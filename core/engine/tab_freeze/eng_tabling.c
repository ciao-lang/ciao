/*
 *  eng_tabling.c
 *
 *  Native (freezing) tabling: local scheduling over frozen segments, the
 *  subgoal-frame layer over the engine's tries, and the tabled-execution
 *  builtins.
 *
 *  Copyright (C) 1996-2002 UPM-CLIP
 *  Copyright (C) 2020 The Ciao Development Team
 */

#include <ciao/eng.h>

#if defined(USE_ENG_TABLING)

/* -------------------------- */
/*          Includes          */
/* -------------------------- */

#include <stdio.h>
#include <string.h>

#include <ciao_prolog.h>
#include <ciao/ciao_gluecode.h> /* ciao_refer() */

#include <ciao/eng.h>
#include <ciao/internals.h>
#include <ciao/basiccontrol.h>
#include <ciao/eng_gc.h> /* PROT_GC (after basiccontrol.h: CONTCODE) */
#include <ciao/instrdefs.h> /* EXECUTE (def_execute_alt) */
#include <ciao/rt_exp.h>
#include <ciao/runtime_control.h>
#include <ciao/eng_start.h>
#include <ciao/eng_bignum.h>
#include <ciao/eng_registry.h>
#include <ciao/io_basic.h>

#include <ciao/eng_frozen.h> /* freeze_segment, for freeze_stacks */

#include <ciao/tab_freeze/eng_tabling.h>

double trail_time;
arena_t global_table_arena;   /* both declared in eng_tabling.h */

/* ----------- */
/* Global Vars */
/* ----------- */

#if defined(FROZEN_SEGMENTS)
//parent tabled call stack
struct gen **ptcp_stk;     
intmach_t iptcp_stk;
intmach_t ptcp_stk_cap;

/* Double the PTCP stack.  It holds generator pointers only (C memory the
   collector does not see), and is always read through ptcp_stk, so it may
   move. */
void ptcp_stk_grow(void) {
  intmach_t nc = 2 * ptcp_stk_cap;
  ptcp_stk = checkrealloc_ARRAY(struct gen *, ptcp_stk_cap, nc, ptcp_stk);
  ptcp_stk_cap = nc;
}
tagged_t args[2];
tagged_t tmp_term;

//first trie node
TrNode trie_node_top;
TrNode auxiliar_trie;
//last generator
struct gen *last_gen_list; /* (only the active scheduling list) */
/* Reuse free lists for per-table abolish (abolish_table/1):
    - freed gens and answer-list nodes are recycled by INIT_CALLID /
      the l_ans allocation
    - freed answer-trie nodes go to trie_node_freelist (tries.c)
    - reset when the arena is wiped by abolish_all_tables (their
      nodes lived in the freed global_table)
*/
struct gen *gen_freelist = NULL;
struct l_ans *l_ans_freelist = NULL;
/* An index of a moded table is the answer with its aggregated position
   blanked: a path in the generator's agg_index trie, whose leaf points at its
   entry (the child, with bit 0 set).  The entry holds the index's live answer
   and its aggregated value: in val when it is a small integer, else as a leaf
   of agg_values, a trie shared by every moded table (values are few, and
   interned). */
struct agg_entry {
  struct l_ans *ans;            /* the live answer, NULL until new_answer */
  tagged_t val;
  TrNode vleaf;                 /* or NULL: then val holds the value */
  struct agg_entry *gnext;      /* the generator's entries, freed with it */
  struct agg_entry *next;       /* free list */
};
static TrNode agg_values = NULL;

struct agg_entry *agg_entry_freelist = NULL;
intmach_t n_zombies = 0; /* # tables abolished-while-in-use, awaiting reclaim_zombies */
/* Registry of every live table (see struct gen):
    - keeps completed tables too, for abolish_table_pred/module + zombie reclaim
    - reset (with the free lists) when abolish_all wipes the arena
*/
struct gen *all_tables = NULL;

node_tr_t *initial_node_tr;             //NodeTR to check nested consumers.

static bool_t tabling_ready = FALSE;    /* ensure_tabling_init has run */

//address for non determinist predicates
try_node_t *address_nd_consume_answer_c;
try_node_t *address_nd_consume_answer_attr_c;
try_node_t *address_nd_resume_cons_c;

tagged_t functor_comma;
tagged_t functor_push_ptcp;
/* $-prefixed projection/entailment functors, cached in ensure_tabling_init
   for the exec_* helpers below */
static tagged_t functor_call_domain_projection;
static tagged_t functor_answer_domain_projection;
static tagged_t functor_call_store_projection;
static tagged_t functor_answer_store_projection;
static tagged_t functor_call_entail;
static tagged_t functor_answer_check_entail;
static tagged_t functor_apply_answer;
static tagged_t functor_current_store;
static tagged_t functor_reinstall_store;
tagged_t atom_pop_ptcp;

/* -------------------------- */
/*            Code            */
/* -------------------------- */

/* --------------------------------------------------------------------------- */
/* Consumer and generator memory: freeze_stacks, the trail cactus stack */
#if defined(FROZEN_SEGMENTS)

CVOID__PROTO(freeze_stacks, node_tr_t *orig_node_tr, node_tr_t *last_node_tr) {
  /* Freeze the consumer's segment down to the generator choicepoint
     (freeze_segment), then thread the node_tr chain. */
  freeze_segment(Arg, PTCP->choice, (frame_t *)orig_node_tr);

  //Updating node_tr list
  LastNodeTR->chain = last_node_tr;
  LastNodeTR = last_node_tr;
}

#endif

/* --------------------------------------------------------------------------- */
/* Scheduler-state printing (debug) */
#if defined(FROZEN_SEGMENTS)
void print_sf(struct sf *sf)
{
  intmach_t i;
  printf("\nSUB_FACT has %ld variables\n",(long)sf->size);
  for (i = 0; i < sf->size; i++)
    printf("\tVAR %ld = %p\n",(long)i,(void*)sf->vars[i]);
}
#endif

/* --------------------------------------------------------------------------- */
/* The substitution-factor layer over the engine's tries */
#if defined(FROZEN_SEGMENTS)

/* The insert walk that captures the call's variables on the way out, and
   the answer loader that binds them back: they take the scheduler's struct
   sf, l_ans and attrs, over the engine's walks (eng_tries.c). */
static trie_store_t tab_store;

/* like trie_put, with cheap cases for ATM and NUM first (put_trie_answer
   walks its own argument vector) */
#define PUT_TRIE_SUB(NODE, TERM) do { \
  tagged_t a__; \
  DEREF(a__, (TERM)); \
  if (TagOf(a__) == ATM || TagOf(a__) == NUM) { \
    (NODE) = trie_node_check_insert(&tab_store, (NODE), a__); \
  } else { \
    (NODE) = trie_put(&tab_store, ts, (NODE), a__); \
  } \
} while(0)

/* This module's store over the engine's shared walks */
void init_tries_module(void) {
  trie_store_init(&tab_store, &global_table_arena);
}

TrNode open_trie(void) {
  return trie_open(&tab_store);
}

void free_trie_children(TrNode root) {
  trie_free_children(&tab_store, root);
}

CFUN__PROTO(put_trie_term, TrNode, TrNode node, tagged_t term) {
  return trie_put_term(Arg, &tab_store, node, term);
}
CFUN__PROTO(get_trie_term, tagged_t, TrNode node) {
  return trie_get_term(Arg, node);
}

/* Substitution factors live in their own arena, which abolish_all_tables
   wipes (sf_wipe); until then a freed one is recycled through a free list
   by cell count.  Not the table arena: a consume choicepoint owns the frame
   it iterates, which outlives the tables. */
static arena_t sf_arena;
static bool_t sf_arena_ready = FALSE;
/* indexed by cell count, linked through the frames' first word */
static struct sf **sf_free_lists = NULL;
static intmach_t sf_free_n = 0;
#define SfBytes(Cells) (sizeof(struct sf) + (Cells) * sizeof(tagged_t))

static struct sf *sf_alloc(intmach_t cells) {
  struct sf *sf;
  if (cells < sf_free_n && (sf = sf_free_lists[cells]) != NULL) {
    sf_free_lists[cells] = *(struct sf **)sf;
    return sf;
  }
  if (!sf_arena_ready) { arena_init(&sf_arena); sf_arena_ready = TRUE; }
  ARENA_ALLOC(&sf_arena, sf, struct sf *, SfBytes(cells));
  return sf;
}

void sf_free(struct sf *sf) {
  intmach_t cells = sf->size + sf->attr_size;
  if (cells >= sf_free_n) {
    intmach_t n = sf_free_n ? sf_free_n : 16;
    while (n <= cells) n *= 2;
    struct sf **v = checkalloc_ARRAY(struct sf *, n);
    for (intmach_t i = 0; i < n; i++)
      v[i] = (i < sf_free_n) ? sf_free_lists[i] : NULL;
    if (sf_free_lists != NULL)
      checkdealloc_ARRAY(struct sf *, sf_free_n, sf_free_lists);
    sf_free_lists = v; sf_free_n = n;
  }
  *(struct sf **)sf = sf_free_lists[cells];
  sf_free_lists[cells] = sf;
}

CFUN__PROTO(put_trie_entry, TrNode,
            TrNode node, tagged_t entry, struct sf **sfp)
{
  struct trie_scratch *ts = trie_ts(w);
  GAPEND_LO(ts->args, ts->term);
  GAPEND_HI(ts->vars, ts->term);
  GAPEND_HI(ts->attrs, ts->attr);

  node = trie_put(&tab_store, ts, node, entry);

  //I cannot use stacks here because a consumer can read
  //all its answers (from a complete generator) and this not
  //chronological
  intmach_t size = (ts->vars.base - ts->vars.cur) / 2;
  intmach_t attr_size = (ts->attrs.base - ts->attrs.cur) / 2;
  struct sf *sf = sf_alloc(size + attr_size);
  sf->size = size;
  sf->attr_size = attr_size;
  sf->vars = (tagged_t *)(sf + 1);
  sf->attrs = sf->vars + size;
  *sfp = sf;
 
  intmach_t index = sf->size - 1;
  while (STACK_NOT_EMPTY(ts->vars.cur++, ts->vars.base)) 
    {
      POP_DOWN(ts->vars.cur);
      *TaggedToPointer(*ts->vars.cur) = *ts->vars.cur;
      sf->vars[index--] = *ts->vars.cur;
    }

  index = sf->attr_size - 1;
  while (STACK_NOT_EMPTY(ts->attrs.cur++, ts->attrs.base)) 
    {
      POP_DOWN(ts->attrs.cur);
      *TaggedToPointer(*ts->attrs.cur) = *ts->attrs.cur;
#if defined(DEBUG_ALL)
      tagged_t term;
      DEREF(term,*ts->attrs.cur);
      printf("\nTRIES %p %p\n",(void*)term,(void*)*ts->attrs.cur);
#endif
      sf->attrs[index--] = *ts->attrs.cur;
    }

  return node;
}

CFUN__PROTO(put_trie_answer, TrNode, TrNode node, struct sf* ans, struct attrs* new_attrs)
{
  struct trie_scratch *ts = trie_ts(w);
  GAPEND_HI(ts->attrs, ts->attr);   /* args/vars are set up by trie_put_sf */

  intmach_t index;
  tagged_t t;
  for (index = 0; index < ans->attr_size; index++)
    {
      t = ans->attrs[index];
      DEREF(t,t);
      if (TagOf(t) == CVA)
        *TaggedToPointer(t) = AttrTrie | ((ts->attrs.base - ts->attrs.cur) << 2);
      PUSH_UP(ts->attrs.cur, t, ts->attr.buf);
      PUSH_UP(ts->attrs.cur, ts->attrs.cur, ts->attr.buf);
    }

  /* the value loop and its var cleanup are the engine's (eng_tries) */
  node = trie_put_sf(Arg, &tab_store, node, ans->size, ans->vars);

  if (new_attrs != NULL)
    {
      new_attrs->size = (ts->attrs.base - ts->attrs.cur) / 2;
      ALLOC_TABLING_STK(new_attrs->attrs, tagged_t*, 
                        new_attrs->size * sizeof(tagged_t));
      index = new_attrs->size - 1;
    }

  while (STACK_NOT_EMPTY(ts->attrs.cur++, ts->attrs.base)) 
    {
      POP_DOWN(ts->attrs.cur);
      if (IsVar(*ts->attrs.cur) && IsTrieAttr(*TaggedToPointer(*ts->attrs.cur)))
        {
          *TaggedToPointer(*ts->attrs.cur) = *ts->attrs.cur;
        }
      new_attrs->attrs[index--] = *ts->attrs.cur;
    }

  return node;
}

#if defined(TABLING_FLAT_LOAD)
/* One pass over the answer path (leaf->root): *plen is its length n, which
   gives the heap-cell bound 4n+64 (trie_path_len), and *pflat whether the
   answer is a flat tuple of atoms and numbers, which rebuilds in one
   direct-bind pass (get_trie_answer's fast path).  The walk is the engine's
   (trie_answer_meta_); this keeps the int/short out-params of struct
   l_ans. */
void trie_answer_meta(TrNode leaf, int *plen, short *pflat) {
  intmach_t n; bool_t flat;
  trie_answer_meta_(leaf, &n, &flat);
  *plen = (int)n;
  *pflat = flat ? 1 : 0;
}
#endif

/* Rebuild the answer LA into a destination given as a cell vector (size,
   vars, attr_size, attrs), not a struct sf; GET_TRIE_ANSWER_SF
   (eng_tabling.h) keeps the sf form.  The general decode is the engine's
   (eng_tries); this unpacks struct l_ans.  The flat test is made here as
   well as in trie_get_sf, so the common case makes no call to another
   file. */
CBOOL__PROTO(get_trie_answer, struct l_ans *la,
             intmach_t sf_size, tagged_t *sf_vars,
             intmach_t sf_attr_size, tagged_t *sf_attrs)
{
#if defined(TABLING_FLAT_LOAD)
  if (la->flat && la->plen == sf_size && sf_attr_size == 0)
    TRIE_BIND_FLAT_RETURN(la->node, sf_size, sf_vars);
#endif
  CBOOL__LASTCALL(trie_get_sf, &tab_store, la->node, la->plen, la->flat,
                  sf_size, sf_vars, sf_attr_size, sf_attrs);
}

#endif

/* --------------------------------------------------------------------------- */
/* Calling back into Prolog: the TCLP projection and entailment hooks */
#if defined(DEBUG_EXEC)
#define TRACE_EXEC 1
#else
#define TRACE_EXEC 0
#endif

/* Each exec_* builds its call structure on the heap with the engine's
   grab-heap-pointer idiom (cf. make_integer / make_structure, internals.c):
   cache heap_top in a local h, HeapPush the functor and input args, LoadHVA
   each fresh OUTPUT arg in place (a self-referential HVA living in the
   structure's own slot), then write h back to heap_top and tag the term as
   Tagp(STR, h - ncells) (functor + args).  DO_COMMIT_CALL_R runs it via
   ciao_commit_call_term_reentry.  load_term (which allocates heap) is called
   before h is cached, so the structure stays contiguous.

   The hook, and load_term, may grow the heap or collect garbage, which
   move heap terms and do not update C variables: a term the C code
   still needs after one of them is a GC root for it (PROT_GC; the goal
   in DO_COMMIT_CALL_R), and the outputs are read from the goal as the
   call leaves it (ArgOfTerm). */

CBOOL__PROTO(exec_call_domain_projection, tagged_t list_of_attrs, tagged_t *attributes)
{
  int result;
  tagged_t exec_functor, out;

  tagged_t *h = Arg->heap_top;
  HeapPush(h, functor_call_domain_projection);
  HeapPush(h, list_of_attrs);
  LoadHVA(out, h);
  Arg->heap_top = h;
  exec_functor = Tagp(STR, h-3);

  if (TRACE_EXEC) PRINT_TERM(Arg, "\t\t exec_call_domain_projection = ", exec_functor);

  DO_COMMIT_CALL_R(Arg, exec_functor, result);

  if (result) {
    *attributes = ArgOfTerm(2, exec_functor);
    if (TRACE_EXEC) PRINT_TERM(Arg, "\t\t EXIT - exec_call_domain_projection = ", exec_functor);
  } else {
    printf("ERROR in exec_call_domain_projection[ \n");
  }
  return result;
}

CBOOL__PROTO(exec_answer_domain_projection, tagged_t list_of_attrs, tagged_t *attributes)
{
  int result;
  tagged_t exec_functor, out;

  tagged_t *h = Arg->heap_top;
  HeapPush(h, functor_answer_domain_projection);
  HeapPush(h, list_of_attrs);
  LoadHVA(out, h);
  Arg->heap_top = h;
  exec_functor = Tagp(STR, h-3);

  if (TRACE_EXEC) PRINT_TERM(Arg, "\t\t exec_answer_domain_projection = ", exec_functor);

  DO_COMMIT_CALL_R(Arg, exec_functor, result);

  if (result) {
    *attributes = ArgOfTerm(2, exec_functor);
    if (TRACE_EXEC) PRINT_TERM(Arg, "\t\t EXIT - exec_answer_domain_projection = ", exec_functor);
  } else {
    printf("ERROR in exec_answer_domain_projection[ \n");
  }
  return result;
}

CBOOL__PROTO(exec_call_store_projection, tagged_t list_of_attrs, tagged_t attributes, TrNode *project)
{
  int result;
  tagged_t exec_functor, out;

  tagged_t *h = Arg->heap_top;
  HeapPush(h, functor_call_store_projection);
  HeapPush(h, list_of_attrs);
  HeapPush(h, attributes);
  LoadHVA(out, h);
  Arg->heap_top = h;
  exec_functor = Tagp(STR, h-4);

  if (TRACE_EXEC) PRINT_TERM(Arg, "\t\t exec_call_store_projection = ", exec_functor);

  DO_COMMIT_CALL_R(Arg, exec_functor, result);

  if (result) {
    if (TRACE_EXEC || tabling_trace == atom_on) PRINT_TERM(Arg, "\t\t ", exec_functor);
    *project = save_term(Arg, ArgOfTerm(3, exec_functor));
  } else {
    printf("ERROR in exec_call_store_projection \n");
  }

  return TRUE;
}

CBOOL__PROTO(exec_answer_store_projection, tagged_t list_of_attrs, tagged_t attributes, TrNode* ans_store)
{
  int result;
  tagged_t exec_functor, out;

  tagged_t *h = Arg->heap_top;
  HeapPush(h, functor_answer_store_projection);
  HeapPush(h, list_of_attrs);
  HeapPush(h, attributes);
  LoadHVA(out, h);
  Arg->heap_top = h;
  exec_functor = Tagp(STR, h-4);

  if (TRACE_EXEC) PRINT_TERM(Arg, "\t\t exec_answer_store_projection = ", exec_functor);

  DO_COMMIT_CALL_R(Arg, exec_functor, result);

  if (result) {
    if (TRACE_EXEC || tabling_trace == atom_on) PRINT_TERM(Arg, "\t\t ", exec_functor);
    *ans_store = save_term(Arg, ArgOfTerm(3, exec_functor));
  } else {
    printf("ERROR in exec_answer_store_projection\n");
  }

  return TRUE;
}

CBOOL__PROTO(exec_call_entail, tagged_t list_of_attrs, tagged_t attributesA, TrNode attributesB, TrNode storeB)
{
  int result;
  tagged_t exec_functor;

  /* load_term allocates: call it before caching h (as before) */
  tagged_t attrB, strB;
  PROT_GC(attrB = load_term(Arg, attributesB), list_of_attrs, attributesA);
  PROT_GC(strB = load_term(Arg, storeB), list_of_attrs, attributesA, attrB);

  tagged_t *h = Arg->heap_top;
  HeapPush(h, functor_call_entail);
  HeapPush(h, list_of_attrs);
  HeapPush(h, attributesA);
  HeapPush(h, attrB);
  HeapPush(h, strB);
  Arg->heap_top = h;
  exec_functor = Tagp(STR, h-5);

  if (TRACE_EXEC) PRINT_TERM(Arg, "\t\t exec_call_entail = ", exec_functor);

  DO_COMMIT_CALL_R(Arg, exec_functor, result);

  return result;
}

CBOOL__PROTO(exec_answer_check_entail, tagged_t list_of_attrs, tagged_t attributesA, TrNode attributesB, TrNode storeB, tagged_t *newattributes)
{
  int result;
  tagged_t exec_functor, out_result, out_attrs;

  tagged_t attrB, strB;
  PROT_GC(attrB = load_term(Arg, attributesB), list_of_attrs, attributesA);
  PROT_GC(strB = load_term(Arg, storeB), list_of_attrs, attributesA, attrB);

  tagged_t *h = Arg->heap_top;
  HeapPush(h, functor_answer_check_entail);
  HeapPush(h, list_of_attrs);
  HeapPush(h, attributesA);
  HeapPush(h, attrB);
  HeapPush(h, strB);
  LoadHVA(out_result, h);
  LoadHVA(out_attrs, h);
  Arg->heap_top = h;
  exec_functor = Tagp(STR, h-7);

  if (TRACE_EXEC) PRINT_TERM(Arg, "\t\t exec_answer_check_entail = ", exec_functor) ;

  DO_COMMIT_CALL_R(Arg, exec_functor, result);

  if (result != 0) {
    DEREF(out_result, ArgOfTerm(5, exec_functor));
    result = IntOfTerm(out_result);
    if (result == 2)
      *newattributes = ArgOfTerm(6, exec_functor);
  }

  return result;
}

CBOOL__PROTO(exec_apply_answer, tagged_t list_of_attrs, TrNode ans_attrs, TrNode ans_store)
{
  int result;
  tagged_t exec_functor;

  tagged_t ansA, ansS;
  PROT_GC(ansA = load_term(Arg, ans_attrs), list_of_attrs);
  PROT_GC(ansS = load_term(Arg, ans_store), list_of_attrs, ansA);

  tagged_t *h = Arg->heap_top;
  HeapPush(h, functor_apply_answer);
  HeapPush(h, list_of_attrs);
  HeapPush(h, ansA);
  HeapPush(h, ansS);
  Arg->heap_top = h;
  exec_functor = Tagp(STR, h-4);

  if (TRACE_EXEC) PRINT_TERM(Arg, "\t\t exec_apply_answer = ", exec_functor);

  DO_COMMIT_CALL_R(Arg, exec_functor, result);

  if (TRACE_EXEC) printf("\t\t result = %d\n", result);

  return result;
}

CBOOL__PROTO(exec_current_store, TrNode *orig)
{
  int result;
  tagged_t exec_functor, out;

  tagged_t *h = Arg->heap_top;
  HeapPush(h, functor_current_store);
  LoadHVA(out, h);
  Arg->heap_top = h;
  exec_functor = Tagp(STR, h-2);

  if (TRACE_EXEC) PRINT_TERM(Arg, "\t\t exec_current_store = ", exec_functor);

  DO_COMMIT_CALL_R(Arg, exec_functor, result);

  if (result) {
    *orig = save_term(Arg, ArgOfTerm(1, exec_functor));
  } else {
    printf("ERROR in exec_current_store \n");
  }

  return TRUE;
}

CBOOL__PROTO(exec_reinstall_store, tagged_t list_of_attrs, TrNode attributes, TrNode store)
{
  int result;
  tagged_t exec_functor;

  tagged_t attrs, str;
  PROT_GC(attrs = load_term(Arg, attributes), list_of_attrs);
  PROT_GC(str = load_term(Arg, store), list_of_attrs, attrs);

  tagged_t *h = Arg->heap_top;
  HeapPush(h, functor_reinstall_store);
  HeapPush(h, list_of_attrs);
  HeapPush(h, attrs);
  HeapPush(h, str);
  Arg->heap_top = h;
  exec_functor = Tagp(STR, h-4);

  if (TRACE_EXEC) PRINT_TERM(Arg, "\t\t exec_reinstall_store = ", exec_functor);

  DO_COMMIT_CALL_R(Arg, exec_functor, result);

  if (!result) {
    printf("ERROR in exec_reinstall_store \n");
  }

  return TRUE;
}

/* --------------------------------------------------------------------------- */
/* Small term helpers */
CBOOL__PROTO(array_to_list, intmach_t size, tagged_t *array, tagged_t*list)
{
  *list = atom_nil;
  for ( ; size > 0; size--)
    {
      MakeLST(*list, array[size - 1], *list);
    }
  return TRUE;
}

CFUN__PROTO(save_term, TrNode, tagged_t term)
{
  TrNode copy;

  if (auxiliar_trie == NULL) auxiliar_trie = open_trie();
  copy = put_trie_term(w, auxiliar_trie, term);

  return copy;
}

CFUN__PROTO(load_term, tagged_t, TrNode copy)
{
  tagged_t term;

  term = get_trie_term(Arg, copy);

  return term;
}

struct gen *get_leader(struct gen *gen)
{
  while (gen != gen->leader) gen = gen->leader;
  return gen;  
}                            

void set_leader(struct gen* gen, struct gen *leader)
{
  while (gen->leader != leader)
    {
      struct gen *aux = gen->leader;
      gen->leader = leader;
      gen = aux;
    }
}                            

intmach_t is_executing(struct gen *gen)
{
  tagged_t term;
  DEREF(term,gen->on_exec);
  return IsVarTerm(term);  
}                            

/* --------------------------------------------------------------------------- */
/* Tabling external-root enumeration (GC + relocation)

   Expose tabling heap/stack references as extra roots for
   GC/relocation (see eng_gc.c for details)
*/

/* traverse active SCC's generators (last_gen_list), youngest first */
#define ForEachGen(G) \
  for ((G) = last_gen_list; (G) != NULL; (G) = (G)->prev)
/* traverse consumers, skips reclaimed consumer slots */
#define ForEachLiveCons(CL, G) \
  for ((CL) = (G)->first_cons; (CL) != NULL; (CL) = (CL)->next) \
    if ((CL)->cons != NULL)

/* Apply f to every trail_sg entry along a node_tr chain, marking nodes visited so the DAG's
   shared tails are walked once. */
static CVOID__PROTO(tgc_nt_chain, node_tr_t *nt, gc_heap_root_visitor f, void *ctx) {
  while (nt != NULL && nt->size >= 0) {
    intmach_t n = nt->size, i;
    for (i = 0; i < n; i++) f(w, &nt->trail_sg[i], ctx);
    nt->size = ~nt->size; /* mark visited (length >= 0, so this is < 0) */
    nt = nt->next;
  }
}
static void tgc_nt_clear(node_tr_t *nt) {
  while (nt != NULL && nt->size < 0) { nt->size = ~nt->size; nt = nt->next; }
}
/* Enumerate every live node_tr (from gen/cons fields + the two globals) once. */
static CVOID__PROTO(tgc_walk_nodetrs, gc_heap_root_visitor f, void *ctx) {
  struct gen *g; struct cons_list *cl;
  ForEachGen(g) {
    tgc_nt_chain(w, g->last_node_tr, f, ctx);
    tgc_nt_chain(w, g->cons_node_tr, f, ctx);
    ForEachLiveCons(cl, g) tgc_nt_chain(w, cl->cons->node_tr, f, ctx);
  }
  tgc_nt_chain(w, LastNodeTR, f, ctx);
  tgc_nt_chain(w, initial_node_tr, f, ctx);
  ForEachGen(g) { /* clear marks */
    tgc_nt_clear(g->last_node_tr);
    tgc_nt_clear(g->cons_node_tr);
    ForEachLiveCons(cl, g) tgc_nt_clear(cl->cons->node_tr);
  }
  tgc_nt_clear(LastNodeTR);
  tgc_nt_clear(initial_node_tr);
}

/* g->sf and a consumer's cons->sf can alias one sf (a generator reused as consumer), so a walk
   reaches it twice; mark to visit only once (e.g., avoid double relocation) */
static CVOID__PROTO(tgc_walk_sf, struct sf *sf, gc_heap_root_visitor f, void *data) {
  intmach_t i, n;
  if (sf == NULL || sf->size < 0) return; /* NULL, or already visited this walk */
  n = sf->size;
  for (i = 0; i < n; i++) f(w, &sf->vars[i], data);
  for (i = 0; i < sf->attr_size; i++) f(w, &sf->attrs[i], data);
  sf->size = ~n; /* mark visited (n >= 0 -> ~n < 0) */
}
static void tgc_clear_sf(struct sf *sf) { if (sf != NULL && sf->size < 0) sf->size = ~sf->size; }

static CVOID__PROTO(tgc_walk_gen, struct gen *g, gc_heap_root_visitor f, void *data) {
  struct cons_list *cl;
  f(w, &g->on_exec, data); /* generator's free "on execution" var (heap) */
  f(w, &g->realcall, data); /* trace term (set only under tabling_trace) */
  tgc_walk_sf(w, g->sf, f, data);
  ForEachLiveCons(cl, g) {
    tgc_walk_sf(w, cl->cons->sf, f, data);
    f(w, &cl->cons->ans_space, data);
    f(w, &cl->cons->attr_vars, data);
  }
}
/* Restore the sf visited marks set by tgc_walk_gen (mirrors its sf enumeration exactly). */
static void tgc_clear_gen(struct gen *g) {
  struct cons_list *cl;
  tgc_clear_sf(g->sf);
  ForEachLiveCons(cl, g) tgc_clear_sf(cl->cons->sf);
}
/* choicepoints that keep an sf in x[0] */
static bool_t tgc_is_consume_cp(try_node_t *alt) {
  return alt == address_nd_consume_answer_c
      || alt == address_nd_consume_answer_attr_c
      ;
}
/* Walk the sf (x[0]) of every live consume choicepoint. */
static CVOID__PROTO(tgc_walk_consume_cps, gc_heap_root_visitor f, void *data) {
  choice_t *b = w->choice;
  while (OffChoicetop(b, Choice_Start)) {
    if (tgc_is_consume_cp(b->next_alt))
      tgc_walk_sf(w, TermToPointer(struct sf, b->x[0]), f, data);
    b = ChoiceCont(b);
  }
}
/* Restore the sf visited marks set by tgc_walk_consume_cps. */
static CVOID__PROTO(tgc_clear_consume_cps) {
  choice_t *b = w->choice;
  while (OffChoicetop(b, Choice_Start)) {
    if (tgc_is_consume_cp(b->next_alt))
      tgc_clear_sf(TermToPointer(struct sf, b->x[0]));
    b = ChoiceCont(b);
  }
}

/* walk_heap_roots hook: every tabling tagged heap root, once. Generators and their consumers
   (last_gen_list), consume choicepoints, plus the cactus/forward trail cover all live
   tabling heap refs. */
static CVOID__PROTO(tgc_walk_heap_roots, gc_heap_root_visitor f, void *data) {
  struct gen *g;
  ForEachGen(g) tgc_walk_gen(w, g, f, data);
  tgc_walk_consume_cps(w, f, data);
  ForEachGen(g) tgc_clear_gen(g); /* restore sf->size visited marks */
  tgc_clear_consume_cps(w);
  tgc_walk_nodetrs(w, f, data); /* cactus/forward trail (own visited mark) */
}

/* reloc_stack_ptrs hook: raw local-stack pointers tabling caches */
static CVOID__PROTO(tgc_stack_reloc, intmach_t rf) {
  struct gen *g; struct cons_list *cl;
  /* (StackFReg/HeapFReg are relocated by the engine itself -- see eng_gc.c
     stack_overflow -- because they are read by NodeLocalTop for every frozen
     choicepoint, whoever froze it.  Visiting them here too would relocate
     twice.) */
  ForEachGen(g) {
    AssignRelocPtrOnArea(g->local_top,  rf, OnStack);
    AssignRelocPtrOnArea(g->stack_freg, rf, OnStack);
    ForEachLiveCons(cl, g) AssignRelocPtrOnArea(cl->cons->frame, rf, OnStack);
  }
}
static CVOID__PROTO(tgc_choice_reloc, intmach_t crf, intmach_t trf) {
  struct gen *g;
  ForEachGen(g) {
    AssignRelocPtrOnArea(g->choice,    crf, OnChoice);
  }
}
/* walk_frame_roots hook (needed since frozen suspended consumers'
   frames sit off the active w->choice chain) */
static CVOID__PROTO(tgc_walk_frame_roots, gc_frame_root_visitor visit, void *data) {
  struct gen *g; struct cons_list *cl;
  ForEachGen(g)
    ForEachLiveCons(cl, g) {
        frame_t *fr = cl->cons->frame;
        /* Skip frames outside the local-stack arena: a
           resumed/reclaimed consumer can keep a stale cons->frame
           into malloc'd memory, and walking it would corrupt the
           gen/cons structs. On a stack move Stack_Start/End still
           hold the OLD bounds here, matching the OLD cons->frame. */
        if (OnStack(fr))
          CVOID__CALL(visit, fr, cl->cons->next_insn, data);
      }
}

/* walk_heap_frontiers hook: the raw saved heap frontiers (each gen's
   heap_top/heap_freg).  Note that they are boundary pointers, not tagged
   terms.  The global HeapFReg is the engine's own; see eng_gc.c. */
static CVOID__PROTO(tgc_walk_heap_frontiers, gc_frontier_visitor visit, void *data) {
  struct gen *g;
  ForEachGen(g) {
    CVOID__CALL(visit, &g->heap_top, data);
    CVOID__CALL(visit, &g->heap_freg, data);
  }
}

// TODO: per-predicate JIT patching to avoid 'address_call' overhead? (JFMC)

/* Last call of the generator's goal without re-entering the engine.

   See EXECUTE_LASTCALL (eng_tabling.h).  The choicepoint pushed there needs an
   alternative that is BYTECODE, not a C predicate: a C alternative would face
   the same TRUE/FALSE ABI limit that made this necessary in the first place.
   def_retry_c (bc_aux.h) shows a try_node_t carries its own minted code -- it
   emits RETRY_CQ <cfun>; this emits EXECUTE <pred> instead. */
try_node_t *address_tabling_lastcall_alt = NULL;

static try_node_t *def_execute_alt(definition_t *target, int arity) {
  try_node_t *item;
  bcp_t P;
  item = (try_node_t *)checkalloc(sizeof(try_node_t)
                                  + FTYPE_size(f_o)
                                  + FTYPE_size(f_E)
#if defined(GAUGE)
                                  + 2*sizeof(intmach_t)
#endif
                                  );
  item->arity = arity;
  item->clause = NULL;
  P = item->emul_p = (bcp_t)(((char *)item)+sizeof(try_node_t));
  item->emul_p2 = P;
  item->next = NULL;
  EMIT_o(EXECUTE);
  EMIT_E(target);
#if defined(GAUGE)
  item->entry_counter = (intmach_t *)P;
  item->entry_counter[0] = 0;
  item->entry_counter[1] = 0;
#endif
  item->previous = NULL;
  return item;
}

/* A generator of tabled_call/1 runs its slave under a frame of no slots whose
   continuation records the answer:

       CALLQ call/1 ; LASTCALL new_answer

   so each derivation of the slave returns here and ends in new_answer, as
   tabling over delimited control records an answer when the worker returns
   (Desouter et al., TPLP 2015).  The slave's clauses therefore do not end in
   new_answer (tabling_tr), and their own last goal is a true last call.
   TCLP's execute_call/4 keeps plain EXECUTE_LASTCALL: its slave clauses still
   end in new_answer_attr. */
static bcp_t tabling_gen_code = NULL;
static definition_t *new_answer_def = NULL;

/* The same code per slave predicate, calling it by definition (CALLQ
   <slave> ; LASTCALL new_answer): call/1 would look it up by functor, under
   the predicate table's lock, on every generator.  Kept for the life of the
   engine: a predicate's definition does not move.  (tablingcc's
   tdc_producer_code is the same cache for its producer frames.) */
typedef struct slave_code {
  tagged_t f;
  bcp_t code;
  struct slave_code *next;
} slave_code_t;
static slave_code_t *slave_code_list = NULL;
#define SLAVE_CODE_CACHE 256
static slave_code_t *slave_code_cache[SLAVE_CODE_CACHE];

static bcp_t tabling_slave_code(tagged_t f) {
  intmach_t slot = (intmach_t)((f >> 3) ^ (f >> 11)) & (SLAVE_CODE_CACHE - 1);
  slave_code_t *c = slave_code_cache[slot];
  if (c != NULL && c->f == f) return c->code;
  for (c = slave_code_list; c != NULL; c = c->next)
    if (c->f == f) { slave_code_cache[slot] = c; return c->code; }
  /* an atom is arity 0 */
  definition_t *def = insert_definition(predicates_location, SetArity(f, 0),
                                        (int)Arity(f), TRUE);
  bcp_t P = (bcp_t)checkalloc_ARRAY(char,
              FTYPE_size(f_o) + FTYPE_size(f_Q) + FTYPE_size(f_E)
              + FTYPE_size(f_e) + FTYPE_size(f_o) + FTYPE_size(f_E));
  bcp_t code = P;
  EMIT_o(CALLQ); EMIT_Q(0); EMIT_E(def);
  EMIT_e(EToY0 * sizeof(tagged_t));
  /* e+o is one word: E lands aligned */
  EMIT_o(LASTCALL); EMIT_E(new_answer_def);
  c = checkalloc_TYPE(slave_code_t);
  c->f = f; c->code = code; c->next = slave_code_list;
  slave_code_list = c;
  slave_code_cache[slot] = c;
  return code;
}

/* tabled_call_c's refusal of an attributed call, EXECUTE_LASTCALL's way. */
static try_node_t *address_tabling_refuse_alt = NULL;

/* Push the frame a generator runs its slave under and load the slave's
   arguments: tabled_call_c then returns TRUE, and the emulator proceeds into
   the slave.  The slave is called by definition; a goal of no predicate shape
   is left to call/1 (tabling_gen_code). */
static CVOID__PROTO(tabling_gen_start, tagged_t g) {
  DEREF(g, g);
  bcp_t code = TaggedIsSTR(g) ? tabling_slave_code(TaggedToHeadfunctor(g))
             : TaggedIsATM(g) ? tabling_slave_code(g)
             : tabling_gen_code;
  frame_t *F;
  CODE_ALLOC(F);
  CODE_CFRAME_SIZED(F, code, EToY0 * sizeof(tagged_t)); /* no slots */
  if (TaggedIsSTR(g)) {         /* the slave's arguments */
    intmach_t n = (intmach_t)Arity(TaggedToHeadfunctor(g));
    for (intmach_t i = 0; i < n; i++) X(i) = *TaggedToArg(g, i + 1);
  }
}

void ensure_tabling_code_init(void) {
  if (address_tabling_lastcall_alt != NULL) return;
  /* meta(primitive(goal)) on tabled_call/1 hands us a directly-callable goal
     (no '$:' wrapper), so plain address_call suffices here */
  address_tabling_lastcall_alt = def_execute_alt(address_call, 1);
  new_answer_def =
    insert_definition(predicates_location,
                      GET_ATOM("tabling_rt:new_answer"), 0, TRUE);
  bcp_t P = (bcp_t)checkalloc_ARRAY(char,
              FTYPE_size(f_o) + FTYPE_size(f_Q) + FTYPE_size(f_E)
              + FTYPE_size(f_e) + FTYPE_size(f_o) + FTYPE_size(f_E));
  tabling_gen_code = P;
  EMIT_o(CALLQ); EMIT_Q(0); EMIT_E(address_call);
  EMIT_e(EToY0 * sizeof(tagged_t));
  /* e+o is one word: E lands aligned */
  EMIT_o(LASTCALL); EMIT_E(new_answer_def);
  address_tabling_refuse_alt = def_execute_alt(
      insert_definition(predicates_location,
                        GET_ATOM("tabling_rt:$attr_call_refuse"), 1, TRUE), 1);
}

/* '$forward_trail'(+Forw, +Back): what the engine's untrail calls for a
   forward-trail entry it does not undo in place (ON_UNDO_GOAL, eng.h): a TCLP
   solver's, or MAKE_UNDO_PUSH_PTCP's in a build without that: run Back.
   Native tabling's own Back is from the closed set RUN_TRAIL_GOAL runs during
   replay, run here directly, where a Prolog clause would meta-call it (a
   second predicate lookup); any other is called, EXECUTE_LASTCALL's way.
   Forw is the replay's. */
CBOOL__PROTO(forward_trail_c) {
  tagged_t b;
  DEREF(b, X(1));
  if (b == atom_pop_ptcp) {
    POP_PTCP;
    CBOOL__PROCEED;
  }
  if (TaggedIsSTR(b) && TaggedToHeadfunctor(b) == functor_push_ptcp) {
    tagged_t a = ArgOfTerm(1, b);
    DEREF(a, a);
    PUSH_PTCP(TermToPointerOrNull(struct gen, a));
    CBOOL__PROCEED;
  }
  ensure_tabling_code_init();
  X(0) = b;
  push_choicept(Arg, address_tabling_lastcall_alt);
  return FALSE;
}

/* The hook table tabling registers with the engine (gc_ext_hooks; see eng_gc.h). */
static const gc_ext_hooks_t tgc_hooks = {
  .walk_heap_roots = tgc_walk_heap_roots,
  .reloc_stack_ptrs = tgc_stack_reloc,
  .reloc_choice_ptrs = tgc_choice_reloc,
  .walk_frame_roots = tgc_walk_frame_roots,
  .walk_heap_frontiers = tgc_walk_heap_frontiers,
};

/* Consumer suspension: the consumer's frames stay alive in place (freeze), and
   a resume points the machine back at them.
     tab_cont_capture(w, cons)    -- at suspension (MAKE_CONSUMER)
     tab_cont_reinstate(w, cons)  -- at resume, after get_trie_answer */
static CVOID__PROTO(tab_cont_capture, struct cons *cons) {
  cons->frame     = w->frame;
  cons->next_insn = w->next_insn;
  freeze_stacks(w, LastNodeTR, cons->node_tr);
}

/* Resume `cons` once. PRE: get_trie_answer already bound its cells. */
static CVOID__PROTO(tab_cont_reinstate, struct cons *cons) {
  w->next_insn = cons->next_insn;
  w->frame     = cons->frame;
  UpdateLocalTop(w->choice, w->frame);
}

CFUN__PROTO(get_cons,
            struct cons_list*,
            struct sf *sf, struct gen *gen, struct gen *last_gen) {
  struct cons_list* res;
  ALLOC_TABLING_STK(res,struct cons_list*,sizeof(struct cons_list));
  ALLOC_TABLING_STK(res->cons,struct cons*,sizeof(struct cons));

  res->cons->sf = sf;
  /* The vector view every downstream use reads; it aliases the sf. */
  res->cons->cells       = sf ? sf->vars  : NULL;
  res->cons->ncells      = sf ? sf->size  : 0;
  res->cons->cell_attrs  = sf ? sf->attrs : NULL;
  res->cons->ncell_attrs = sf ? sf->attr_size : 0;

#if defined(DEBUG_ALL)
  printf("\nFreezing state\n");
#endif

  INIT_NODE_TR(res->cons->node_tr);
  if (last_gen == MODE_CONSUMER)
    res->type = CONSUMER;
  else
    {
      res->type = GENERATOR;
      last_gen->cons_node_tr->next = res->cons->node_tr;
    }

#if defined(DEBUG_ALL)
  printf("\nConsumer %p con node_tr %p\n",res,res->cons->node_tr);
#endif

  res->cons->last_ans = NULL;
  res->cons->ptcp = PTCP;
  res->cons->gen = gen;
  /* init the tagged_t fields: the GC hooks walk them as heap roots, so they must not hold garbage. */
  res->cons->ans_space = atom_nil;
  res->cons->attr_vars = atom_nil;
  res->next = NULL;

  /* NB: suspension (tab_cont_capture) is NOT done here. A consumer is
     reachable from the GC root walk only through its generator's consumer
     list, which the caller links AFTER we return (MAKE_CONSUMER), so a
     collection triggered here would not relocate cons->sf->vars and would
     leave them dangling. */
#if defined(DEBUG_ALL)
  printf("\nEnd freezing - get_consumer\n");
#endif

  return res;
}


/* Free the frames of the consumers an SCC completion discards.  A consumer's
   frame (cons->sf) outlives the scheduling, and only its cons record, on the
   tabling stack the completion pops, points at it; once the SCC completes those
   consumers are dead.  A frame one of the SCC's generators still owns (a
   generator registered as a consumer of itself) is left to it, and a frame
   reachable twice is freed once, both by the collector's visited mark
   (sf->size = ~size). */
static void scc_mark_sf(struct sf *sf) {
  if (sf != NULL && sf->size >= 0) sf->size = ~sf->size;
}
static CVOID__PROTO(free_scc_consumer_frames, struct gen *leader) {
  struct gen *g;
  struct cons_list *cl;
  struct sf *sbuf[64], **v = sbuf;
  intmach_t n = 0, cap = 64;
  for (g = last_gen_list; g != leader->prev; g = g->prev) scc_mark_sf(g->sf);
  for (g = last_gen_list; g != leader->prev; g = g->prev) {
    ForEachLiveCons(cl, g) {
      struct sf *sf = cl->cons->sf;
      if (sf == NULL || sf->size < 0) continue; /* none, owned, or taken */
      scc_mark_sf(sf);
      if (n == cap) {
        struct sf **nv = checkalloc_ARRAY(struct sf *, 2 * cap);
        for (intmach_t i = 0; i < n; i++) nv[i] = v[i];
        if (v != sbuf) checkdealloc_ARRAY(struct sf *, cap, v);
        v = nv; cap *= 2;
      }
      v[n++] = sf;
    }
  }
  for (g = last_gen_list; g != leader->prev; g = g->prev) tgc_clear_sf(g->sf);
  for (intmach_t i = 0; i < n; i++) {
    tgc_clear_sf(v[i]);
    checkdealloc_sf(v[i]);
  }
  if (v != sbuf) checkdealloc_ARRAY(struct sf *, cap, v);
}

CFUN__PROTO(complete, int,
            struct gen *call, struct gen *parentcall) {
  if (call == call->leader) 
    {
      /* before the pop frees their records */
      CVOID__CALL(free_scc_consumer_frames, call);
      HeapFReg = call->heap_freg;
      StackFReg = call->stack_freg;
      Arg->heap_top = call->heap_top;
      Arg->local_top = call->local_top;
      DEALLOC_TABLING_STK(call->tabl_stk_top);
      LastNodeTR = call->last_node_tr;

      while (last_gen_list != call->prev)
        {
          last_gen_list->state = COMPLETE;
          last_gen_list->on_exec = NOEXECUTING;
          last_gen_list = last_gen_list->prev;
        } 
      if (last_gen_list != NULL) last_gen_list->post = NULL;
    }
  return TRUE;
}
#endif

/* -------------------------- */
/*            API             */
/* -------------------------- */

/* Per-table abolish (abolish_table/1, abolish_table_pred/1,
   abolish_module_tables/1). 

   Completed tables reclaimed to the reuse free lists. */

/* Free a complete table's answer-trie nodes back to
   trie_node_freelist (reused by future answer tries).

   Native answer-trie leaves flag a stored answer with
   child==(TrNode)1, and a moded table's index leaves point at their entry
   with bit 0 set (agg_store_c): neither is a level to descend into. Plain
   tabling only; attributed (TCLP) tables are refused by
   abolish_table_c. */
#define TRIE_CHILD_IS_LEVEL(C) ((C) != NULL && !((uintptr_t)(C) & 1))
static void free_answer_trie_level(TrNode x) {
  if (IS_TRIE_HASH(x)) {
    TrHash h = (TrHash)x;
    TrNode *bkt = TrHash_buckets(h);
    intmach_t nb = TrHash_num_buckets(h), i;
    for (i = 0; i < nb; i++) {
      TrNode n = bkt[i];
      while (n != NULL) {
        TrNode next = TrNode_next(n), c = TrNode_child(n);
        if (TRIE_CHILD_IS_LEVEL(c)) free_answer_trie_level(c);
        free_trie_node(&tab_store, n);
        n = next;
      }
    }
    trie_free_hash_buckets(&tab_store, (void **)bkt, nb); /* recycle the (variable-size) bucket array + header */
    trie_free_hash(&tab_store, h);
  } else {
    TrNode n = x;
    while (n != NULL) {
      TrNode next = TrNode_next(n), c = TrNode_child(n);
      if (TRIE_CHILD_IS_LEVEL(c)) free_answer_trie_level(c);
      free_trie_node(&tab_store, n);
      n = next;
    }
  }
}
static void free_answer_trie(TrNode root) {   /* also reclaim the root: no residue */
  TrNode c = TrNode_child(root);
  if (TRIE_CHILD_IS_LEVEL(c)) free_answer_trie_level(c);
  /* unlink the root from the global tries list (open_trie linked it
     at the head), then recycle it too */
  if (tab_store.TRIES == root) tab_store.TRIES = TrNode_next(root);
  else { TrNode p = tab_store.TRIES;
         while (p != NULL && TrNode_next(p) != root) p = TrNode_next(p);
         if (p != NULL) TrNode_next(p) = TrNode_next(root); }
  free_trie_node(&tab_store, root);
}

/* Reclaim a complete table's memory now: answer-trie nodes (+root),
   answer-list nodes and the generator -- to the reuse free lists.

   Unlinks it from the persistent all-tables registry first (a
   complete table is not on last_gen_list -- `complete' already popped
   it -- so we must not touch that list here). Caller ensured no live
   consumer CP references it (see gen_in_use). */
static void free_gen_now(struct gen *g) {
  if (g->all_next != NULL) g->all_next->all_prev = g->all_prev;
  if (g->all_prev != NULL) {
    g->all_prev->all_next = g->all_next;
  } else {
    all_tables = g->all_next;
  }
  {
    struct l_ans *a = g->first_ans, *nx; /* recycle answer-list nodes */
    while (a != NULL) { nx = a->next; TAB_POOL_FREE(a, l_ans_freelist, next); a = nx; }
  }
  if (g->trie_ans != NULL)       /* recycle answer-trie nodes + root */
    free_answer_trie(g->trie_ans);
  if (g->agg_index != NULL) {    /* a moded table's index and its entries */
    struct agg_entry *e = g->agg_entries, *en;
    while (e != NULL) {
      en = e->gnext;
      TAB_POOL_FREE(e, agg_entry_freelist, next);
      e = en;
    }
    free_answer_trie(g->agg_index);
    g->agg_index = NULL; g->agg_entries = NULL;
  }
  /* Free the subgoal frame iff the consume CP has not already freed it.

     The generator's sf (isGen) aliases that CP's x[0]; on exhaustion
     the CP does checkdealloc_sf and nulls g->sf (see
     nd_consume_answer_c/_attr_c). So:
     - g->sf != NULL => cut/not fully backtracked, still owns its sf, free here
     - g->sf == NULL => already freed, skip (avoiding a double free)
  */
  if (g->sf != NULL) { checkdealloc_sf(g->sf); g->sf = NULL; }
  if (g->is_zombie) n_zombies--;
  g->is_zombie = 0;
  TAB_POOL_FREE(g, gen_freelist, post); /* recycle the generator */
}

/* Is a complete table still being backtracked? A consume choicepoint
   keeps the gen it iterates in x[2] (CONSUME_ANSWER; a completed
   generator CP is likewise converted to a consume CP with x[2]=gen).
   
   So g is in use iff some live consume CP has x[2]==g. Scan cost is
   O(#choicepoints), paid only at abolish time -- no hot-path
   bookkeeping. */
static CBOOL__PROTO(gen_in_use, struct gen *g) {
  choice_t *b = w->choice;
  while (OffChoicetop(b, Choice_Start)) {
    if (tgc_is_consume_cp(b->next_alt) &&
        TermToPointer(struct gen, b->x[2]) == g)
      return TRUE;
    b = ChoiceCont(b);
  }
  return FALSE;
}

/* Deferred-abolish sweep: free any zombie table (one abolished while
   in use) whose last consumer choicepoint is now gone.

   Run at each abolish_table entry; abolish_all reclaims the rest wholesale.
*/
static CVOID__PROTO(reclaim_zombies) {
  if (n_zombies == 0) return; /* common case: no deferred abolishes */
  struct gen *g = all_tables, *ng; /* zombies are COMPLETE -> all_tables */
  while (g != NULL) {
    ng = g->all_next; /* save: free_gen_now may unlink g */
    if (g->is_zombie && !gen_in_use(w, g)) free_gen_now(g);
    g = ng;
  }
}

/* Abolish one table (gen at `leaf`): the shared core of abolish_table/pred/module.

   - A complete table with no live consumer CP is freed immediately;
   - A complete table still being backtracked is deferred: detached
     from the call index (new calls recompute) but kept live in
     last_gen_list for the in-flight consumer, then reclaimed by a
     later reclaim_zombies.
   - Returns 0 (refused) for an incomplete or attributed (TCLP) table, else 1.
*/
static CFUN__PROTO(abolish_one_gen, int, struct gen *g, TrNode leaf) {
  if (g == NULL || g == (struct gen *)1) return 1; /* nothing there: treat as done */
  if (g->state != COMPLETE) return 0; /* only completed tables are safe */
  {
    struct l_ans *a; /* refuse attributed (TCLP) tables */
    for (a = g->first_ans; a != NULL; a = a->next) if (a->attr != NULL) return 0;
  }
  if (leaf != NULL) TrNode_child(leaf) = NULL; /* detach: a later call recreates it */
  if (gen_in_use(w, g)) { g->is_zombie = 1; n_zombies++; } /* backtracked -> defer */
  else free_gen_now(g); /* not in use -> reclaim now */
  return 1;
}

/* abolish_table(+Goal): reclaim the single table for Goal. No-op
   success if no such table; fails (FALSE) for an incomplete or
   attributed table. */
CBOOL__PROTO(abolish_table_c) {
#if defined(FROZEN_SEGMENTS)
  if (!tabling_ready) return TRUE;
  DEREF(X(0), X(0));
  reclaim_zombies(w); /* sweep deferred-abolish zombies */
  if (trie_node_top == NULL) return TRUE; /* no tables at all */
  TrNode leaf = trie_find_term(w, trie_node_top, X(0)); /* non-mutating call lookup */
  if (leaf == NULL) return TRUE; /* no such table */
  struct gen *g = (struct gen *) TrNode_child(leaf);
  if (g == NULL || g == (struct gen *)1) return TRUE;
  return abolish_one_gen(w, g, leaf) ? TRUE : FALSE;
#else
  return FALSE;
#endif
}

/* '$table_complete'(+Call): Call's table exists and is complete.  Looked up
   without creating it, as abolish_table does. */
CBOOL__PROTO(table_complete_c) {
#if defined(FROZEN_SEGMENTS)
  if (!tabling_ready || trie_node_top == NULL) return FALSE;
  DEREF(X(0), X(0));
  TrNode leaf = trie_find_term(w, trie_node_top, X(0));
  if (leaf == NULL) return FALSE;
  struct gen *g = (struct gen *) TrNode_child(leaf);
  if (g == NULL || g == (struct gen *)1 || g->is_zombie) return FALSE;
  return g->state == COMPLETE;
#else
  return FALSE;
#endif
}

// TODO: better way? integration with module system?

/* abolish_table_pred(+MangledTemplate): abolish every table whose
   call functor matches -- all variant tables of one tabled predicate
   (functor is '<Module>:$F'/N). */
CBOOL__PROTO(abolish_table_pred_c) {
#if defined(FROZEN_SEGMENTS)
  if (!tabling_ready) return TRUE;
  DEREF(X(0), X(0));
  reclaim_zombies(w);
  tagged_t target = IsApplTerm(X(0)) ? TaggedToHeadfunctor(X(0)) : X(0);
  struct gen *g = all_tables, *ng;
  while (g != NULL) {
    ng = g->all_next; /* save: abolish may unlink g */
    if (!g->is_zombie && g->call_functor == target) abolish_one_gen(w, g, g->leaf);
    g = ng;
  }
  return TRUE;
#else
  return FALSE;
#endif
}

// TODO: weak... better integration with module system?

/* abolish_module_tables(+PrefixAtom): abolish every table whose call
   functor name starts with the '<Module>:' prefix (all tabled
   predicates of a module) */
CBOOL__PROTO(abolish_module_tables_c) {
#if defined(FROZEN_SEGMENTS)
  if (!tabling_ready) return TRUE;
  DEREF(X(0), X(0));
  reclaim_zombies(w);
  char *prefix = GetString(X(0));
  intmach_t plen = strlen(prefix);
  struct gen *g = all_tables, *ng;
  while (g != NULL) {
    ng = g->all_next;
    if (!g->is_zombie && g->call_functor != atom_nil) {
      char *name = GetString(SetArity(g->call_functor, 0));
      if (strncmp(name, prefix, plen) == 0) abolish_one_gen(w, g, g->leaf);
    }
    g = ng;
  }
  return TRUE;
#else
  return FALSE;
#endif
}

/* Reset all tabling state that lives in the global-table arena.

   Called by ensure_tabling_init and by abolish_all_tables
   after the arena is wiped (DEALLOC_GLOBAL_TABLE): every pointer
   reset here is into that arena and dangles once it is freed, so both
   callers must reset the same set. */
static void reset_tabling_tables(void) {
  trie_node_top = NULL;
  auxiliar_trie = NULL;
  last_gen_list = NULL;    /* active scheduling list */
  all_tables = NULL;       /* persistent registry (traversed by abolish_table_pred/module) */
  gen_freelist = NULL;     /* gen / answer-list reuse lists (their nodes lived in the arena) */
  l_ans_freelist = NULL;
  agg_entry_freelist = NULL;
  agg_values = NULL;       /* moded tables' non-small values */
  n_zombies = 0;           /* deferred-abolish zombies are wiped with the arena */
  init_tries_module();     /* trie node/hash reuse lists + TRIES/HASHES */
}

/* Wipe the frame arena with the tables.  As in free_gen_now, a frame that a
   live consume choicepoint still iterates belongs to that choicepoint, which
   frees it on exhaustion: it moves into the fresh arena (x[0] follows), and
   its cells with it, so nothing may hold them (only the choicepoint does). */
static CVOID__PROTO(sf_wipe) {
  if (!sf_arena_ready) return;
  struct sf *buf[16], **kept = buf;
  choice_t *cbuf[16], **cps = cbuf;
  intmach_t n = 0, cap = 16;
  for (choice_t *b = w->choice; OffChoicetop(b, Choice_Start);
       b = ChoiceCont(b)) {
    if (!tgc_is_consume_cp(b->next_alt)) continue;
    struct sf *sf = TermToPointer(struct sf, b->x[0]);
    intmach_t bytes = SfBytes(sf->size + sf->attr_size);
    if (n == cap) {
      struct sf **nk = checkalloc_ARRAY(struct sf *, 2 * cap);
      choice_t **nc = checkalloc_ARRAY(choice_t *, 2 * cap);
      for (intmach_t i = 0; i < n; i++) { nk[i] = kept[i]; nc[i] = cps[i]; }
      if (kept != buf) {
        checkdealloc_ARRAY(struct sf *, cap, kept);
        checkdealloc_ARRAY(choice_t *, cap, cps);
      }
      kept = nk; cps = nc; cap *= 2;
    }
    kept[n] = (struct sf *)checkalloc(bytes);   /* out of the arena first */
    memcpy(kept[n], sf, bytes);
    cps[n++] = b;
  }
  arena_reset(&sf_arena);
  for (intmach_t i = 0; i < sf_free_n; i++) sf_free_lists[i] = NULL;
  for (intmach_t i = 0; i < n; i++) {
    intmach_t cells = kept[i]->size + kept[i]->attr_size;
    struct sf *sf = sf_alloc(cells);
    memcpy(sf, kept[i], SfBytes(cells));
    sf->vars = (tagged_t *)(sf + 1);
    sf->attrs = sf->vars + sf->size;
    cps[i]->x[0] = PointerToTerm(sf);
    checkdealloc((char *)kept[i], SfBytes(cells));
  }
  if (kept != buf) {
    checkdealloc_ARRAY(struct sf *, cap, kept);
    checkdealloc_ARRAY(choice_t *, cap, cps);
  }
}

CBOOL__PROTO(abolish_all_tables_c) {
#if defined(FROZEN_SEGMENTS)
  if (!tabling_ready) return TRUE;
#if defined(DEBUG_ALL)
  printf("\nabolish START\n"); fflush(stdout);
#endif

  CVOID__CALL(sf_wipe);
  DEALLOC_GLOBAL_TABLE;
  /* NOTE: the tabling stack is deliberately not reset here:
     abolish_all_tables can run while the ongoing computation still
     references live tabling-stack content. Segments grow to the
     high-water mark and are retained for the process lifetime. */

  reset_tabling_tables();   /* all_tables/last_gen_list/free lists lived in the wiped arena */

#if defined(ANS_COUNTER)
  ans_no_saved=0;
  ans_removed=0;
  ans_saved=0;
  ans_aggregated=0;
#endif

#if defined(DEBUG_ALL)
  printf("\nabolish END\n"); fflush(stdout);
#endif

  return TRUE;
#else
  printf("\nTABLING Flag must be activated\n");
  return FALSE;
#endif
}

/* -------------------------- */
/*            tabled_call     */     
/* -------------------------- */
/* Local scheduling: no answer leaves an SCC before it completes.  A generator
   records each answer (new_answer) and fails; a call to an incomplete table is
   a consumer, frozen after the answers so far.  The generator's bottom
   choicepoint (nd_resume_cons) resumes the consumers to a fixpoint, and at the
   leader complete() releases the SCC's frozen segments. */
//tabled_call version for non constraint mode
CBOOL__PROTO(tabled_call_c) {
  ENSURE_HEAP_CELLS(16); /* LoadHVA/MkApplTerm below */
#if defined(FROZEN_SEGMENTS)
#if defined(DEBUG_ALL)
  printf("\ntabled_call START\n"); fflush(stdout);
#endif

  struct sf *sf;
  struct gen *callid;
  TrNode node;
  TABLED_CALL(Arg, X(0), node, sf);
  callid = (struct gen*) node->child;

  if (callid == NULL) //it is a generator
    {
      /* An attributed call: TCLP's go through lookup_attr_call, so this one
         comes from a module compiled without `:- active_tclp', and nothing on
         this path handles one.  Its trie path numbers the attributed
         positions, so it is never a variant of an unattributed call, and a
         refused one gets no generator: testing here, once per table, refuses
         every such call.  tabling_rt:'$attr_call_refuse'/1 throws the error. */
      if (sf->attr_size != 0) {
        checkdealloc_sf(sf);
        push_choicept(Arg, address_tabling_refuse_alt); /* X(0) is the call */
        return FALSE;
      }
      tagged_t on_exec;
      LoadHVA(on_exec, Arg->heap_top);
      //TODO - replicate for constraints

      push_choicept(Arg, address_nd_resume_cons_c);
      //TODO: store this information in subgoal frame!! 
      Arg->choice->x[0] = PointerToTermOrZero(NULL); /* cons_list ptr -> GC-safe tagged */
      Arg->choice->x[1] = MakeSmall(NO_ATTR);        /* is_attr flag -> GC-safe tagged */
      Arg->choice->x[2] = MakeSmall(0);              /* unused (arity 3) -> neutralise for GC */

      //TODO - replicate for constraints

      INIT_CALLID(Arg, &callid, sf, on_exec);

      if (tabling_trace == atom_on) {
        callid->realcall = X(0);
        printf("Call no constraints id = %ld \t\t ", (long)callid->id);
        PRINT_TERM(Arg, " ", X(0));
      }

      node->child = (TrNode) callid;
      callid->leaf = node;                 /* for by-functor / by-module abolish */
      { tagged_t g0; DEREF(g0, X(0));
        callid->call_functor = IsApplTerm(g0) ? TaggedToHeadfunctor(g0) : g0; }
      PUSH_PTCP(callid);
#if defined(DEBUG_ALL)
      printf("\nPUSH_PTCP %p\n",callid);
#endif
      MAKE_UNDO_PUSH_PTCP(Arg,callid);

      callid->state = EVALUATING;
      CVOID__CALL(tabling_gen_start, X(0));
      return TRUE;
    }

  //it is a consumer
  struct gen *leader = get_leader(callid);
  set_leader(callid,leader);
  if (is_executing(leader))
    {
      //new dependency - update leader field
      intmach_t i;
      for (i = iptcp_stk - 1; i > 0; i--)
        {
          if (ptcp_stk[i]->leader->id <= leader->id) break;
          ptcp_stk[i]->leader = leader;
        }
    }                                                                   
  
  struct cons_list* cons;
  CONSUME_ANSWER(Arg, callid, sf, NO_ATTR);
  MAKE_CONSUMER(Arg, cons, callid, sf, MODE_CONSUMER);
#if defined(DEBUG_ALL)
  printf("\nConsumer %p\n", cons);
#endif
  
#if defined(DEBUG_ALL)
  printf("\ntabled_call END\n"); fflush(stdout);
#endif

  return FALSE;
#else
  printf("\nTABLING Flag must be activated\n");
  return FALSE;
#endif
}

CBOOL__PROTO(nd_consume_answer_c)
{
#if defined(FROZEN_SEGMENTS)
#if defined(DEBUG_ALL)
  printf("\nnd_consume_answer START\n"); fflush(stdout);
#endif

  //TODO: take this info from data structures
  struct sf *sf = TermToPointer(struct sf, X(0));
  struct l_ans *l_ans = TermToPointerOrNull(struct l_ans, X(1));
  struct l_ans *nx = live_ans(l_ans->next);
  
  if (nx == NULL)
    {
      { struct gen *g2 = TermToPointer(struct gen, X(2)); /* if x[0] IS this gen's own sf, null   */
        if (g2 != NULL && g2->sf == sf) g2->sf = NULL; }  /* g->sf so abolish won't double-free it */
      checkdealloc_sf(sf);
      pop_choicept(Arg);
      return FALSE;
    }

  l_ans = nx;
  //TODO: storing this info in data structures
  Arg->choice->x[1] = PointerToTerm(l_ans); /* l_ans ptr -> GC-safe tagged */

  if (!GET_TRIE_ANSWER_SF(Arg, l_ans, sf)) return FALSE;

#if defined(DEBUG_ALL)
  printf("\nnd_consume_answer END\n"); fflush(stdout);
#endif

  return TRUE;

#else
  printf("\nTABLING Flag must be activated\n");
  return FALSE;
#endif
}

/**                                 **/

/* '$gen_table'(-Table): the identity of the TABLE the running generator is
   producing into -- its call-trie leaf, which is the table and lives as long
   as it does.  (The generator's own `id' is handed out again to a later
   generator, so it cannot name a table.)

   Answer subsumption without TCLP keeps one frontier per table (tabling_rt's
   '$agg_store'/2), as the copying backend keeps one answer set per table: a
   frontier shared by a predicate's tables would reject the answers of a call
   whose arguments are bound (p(1), when another table's best is 2), leaving
   that table empty. */
CBOOL__PROTO(gen_table_c) {
#if defined(FROZEN_SEGMENTS)
  if (EMPTY_PTCP || PTCP == NULL || PTCP->leaf == NULL) CBOOL__FAIL;
  CBOOL__LASTUNIFY(X(0), PointerToTermOrZero(PTCP->leaf));
#else
  CBOOL__FAIL;
#endif
}

/* --------------------------------------------------------------------------- */
/* Moded tables: one live answer per index */

#define AGG_KEY_INLINE 16
CBOOL__PROTO(bu2_numlt, tagged_t x0, tagged_t x1); /* arithmetic.c */

/* '$agg_store_c'(+Goal, +Pos, +Op): Goal, a derivation of the table being
   produced, holds the aggregated value at Pos (Op: 0 min, 1 max).  Succeed
   iff it improves on its index's live answer (or the index is new); the
   new_answer that follows records it and marks that answer deleted, so that
   no consumer is fed it again.  A value that is not a small integer is
   compared, and kept, as a term. */
CBOOL__PROTO(agg_store_c) {
#if defined(FROZEN_SEGMENTS)
  if (EMPTY_PTCP || PTCP == NULL) CBOOL__FAIL;
  struct gen *g = PTCP;
  tagged_t goal, t;
  DEREF(goal, X(0));
  DEREF(t, X(1)); intmach_t pos = GetSmall(t);
  DEREF(t, X(2)); intmach_t op = GetSmall(t);
  if (!TaggedIsSTR(goal)) CBOOL__FAIL;
  intmach_t n = Arity(TaggedToHeadfunctor(goal));
  if (pos < 1 || pos > n) CBOOL__FAIL;

  /* the index: the arguments but the aggregated one */
  tagged_t kbuf[AGG_KEY_INLINE], *key = kbuf;
  if (n - 1 > AGG_KEY_INLINE) key = checkalloc_ARRAY(tagged_t, n - 1);
  for (intmach_t i = 1, j = 0; i <= n; i++)
    if (i != pos) key[j++] = *TaggedToArg(goal, i);
  if (g->agg_index == NULL) g->agg_index = open_trie();
  TrNode leaf = trie_put_sf(Arg, &tab_store, g->agg_index, n - 1, key);
  if (key != kbuf) checkdealloc_ARRAY(tagged_t, n - 1, key);

  struct agg_entry *e = (struct agg_entry *)
    ((uintptr_t)TrNode_child(leaf) & ~(uintptr_t)1);
  tagged_t v; DEREF(v, *TaggedToArg(goal, pos));
  if (e == NULL) {                                 /* a new index */
    TAB_POOL_ALLOC(e, struct agg_entry*, agg_entry_freelist, next,
                   sizeof(struct agg_entry));
    e->ans = NULL; e->vleaf = NULL; e->val = (tagged_t)0;
    e->gnext = g->agg_entries; g->agg_entries = e;
    TrNode_child(leaf) = (TrNode)((uintptr_t)e | 1);
  } else { /* better than the live one? */
    tagged_t old = e->val;
    bool_t better;
    if (e->vleaf == NULL && TaggedIsSmall(v)) {
      /* small ints order as tagged */
      better = (op == 0) ? (v < old) : (old < v);
    } else {
      /* rebuild the kept value: reserve first, so that no collection moves
         Goal's value under the compare */
      intmach_t need = (e->vleaf == NULL) ? 0 : trie_ncells(e->vleaf);
      TEST_HEAP_OVERFLOW(w->heap_top,
                         (need + 64) * (intmach_t)sizeof(tagged_t), 3);
      DEREF(goal, X(0)); DEREF(v, *TaggedToArg(goal, pos));
      if (e->vleaf != NULL) old = trie_get_term(Arg, e->vleaf);
      better = (op == 0) ? CBOOL__SUCCEED(bu2_numlt, v, old)
                         : CBOOL__SUCCEED(bu2_numlt, old, v);
    }
    if (!better) CBOOL__FAIL;
  }
  if (TaggedIsSmall(v)) { e->val = v; e->vleaf = NULL; }
  else {
    if (agg_values == NULL) agg_values = open_trie();
    e->vleaf = trie_put_term(Arg, &tab_store, agg_values, v);
  }
  g->agg_pend = e;
  g->agg_pend_old = e->ans;
  CBOOL__PROCEED;
#else
  CBOOL__FAIL;
#endif
}

//tabled_call version for TCLP mode 
// + execute_call + consume_answer
CBOOL__PROTO(lookup_trie_c) {
#if defined(FROZEN_SEGMENTS)
#if defined(DEBUG_ALL)
  printf("\nlookup_trie START\n"); fflush(stdout);
#endif

  struct sf *sf;
  TrNode node;
  TABLED_CALL(Arg, X(0), node, sf);

#if defined(DEBUG_ALL)
  printf("\nlookup_trie END\n"); fflush(stdout);
#endif

  CBOOL__UNIFY(X(1),PointerToTermOrZero(node));
  CBOOL__LASTUNIFY(X(2),PointerToTermOrZero(sf));

#else
  printf("\nTABLING Flag must be activated\n");
  return FALSE;
#endif
}

CBOOL__PROTO(lookup_attr_call_c)
{
#if defined(FROZEN_SEGMENTS)
#if defined(DEBUG_ALL)
  printf("\nlookup_attr_call START\n"); fflush(stdout);
#endif

  /* X(2..4) are unified at the end */
  TEST_HEAP_OVERFLOW(G->heap_top, 16*sizeof(tagged_t)+CONTPAD, 5); /* array_to_list below */
  DEREF(X(0),X(0));
  DEREF(X(1),X(1));

  TrNode node =  TermToPointerOrNull(trie_node_t, X(0));
  struct l_gen *l_gen = (struct l_gen*) node->child;
  struct sf *sf = TermToPointerOrNull(struct sf, X(1));
  tagged_t list_of_attrs, attributes;
  tagged_t x2 = X(2), x3 = X(3), x4 = X(4);

  // Maybe create this list previously and pass it as argument 
  // (it is also used in loopup_attr_answer_c)

  array_to_list(Arg, sf->attr_size, sf->attrs, &list_of_attrs); //if size == 0 -> list_of_attrs = atom_nil

  PROT_GC(exec_call_domain_projection(Arg, list_of_attrs, &attributes), list_of_attrs, x2, x3, x4); //it should works for list_of_attrs == atom_nil

  // Only mandatory to give the correct values to l_gen...
  if (sf->attr_size == 0)
    {
      if (l_gen == NULL)
        {         
          ALLOC_GLOBAL_TABLE(l_gen, struct l_gen*, sizeof(struct l_gen));
          l_gen->node = NULL;
          l_gen->next = NULL;
          node->child = (TrNode) l_gen;

          PROT_GC(exec_current_store(Arg, &l_gen->orig_space), list_of_attrs, attributes, x2, x3, x4);
          PROT_GC(exec_call_store_projection(Arg, list_of_attrs, attributes, &l_gen->space), list_of_attrs, attributes, x2, x3, x4);
          l_gen->orig_attrs = save_term(Arg, attributes);
        }
    }
  else // sf->attr_size > 0
    {
      for ( ; l_gen != NULL; l_gen = l_gen->next)
        {
          bool_t entailed;
          PROT_GC(entailed = exec_call_entail(Arg, list_of_attrs, attributes, l_gen->orig_attrs, l_gen->space), list_of_attrs, attributes, x2, x3, x4);
          if (entailed)
            {       
              break;
            }
        }

#if defined(DEBUG_ALL)
      printf("\nLGEN = %p\n",l_gen);
#endif
      if (l_gen == NULL)
        {
          ALLOC_GLOBAL_TABLE(l_gen, struct l_gen*, sizeof(struct l_gen));
          l_gen->node = NULL;
          l_gen->next = (struct l_gen*) node->child;
          node->child = (TrNode) l_gen;

          PROT_GC(exec_current_store(Arg, &l_gen->orig_space), list_of_attrs, attributes, x2, x3, x4);
          PROT_GC(exec_call_store_projection(Arg, list_of_attrs, attributes, &l_gen->space), list_of_attrs, attributes, x2, x3, x4);
          l_gen->orig_attrs = save_term(Arg, attributes);
        }       
    } // end if (sf->size == 0)

#if defined(DEBUG_ALL)
  printf("\nlookup_attr_call END\n"); fflush(stdout);
#endif

  tagged_t l_prune = (tagged_t)NULL;

  
  CBOOL__UNIFY(x2,PointerToTermOrZero((&(l_gen->node))));
  CBOOL__UNIFY(x3,PointerToTermOrZero(l_gen));
  CBOOL__LASTUNIFY(x4,PointerToTermOrZero(l_prune));

#else
  printf("\nTABLING Flag must be activated\n");
  return FALSE;
#endif
}

CBOOL__PROTO(execute_call_c)
{
#if defined(FROZEN_SEGMENTS)
#if defined(DEBUG_ALL)
  printf("\nexecute_call START\n"); fflush(stdout);
#endif

  DEREF(X(0),X(0));
  DEREF(X(1),X(1));
  DEREF(X(2),X(2));
  DEREF(X(3),X(3));

  //TODO: pruning of LPrune (4th argument)
  struct sf *sf = TermToPointerOrNull(struct sf, X(1));
  struct gen **callid = TermToPointerOrNull(struct gen*, X(2));
  if (*callid == NULL)
    {
      sf->isGen = 1;

      tagged_t on_exec;

      LoadHVA(on_exec, Arg->heap_top);

      push_choicept(Arg, address_nd_resume_cons_c);
      //TODO: storing this info in subgoal frame!
      Arg->choice->x[0] = PointerToTermOrZero(NULL); /* cons_list ptr -> GC-safe tagged */
      Arg->choice->x[1] = MakeSmall(ATTR);           /* is_attr flag -> GC-safe tagged */
      Arg->choice->x[2] = MakeSmall(0);              /* unused (arity 3) -> neutralise for GC */


      INIT_CALLID(Arg, callid, sf, on_exec);

      if (tabling_trace == atom_on) {
        (*callid)->realcall = X(0);
        printf("Call id = %ld \t\t ", (long)(*callid)->id);
        PRINT_TERM(Arg, " ", X(0)); 
      }

      PUSH_PTCP(*callid);
#if defined(DEBUG_ALL)
      printf("\nPUSH_PTCP %p\n",*callid);
#endif
      MAKE_UNDO_PUSH_PTCP(Arg,*callid);

      EXECUTE_LASTCALL(Arg, X(0), *callid);
    }
  else
    sf->isGen = 0;

  struct gen *leader = get_leader(*callid);
  set_leader(*callid,leader);
  if (is_executing(leader))             
    {                                                                   
      intmach_t i;
      for (i = iptcp_stk - 1; i > 0; i--)
        {
          if (ptcp_stk[i]->leader->id <= leader->id) break;
          ptcp_stk[i]->leader = leader;
        }
    }           
  
#if defined(DEBUG_ALL)
  printf("\nexecute_call END\n"); fflush(stdout);
#endif

  return TRUE;

#else
  printf("\nTABLING Flag must be activated\n");
  return FALSE;
#endif
}

CBOOL__PROTO(consume_answer_c) {
#if defined(FROZEN_SEGMENTS)
#if defined(DEBUG_ALL)
  printf("\nconsume_answer START\n"); fflush(stdout);
#endif

  DEREF(X(0),X(0));
  DEREF(X(1),X(1));
  DEREF(X(2),X(2));
  DEREF(X(3),X(3));

  struct sf *sf = TermToPointerOrNull(struct sf, X(0));
  struct gen *gen = *(TermToPointerOrNull(struct gen*, X(1)));
  struct cons_list* cons;

  if (sf->isGen) {LastNodeTR = gen->last_node_tr;}

  CONSUME_ANSWER(Arg, gen, sf, ATTR); // push_choicept(nd_consume_answer_attr_c)

  if (sf->isGen) {MAKE_CONSUMER(Arg, cons, gen, sf, gen);}
  else {MAKE_CONSUMER(Arg, cons, gen, sf, MODE_CONSUMER);}

  //TODO - I do not like this!
  cons->cons->ans_space = X(2);
  
  PRINT_DEREF(Arg, "ans_space = X(2) = ", X(2));
  cons->cons->attr_vars = X(3);
  PRINT_DEREF(Arg, "attr_vars = X(3) = ", X(3));

#if defined(DEBUG_ALL)
  printf("\nconsume_answer END\n"); fflush(stdout);
#endif
  
  return FALSE;

#else
  printf("\nTABLING Flag must be activated\n");
  return FALSE;
#endif
}

CBOOL__PROTO(reinstall_gen_space_c)
{
#if defined(FROZEN_SEGMENTS)
#if defined(DEBUG_ALL)
  printf("\nreinstall_gen_space START\n"); fflush(stdout);
#endif

  DEREF(X(0),X(0));
  DEREF(X(1),X(1));

  struct sf *sf = TermToPointerOrNull(struct sf, X(0));

  /* printf("reinstall enter size %d Is gen? %d\n", sf->attr_size, sf->isGen); */
  /* PRINT_TERM(Arg, "CallSpace in reisntall_gen_space ", X(1)); */

  if (sf->isGen)
    {
      struct l_gen *l_gen = TermToPointerOrNull(struct l_gen, X(1));
      tagged_t list_of_attrs;

      array_to_list(Arg, sf->attr_size, sf->attrs, &list_of_attrs);

      exec_reinstall_store(Arg, list_of_attrs, l_gen->orig_attrs, l_gen->orig_space);
    }

#if defined(DEBUG_ALL)
  printf("\nreinstall_gen_space END\n"); fflush(stdout);
#endif

  return TRUE;

#else
  printf("\nTABLING Flag must be activated\n");
  return FALSE;
#endif
}

CBOOL__PROTO(consume_attr_answer_c)
{
#if defined(FROZEN_SEGMENTS)
#if defined(DEBUG_ALL)
  printf("\nconsume_attr_answer START\n"); fflush(stdout);
#endif

  PRINT_DEREF(Arg, "consume_attr_answer ", X(0));
  DEREF(X(0),X(0));
  DEREF(X(1),X(1));

  struct attrs *attrs = TermToPointerOrNull(struct attrs, X(1));
  int result;

  if (attrs->size > 0) 
    {
      struct l_ans_attr *answ = TermToPointerOrNull(struct l_ans_attr, X(0));

      if (answ->valid) {
        tagged_t list_of_attrs;
        array_to_list(Arg, attrs->size, attrs->attrs, &list_of_attrs);
        result = exec_apply_answer(Arg, list_of_attrs, answ->ans_attrs, answ->space);
      }
      else  {
        result = FALSE;   // Do not apply NO valid ansers
      }
      
      checkdealloc_ARRAY(tagged_t, attrs->size, attrs->attrs);
    }
  else // attrs->size == 0 
    { 
      result = TRUE;
    }

  checkdealloc_TYPE(struct attrs, attrs);

  return result;

#else
  printf("\nTABLING Flag must be activated\n");
  return FALSE;
#endif
}

CBOOL__PROTO(nd_consume_answer_attr_c) {
#if defined(FROZEN_SEGMENTS)
#if defined(DEBUG_ALL)
  printf("\nnd_consume_answer_attr START\n"); fflush(stdout);
#endif

  //TODO: take this info from data structures
  struct sf *sf = TermToPointer(struct sf, X(0));
  struct l_ans *l_ans = TermToPointerOrNull(struct l_ans, X(1));
  struct l_ans *nx = live_ans(l_ans->next);

  if (nx == NULL)
    {
      {
        /* mark the gen's own sf freed so abolish won't double-free it */
        struct gen *g2 = TermToPointer(struct gen, X(2));
        if (g2 != NULL && g2->sf == sf) g2->sf = NULL;
      }
      checkdealloc_sf(sf);
      pop_choicept(Arg);

      return FALSE;
    }

  l_ans = nx;
  // there is always an active answer at the end.
  //TODO: storing this info in data structures
  Arg->choice->x[1] = PointerToTerm(l_ans); /* l_ans ptr -> GC-safe tagged */

  if (!GET_TRIE_ANSWER_SF(Arg, l_ans, sf)) return FALSE;

  struct attrs *attrs;
  GET_ATTRS_ANSW(X(3),l_ans->attr,attrs,X(4));

#if defined(DEBUG_ALL)
  printf("\nnd_consume_answer_attr END\n"); fflush(stdout);
#endif

  return TRUE;

#else
  printf("\nTABLING Flag must be activated\n");
  return FALSE;
#endif
}

//TODO: separate constraint and standard versions
//TODO: optimize switch between consumers!
CBOOL__PROTO(nd_resume_cons_c) {
#if defined(FROZEN_SEGMENTS)
#if defined(DEBUG_ALL)
  printf("\nnd_resume_icons START\n"); fflush(stdout);
#endif

  struct cons_list *icons_l_init = TermToPointerOrNull(struct cons_list, X(0));
  struct cons_list *icons_l = icons_l_init;
  intmach_t is_attr = GetSmall(X(1));

  struct l_ans *l_ans;
  node_tr_t *inode_tr, *inode_tr_cons, *inode_tr_prev;
  struct attrs *attrs;
  intmach_t iTrail;

#if defined(DEBUG_ALL)
  printf("\nCONS %p is attr = %ld\n", icons_l, (long)is_attr); fflush(stdout);
#endif

  //check if nd_resume_cons has already been executed before
  if (icons_l != NULL)
    {
      //Link shared trail of children consumers
      if (LastNodeTR != icons_l->cons->node_tr)
        {
          LastNodeTR->next = icons_l->cons->node_tr;
          //it was linked to previous LastNodeTR
          icons_l->cons->node_tr->chain = NULL; 
        }
      CHECK_NEXT_ANSWER;  // goto consume_answer
      //Untrailing of previous consumer
#if defined(DEBUG_ALL)
      printf("\nUntrailing\n");
#endif
      UNTRAILING(Arg,inode_tr,icons_l->cons->node_tr);

      struct cons_list *prev_gen = icons_l->cons->ptcp->cons;
      //check icons_l - it could be a generator! (better before untrailing)
      CHECK_CONSUMERS(icons_l,NULL);
    }
  else
    {
      LAST_PTCP->cons_node_tr = LastNodeTR;
    }
  
  struct cons_list *prev_gen = NULL;
  CHECK_CONSUMERS(LAST_PTCP->first_cons, icons_l_init);

#if defined(DEBUG_ALL)
  printf("\nRESUME CALLS FINISHING\n"); fflush(stdout);
#endif
  complete(Arg, LAST_PTCP, LAST_PTCP);
  pop_choicept(Arg);

#if defined(DEBUG_ALL)
    printf("\nCOMPLETE Generator\n");
#endif

  if (!is_attr)
    {
      struct cons_list* cons;
      LastNodeTR = LAST_PTCP->last_node_tr;
      CONSUME_ANSWER(Arg, LAST_PTCP, LAST_PTCP->sf, NO_ATTR);

      //To force freezing with the original LastNodeTR
      MAKE_CONSUMER(Arg, cons, LAST_PTCP, LAST_PTCP->sf, LAST_PTCP);
      LAST_PTCP->cons = cons;

#if defined(DEBUG_ALL)
      printf("\nGENERATOR %p becomes a consumer %p\n",LAST_PTCP,cons);
#endif

#if defined(DEBUG_ALL)
      printf("\nnd_resume_cons END e\n"); fflush(stdout);
#endif
      return FALSE;
    }

#if defined(DEBUG_ALL)
  printf("\nnd_resume_cons END\n"); fflush(stdout);
#endif

  return TRUE;

 consume_answer:
  // there is always an active answer at the end.
#if defined(DEBUG_ALL)
  printf("\nConsuming from consumer %p\n", icons_l);
#endif
  icons_l->cons->last_ans = l_ans;
  if (icons_l != icons_l_init)
    {
#if defined(DEBUG_ALL)
      printf("\nForward trail\n");
#endif
      Arg->choice->x[0] = PointerToTerm(icons_l); /* cons_list ptr -> GC-safe tagged */
      //Reinstalling the trail
      FORWARD_TRAIL(Arg,icons_l->cons,inode_tr,iTrail,
                    inode_tr_cons,inode_tr_prev);      // XA check here
    }

  LastNodeTR = icons_l->cons->node_tr;
  //Reinstalling subtitution factor from answer
  /* do NOT resume on a failed unification: the state is mid-failure */
  { struct cons *c__ = icons_l->cons;
    if (!get_trie_answer(Arg, l_ans, c__->ncells, c__->cells,
                         c__->ncell_attrs, c__->cell_attrs)) return FALSE; }

  tab_cont_reinstate(Arg, icons_l->cons);
  
  //TODO - it should be a consumer ATTR, right?
  if (is_attr)
    {
      GET_ATTRS_ANSW(icons_l->cons->ans_space,
                         l_ans->attr,
                         attrs,
                         icons_l->cons->attr_vars);
    }

#if defined(DEBUG_ALL)
  printf("\nnd_resume_cons CONSUMING END \n"); fflush(stdout);
#endif
  return TRUE;

#else
  printf("\nTABLING Flag must be activated\n");
  return FALSE;
#endif
}

#if defined(FROZEN_SEGMENTS)
CFUN__PROTO(set_diff_answer_trie, TrNode, struct attrs *attrs)
{
  struct gen *call = PTCP;

  if (call->trie_ans == NULL) call->trie_ans = open_trie();
  return put_trie_answer(w, call->trie_ans, call->sf, attrs);
}
#endif

/* -------------------------- */
/*            new_answer      */     
/* -------------------------- */
//new_answer version for non constraint mode
CBOOL__PROTO(new_answer_c) {
#if defined(FROZEN_SEGMENTS)
#if defined(DEBUG_ALL)
  printf("\nnew_answer START\n"); fflush(stdout);
#endif

  TrNode node = set_diff_answer_trie(w, NULL);

  if (node->child == NULL)
    { 
      if (tabling_trace == atom_on) {
        printf("New no constraints answer id = %ld \t ", (long)PTCP->id);
        PRINT_TERM(Arg, " ", PTCP->realcall); }

      struct l_ans *answ;
      TAB_POOL_ALLOC(answ, struct l_ans*, l_ans_freelist, next, sizeof(struct l_ans));
      answ->node = node;
#if defined(TABLING_FLAT_LOAD)
      trie_answer_meta(node, &answ->plen, &answ->flat); /* one walk: path length + flat */
#else
      answ->plen = trie_path_len(node);
      answ->flat = 0;
#endif
      answ->attr = NULL;
      answ->next = NULL;
      answ->deleted = 0;

      if (PTCP->first_ans == NULL) PTCP->first_ans = answ;      
      if (PTCP->last_ans != NULL) PTCP->last_ans->next = answ;
      PTCP->last_ans = answ;
      node->child = (TrNode)1;
      /* a moded table's improvement ('$agg_store_c'): this answer replaces
         its index's live one */
      if (PTCP->agg_pend != NULL) {
        if (PTCP->agg_pend_old != NULL) PTCP->agg_pend_old->deleted = 1;
        PTCP->agg_pend->ans = answ;
        PTCP->agg_pend = NULL;
      }

      //TODO - replicate for constraints
    }

#if defined(DEBUG_ALL)
  printf("\nnew_answer END\n"); fflush(stdout);
#endif

  return FALSE;  

#else
  printf("\nTABLING Flag must be activated\n");
  return FALSE;
#endif
}

//new_answer version for TCLP mode
CBOOL__PROTO(new_answer_attr_c)
{
#if defined(FROZEN_SEGMENTS)
#if defined(DEBUG_ALL)
  printf("\nnew_answer_attr START\n"); fflush(stdout);
  printf("\nlookup_answer START\n"); fflush(stdout);
#endif

  struct attrs *attrs;
  ALLOC_TABLING_STK(attrs, struct attrs*, sizeof(struct attrs));
  TrNode node = set_diff_answer_trie(w, attrs);

#if defined(DEBUG_ALL)
  printf("\nlookup_answer END\n"); fflush(stdout);
#endif

#if defined(DEBUG_ALL)
  printf("\nlookup_attr_answer START\n"); fflush(stdout);
#endif

  struct l_ans_attr *l_ans = (struct l_ans_attr*) node->child;

  tagged_t list_of_attrs, attributes, newattributes;
  int comparation;

  if (attrs->size ==  0)
    {
      if (l_ans != NULL)
        {
#if defined(DEBUG_ALL)
          printf("\nlookup_attr_answer END I\n"); fflush(stdout);
#endif
          //Tabling_stk is used as tmp memory (this is safe)
          DEALLOC_TABLING_STK(attrs);
          return FALSE;
        }
    }
  else // attrs->size > 0
    {
      array_to_list(Arg, attrs->size, attrs->attrs, &list_of_attrs);

      PROT_GC(exec_answer_domain_projection(Arg, list_of_attrs, &attributes), list_of_attrs);

      for ( ; l_ans != NULL; l_ans = l_ans->next)
        {
          if (l_ans->valid) {
            PROT_GC(comparation = exec_answer_check_entail(Arg, list_of_attrs, attributes, l_ans->ans_attrs, l_ans->space, &newattributes), list_of_attrs, attributes);
            if (comparation == 1) {
#if defined(ANS_COUNTER)
              ans_no_saved++;
#endif
              break;
            }
            else if (comparation == -1) { 
#if defined(ANS_COUNTER)
              ans_removed++;
#endif
              l_ans->valid = FALSE;
            }
            else if (comparation == 2) {
#if defined(ANS_COUNTER)
              ans_aggregated++;
#endif
              attributes = newattributes;
              l_ans->valid = FALSE;
            }
          } // check only the valid answers              
        }

      if (l_ans != NULL)
        {
          //Tabling_stk is used as tmp memory (this is safe)
          DEALLOC_TABLING_STK(attrs);
#if defined(DEBUG_ALL)
  printf("\nlookup_attr_answer END II\n"); fflush(stdout);
#endif
          return FALSE;
        }
    } // end (attrs->size > 0)

  ALLOC_GLOBAL_TABLE(l_ans, struct l_ans_attr*, sizeof(struct l_ans_attr));

#if defined(ANS_COUNTER)
  ans_saved++;
  if (ans_saved  > 1140000)
    print_counters_c(Arg);
#endif

  if (attrs->size == 0)
    {
      /* l_ans->space = (TrNode)NULL; */
      /* l_ans->ans_attrs = (TrNode)NULL; */
    }
  else
    {
      PROT_GC(exec_answer_store_projection(Arg, list_of_attrs, attributes, &l_ans->space), attributes);
      
      l_ans->ans_attrs = save_term(Arg, attributes);
    }

  l_ans->next = (struct l_ans_attr*) node->child;
  l_ans->valid = TRUE;
  node->child = (TrNode)l_ans;

  //Tabling_stk is used as tmp memory (this is safe)
  DEALLOC_TABLING_STK(attrs);

#if defined(DEBUG_ALL)
  printf("\nlookup_attr_answer END III\n"); fflush(stdout);
#endif

#if defined(DEBUG_ALL)
  printf("l_ans = %p\n", (void*)l_ans->space);
#endif

#if defined(DEBUG_ALL)
  printf("\nnew_attr_answer START\n"); fflush(stdout);
#endif

  if (tabling_trace == atom_on) {
    printf("New answer id = %ld \t ", (long)PTCP->id);
    PRINT_TERM(Arg, " ", PTCP->realcall); }

  struct l_ans *answ;
  TAB_POOL_ALLOC(answ, struct l_ans*, l_ans_freelist, next, sizeof(struct l_ans));
  answ->node = node;                   //TermToPointerOrNull(trie_node_t, X(0));
  answ->plen = trie_path_len(node);
  answ->flat = 0;                      /* attributed answers are never flat */
  answ->attr = l_ans;                // -> this answer's l_ans_attr entry
  answ->next = NULL;
  answ->deleted = 0;

  struct gen *call = PTCP;
  if (call->first_ans == NULL) call->first_ans = answ;      
  if (call->last_ans != NULL) call->last_ans->next = answ;
  call->last_ans = answ;

#if defined(DEBUG_ALL)
  printf("\nnew_attr_answer END\n"); fflush(stdout);
#endif

  return FALSE;

#else
  printf("\nTABLING Flag must be activated\n");
  return FALSE;
#endif
}

CBOOL__PROTO(push_ptcp_c)
{
#if defined(FROZEN_SEGMENTS)

  DEREF(X(0),X(0));
  struct gen *gen = TermToPointerOrNull(struct gen, X(0));
  PUSH_PTCP(gen);
#if defined(DEBUG_ALL)
  printf("\nPUSH_PTCP %p\n",gen);
#endif
  return TRUE;

#else
  printf("\nTABLING Flag must be activated\n");
  return FALSE;
#endif
}

CBOOL__PROTO(pop_ptcp_c) {
#if defined(FROZEN_SEGMENTS)

#if defined(DEBUG_ALL)
  printf("\nPOP_PTCP %p\n",PTCP);
#endif
  POP_PTCP;
  return TRUE;

#else
  printf("\nTABLING Flag must be activated\n");
  return FALSE;
#endif
}

#if defined(FROZEN_SEGMENTS)
/* The tabling state is set up on first use, not by a Prolog
   `:- initialization', which the loader skips for a module whose compilation
   aborted though its code is loaded.  TABLED_CALL runs it from its first-table
   branch, which every tabling entry passes through; the abolish primitives
   have nothing to do before it. */
CVOID__PROTO(ensure_tabling_init) {
  if (tabling_ready) return;
  tabling_ready = TRUE;
  functor_comma = SetArity(GET_ATOM(","), 2);
  functor_forward_trail =
    SetArity(GET_ATOM("tabling_rt:$forward_trail"), 2);
  functor_push_ptcp =
    SetArity(GET_ATOM("tabling_rt:$push_ptcp"), 1);
  functor_call_domain_projection = SetArity(GET_ATOM("tabling_rt:$call_domain_projection"), 2);
  functor_answer_domain_projection = SetArity(GET_ATOM("tabling_rt:$answer_domain_projection"), 2);
  functor_call_store_projection = SetArity(GET_ATOM("tabling_rt:$call_store_projection"), 3);
  functor_answer_store_projection = SetArity(GET_ATOM("tabling_rt:$answer_store_projection"), 3);
  functor_call_entail = SetArity(GET_ATOM("tabling_rt:$call_entail"), 4);
  functor_answer_check_entail = SetArity(GET_ATOM("tabling_rt:$answer_check_entail"), 6);
  functor_apply_answer = SetArity(GET_ATOM("tabling_rt:$apply_answer"), 3);
  functor_current_store = SetArity(GET_ATOM("tabling_rt:$current_store"), 1);
  functor_reinstall_store = SetArity(GET_ATOM("tabling_rt:$reinstall_store"), 3);
  atom_pop_ptcp = GET_ATOM("tabling_rt:$pop_ptcp");

  INIT_GLOBAL_TABLE;
  INIT_TABLING_STACK;

  iptcp_stk = 0;
  ptcp_stk_cap = PTCP_STKSIZE;
  ptcp_stk = checkalloc_ARRAY(struct gen *, PTCP_STKSIZE);
  PUSH_PTCP(NULL);

  reset_tabling_tables();
  address_nd_consume_answer_c = def_retry_c(nd_consume_answer_c,3);
  address_nd_consume_answer_attr_c = def_retry_c(nd_consume_answer_attr_c,5);
  //arity 3 for compatibility with consume answer
  address_nd_resume_cons_c = def_retry_c(nd_resume_cons_c,3);

  //Initialize LastNodeTR
  INIT_NODE_TR(initial_node_tr);
  INIT_NODE_TR(LastNodeTR);

  ensure_tabling_code_init();

  /* from here on, GC and area moves see the tabling roots via the hooks above */
  gc_ext_hooks = &tgc_hooks;

#if defined(ANS_COUNTER)
  ans_no_saved=0;
  ans_removed=0;
  ans_saved=0;
  ans_aggregated=0;
#endif

}

#endif

/* --------------------------------------------------------------------------- */
/* Debug and trace flags */
tagged_t tabling_debug;
tagged_t tabling_debug_tries;
tagged_t tabling_trace;
tagged_t tabling_print;
tagged_t tabling_bypass;

#if defined(ANS_COUNTER)
intmach_t ans_no_saved, ans_removed, ans_saved, ans_aggregated;

CBOOL__PROTO(print_counters_c) 
{
  printf("answers saved      = %10ld \n", (long)ans_saved);
  printf("answers discarded  = %10ld \n", (long)ans_no_saved);
  printf("answers removed    = %10ld \n", (long)ans_removed);
  printf("answers aggregated = %10ld \n", (long)ans_aggregated);
  return TRUE;
}
#endif

CBOOL__PROTO(set_tabling_flag_c) {
#if defined(FROZEN_SEGMENTS)
#if defined(DEBUG_ALL)
  if (tabling_debug == atom_on)
    printf("Set_tabling_flag\n"); //XS
#endif

  char * flag, * value;
  tagged_t newvalue;

  /* check value is on or off */

  DEREF(X(1),X(1));
  value = (char *)TaggedToAtom(X(1))->name;
  
  if (strcmp(value, "off")==0) newvalue = atom_off;
  else if (strcmp(value, "on")==0) newvalue = atom_on;
  else  return FALSE;

  /* check flag is correct */

  DEREF(X(0),X(0));
  flag = (char *)TaggedToAtom(X(0))->name;

  if (strcmp(flag, "debug")==0) tabling_debug = newvalue;
  else if (strcmp(flag, "debug_tries")==0) tabling_debug_tries = newvalue;
  else if (strcmp(flag, "trace")==0) tabling_trace = newvalue;
  else if (strcmp(flag, "print")==0) tabling_print = newvalue;
  else if (strcmp(flag, "bypass")==0) tabling_bypass = newvalue;
  else return FALSE; 

  return TRUE;

#else
  printf("\nTABLING Flag must be activated\n");
  return FALSE;
#endif
}

// TODO XS: current_tabling_flag can NOT be used to request flags as current_prolog_flag(X,Y).
CBOOL__PROTO(current_tabling_flag_c) {
#if defined(FROZEN_SEGMENTS)
#if defined(DEBUG_ALL)
  if (tabling_debug == atom_on)
    printf("Set_tabling_flag\n"); //XS
#endif

  char * flag;

  /* check flag is correct */

  DEREF(X(0),X(0));
  if (TaggedIsATM(X(0))) {
    flag = (char *)TaggedToAtom(X(0))->name;
  } else {
    printf("First argument it is not instanciated\n"); 
    return FALSE;
  }

  if (strcmp(flag, "debug")==0) CBOOL__LASTUNIFY(X(1),tabling_debug);
  else if (strcmp(flag, "debug_tries")==0) CBOOL__LASTUNIFY(X(1),tabling_debug_tries);
  else if (strcmp(flag, "trace")==0) CBOOL__LASTUNIFY(X(1),tabling_trace);
  else if (strcmp(flag, "print")==0) CBOOL__LASTUNIFY(X(1),tabling_print);
  else if (strcmp(flag, "bypass")==0) CBOOL__LASTUNIFY(X(1),tabling_bypass);

  printf("The flag '%s' does not exists\n", flag);
  return FALSE;

#else
  printf("\nTABLING Flag must be activated\n");
  return FALSE;
#endif
}

CBOOL__PROTO(tabling_stats_c){
  CVOID__CALL(ensure_tabling_init);

  printf("TABLING_GLOBAL_TABLE (%p-%p) size = %lu\n\n",   /* global_table_arena instance */
         global_table_arena.base, global_table_arena.end,
         (global_table_arena.free - global_table_arena.base));

  printf("TABLING_STACK_TABLE  (%p-%p) size = %lu\n\n",   /* current segstk segment */
         tabling_stack.base, tabling_stack.end, (tabling_stack.free - tabling_stack.base));

  return TRUE;

}

#endif /* USE_ENG_TABLING */
