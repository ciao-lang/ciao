/* -------------------------- */
/*          Includes          */
/* -------------------------- */

#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include <ciao_prolog.h>

#include <ciao/eng.h>
#include <ciao/internals.h>
#include <ciao/eng_gc.h>
#include <ciao/instrdefs.h> /* EXECUTE (def_execute_alt) */
#include <ciao/rt_exp.h>
#include <ciao/runtime_control.h>
#include <ciao/eng_start.h>
#include <ciao/basiccontrol.h>
#include <ciao/eng_bignum.h>
#include <ciao/eng_registry.h>
#include <ciao/io_basic.h>


#include <ciao/tabling.h>

#include "engine.h"
#include "debug.h"
#include "tabling_terms.h"
#include "tries.h"
#include "chat_tabling.h"

//#include "call_prolog_functions.h"

/* ----------- */
/* Global Vars */
/* ----------- */

#if defined(TABLING)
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
FTYPE_ctype(f_o) dummy_frame_op = LASTCALL; /* TODO: (JFMC) */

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
intmach_t n_zombies = 0; /* # tables abolished-while-in-use, awaiting reclaim_zombies */
/* Registry of every live table (see struct gen):
    - keeps completed tables too, for abolish_table_pred/module + zombie reclaim
    - reset (with the free lists) when abolish_all wipes the arena
*/
struct gen *all_tables = NULL;

node_tr_t *initial_node_tr;             //NodeTR to check nested consumers.

//address for non determinist predicates
try_node_t *address_nd_consume_answer_c;
try_node_t *address_nd_consume_answer_attr_c;
try_node_t *address_nd_resume_cons_c;
try_node_t *address_nd_back_answer_c;


//int total_memory;

tagged_t functor_comma;
tagged_t functor_copy_term;
tagged_t functor_push_ptcp;
/* $-prefixed projection/entailment functors, cached once in
   initial_tabling_c; used only by exec_prolog_functions.c. */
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
tagged_t atom_gen_tree_backtracking;


/* -------------------------- */
/*            Code            */
/* -------------------------- */

#include "memo_management.c"
#include "print_st.c"
#include "tries.c"
#include "exec_prolog_functions.c"
#include "chat_tabling_tab.c"


//#include <time.h>
//
//double sch_time;
//double timeval_diff(struct timeval *finishtime, struct timeval *starttime)
//{
//  double msec;
//  msec=(((double)finishtime->tv_sec-starttime->tv_sec)*1000)/CLOCKS_PER_SEC;
//  return msec;
//}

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
    tgc_nt_chain(w, g->answer_node_tr, f, ctx);
    ForEachLiveCons(cl, g) tgc_nt_chain(w, cl->cons->node_tr, f, ctx);
  }
  tgc_nt_chain(w, LastNodeTR, f, ctx);
  tgc_nt_chain(w, initial_node_tr, f, ctx);
  ForEachGen(g) { /* clear marks */
    tgc_nt_clear(g->last_node_tr);
    tgc_nt_clear(g->cons_node_tr);
    tgc_nt_clear(g->answer_node_tr);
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
  tgc_walk_sf(w, g->sf_priv, f, data); /* SWAPPING private SF */
  tgc_walk_sf(w, g->swap_sf, f, data); /* SWAPPING swap SF */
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
  tgc_clear_sf(g->sf_priv);
  tgc_clear_sf(g->swap_sf);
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
  AssignRelocPtrOnArea(StackFReg, rf, OnStack); /* global stack freeze register */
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
    AssignRelocPtrOnArea(g->answer_cp, crf, OnChoice);
    AssignRelocPtrOnArea(g->answer_tr, trf, OnTrail);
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

/* walk_heap_frontiers hook: the raw saved heap frontiers (HeapFReg,
   each gen's heap_top/heap_freg).  Note that they are boundary
   pointers, not tagged terms. */
static CVOID__PROTO(tgc_walk_heap_frontiers, gc_frontier_visitor visit, void *data) {
  struct gen *g;
  CVOID__CALL(visit, &HeapFReg, data); /* global freeze register (heap frontier) */
  ForEachGen(g) {
    CVOID__CALL(visit, &g->heap_top, data);
    CVOID__CALL(visit, &g->heap_freg, data);
  }
}

// TODO: per-predicate JIT patching to avoid 'address_call' overhead? (JFMC)

/* Last call of the generator's goal without re-entering the engine.

   See EXECUTE_LASTCALL (chat_tabling.h).  The choicepoint pushed there needs an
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

void ensure_tabling_code_init(void) {
  if (address_tabling_lastcall_alt != NULL) return;
  /* meta(primitive(goal)) on tabled_call/1 hands us a directly-callable goal
     (no '$:' wrapper), so plain address_call suffices here */
  address_tabling_lastcall_alt = def_execute_alt(address_call, 1);
}

/* The hook table tabling registers with the engine (gc_ext_hooks; see eng_gc.h). */
static const gc_ext_hooks_t tgc_hooks = {
  .walk_heap_roots = tgc_walk_heap_roots,
  .reloc_stack_ptrs = tgc_stack_reloc,
  .reloc_choice_ptrs = tgc_choice_reloc,
  .walk_frame_roots = tgc_walk_frame_roots,
  .walk_heap_frontiers = tgc_walk_heap_frontiers,
};

CFUN__PROTO(get_cons,
            struct cons_list*,
            struct sf *sf, struct gen *gen, struct gen *last_gen) {
  struct cons_list* res;
  ALLOC_TABLING_STK(res,struct cons_list*,sizeof(struct cons_list));
  ALLOC_TABLING_STK(res->cons,struct cons*,sizeof(struct cons));

  res->cons->sf = sf;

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

  res->cons->frame = Arg->frame;
  res->cons->next_insn = Arg->next_insn; //continuation
  res->cons->last_ans = NULL;
  res->cons->ptcp = PTCP;
  res->cons->gen = gen;
  /* init the tagged_t fields: the GC hooks walk them as heap roots, so they must not hold garbage. */
  res->cons->ans_space = atom_nil;
  res->cons->attr_vars = atom_nil;
  res->next = NULL;

  freeze_stacks(Arg,LastNodeTR,res->cons->node_tr);
#if defined(DEBUG_ALL)
  printf("\nEnd freezing - get_consumer\n");
#endif

  return res;
}

#if defined(SWAPPING)
CVOID__PROTO(swapping, struct gen *oldGen) {
  //index variables for looping
  choice_t *inode;
  tagged_t *itrail;
  struct gen *igen;
  //pointers for auxiliary memory
  tagged_t *aux_stack;
  int aux_stack_tam;
  //memory segment sizes
  int oldgen_cp_tam, younger_cp_tam, oldgen_tr_tam, younger_tr_tam;
  //frontier pointers (last of choice/trail moved down)
  tagged_t *frontier_tr;
  choice_t *frontier_cp;
  //temporary information
  struct sf *newGenSF;
  
#if defined(DEBUG_SWAPPING)
  printf("\nSWAPPING OPERATION\n");
  printf("\nGENERATOR %p: choice %p trail %p\n",
         oldGen, oldGen->choice, oldGen->choice->trail_top);
  printf("\nANSWER: choice %p trail %p\n", oldGen->answer_cp, oldGen->answer_tr);
#endif
  
  newGenSF = TermToPointer(struct sf, Arg->choice->x[0]);
  //Remove choice_pt of consumer (I will generate a generator cp on stack top
  Arg->choice = PREV_CP(Arg->choice);

  //Computing local_top
  GetFrameTop(Arg->local_top,Arg->choice,G->frame);
  
  //Check if last execution path has to be swapped.
  if (oldGen->answer_cp != NULL) 
    {
#if defined(DEBUG_SWAPPING)
      printf("\nSWAPPING OPERATION\n");
      printf("\nGENERATOR %p: choice %p trail %p\n",
             oldGen, oldGen->choice, oldGen->choice->trail_top);
      printf("\nANSWER: choice %p trail %p\n", 
             oldGen->answer_cp, oldGen->answer_tr);

      for(inode = Arg->choice; !ChoiceYounger(oldGen->choice,inode); 
          inode = PREV_CP(inode))
        {
          printf("\nNode %p=%p trail value %p=%p\n",
                 inode,inode->next_alt,inode->trail_top,
                 (void*)*TrailTopUnmark(inode->trail_top));
        }
      for (itrail = Arg->trail_top; 
           !TrailYounger(oldGen->choice->trail_top,itrail); itrail--)
        printf("\nitrail %p=%x\n",itrail,*TaggedToPointer(itrail));
#endif

      // STEP ZERO: Calculate sizes of auxiliary data structures.
      // Stack and trail grow in different directions
      oldgen_cp_tam = ChoiceCharDifference(oldGen, oldGen->answer_cp);
      younger_cp_tam = ChoiceCharDifference(oldGen->answer_cp,Arg->choice);
      oldgen_tr_tam = TrailCharDifference(oldGen->choice->trail_top,
                                          oldGen->answer_tr);
      younger_tr_tam = TrailCharDifference(oldGen->answer_tr,Arg->trail_top);
          
      // STEP ONE: save memory for auxiliary data structures
      // Behavior of memcpy when overlapping is undetermined.
      // Therefore, we need to move younger section of stack to another
      // auxiliary place in memory before moving it down on the stack

      //Getting the biggest memory section
      if (oldgen_tr_tam > younger_tr_tam) aux_stack_tam = oldgen_tr_tam;
      else aux_stack_tam = younger_tr_tam;
      if (oldgen_cp_tam > aux_stack_tam) aux_stack_tam = oldgen_cp_tam;
      if (younger_cp_tam > aux_stack_tam) aux_stack_tam = younger_cp_tam;

      ALLOC_TABLING_STK(aux_stack, tagged_t*, aux_stack_tam);

      frontier_tr = TrailCharOffset(Arg->trail_top, -oldgen_tr_tam);
      if (oldgen_tr_tam > younger_tr_tam)
        {
          // STEP ONE: Copy trail cells of oldgen execution to
          // auxiliary data structures
          memcpy(aux_stack, oldGen->choice->trail_top, oldgen_tr_tam);
          // STEP TWO: Move younger trail cells down
          memcpy(oldGen->choice->trail_top, oldGen->answer_tr, younger_tr_tam);
          // STEP THREE: Move oldgen trail cells to top of stack
          memcpy(frontier_tr, aux_stack, oldgen_tr_tam);
        }
      else
        {
          memcpy(aux_stack, oldGen->answer_tr, younger_tr_tam);
          memcpy(frontier_tr, oldGen->choice->trail_top, oldgen_tr_tam);
          memcpy(oldGen->choice->trail_top, aux_stack, younger_tr_tam);
        }

      frontier_cp = ChoiceCharOffset(Arg->choice, -oldgen_cp_tam);
      if (oldgen_cp_tam > younger_cp_tam)
        {
          // STEP ONE: Copy choice points of goal execution to
          // auxiliary data structures
          memcpy(aux_stack, oldGen->answer_cp, oldgen_cp_tam);
          // STEP TWO: Move younger choice points down
          memcpy(frontier_cp, Arg->choice, younger_cp_tam);
          // STEP THREE: Move pargoal_node to top of stack
          memcpy(Arg->choice, aux_stack, oldgen_cp_tam);
        }
      else
        {
          memcpy(aux_stack, Arg->choice, younger_cp_tam);
          memcpy(Arg->choice, oldGen->answer_cp, oldgen_cp_tam);
          memcpy(frontier_cp, aux_stack, younger_cp_tam);
        }
      DEALLOC_TABLING_STK(aux_stack);

      // STEP SIX: Update trail pointers of choice points that are
      // moved down the stack
      for (inode = frontier_cp; ChoiceYounger(inode,oldGen->choice);
           inode = PREV_CP(inode))
        inode->trail_top = TrailCharOffset(inode->trail_top, -oldgen_tr_tam);

      // STEP SEVEN: Update trail pointers of choice points that are
      // moved on top of the stack (and nullify fake trails)
      itrail = Arg->trail_top;
      for (inode = Arg->choice; ChoiceYounger(inode, frontier_cp); 
           inode = PREV_CP(inode))
        {
          //nullifying fake trail cells
          if (inode->heap_top != (tagged_t*)(&(HeapFReg)))
            {
              for (; !TrailYounger(inode->trail_top,itrail); itrail--)
                {
                  if (TaggedIsHVA(*TaggedToPointer(itrail)))
                    {
                      if (!HeapYounger(inode->heap_top,*TaggedToPointer(itrail)))
                        NullifyTrailEntry(itrail);
                    }
                  else if (TaggedIsSVA(*TaggedToPointer(itrail)))
                    {
                      if (!StackYounger(inode->local_top,*TaggedToPointer(itrail)))
                        NullifyTrailEntry(itrail);
                    }
                }       
              //Protect current memory if node is not frozen
              inode->heap_top = Arg->heap_top;
              inode->local_top = Arg->local_top;
            }
          //Update trail pointer
          inode->trail_top = TrailCharOffset(inode->trail_top, younger_tr_tam);
        }
          
      // STEP EIGHT: answer_cp and answer_tr pointers of generators
      for (igen = last_gen_list; igen != NULL; igen = igen->prev)
        {
          if (ChoiceYounger(igen->choice,oldGen->choice))
            {
              if (ChoiceYounger(igen->answer_cp,oldGen->answer_cp))
                igen->answer_cp = 
                  ChoiceCharOffset(igen->answer_cp,-oldgen_cp_tam);
              else
                igen->answer_cp = 
                  ChoiceCharOffset(igen->answer_cp, younger_cp_tam);
            }

          if (igen->answer_cp == NULL) continue;

          if (ChoiceYounger(igen->answer_cp,oldGen->choice))
            {
              if (ChoiceYounger(igen->answer_cp,oldGen->answer_cp))
                igen->answer_cp = 
                  ChoiceCharOffset(igen->answer_cp,-oldgen_cp_tam);
              else
                igen->answer_cp = 
                  ChoiceCharOffset(igen->answer_cp, younger_cp_tam);
            }

          if (TrailYounger(igen->answer_tr,oldGen->choice->trail_top))
            {
              if (TrailYounger(igen->answer_tr,oldGen->answer_tr))
                igen->answer_tr = 
                  TrailCharOffset(igen->answer_tr,-oldgen_tr_tam);
              else
                igen->answer_tr = 
                  TrailCharOffset(igen->answer_tr, younger_tr_tam);
            }
        }

      //Reordering generator list executions
      if (oldGen != last_gen_list)
        {
          igen = oldGen->post;
          oldGen->post = NULL;
          while ((igen->ptcp->post == NULL) && (igen->post != NULL))
            {
              igen = igen->post;
              igen->prev->post = NULL;
            }
          //Not need to reorder - just reinstall post fields.
          if (igen->post != NULL) 
            {
              //Moving subchain
              struct gen *aux = igen->prev;
              aux->post = NULL;
              last_gen_list->post = oldGen;
              igen->prev = oldGen->prev;
              oldGen->prev = last_gen_list;
              int last_id = last_gen_list->id + 1;
              last_gen_list = aux;
              igen = aux;
              //Reinstall post fields
              for ( ; aux != oldGen; aux = aux->prev)
                aux->prev->post = aux;
              for ( ; aux != NULL; aux = aux->post)
                aux->id = last_id++;
            }
          for ( ; igen != oldGen; igen = igen->prev)
            {
              igen->leader = igen;
              igen->prev->post = igen;
            }
          igen->leader = igen;
        }
      
#if defined(DEBUG_SWAPPING)
      printf("\nPOST SWAPPING\n");
      for(inode = Arg->choice; !ChoiceYounger(oldGen->choice,inode); 
          inode = PREV_CP(inode))
        {
          printf("\nNode %p=%p trail value %p=%p\n",
                 inode,inode->next_alt,inode->trail_top,
                 (void*)*TrailTopUnmark(inode->trail_top));
        }
      for (itrail = Arg->trail_top; 
           !TrailYounger(oldGen->choice->trail_top,itrail); itrail--)
        printf("\nitrail %p=%p\n",itrail,(void*)*TaggedToPointer(itrail));
#endif
    }

  //Exhausted old generator
  if (oldGen->cons != NULL)
    {
      oldGen->cons->type = CONSUMER;
      oldGen->cons->cons->last_ans = oldGen->last_ans;
    }
  //Old generator still has a choice point (it is not exhausted)
  else
    {
      //do I have to freeze oldGen->newCons - check if previous cp is frozen
      //next cp is back_answer -> arity = 1
      inode = ChoiceNext0(oldGen->choice,1);
      if (inode->heap_top == (tagged_t*)(&(HeapFReg)))
        {
          oldGen->choice->heap_top = (tagged_t*)(&(HeapFReg));
          oldGen->choice->local_top = inode->local_top;
        }
    }

  SetChoice(w->choice);
  //Push new gen!
  push_choicept(Arg, address_nd_resume_cons_c);
  inode = Arg->choice;
  //take arguments from oldGen
  if (oldGen->answer_cp != NULL) 
    {
      inode->x[0] = oldGen->choice->x[0];
      inode->x[1] = oldGen->choice->x[1];
    }
  else
    {
      inode->x[0] = PointerToTermOrZero(NULL);
      inode->x[1] = oldGen->choice->x[1];
    }
  //update arguments of oldGen
  if (oldGen->cons == NULL)
    {
      //SF for consuming answers
      oldGen->choice->x[0] = PointerToTerm(oldGen->sf);
      //last consumed answer
      oldGen->choice->x[1] = PointerToTermOrZero(oldGen->last_ans);
      //generator of the consumer
      oldGen->choice->x[2] = PointerToTerm(oldGen);
      //update next_alt of oldGen -> it is now a consumer
      oldGen->choice->next_alt = address_nd_consume_answer_c;
      //TODO - update FReg of first not moved generator with the ones of oldGen
    }
  //New initial FRegs
  oldGen->heap_freg = HeapFReg;
  oldGen->stack_freg = StackFReg;
  //Protect memory (there could be frozen choice_pts)
  HeapFReg = Arg->heap_top;
  StackFReg = Arg->local_top;
  //Update tricky frame
  oldGen->first_frame->frame = inode->frame;
  //Update oldGen->sf
  oldGen->sf = newGenSF;
  oldGen->leader = oldGen;
  oldGen->ptcp = PTCP;
  oldGen->last_node_tr = LastNodeTR;
  oldGen->tabl_stk_top = TABLING_STK_TOP;
  //Update leader using consumers
  struct cons_list *icons;
  struct gen *aux_gen;
  for (igen = last_gen_list; igen != oldGen->prev; igen = igen->prev)
    {
      for (icons = igen->first_cons; icons != NULL; icons = icons->next)
        {
          if ((icons->type == CONSUMER) && is_executing(icons->cons->gen))
            {        
              for  (aux_gen = icons->cons->ptcp;
                    aux_gen->leader->id > icons->cons->gen->id;
                    aux_gen = aux_gen->ptcp)
                aux_gen->leader = icons->cons->gen;
            }       
        }
    }
}
#endif

CBOOL__PROTO(nd_back_answer_c) {
#if defined(TABLING)

  pop_choicept(Arg);
  return FALSE;

#else
  printf("\nTABLING Flag must be activated\n");
  return FALSE;
#endif
}


CFUN__PROTO(complete, int,
            struct gen *call, struct gen *parentcall) {
  if (call == call->leader) 
    {
      HeapFReg = call->heap_freg;
      StackFReg = call->stack_freg;
      Arg->heap_top = call->heap_top;
      Arg->local_top = call->local_top;
      DEALLOC_TABLING_STK(call->tabl_stk_top);
      LastNodeTR = call->last_node_tr;

#if defined(SWAPPING)
      struct gen *igen = last_gen_list;
      while (igen != NULL)
        {
          if (igen->leader == call)
            {
              igen->state = COMPLETE;
              igen->on_exec = NOEXECUTING;
              if (igen == last_gen_list)
                {
                  last_gen_list = igen->prev;
                  last_gen_list->post = NULL;
                }
            }
          igen = igen->prev;
        } 
      igen = last_gen_list;
      while (igen != NULL)
        {
          if ((igen->prev != NULL) && (igen->prev->state == COMPLETE))
            {
              igen->prev = igen->prev->prev;
              igen->prev->post = igen;
            }
          else igen = igen->prev;
        } 
#else
      while (last_gen_list != call->prev)
        {
          last_gen_list->state = COMPLETE;
          last_gen_list->on_exec = NOEXECUTING;
          last_gen_list = last_gen_list->prev;
        } 
      if (last_gen_list != NULL) last_gen_list->post = NULL;
#endif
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
   child==(TrNode)1 -- must NOT descend into that marker. Plain
   tabling only; attributed (TCLP) tables are refused by
   abolish_table_c. */
static void free_answer_trie_level(TrNode x) {
  if (IS_TRIE_HASH(x)) {
    TrHash h = (TrHash)x;
    TrNode *bkt = TrHash_buckets(h);
    intmach_t nb = TrHash_num_buckets(h), i;
    for (i = 0; i < nb; i++) {
      TrNode n = bkt[i];
      while (n != NULL) {
        TrNode next = TrNode_next(n), c = TrNode_child(n);
        if (c != NULL && c != (TrNode)1) free_answer_trie_level(c);
        free_trie_node(n);
        n = next;
      }
    }
    free_hash_buckets((void **)bkt, nb); /* recycle the (variable-size) bucket array + header */
    free_trie_hash(h);
  } else {
    TrNode n = x;
    while (n != NULL) {
      TrNode next = TrNode_next(n), c = TrNode_child(n);
      if (c != NULL && c != (TrNode)1) free_answer_trie_level(c);
      free_trie_node(n);
      n = next;
    }
  }
}
static void free_answer_trie(TrNode root) {   /* also reclaim the root: no residue */
  TrNode c = TrNode_child(root);
  if (c != NULL && c != (TrNode)1) free_answer_trie_level(c);
  /* unlink the root from the global tries list (open_trie linked it
     at the head), then recycle it too */
  if (TRIES == root) TRIES = TrNode_next(root);
  else { TrNode p = TRIES;
         while (p != NULL && TrNode_next(p) != root) p = TrNode_next(p);
         if (p != NULL) TrNode_next(p) = TrNode_next(root); }
  free_trie_node(root);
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
  free_answer_trie(g->trie_ans); /* recycle answer-trie nodes + root */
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
#if defined(TABLING)
  DEREF(X(0), X(0));
  reclaim_zombies(w); /* sweep deferred-abolish zombies */
  if (trie_node_top == NULL) return TRUE; /* no tables at all */
  TrNode leaf = find_trie_term(w, trie_node_top, X(0)); /* non-mutating call lookup */
  if (leaf == NULL) return TRUE; /* no such table */
  struct gen *g = (struct gen *) TrNode_child(leaf);
  if (g == NULL || g == (struct gen *)1) return TRUE;
  return abolish_one_gen(w, g, leaf) ? TRUE : FALSE;
#else
  return FALSE;
#endif
}

// TODO: better way? integration with module system?

/* abolish_table_pred(+MangledTemplate): abolish every table whose
   call functor matches -- all variant tables of one tabled predicate
   (functor is '<Module>:$F'/N). */
CBOOL__PROTO(abolish_table_pred_c) {
#if defined(TABLING)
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
   functor name starts with the '<Module>:$' prefix (all tabled
   predicates of a module) */
CBOOL__PROTO(abolish_module_tables_c) {
#if defined(TABLING)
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

   Called at startup (initial_tabling_c) and by abolish_all_tables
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
  n_zombies = 0;           /* deferred-abolish zombies are wiped with the arena */
  init_tries_module();     /* trie node/hash reuse lists + TRIES/HASHES */
}

CBOOL__PROTO(abolish_all_tables_c) {
#if defined(TABLING)
#if defined(DEBUG_ALL)
  printf("\nabolish START\n"); fflush(stdout);
#endif

//  printf("\nTOTAL trail time %g\n",trail_time);
//  printf("\nTOTAL sch time %g\n",sch_time);
//  trail_time = 0;
//  sch_time = 0;

  DEALLOC_GLOBAL_TABLE;
  /* NOTE: the tabling stack is deliberately not reset here:
     abolish_all_tables can run while the ongoing computation still
     references live tabling-stack content. Segments grow to the
     high-water mark and are retained for the process lifetime. */

//  printf("\nTOTAL MEMORY %g\n",(total_memory-24816)/(double)1024);
//  GetFrameTop(Arg->local_top,Arg->choice,G->frame);
//  printf("\nINIT %d %d %d %d %d\n",
//       HeapCharDifference(Arg->heap_start,Arg->heap_top),
//       StackCharDifference(Arg->stack_start,Arg->local_top),
//       TrailCharDifference(Arg->trail_start,Arg->trail_top),
//       ChoiceCharDifference(Arg->choice_start,Arg->choice),
//       (tabling_stack_free - tabling_stack) * sizeof(tagged_t));
//  total_memory = 0;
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
//tabled_call version for non constraint mode
CBOOL__PROTO(tabled_call_c) {
  ENSURE_HEAP_CELLS(16); /* LoadHVA/MkApplTerm below */
#if defined(TABLING)
#if defined(DEBUG_ALL)
  printf("\ntabled_call START\n"); fflush(stdout);
#endif

  //I cannot use stacks here because a consumer can read
  //all its answers (from a complete generator) and this not
  //chronological
  struct sf *sf = (struct sf*) checkalloc(sizeof(struct sf));
  struct gen *callid;
  TrNode node;
  TABLED_CALL(Arg, X(0), node, sf);
  callid = (struct gen*) node->child;

  if (callid == NULL) //it is a generator
    {
      tagged_t on_exec;
      LoadHVA(on_exec, Arg->heap_top);
      //TODO - replicate for constraints
      struct sf *sf_priv = NULL; /* NULL when SWAPPING off, else INIT_CALLID stores garbage */
#if defined(SWAPPING)
      sf_priv = (struct sf*) checkalloc(sizeof(struct sf));
      //copy_term X(0) -> private_term
      tagged_t private_term;
      LoadHVA(private_term, Arg->heap_top);
      args[0] = X(0);
      args[1] = private_term;
      tagged_t copy_term_call;
      {
        tagged_t *h = Arg->heap_top;
        HeapPush(h, functor_copy_term);
        HeapPush(h, args[0]);
        HeapPush(h, args[1]);
        Arg->heap_top = h;
        copy_term_call = Tagp(STR, h - 3);
      }
      ciao_frame_re_begin(Arg->misc->goal_desc_ptr);
      ciao_commit_call_term(ciao_refer(copy_term_call));
      ciao_frame_re_end();
      //end copy
      TABLED_CALL(Arg, private_term, node, sf_priv);
#endif

      push_choicept(Arg, address_nd_resume_cons_c);
      //TODO: store this information in subgoal frame!! 
      Arg->choice->x[0] = PointerToTermOrZero(NULL); /* cons_list ptr -> GC-safe tagged */
      Arg->choice->x[1] = MakeSmall(NO_ATTR);        /* is_attr flag -> GC-safe tagged */
      Arg->choice->x[2] = MakeSmall(0);              /* unused (arity 3) -> neutralise for GC */

      //TODO - replicate for constraints
#if defined(SWAPPING)
      //tricky frame for swapping
      GetFrameTop(Arg->local_top,Arg->choice,G->frame);
      Arg->local_top->next_insn = &dummy_frame_op;
      Arg->local_top->frame = Arg->frame;
      Arg->frame = Arg->local_top;
      Arg->local_top = (frame_t *)Offset(Arg->local_top,EToY0);
#endif

      INIT_CALLID(Arg, &callid, sf, on_exec, sf_priv);

      //#if defined(DEBUG_ALL)
      if (tabling_trace == atom_on) {
        callid->realcall = X(0);
        printf("Call no constraints id = %ld \t\t ", (long)callid->id);
        PRINT_TERM(Arg, " ", X(0));
      }
      //#endif

      node->child = (TrNode) callid;
      callid->leaf = node;                 /* for by-functor / by-module abolish */
      { tagged_t g0; DEREF(g0, X(0));
        callid->call_functor = IsApplTerm(g0) ? TaggedToHeadfunctor(g0) : g0; }
      PUSH_PTCP(callid);
#if defined(DEBUG_ALL)
      printf("\nPUSH_PTCP %p\n",callid);
#endif
      MAKE_UNDO_PUSH_PTCP(Arg,callid);

      EXECUTE_LASTCALL(Arg, X(0), callid);
    }

  //it is a consumer
  //  if (callid->state != COMPLETE)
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
#if defined (TABLING)
#if defined(DEBUG_ALL)
  printf("\nnd_consume_answer START\n"); fflush(stdout);
#endif

  //TODO: take this info from data structures
  struct sf *sf = TermToPointer(struct sf, X(0));
  struct l_ans *l_ans = TermToPointerOrNull(struct l_ans, X(1));
  
  if(l_ans->next == NULL)
    {
      { struct gen *g2 = TermToPointer(struct gen, X(2)); /* if x[0] IS this gen's own sf, null   */
        if (g2 != NULL && g2->sf == sf) g2->sf = NULL; }  /* g->sf so abolish won't double-free it */
      checkdealloc_sf(sf);
      //check for swapping
#if defined(SWAPPING)
      struct gen *callid = TermToPointer(struct gen, X(2));
      if (callid->state != COMPLETE)
        {
          struct gen *leader = get_leader(callid);
          set_leader(callid,leader);
          if (!is_executing(leader)) swapping(Arg,callid);
          else
            {
              pop_choicept(Arg);
              struct cons_list* cons;
              MAKE_CONSUMER(Arg, cons, callid, sf, CONSUMER);
            }
        }
      else
#endif
        pop_choicept(Arg);
      return FALSE;
    }

  l_ans = l_ans->next;
  //TODO: storing this info in data structures
  Arg->choice->x[1] = PointerToTerm(l_ans); /* l_ans ptr -> GC-safe tagged */

  get_trie_answer(Arg, l_ans, sf);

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

//tabled_call version for TCLP mode 
// + execute_call + consume_answer
CBOOL__PROTO(lookup_trie_c) {
#if defined(TABLING)
#if defined(DEBUG_ALL)
  printf("\nlookup_trie START\n"); fflush(stdout);
#endif

  //I cannot use stacks here because a consumer can read
  //all its answers (from a complete generator) and this not
  //chronological
  struct sf *sf = (struct sf*) checkalloc(sizeof(struct sf));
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

/* ===== library(tries): safe general term-set / key->value map =====

  A variant-keyed trie based on the native term trie (open_trie /
  put_trie_term / get_trie_term).
 
  Handle is '$trie'(<address>,<label>) (similar to '$stream'):
   - <address> boxes a trie_handle_t*
   - <label> a unique small int also kept in the struct.
   - trie_from_term validates like stream_to_ptr (functor, both args
     small, label match), so a wrong-type, unbound or stale handle
     fails cleanly.
   - destroy sets label=ERRORTAG and KEEPS the struct, so
     use-after-destroy reads a live struct and fails rather than
     touching freed memory. As with streams, a forged
     '$trie'(int,label) can still deref a wild pointer (accepted
     norm).
 
  For KEY->VALUE: two native tries `keys' and `vals': a key leaf's
  `child' holds the value's leaf in `vals' (a trie node --
  GC-independent; get_trie_term rebuilds on demand).

  Key present iff its leaf child != NULL; set entries store `true'. 

  lookup/contains use find_trie_term: a non-mutating walk that never
  creates nodes, so an absent-key lookup does not grow the trie.
*/
#if defined(TABLING)
typedef struct {
  TrNode keys;
  TrNode vals;
  tagged_t label;
  /* entries[] lists every key-leaf (in insertion order) so
     enumeration ($trie_count/$trie_nth) can reconstruct each Key +
     Value without a trie walk (which the key-leaf-child value
     overload would otherwise make ambiguous) */
  TrNode *entries; /* (reserved with checkalloc, freed on destroy) */
  intmach_t n_entries, cap_entries;
} trie_handle_t;
static tagged_t functor_trie_2 = (tagged_t)0;
static intmach_t trie_label_ctr = 0;

static void trie_entries_append(trie_handle_t *h, TrNode kleaf) {
  /* NOTE: checkrealloc cannot be called with a NULL pointer, use
     checkalloc for the first allocation. */
  if (h->entries == NULL) {
    h->cap_entries = 8;
    h->entries = checkalloc_ARRAY(TrNode, h->cap_entries);
  } else if (h->n_entries == h->cap_entries) {
    intmach_t nc = h->cap_entries * 2;
    h->entries = checkrealloc_ARRAY(TrNode, h->cap_entries, nc, h->entries);
    h->cap_entries = nc;
  }
  h->entries[h->n_entries++] = kleaf;
}

/* '$trie'(<address>,<label>) --> trie_handle_t*, or NULL if invalid.
   Mirrors stream_to_ptr's STR branch. */
static trie_handle_t *trie_from_term(tagged_t t) {
  DEREF(t, t);
  if (!(TaggedIsSTR(t) && TaggedToHeadfunctor(t) == functor_trie_2)) return NULL;
  tagged_t x1, x2;
  DerefArg(x1, t, 1);
  DerefArg(x2, t, 2);
  if (!TaggedIsSmall(x1) || !TaggedIsSmall(x2)) return NULL;
  trie_handle_t *h = TermToPointer(trie_handle_t, x1);
  if (h->label != x2) return NULL; /* stale/destroyed -> label mismatch */
  return h;
}

/* value `true' for set entries. */
static tagged_t trie_true_val(void) {
  static tagged_t v = (tagged_t)0;
  if (v == (tagged_t)0) v = GET_ATOM("true");
  return v;
}
#endif

/* '$trie_new'(-Trie) */
CBOOL__PROTO(tcc_trie_new_c) {
#if defined(TABLING)
  if (functor_trie_2 == (tagged_t)0) functor_trie_2 = deffunctor("$trie", 2);
  trie_handle_t *h = checkalloc_TYPE(trie_handle_t);
  h->keys  = open_trie();
  h->vals  = open_trie();
  h->label = MakeSmall(++trie_label_ctr);
  h->entries = NULL; h->n_entries = 0; h->cap_entries = 0;
  /* build '$trie'(PointerToTerm(h), h->label) -- mirrors ptr_to_stream_noalias */
  ENSURE_HEAP_CELLS(3);
  tagged_t *pt = Arg->heap_top;
  HeapPush(pt, functor_trie_2);
  HeapPush(pt, PointerToTerm(h));
  HeapPush(pt, h->label);
  Arg->heap_top = pt;
  CBOOL__LASTUNIFY(X(0), Tagp(STR, HeapCharOffset(pt, -3*sizeof(tagged_t))));
#else
  return FALSE;
#endif
}

/* '$trie_is'(+Trie) semidet */
CBOOL__PROTO(tcc_trie_is_c) {
#if defined(TABLING)
  return (trie_from_term(X(0)) != NULL);
#else
  return FALSE;
#endif
}

/* '$trie_destroy'(+Trie) */
CBOOL__PROTO(tcc_trie_destroy_c) {
#if defined(TABLING)
  trie_handle_t *h = trie_from_term(X(0));
  if (h == NULL) return FALSE;
  /* Reclaim the trie's structure to the free lists (reused by
     new_trie_node etc.):

     - First sever every key-leaf -> value-leaf cross-pointer (all
       key-leaves are in entries[], so freeing the `keys' trie does
       not descend into `vals')

     - Then free each structurally: everything under the two roots
       (nodes + hash structures) is recycled, the roots themselves
       left for abolish_all_tables (see library(tries) doc(bug)).

     - Then invalidate the handle and free the engine-malloc entries[]
       index.
  */
  intmach_t i;
  for (i = 0; i < h->n_entries; i++) TrNode_child(h->entries[i]) = NULL;
  free_trie_children(h->keys);
  free_trie_children(h->vals);
  if (h->entries != NULL) {
    checkdealloc_ARRAY(TrNode, h->cap_entries, h->entries);
    h->entries = NULL; h->n_entries = 0; h->cap_entries = 0;
  }
  h->label = ERRORTAG;
  return TRUE;
#else
  return FALSE;
#endif
}

/* '$trie_add'(+Trie,+Key,-IsNew): set add, no clobber */
CBOOL__PROTO(tcc_trie_add_c) {
#if defined(TABLING)
  trie_handle_t *h = trie_from_term(X(0));
  if (h == NULL) return FALSE;
  DEREF(X(1), X(1));
  TrNode kleaf = put_trie_term(w, h->keys, X(1));
  intmach_t isnew;
  if (TrNode_child(kleaf) == NULL) {
    TrNode_child(kleaf) = put_trie_term(w, h->vals, trie_true_val());
    trie_entries_append(h, kleaf);
    isnew = 1;
  } else isnew = 0;
  CBOOL__LASTUNIFY(X(2), MakeSmall(isnew));
#else
  return FALSE;
#endif
}

/* '$trie_put'(+Trie,+Key,+Value,-IsNew): map, overwrite */
CBOOL__PROTO(tcc_trie_put_c) {
#if defined(TABLING)
  trie_handle_t *h = trie_from_term(X(0));
  if (h == NULL) return FALSE;
  DEREF(X(1), X(1));
  TrNode kleaf = put_trie_term(w, h->keys, X(1));
  intmach_t isnew = (TrNode_child(kleaf) == NULL) ? 1 : 0;
  DEREF(X(2), X(2));
  TrNode_child(kleaf) = put_trie_term(w, h->vals, X(2));
  if (isnew) trie_entries_append(h, kleaf);
  CBOOL__LASTUNIFY(X(3), MakeSmall(isnew));
#else
  return FALSE;
#endif
}

/* '$trie_lookup'(+Trie,+Key,-Value) semidet */
CBOOL__PROTO(tcc_trie_lookup_c) {
#if defined(TABLING)
  trie_handle_t *h = trie_from_term(X(0));
  if (h == NULL) return FALSE;
  DEREF(X(1), X(1));
  TrNode kleaf = find_trie_term(w, h->keys, X(1));  /* non-mutating */
  if (kleaf == NULL) return FALSE; /* absent */
  TrNode vleaf = TrNode_child(kleaf);
  if (vleaf == NULL) return FALSE; /* defensive */
  CBOOL__LASTUNIFY(X(2), get_trie_term(Arg, vleaf));
#else
  return FALSE;
#endif
}

/* '$trie_contains'(+Trie,+Key) semidet */
CBOOL__PROTO(tcc_trie_contains_c) {
#if defined(TABLING)
  trie_handle_t *h = trie_from_term(X(0));
  if (h == NULL) return FALSE;
  DEREF(X(1), X(1));
  TrNode kleaf = find_trie_term(w, h->keys, X(1)); /* non-mutating */
  return (kleaf != NULL && TrNode_child(kleaf) != NULL);
#else
  return FALSE;
#endif
}

/* '$trie_count'(+Trie,-N) */
CBOOL__PROTO(tcc_trie_count_c) {
#if defined(TABLING)
  trie_handle_t *h = trie_from_term(X(0));
  if (h == NULL) return FALSE;
  CBOOL__LASTUNIFY(X(1), MakeSmall(h->n_entries));
#else
  return FALSE;
#endif
}

/* '$trie_nth'(+Trie,+I,-Key,-Value) semidet */
CBOOL__PROTO(tcc_trie_nth_c) {
#if defined(TABLING)
  trie_handle_t *h = trie_from_term(X(0));
  if (h == NULL) return FALSE;
  DEREF(X(1), X(1));
  if (!TaggedIsSmall(X(1))) return FALSE;
  intmach_t i = GetSmall(X(1));
  if (i < 0 || i >= h->n_entries) return FALSE;
  TrNode kleaf = h->entries[i];
  /* Bind Key into X(2) before reconstructing Value, so a GC during the second
     get_trie_term keeps Key alive (X(2) is a root). */
  CBOOL__UNIFY(X(2), get_trie_term(Arg, kleaf));
  CBOOL__LASTUNIFY(X(3), get_trie_term(Arg, TrNode_child(kleaf)));
#else
  return FALSE;
#endif
}

CBOOL__PROTO(lookup_attr_call_c)
{
  ENSURE_HEAP_CELLS(16);
#if defined(TABLING)
#if defined(DEBUG_ALL)
  printf("\nlookup_attr_call START\n"); fflush(stdout);
#endif

  DEREF(X(0),X(0));
  DEREF(X(1),X(1));
  ENSURE_HEAP_CELLS(16); /* LoadHVA below */

  TrNode node =  TermToPointerOrNull(trie_node_t, X(0));
  struct l_gen *l_gen = (struct l_gen*) node->child;
  struct sf *sf = TermToPointerOrNull(struct sf, X(1));
  tagged_t list_of_attrs, attributes;

  // Maybe create this list previously and pass it as argument 
  // (it is also used in loopup_attr_answer_c)

  array_to_list(Arg, sf->attr_size, sf->attrs, &list_of_attrs); //if size == 0 -> list_of_attrs = atom_nil

  exec_call_domain_projection(Arg, list_of_attrs, &attributes); //it should works for list_of_attrs == atom_nil

  // Only mandatory to give the correct values to l_gen...
  if (sf->attr_size == 0)
    {
      if (l_gen == NULL)
        {         
          ALLOC_GLOBAL_TABLE(l_gen, struct l_gen*, sizeof(struct l_gen));
          l_gen->node = NULL;
          l_gen->next = NULL;
          node->child = (TrNode) l_gen;

          exec_current_store(Arg, &l_gen->orig_space);
          exec_call_store_projection(Arg, list_of_attrs, attributes, &l_gen->space);
          l_gen->orig_attrs = save_term(Arg, attributes);
        }
    }
  else // sf->attr_size > 0
    {
      for ( ; l_gen != NULL; l_gen = l_gen->next)
        {
          if (exec_call_entail(Arg, list_of_attrs, attributes, l_gen->orig_attrs, l_gen->space))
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

          exec_current_store(Arg, &l_gen->orig_space);
          exec_call_store_projection(Arg, list_of_attrs, attributes, &l_gen->space);
          l_gen->orig_attrs = save_term(Arg, attributes);
        }       
    } // end if (sf->size == 0)

#if defined(DEBUG_ALL)
  printf("\nlookup_attr_call END\n"); fflush(stdout);
#endif

  tagged_t l_prune = (tagged_t)NULL;

  //  PRINT_TERM(Arg, "CallSpace in lookup_trie ", MkIntTerm((int)l_gen));
  
  CBOOL__UNIFY(X(2),PointerToTermOrZero((&(l_gen->node))));
  CBOOL__UNIFY(X(3),PointerToTermOrZero(l_gen));
  CBOOL__LASTUNIFY(X(4),PointerToTermOrZero(l_prune));

#else
  printf("\nTABLING Flag must be activated\n");
  return FALSE;
#endif
}


CBOOL__PROTO(execute_call_c)
{
#if defined(TABLING)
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
      struct sf *sf_priv = NULL; /* NULL when SWAPPING off, else INIT_CALLID stores garbage */

      push_choicept(Arg, address_nd_resume_cons_c);
      //TODO: storing this info in subgoal frame!
      Arg->choice->x[0] = PointerToTermOrZero(NULL); /* cons_list ptr -> GC-safe tagged */
      Arg->choice->x[1] = MakeSmall(ATTR);           /* is_attr flag -> GC-safe tagged */
      Arg->choice->x[2] = MakeSmall(0);              /* unused (arity 3) -> neutralise for GC */

#if defined(SWAPPING)
      //tricky frame for swapping
      GetFrameTop(Arg->local_top,Arg->choice,G->frame);
      Arg->local_top->next_insn = &dummy_frame_op;
      Arg->local_top->frame = Arg->frame;
      Arg->frame = Arg->local_top;
      Arg->local_top = (frame_t *)Offset(Arg->local_top,EToY0);
#endif

      INIT_CALLID(Arg, callid, sf, on_exec, sf_priv);

      //#if defined(DEBUG_ALL)
      if (tabling_trace == atom_on) {
        (*callid)->realcall = X(0);
        printf("Call id = %ld \t\t ", (long)(*callid)->id);
        PRINT_TERM(Arg, " ", X(0)); 
      }
      //#endif

      PUSH_PTCP(*callid);
#if defined(DEBUG_ALL)
      printf("\nPUSH_PTCP %p\n",*callid);
#endif
      MAKE_UNDO_PUSH_PTCP(Arg,*callid);

      EXECUTE_LASTCALL(Arg, X(0), *callid);
    }
  else
    sf->isGen = 0;

  //  if ((*callid)->state != COMPLETE)         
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
#if defined (TABLING)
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
#if defined(TABLING)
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
#if defined(TABLING)
#if defined(DEBUG_ALL)
  printf("\nconsume_attr_answer START\n"); fflush(stdout);
#endif

  PRINT_DEREF(Arg, "consume_attr_answer ", X(0));
  DEREF(X(0),X(0));
  DEREF(X(1),X(1));

  //  PRINT_TERM(Arg, "Attrs in consume_attr_answer ", X(1));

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

  //  printf("Dealloc attrs %d\n", (int)attrs);
  checkdealloc_TYPE(struct attrs, attrs);

  return result;

#else
  printf("\nTABLING Flag must be activated\n");
  return FALSE;
#endif
}



CBOOL__PROTO(nd_consume_answer_attr_c) {
#if defined(TABLING)
#if defined(DEBUG_ALL)
  printf("\nnd_consume_answer_attr START\n"); fflush(stdout);
#endif

  //TODO: take this info from data structures
  struct sf *sf = TermToPointer(struct sf, X(0));
  struct l_ans *l_ans = TermToPointerOrNull(struct l_ans, X(1));

  if(l_ans->next == NULL)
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

  l_ans = l_ans->next;
  // there is always an active answer at the end.
  //  while (!l_ans->answer->active) l_ans = l_ans->sig; 
  //TODO: storing this info in data structures
  Arg->choice->x[1] = PointerToTerm(l_ans); /* l_ans ptr -> GC-safe tagged */

  get_trie_answer(Arg, l_ans, sf);

  struct attrs *attrs;
  GET_ATTRS_ANSW(X(3),l_ans->attr,attrs,X(4));

#if defined(DEBUG_ALL)
  printf("\nnd_consume_answer_attr END\n"); fflush(stdout);
#endif

  return TRUE;
  //  return separation_add_answer_constraint_c
  //(l_ans->answer->space, l_ans->answer->size, 
  //                      sf->attrs, l_ans->answer->attrs, 
  //                      l_ans->answer->not_new_size);

#else
  printf("\nTABLING Flag must be activated\n");
  return FALSE;
#endif
}




//TODO: separate constraint and standard versions
//TODO: optimize switch between consumers!
CBOOL__PROTO(nd_resume_cons_c) {
#if defined(TABLING)
#if defined(DEBUG_ALL)
  printf("\nnd_resume_icons START\n"); fflush(stdout);
#endif

//  clock_t ts_ini, ts_fin;
//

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

//  ts_ini = clock();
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
#if defined(SWAPPING)
      struct gen *leader = get_leader(icons_l->cons->gen);
      set_leader(icons_l->cons->gen,leader);
      if (!is_executing(leader))
        {
          swapping(Arg,icons_l->cons->gen);
          return FALSE;
        }
#endif
      //Untrailing of previous consumer
//      clock_t t_ini, t_fin;
//      t_ini = clock();
#if defined(DEBUG_ALL)
      printf("\nUntrailing\n");
#endif
      UNTRAILING(Arg,inode_tr,icons_l->cons->node_tr);
//      t_fin = clock();
//      trail_time += (((double) (t_fin - t_ini))*1000) / CLOCKS_PER_SEC;

      struct cons_list *prev_gen = icons_l->cons->ptcp->cons;
      //check icons_l - it could be a generator! (better before untrailing)
      CHECK_CONSUMERS(icons_l,NULL);
    }
  else
    {
      LAST_PTCP->cons_node_tr = LastNodeTR;
#if defined(SWAPPING)
      //Updating gen->choice pointers
      struct gen *gen = last_gen_list;
      while (gen != LAST_PTCP)
        gen->choice = Arg->choice;
#endif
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
#if defined(SWAPPING)
      LAST_PTCP->choice = PTCP->choice;
#endif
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
  // while (!l_ans->answer->active) l_ans = l_ans->sig;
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
//      struct timeval t_ini, t_fin;
//      gettimeofday(&t_ini,NULL);
      FORWARD_TRAIL(Arg,icons_l->cons,inode_tr,iTrail,
                    inode_tr_cons,inode_tr_prev);      // XA check here
//      gettimeofday(&t_fin,NULL);
//      trail_time = trail_time + timeval_diff(&t_fin, &t_ini);
    }

  LastNodeTR = icons_l->cons->node_tr;
  //Reinstalling subtitution factor from answer
  get_trie_answer(Arg, l_ans, icons_l->cons->sf);
  
  Arg->next_insn = icons_l->cons->next_insn;
  Arg->frame = icons_l->cons->frame;
  UpdateLocalTop(Arg->choice, Arg->frame); /* local_top must track the reinstated frame, else NewShadowregs/local_uncond compute a bogus top */
  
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
//  ts_fin = clock();
//  sch_time = sch_time + (((double) (ts_fin - ts_ini))*1000) / CLOCKS_PER_SEC;
  return TRUE;

#else
  printf("\nTABLING Flag must be activated\n");
  return FALSE;
#endif
}

#if defined(TABLING)
CFUN__PROTO(set_diff_answer_trie, TrNode, struct attrs *attrs)
{
  struct gen *call = PTCP;

#if defined(SWAPPING)
  return put_trie_answer(w, call->trie_ans, call->sf_priv, attrs);
#else
  return put_trie_answer(w, call->trie_ans, call->sf, attrs);
#endif
}
#endif



/* -------------------------- */
/*            new_answer      */     
/* -------------------------- */
//new_answer version for non constraint mode
CBOOL__PROTO(new_answer_c) {
#if defined(TABLING)
#if defined(DEBUG_ALL)
  printf("\nnew_answer START\n"); fflush(stdout);
#endif

//  GetFrameTop(Arg->local_top,Arg->choice,G->frame);
//  int current_memory = HeapCharDifference(Arg->heap_start,Arg->heap_top);
//  current_memory += StackCharDifference(Arg->stack_start,Arg->local_top);
//  current_memory += TrailCharDifference(Arg->trail_start,Arg->trail_top);
//  current_memory += ChoiceCharDifference(Arg->choice_start,Arg->choice);
//  current_memory += (tabling_stack_free - tabling_stack) * sizeof(tagged_t);
//  
//  if (current_memory > total_memory)
//    {
////      printf("\nNew TOTAL %d %d %d %d %d\n",
////         HeapCharDifference(Arg->heap_start,Arg->heap_top),
////         StackCharDifference(Arg->stack_start,Arg->local_top),
////         TrailCharDifference(Arg->trail_start,Arg->trail_top),
////         ChoiceCharDifference(Arg->choice_start,Arg->choice),
////         (tabling_stack_free - tabling_stack) * sizeof(tagged_t));
//      total_memory = current_memory;
//    }

  TrNode node = set_diff_answer_trie(w, NULL);

  if (node->child == NULL)
    { 
      //#if defined(DEBUG_ALL)
      if (tabling_trace == atom_on) {
        printf("New no constraints answer id = %ld \t ", (long)PTCP->id);
        PRINT_TERM(Arg, " ", PTCP->realcall); }
      //#endif

      struct l_ans *answ;
      TAB_POOL_ALLOC(answ, struct l_ans*, l_ans_freelist, next, sizeof(struct l_ans));
      answ->node = node;
#if defined(TABLING_FLAT_LOAD)
      trie_answer_meta(node, &answ->plen, &answ->flat); /* one walk: path length + flat */
#else
      answ->plen = trie_answer_plen(node);
      answ->flat = 0;
#endif
      answ->attr = NULL;
      answ->next = NULL;

      if (PTCP->first_ans == NULL) PTCP->first_ans = answ;      
      if (PTCP->last_ans != NULL) PTCP->last_ans->next = answ;
      PTCP->last_ans = answ;
      node->child = (TrNode)1;

      //TODO - replicate for constraints
#if defined(SWAPPING)
      cunify(Arg,PTCP->on_exec,NOEXECUTING);
      //MAKE_UNDO has to be before answer_tr updating
      MAKE_UNDO_GEN_TREE_BACKTRACKING(Arg); 
      //insert UNDO POP_PTCP (undo before POP -> PTCP is the right value)
      MAKE_UNDO_POP_PTCP(Arg,PTCP);
      PTCP->answer_cp = Arg->choice;
      PTCP->answer_tr = Arg->trail_top;
      PTCP->answer_node_tr = LastNodeTR;
      push_choicept(Arg, address_nd_back_answer_c);
      Arg->choice->x[0] = PointerToTerm(PTCP); /* gen ptr -> GC-safe tagged */
      //TODO - Consume current answer
      get_trie_answer(Arg, answ, PTCP->sf);
      POP_PTCP;
#if defined(DEBUG_ALL)
  printf("\nNEW new_answer END\n"); fflush(stdout);
#endif
      return TRUE;
#endif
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
#if defined(TABLING)
#if defined(DEBUG_ALL)
  printf("\nnew_answer_attr START\n"); fflush(stdout);
  printf("\nlookup_answer START\n"); fflush(stdout);
#endif

  struct attrs *attrs;
  ALLOC_TABLING_STK(attrs, struct attrs*, sizeof(struct attrs));
//  attrs = (struct attrs*) checkalloc(sizeof(struct attrs));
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

      exec_answer_domain_projection(Arg, list_of_attrs, &attributes);

      //    look_more_general:
      for ( ; l_ans != NULL; l_ans = l_ans->next)
        {
          if (l_ans->valid) {
            comparation = exec_answer_check_entail(Arg, list_of_attrs, attributes, l_ans->ans_attrs, l_ans->space, &newattributes);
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
      exec_answer_store_projection(Arg, list_of_attrs, attributes, &l_ans->space);
      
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


  //#if defined(DEBUG_ALL)
  if (tabling_trace == atom_on) {
    printf("New answer id = %ld \t ", (long)PTCP->id);
    PRINT_TERM(Arg, " ", PTCP->realcall); }
  //#endif

  struct l_ans *answ;
  TAB_POOL_ALLOC(answ, struct l_ans*, l_ans_freelist, next, sizeof(struct l_ans));
  answ->node = node;                   //TermToPointerOrNull(trie_node_t, X(0));
  answ->plen = trie_answer_plen(node);
  answ->flat = 0;                      /* attributed answers are never flat */
  answ->attr = l_ans;                // -> this answer's l_ans_attr entry
  answ->next = NULL;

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
#if defined (TABLING)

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
#if defined (TABLING)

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

CBOOL__PROTO(gen_tree_backtracking_c) {
#if defined (TABLING)

#if defined(DEBUG_ALL)
  printf("\nGEN_TREE_BACTRACKING %p\n",PTCP);
#endif

  PTCP->answer_cp = NULL;
  PTCP->answer_tr = NULL;

  if (LastNodeTR != PTCP->answer_node_tr)
    {
      PTCP->heap_freg = HeapFReg;
      PTCP->stack_freg = StackFReg;
      PTCP->tabl_stk_top = TABLING_STK_TOP;
      LastNodeTR = PTCP->answer_node_tr;
    }

  PTCP->answer_node_tr = NULL; 

  return TRUE;

#else
  printf("\nTABLING Flag must be activated\n");
  return FALSE;
#endif
}

CBOOL__PROTO(initial_tabling_c) {
#if defined(TABLING)
#if defined(DEBUG_ALL)
  printf("\nInitial Tabling\n"); fflush(stdout);
#endif

  functor_comma = SetArity(GET_ATOM(","), 2);
  functor_copy_term = SetArity(GET_ATOM("term_basic:copy_term"), 2);
  functor_forward_trail =
    SetArity(GET_ATOM("forward_trail:$forward_trail"), 2);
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
  atom_gen_tree_backtracking = GET_ATOM("tabling_rt:$gen_tree_backtracking");

  INIT_GLOBAL_TABLE;
  INIT_TABLING_STACK;

//  trail_time = 0;
//  sch_time = 0;
  iptcp_stk = 0;
  ptcp_stk_cap = PTCP_STKSIZE;
  ptcp_stk = checkalloc_ARRAY(struct gen *, PTCP_STKSIZE);
  PUSH_PTCP(NULL);

//  total_memory = 0;

  reset_tabling_tables();
  address_nd_consume_answer_c = def_retry_c(nd_consume_answer_c,3);
  address_nd_consume_answer_attr_c = def_retry_c(nd_consume_answer_attr_c,5);
  //arity 3 for compatibility with consume answer
  address_nd_resume_cons_c = def_retry_c(nd_resume_cons_c,3);
  address_nd_back_answer_c = def_retry_c(nd_back_answer_c,1);

  //Initialize LastNodeTR
  INIT_NODE_TR(initial_node_tr);
  INIT_NODE_TR(LastNodeTR);

  /* from here on, GC and area moves see the tabling roots via the hooks above */
  gc_ext_hooks = &tgc_hooks;

#if defined(ANS_COUNTER)
  ans_no_saved=0;
  ans_removed=0;
  ans_saved=0;
  ans_aggregated=0;
#endif


  /* printf("Heap (%p-%p) stack (%p-%p)\n\n", */
  /*     Heap_Start, Heap_End, */
  /*     Stack_Start, Stack_End); */
  /* printf("GLOBAL_TABLE (%p-%p)\n\n", */
  /*     global_table, global_table_end); */

  return TRUE;

#else
  printf("\nTABLING Flag must be activated\n");
  return FALSE;
#endif
}
