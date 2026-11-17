/*
 *  eng_tabling.h
 *
 *  Native (freezing) tabling: the scheduler's layouts and macros, private to
 *  eng_tabling.c and to the bundles that reach into those layouts (the
 *  substrate's header is eng_frozen.h).
 *
 *  Copyright (C) 1996-2002 UPM-CLIP
 *  Copyright (C) 2020 The Ciao Development Team
 */

#ifndef _CIAO_ENG_TABLING_H
#define _CIAO_ENG_TABLING_H

/* --------------------------------------------------------------------------- */
/* Tags and term macros */

/* Trie markers (VarTrie, AttrTrie) are not Ciao terms. */

#if defined(FROZEN_SEGMENTS)
/* -------------------------- */
/*          Includes          */
/* -------------------------- */

#include <ciao/eng_frozen.h>
#include <ciao/mem_arena.h>

/* Native tabling's globals and table allocator */
#define CONSUMER    0
#define GENERATOR   1

extern double trail_time;

/* TODO: embed in misc_t for multithread safe tabling */
extern arena_t global_table_arena; /* global table: trie nodes / gen / l_ans */

#define INIT_GLOBAL_TABLE    arena_init(&global_table_arena)
#define DEALLOC_GLOBAL_TABLE  arena_reset(&global_table_arena)
#define ALLOC_GLOBAL_TABLE(PTR,PTR_TYPE,SIZE)      ARENA_ALLOC(&global_table_arena,PTR,PTR_TYPE,SIZE)
#define TAB_POOL_ALLOC(PTR,PTR_TYPE,FL,LINK,SIZE)  POOL_ALLOC(&global_table_arena,PTR,PTR_TYPE,FL,LINK,SIZE)
#define TAB_POOL_FREE(PTR,FL,LINK)                 POOL_FREE(PTR,FL,LINK)

/* -------------- */
/*      Tags      */
/* -------------- */
/* WARNING: these macros need Ciao tag scheme */

#if tagged__size == 64
#define PairInitTag  0xC000000000000001  //to mark the begining of a list in trie.c
#define PairEndTag   0xD000000000000001  //to mark the end of a list in trie.c

#define CommaInitTag 0xB000000000000001  //to mark the begining of comma functor
#define CommaEndTag  0xF000000000000001  //to mark the end of comma functor in trie.c

#define BlobInitTag  0xB000000000000002  // begin a blob (bignum or float) in trie.c
#define BlobEndTag   0xF000000000000002  // end a blob (bignum or float) in trie.c

#define VarTrie      0xE000000000000001  //ID of trie vars
#define AttrTrie     0xE000000000000002  //ID of trie attrs
#define TrieVarIndex(TERM)  (((TERM) & 0x0FFFFFFFFFFFFFFF) >> 3)

#elif tagged__size == 32

#define PairInitTag  0xC0000001  //to mark the begining of a list in trie.c
#define PairEndTag   0xD0000001  //to mark the end of a list in trie.c

#define CommaInitTag 0xB0000001  //to mark the begining of comma functor
#define CommaEndTag  0xF0000001  //to mark the end of comma functor in trie.c

#define BlobInitTag  0xB0000002  // begin a blob (bignum or float) in trie.c
#define BlobEndTag   0xF0000002  // end a blob (bignum or float) in trie.c

#define VarTrie      0xE0000001  //ID of trie vars
#define AttrTrie     0xE0000002  //ID of trie attrs
#define TrieVarIndex(TERM)  (((TERM) & 0x0FFFFFFF) >> 3)

#else
#error "undefined tagged size in tabling/engine.h"
#endif

#define NOEXECUTING  atom_off

/* ------------------------- */
/*      Construct Terms      */
/* ------------------------- */
/* Term construction is unfolded at the call sites using engine primitives:
   variables -> LoadHVA, lists -> MakeLST, scalars -> IntvalToTagged/BoxFloat,
   aligned pointers -> PointerToTerm, structures -> grab heap_top, HeapPush the
   functor + args, then Tagp(STR, base). */

/* Ensure room for N heap cells before building terms below.  Inlines
   ciao_ensure_heap's body (the engine's TEST_HEAP_OVERFLOW idiom): a cheap
   HeapCharAvailable pointer test, calling explicit_heap_overflow ONLY when the
   heap is actually short -- avoiding the cross-dylib ciao_ensure_heap() call +
   PLT stub on the hot per-answer retrieval path.  ARITY 0: callers ensure UP
   FRONT, before any partial term sits on the (non-GC-root) TERM_STACK, so no
   live X regs need preserving. */
#define ENSURE_HEAP_CELLS(N) \
  TEST_HEAP_OVERFLOW(w->heap_top, (N)*sizeof(tagged_t) + CONTPAD, 0)
          

/* ------------------------ */
/*      Destruct Terms      */
/* ------------------------ */
#define IntOfTerm(TERM) (TaggedToIntmach(TERM)) 
#define FloatOfTerm(TERM) (TaggedToFloat(TERM)) 
#define AtomName(ATOM) (((atom_t *)TaggedToAtom(ATOM))->name)
#define HeadOfTerm(TERM) (*TaggedToPointer(TERM))
#define TailOfTerm(TERM) (*(TaggedToPointer(TERM) + 1))
#define ArgOfTerm(A,TERM) (*TaggedToArg(TERM,A))
#define NameOfFunctor(FUNCTOR) (((atom_t *)TaggedToAtom(SetArity(TaggedToHeadfunctor(FUNCTOR),0)))->name)
#define ArityOfFunctor(FUNCTOR)(Arity(TaggedToHeadfunctor(FUNCTOR)))

/* -------------------- */
/*      Test Terms      */
/* -------------------- */
#define IsAtomTerm(TERM) (TaggedIsATM(TERM)) 
#define IsPairTerm(TERM) (TaggedIsLST(TERM)) 
#define IsApplTerm(TERM) (TaggedIsSTR(TERM) && !IsNumber(TERM))
#define IsVarTerm(TERM) (IsVar(TERM))
#define IsNonVarTerm(TERM) (!IsVar(TERM))
#define IsFreeVar(X) (IsVar(X) && ((X) == *TaggedToPointer(X)))

/* NOTE: Trie variables and attributed variables are not Ciao terms: they are
   markers stored in trie nodes */
#if tagged__size == 64
#define IsTrieVar(TERM)   (((TERM) & 0xF000000000000003) == VarTrie)
#define IsTrieAttr(TERM)  (((TERM) & 0xF000000000000003) == AttrTrie)
#elif tagged__size == 32
#define IsTrieVar(TERM)   (((TERM) & 0xF0000003) == VarTrie)
#define IsTrieAttr(TERM)  (((TERM) & 0xF0000003) == AttrTrie)
#else
#error "undefined tagged size in tabling/engine.h"
#endif

#endif

/* --------------------------------------------------------------------------- */
/* Debug and trace flags */

/*
 *  debug.h
 *
 *  Code for debuging tabling.
 *
 *  XS
 */

#if defined(FROZEN_SEGMENTS)

extern tagged_t tabling_debug;
extern tagged_t tabling_debug_tries;
extern tagged_t tabling_trace;
extern tagged_t tabling_print;
extern tagged_t tabling_bypass;

#if defined(ANS_COUNTER)
CBOOL__PROTO(print_counters_c);
extern intmach_t ans_no_saved, ans_removed, ans_saved, ans_aggregated;
#endif

CBOOL__PROTO(set_tabling_flag_c);
CBOOL__PROTO(current_tabling_flag_c);

#endif

/* --------------------------------------------------------------------------- */
/* The scheduler layouts: struct sf, gen, l_ans, cons and attrs */

#if defined(FROZEN_SEGMENTS)

////////////////////////////////////////////////////////////////////////////
/////////   GLOBAL TABLE  //////////////////////////////////////////////////
////////////////////////////////////////////////////////////////////////////

/* Tabling scheduler struct layouts.  struct gen's full definition stays private below;
   only a forward declaration is needed here (cons/l_gen reference it by pointer). */
struct gen; /* full definition below */
struct agg_entry; /* eng_tabling.c */

/* Trie nodes and hashed levels are the engine's (eng_tries.h) */
#include <ciao/eng_tries.h>

/* A call's substitution factor: the cells of its variables (vars) and of
   their attributes (attrs), which follow the struct in the same block
   (put_trie_entry allocates it, sf_free releases it). */
struct sf {
  intmach_t isGen;
  intmach_t size;
  tagged_t *vars;
  intmach_t attr_size;
  tagged_t *attrs;
};

struct attrs {
  intmach_t size;
  tagged_t *attrs;
};

struct l_gen {
  struct gen *node;
  TrNode space;
  TrNode orig_space;
  TrNode orig_attrs;
  struct l_gen *next;
};

/* TCLP attribute entry: the projected constraint store for one attributed answer,
   chained at the trie leaf's node->child.  Separate from the answer-list node so plain
   answers carry none of these fields. */
struct l_ans_attr {
  TrNode space;                  /* projected constraint space */
  TrNode ans_attrs;              /* saved attributes */
  struct l_ans_attr *next;       /* chain at node->child */
  short valid;                   /* subsumption validity */
};

/* gen answer-list node (plain and attributed).  Metadata computed once at insertion
   (trie_answer_meta): plen is the trie path length n (heap-cell bound 4n+64, derived);
   flat marks a flat plain atom/num tuple (single-pass bind).  attr links to this
   answer's l_ans_attr entry when attributed, NULL when plain.  deleted marks an
   answer of a moded table that a better one superseded: consumers skip it.  32
   bytes. */
struct l_ans {
  trie_node_t *node;
  struct l_ans *next;
  struct l_ans_attr *attr;
  int plen;
  short flat;
  short deleted;
};

/* The first live answer from A on.  The newest answer of a list is never
   deleted (an improvement deletes the old answer when it appends the new
   one), so from a non-NULL A this stops at a live answer. */
static inline struct l_ans *live_ans(struct l_ans *a) {
  while (a != NULL && a->deleted) a = a->next;
  return a;
}

struct cons_list {
  intmach_t type;
  struct cons *cons;
  struct cons_list *next;
};

struct cons {
  struct sf* sf;
  /* The answer destination as a cell vector (get_trie_answer takes one).  They
     ALIAS sf->vars / sf->attrs, which is safe to cache: a frame does not move
     while its table lives (GC relocates its contents in place, and sf_wipe
     moves only the frames consume choicepoints own). */
  tagged_t *cells;      intmach_t ncells;
  tagged_t *cell_attrs; intmach_t ncell_attrs;
  node_tr_t *node_tr;
  frame_t *frame;
  bcp_t next_insn;
  struct l_ans *last_ans;
  struct gen *ptcp;
  struct gen *gen;
  tagged_t ans_space;
  tagged_t attr_vars;
};

//TODO - only essential info, this is global memory!
struct gen 
{
  intmach_t id;                        //generator identifier
  struct gen *leader;             //for precise SCC management.
  tagged_t on_exec;               //free var if the generator is on execution.
  intmach_t state;                     //state of the call.
  struct gen *ptcp;               //to represent Global Dependence Tree (GDT).
  tagged_t realcall;          //temporal DELETE

  struct sf* sf;                  //substitution factor of the generator.

  struct cons_list* first_cons;   //list of consumers.
  struct cons_list* last_cons;    //last consumer.

  trie_node_t *trie_ans;          /* answer trie, opened at the first answer */

  struct l_ans *first_ans;       //list of answers.
  struct l_ans *last_ans;        //last answer.

  frame_t *local_top;             //original stack freg.
  tagged_t *heap_top;             //original heap freg.
  frame_t *stack_freg;            //original stack freg.
  tagged_t *heap_freg;            //original heap freg.
  tagged_t *tabl_stk_top;         //original tabling_stack_top
  node_tr_t *last_node_tr;        //original value of LastNodeTR.
  node_tr_t *cons_node_tr;        //NodeTR if gen -> cons
  
  choice_t *choice;               //generator choice point
  struct cons_list *cons;         //pointer to consumer (non-leader generator)

  // ---------------------------------------------------------------------------

  // Double linked list of struct gen
  struct gen *prev;
  struct gen *post;

  // TRUE if abolished while a consumer CP still reads it:
  //  - kept live in last_gen_list (so GC keeps tracing it for that in-flight CP)
  //  - reclaimed by reclaim_zombies once no consume CP references it
  short is_zombie;                

  // functor of the tabled call (for abolish_table_pred/module)
  tagged_t call_functor;          
  // call-trie leaf this gen hangs off (stable arena ptr)
  // (for by-functor/by-module abolish)
  trie_node_t *leaf;

  // All live tables (survives completion):
  //  - independent of last_gen_list (only active scheduling list)
  //  - tables stay here from creation until abolish, so abolish_table_pred/module + reclaim_zombies can
  //    find completed tables
  //  - free_gen_now unlinks from here
  struct gen *all_next;
  struct gen *all_prev;

  /* A moded (aggregate) table's live answers, by index ('$agg_store_c'):
     NULL for any other table.  agg_pend is the entry an improvement leaves
     for new_answer, agg_pend_old the answer it supersedes. */
  TrNode agg_index;
  struct agg_entry *agg_entries;
  struct agg_entry *agg_pend;
  struct l_ans *agg_pend_old;
};

#endif

/* --------------------------------------------------------------------------- */
/* The substitution-factor layer over the engine's tries */

#if defined(FROZEN_SEGMENTS)
/* This module's trie entry points, which take the scheduler's struct sf,
   l_ans and attrs (the walks themselves are eng_tries'). */
#include <ciao/eng_tries.h>

/* --------------------------- */
/*             API             */
/* --------------------------- */

/* TABLING_FLAT_LOAD: fast retrieval for answers that are flat tuples of ground
   atoms/ints (no compounds, vars, or boxed values -- the reachability/closure/
   same-generation shape).  Flagged at insertion (l_ans.flat); when attribute-free,
   rebuilt by binding the goal vars in one leaf-to-root pass, skipping the operand-stack
   decode and per-answer heap reserve (the ground bind cannot fail).  Non-flat answers
   fall back to the generic decoder at no cost.  ~12% on tcr/tcn/sgm, neutral otherwise. */

void init_tries_module(void);
TrNode open_trie(void);
CFUN__PROTO(put_trie_entry, TrNode,
            TrNode node, tagged_t entry, struct sf **sfp);
void sf_free(struct sf *sf);
CFUN__PROTO(put_trie_answer, TrNode, TrNode node, struct sf* ans, struct attrs* new_attrs);
/* FAILS if the answer does not unify with the destination cells. */
CBOOL__PROTO(get_trie_answer, struct l_ans *la,
             intmach_t sf_size, tagged_t *sf_vars,
             intmach_t sf_attr_size, tagged_t *sf_attrs);
/* The sf form, for the callers that hold one */
#define GET_TRIE_ANSWER_SF(Arg, LA, SF) \
    get_trie_answer((Arg), (LA), (SF)->size, (SF)->vars, \
                    (SF)->attr_size, (SF)->attrs)
#if defined(TABLING_FLAT_LOAD)
void trie_answer_meta(TrNode leaf, int *plen, short *pflat); /* one metadata pass */
#endif
#endif

/* --------------------------------------------------------------------------- */
/* CHAT/freeze scheduling: macros and prototypes */

#if defined(FROZEN_SEGMENTS)

CBOOL__PROTO(array_to_list, intmach_t size, tagged_t *array, tagged_t*list);
CFUN__PROTO(save_term, TrNode, tagged_t term);
CFUN__PROTO(load_term, tagged_t, TrNode copy);

/* --------------------------- */
/*           Defines           */
/* --------------------------- */

extern tagged_t functor_comma;
extern tagged_t functor_push_ptcp;
extern tagged_t atom_pop_ptcp;

#define TRUE            1
#define FALSE           0
#define ATTR            1
#define NO_ATTR         0
#define READY           0
#define EVALUATING      1
#define COMPLETE        2
#define MEMSIZE         512*2*2*2*4*4*4

#define MODE_CONSUMER   NULL

/* The stack of running generators (PTCP), one entry per generator nested in
   another's evaluation: as deep as the program nests tabled calls, so it
   grows (ptcp_stk_grow).  Its first size: */
#define PTCP_STKSIZE          2048

/* --------------------------- */
/*           Macros            */
/* --------------------------- */

extern struct gen **ptcp_stk;
extern intmach_t iptcp_stk, ptcp_stk_cap;
void ptcp_stk_grow(void);

#define EMPTY_PTCP (iptcp_stk == 1)
#define PTCP (ptcp_stk[iptcp_stk - 1])
/* the generator popped last: the slot above the top, which a push keeps in
   the array */
#define LAST_PTCP (ptcp_stk[iptcp_stk])
#define PUSH_PTCP(GEN) do { \
    if (iptcp_stk + 1 >= ptcp_stk_cap) ptcp_stk_grow(); \
    ptcp_stk[iptcp_stk++] = (GEN); \
  } while (0)
#define POP_PTCP (iptcp_stk--)
#define PREV_CP(NODE) ChoiceCont((NODE))

#define SETMIN(x, y) if (y < x) x = y;

#define TABLED_CALL(ARG, CALL, NODE, SF)                                \
  {                                                                     \
    if (trie_node_top == NULL) {                                        \
      CVOID__CALL(ensure_tabling_init);                                 \
      trie_node_top = open_trie();                                      \
    }                                                                   \
    NODE = put_trie_entry((ARG), trie_node_top, (CALL), &(SF));         \
  }

#define INIT_CALLID(ARG, CALLID, SF, ON_EXEC)                           \
  {                                                                     \
    TAB_POOL_ALLOC(*(CALLID), struct gen*, gen_freelist, post, sizeof(struct gen)); \
    (*(CALLID))->ptcp = PTCP;                                           \
    (*(CALLID))->on_exec = (ON_EXEC);                                   \
    (*(CALLID))->sf = (SF);                                             \
    (*(CALLID))->trie_ans = NULL;                                       \
    (*(CALLID))->first_ans = NULL;                                      \
    (*(CALLID))->last_ans = NULL;                                       \
    (*(CALLID))->first_cons = NULL;                                     \
    (*(CALLID))->last_cons = NULL;                                      \
    GetFrameTop(Arg->local_top,Arg->choice,G->frame);                   \
    (*(CALLID))->local_top = Arg->local_top;                            \
    (*(CALLID))->heap_top = Arg->heap_top;                              \
    (*(CALLID))->stack_freg = StackFReg;                                \
    (*(CALLID))->heap_freg = HeapFReg;                                  \
    (*(CALLID))->tabl_stk_top = TABLING_STK_TOP;                        \
    (*(CALLID))->last_node_tr = LastNodeTR;                             \
    (*(CALLID))->choice = Arg->choice;                                      \
    (*(CALLID))->cons = NULL;                                           \
    /* the GC/reloc hooks walk these WAM-referencing fields: realcall   \
       and cons_node_tr are set lazily, so pre-init them */             \
    (*(CALLID))->realcall = atom_nil;                                   \
    (*(CALLID))->cons_node_tr = NULL;                                   \
                                                                        \
    if (last_gen_list == NULL) (*(CALLID))->id = 0;                     \
    else (*(CALLID))->id = ((struct gen *)last_gen_list)->id + 1;       \
                                                                        \
    (*(CALLID))->leader = *(CALLID);                                    \
    (*(CALLID))->is_zombie = 0;                                         \
    (*(CALLID))->call_functor = atom_nil; /* set by tabled_call once the leaf is known */ \
    (*(CALLID))->leaf = NULL;                                           \
    (*(CALLID))->agg_index = NULL;                                      \
    (*(CALLID))->agg_entries = NULL;                                    \
    (*(CALLID))->agg_pend = NULL;                                       \
    (*(CALLID))->agg_pend_old = NULL;                                   \
    /* link into the persistent all-tables registry (survives completion) */ \
    (*(CALLID))->all_prev = NULL;                                       \
    (*(CALLID))->all_next = all_tables;                                 \
    if (all_tables != NULL) all_tables->all_prev = (*(CALLID));         \
    all_tables = (*(CALLID));                                           \
    (*(CALLID))->prev = last_gen_list;                                  \
    (*(CALLID))->post = NULL;                                           \
    if (last_gen_list != NULL) last_gen_list->post = (*(CALLID));       \
    last_gen_list = (*(CALLID));                                        \
    (*(CALLID))->state = READY;                                         \
  }

extern try_node_t *address_tabling_lastcall_alt;
void ensure_tabling_code_init(void);
CVOID__PROTO(ensure_tabling_init);

#define EXECUTE_LASTCALL(ARG, CALL, CALLID) do { \
  ensure_tabling_code_init(); \
  (CALLID)->state = EVALUATING; \
  PRINT_REG("\n\n\t EXECUTE_LASTCALL (fastcall)\n"); \
  X(0) = (CALL); \
  push_choicept((ARG), address_tabling_lastcall_alt); \
  return FALSE; \
} while(0)

#define CONSUME_ANSWER(ARG, CALLID, SF, TYPE)                           \
  {                                                                     \
    struct gen *leader = get_leader(CALLID);                            \
    set_leader((CALLID),leader);                                        \
    if (!is_executing(leader))                                          \
      {                                                                 \
        if ((CALLID)->first_ans != NULL)                                \
          {                                                             \
            /* there is always an active answer at the end */           \
            /* - I should release memory here. */                       \
            struct l_ans *first__ = live_ans((CALLID)->first_ans);      \
            if (TYPE)                                                   \
              {                                                         \
                push_choicept((ARG),address_nd_consume_answer_attr_c);  \
                (ARG)->choice->x[3] = X(2);                            \
                (ARG)->choice->x[4] = X(3);                            \
              }                                                         \
            else                                                        \
              push_choicept((ARG),address_nd_consume_answer_c);         \
            (ARG)->choice->x[0] = PointerToTerm(SF);                   \
            (ARG)->choice->x[1] = PointerToTermOrZero(first__);        \
            (ARG)->choice->x[2] = PointerToTerm(CALLID);               \
            /* an answer that does not unify must take the failure path: the \
               pushed choicept then retries with the next one */              \
            if (!GET_TRIE_ANSWER_SF((ARG), first__, (SF)))                    \
              return FALSE;                                                   \
                                                                        \
            if (TYPE)                                                   \
              {                                                         \
                struct attrs *attrs;                                    \
                GET_ATTRS_ANSW(X(2),first__->attr,attrs,X(3));          \
              }                                                         \
            return TRUE;                                                \
          }                                                             \
        /* no answers: free the frame, and drop the generator's claim */ \
        /* on it, as nd_consume_answer_c does -- abolish frees g->sf. */ \
        /* SF is read ONCE: a caller passes (CALLID)->sf itself.      */ \
        { struct sf *sf__ = (SF);                                        \
          if ((CALLID)->sf == sf__) (CALLID)->sf = NULL;                \
          checkdealloc_sf(sf__); }                                      \
        return FALSE;                                                   \
      }                                                                 \
  }

#define checkdealloc_sf(SF) sf_free(SF)

#define INSERT_CONSUMER(GEN,CONS)                                       \
  {                                                                     \
    if ((GEN)->last_cons == NULL)                                       \
      {                                                                 \
        (GEN)->first_cons = (CONS);                                     \
        (GEN)->last_cons = (CONS);                                      \
      }                                                                 \
    else                                                                \
      {                                                                 \
        (GEN)->last_cons->next = (CONS);                                \
        (GEN)->last_cons = (CONS);                                      \
      }                                                                 \
  }

#define MAKE_CONSUMER(ARG, CONS, CALLID, SF, MODE)                      \
  {                                                                     \
    (CONS) = get_cons((ARG), (SF), (CALLID), (MODE));                   \
    INSERT_CONSUMER((PTCP),(CONS));                                     \
    /* only now is the consumer reachable from the GC root walk, so only now  \
       may suspension allocate (and thus collect) -- see get_cons */          \
    tab_cont_capture((ARG), (CONS)->cons);                               \
  }

#define SHOW_TRAIL(NodeTR)                                              \
  {                                                                     \
    printf("\nShowing trail\n");                                        \
    for ( ;                                                             \
          (NodeTR) != NULL;                                             \
          (NodeTR) = (NodeTR)->next)                                    \
      {                                                                 \
        for ((iTrail) = 0;                                              \
             (iTrail) < (NodeTR)->size;                                 \
             (iTrail) = (iTrail) + 2)                                   \
          {                                                             \
            printf("\nVar %lx Value %lx\n",                             \
                   (NodeTR)->trail_sg[(iTrail)],                        \
                   (NodeTR)->trail_sg[(iTrail+1)]);                     \
          }                                                             \
      }                                                                 \
  }

#define SHOW_VALUE(NodeTR)                                              \
  {                                                                     \
    printf("\nShowing value\n");                                        \
    for ( ;                                                             \
          (NodeTR) != NULL;                                             \
          (NodeTR) = (NodeTR)->next)                                    \
      {                                                                 \
        for ((iTrail) = 0;                                              \
             (iTrail) < (NodeTR)->size;                                 \
             (iTrail) = (iTrail) + 2)                                   \
          {                                                             \
            printf("\nState %lx\n",                                     \
                   *TaggedToPointer((NodeTR)->trail_sg[(iTrail)]));        \
          }                                                             \
      }                                                                 \
  }

#define SHOW_CHAIN(NodeTR)                                              \
  {                                                                     \
    printf("\nShowing chain: ");                                        \
    for ( ;                                                             \
          (NodeTR) != NULL;                                             \
          (NodeTR) = (NodeTR)->next)                                    \
      {                                                                 \
        printf("%p ",(NodeTR));                                         \
      }                                                                 \
  }

#define REVERSE_NODE_TR(NodeTR,Ini,Aux,Prev)                            \
  {                                                                     \
    (Prev) = NULL;                                                      \
    for ((NodeTR) = (Ini);                                              \
         (NodeTR) != NULL;                                              \
         (NodeTR) = (Aux))                                              \
      {                                                                 \
        (Aux) = (NodeTR)->next;                                         \
        (NodeTR)->next = (Prev);                                        \
        (Prev) = (NodeTR);                                              \
      }                                                                 \
    (NodeTR) = (Prev);                                                  \
  }                                                                     \

#define DO_COMMIT_CALL(ARG, TERM) do { \
  ciao_frame_re_begin((ARG)->misc->goal_desc_ptr); \
  ciao_commit_call_term_reentry(ciao_refer(TERM)); \
  ciao_frame_re_end(); \
} while(0);

/* As DO_COMMIT_CALL but captures the success/failure of the committed call
   into RES (exec_* read it to decide whether to commit the output arg). */
#define DO_COMMIT_CALL_R(ARG, TERM, RES) do { \
  ciao_frame_re_begin((ARG)->misc->goal_desc_ptr); \
  (RES) = ciao_commit_call_term_reentry(ciao_refer(TERM)); \
  ciao_frame_re_end(); \
} while(0)

#if defined(TABLING_PTCP_FASTPATH)
/* Fast path for running '$push_ptcp'(GEN) and '$pop_ptcp' trail goals
   without re-entering wam() (which is very slow) */
#define RUN_TRAIL_GOAL(ARG, TERM) do { \
  tagged_t g__ = (TERM); \
  if (g__ == atom_pop_ptcp) { \
    POP_PTCP; \
  } else if (TaggedIsSTR(g__) && TaggedToHeadfunctor(g__) == functor_push_ptcp) { \
    tagged_t a__ = ArgOfTerm(1, g__); \
    DEREF(a__, a__); \
    PUSH_PTCP(TermToPointerOrNull(struct gen, a__)); \
  } else { \
    DO_COMMIT_CALL((ARG), g__); \
  } \
} while(0)
#else
#define RUN_TRAIL_GOAL(ARG, TERM) DO_COMMIT_CALL((ARG), (TERM))
#endif

#define FORWARD_TRAIL(ARG,C,NodeTR,iTrail,Aux,Prev)                     \
  {                                                                     \
    REVERSE_NODE_TR((NodeTR),(C)->node_tr,(Aux),(Prev));                \
    (Aux) = (NodeTR);                                                   \
    /* NodeTr is initialized by REVERSE_NODE_TR */                      \
    for ( ;                                                             \
          (NodeTR) != NULL;                                             \
          (NodeTR) = (NodeTR)->next)                                    \
      {                                                                 \
        for ((iTrail) = (NodeTR)->size - 2;                             \
             (iTrail) >= 0 ;                                            \
             (iTrail) = (iTrail) - 2)                                   \
          {                                                             \
            if (IsVar((NodeTR)->trail_sg[(iTrail)]))                    \
              {                                                         \
                *TaggedToPointer((NodeTR)->trail_sg[(iTrail)]) =           \
                  (NodeTR)->trail_sg[(iTrail) + 1];                     \
              }                                                         \
            else if (TaggedToHeadfunctor((NodeTR)->trail_sg[(iTrail)])  \
                     == functor_Dsetarg)                                \
              {                                                         \
                /* a setarg's undo: nothing to redo, the slot's own     \
                   entry (younger, so replayed after) sets it */        \
              }                                                         \
            else                                                        \
              {                                                         \
                /*Execute forward trail*/                               \
                PRINT_REG("\n\t FORWARD_TRAIL - A -\n");                \
                tagged_t term = ArgOfTerm(1, (NodeTR)->trail_sg[(iTrail)]); \
                RUN_TRAIL_GOAL((ARG), term);                            \
                PRINT_REG("\n\t FORWARD_TRAIL - C -\n");                \
              }                                                         \
          }                                                             \
      }                                                                 \
    REVERSE_NODE_TR((NodeTR),(Aux),(Aux),(Prev));                       \
  }

#define UNTRAILING(ARG,NodeTR,Ini)                                      \
  {                                                                     \
    for ((NodeTR)=(Ini); (NodeTR) != NULL; (NodeTR)=(NodeTR)->next)     \
      {                                                                 \
        for ((iTrail) = 0;                                              \
             (iTrail) < (NodeTR)->size;                                 \
             (iTrail) = (iTrail) + 2)                                   \
          {                                                             \
            if (IsVar((NodeTR)->trail_sg[(iTrail)]))                    \
              {                                                         \
                *TaggedToPointer((NodeTR)->trail_sg[(iTrail)]) =           \
                  (NodeTR)->trail_sg[(iTrail)];                         \
              }                                                         \
            else if (TaggedToHeadfunctor((NodeTR)->trail_sg[(iTrail)])  \
                     == functor_Dsetarg)                                \
              {                                                         \
                /* a setarg's undo, run as backtracking runs it: after  \
                   the slot's own entry (younger, so reset first) has   \
                   left it unbound, restore the old value */            \
                RUN_TRAIL_GOAL((ARG), (NodeTR)->trail_sg[(iTrail)]);     \
              }                                                         \
            else                                                        \
              {                                                         \
                /*Execute forward trail*/                               \
                PRINT_REG("\n\t UNTRAILING - A -\n");                   \
                tagged_t term = ArgOfTerm(2, (NodeTR)->trail_sg[(iTrail)]); \
                RUN_TRAIL_GOAL((ARG), term);                            \
                PRINT_REG("\n\t UNTRAILING - C -\n");                   \
              }                                                         \
          }                                                             \
      }                                                                 \
  }

#define CHECK_NEXT_ANSWER                                               \
  {                                                                     \
    l_ans = icons_l->cons->last_ans;                                    \
                                                                        \
    if (l_ans != icons_l->cons->gen->last_ans)                          \
      {                                                                 \
        l_ans = live_ans(l_ans->next);                                  \
        /* there is always an active answer at the end.*/               \
        goto consume_answer;                                            \
      }                                                                 \
  }

#define CHECK_FIRST_ANSWER                                              \
  {                                                                     \
    l_ans = icons_l->cons->last_ans;                                    \
                                                                        \
    if (l_ans != icons_l->cons->gen->last_ans)                          \
      {                                                                 \
        if (l_ans == NULL) l_ans = icons_l->cons->gen->first_ans;       \
        else l_ans = l_ans->next;                                       \
        l_ans = live_ans(l_ans);                                        \
        goto consume_answer;                                            \
      }                                                                 \
  }

//Before calling CHECK_CONSUMERS, prev_GEN has to be updated!
#define CHECK_CONSUMERS(INIT,END)                                       \
  {                                                                     \
    for (icons_l = (INIT); ; )                                          \
      {                                                                 \
        if ((icons_l == (END)) || (icons_l == NULL))                    \
          {                                                             \
            if ((END) != NULL) break;                                   \
            else                                                        \
              {                                                         \
                if (prev_gen == NULL) break;                            \
                icons_l = prev_gen->next;                               \
                prev_gen = prev_gen->cons->ptcp->cons;                  \
                continue;                                               \
              }                                                         \
          }                                                             \
        CHECK_FIRST_ANSWER;                                             \
        if (icons_l->type == GENERATOR)                                 \
          {                                                             \
            prev_gen = icons_l;                                         \
            icons_l = prev_gen->cons->gen->first_cons;                  \
            continue;                                                   \
          }                                                             \
        icons_l = icons_l->next;                                        \
      }                                                                 \
  }

/* Reads the residual attr scratch left by the preceding get_trie_answer, now per-worker:
   ts__ (distinct from the tries.c-local `ts`) reaches it via trie_ts(Arg). */
#define GET_ATTRS_ANSW(SPACE,ANSW_SPACE,ATTRS,ATTR_VARS)                \
  {                                                                     \
    struct trie_scratch *ts__ = trie_ts(Arg);                          \
    cunify(Arg,(SPACE),PointerToTermOrZero((ANSW_SPACE)));                  \
    (ATTRS) = (struct attrs*) checkalloc (sizeof(struct attrs));        \
    (ATTRS)->size = (ts__->attrs.cur - ts__->attrs.base);      \
    if ((ATTRS)->size > 0)  {                                           \
      (ATTRS)->attrs = (tagged_t*) checkalloc                           \
        ((ATTRS)->size * sizeof(tagged_t));                             \
      intmach_t i;                                                              \
      for (i = 0; i < (ATTRS)->size; i++)                               \
        {                                                               \
          (ATTRS)->attrs[i] = ts__->attrs.base[i];               \
        }                                                               \
    }                                                                   \
    cunify(Arg,(ATTR_VARS),PointerToTermOrZero((ATTRS)));                           \
  }

#define GET_ATTRS_ANSW_ANS(SPACE,ANSW_SPACE,ATTRS,ATTR_VARS)            \
  {                                                                     \
    PRINT_DEREF(Arg, " SPACE ", SPACE);                                 \
    printf(" Unify with ANSW_SPACE = %d\n", (intmach_t)ANSW_SPACE);             \
    if (TagOf(*(TaggedToPointer(SPACE))) != NUM && *(TaggedToPointer(SPACE)) != SPACE) \
      { printf("ERROR\n");                                              \
        *(TaggedToPointer(SPACE)) = (SPACE);       }                       \
    PRINT_DEREF(Arg, " SPACE ", SPACE);                                 \
    cunify(Arg,(SPACE),PointerToTermOrZero((ANSW_SPACE)));                  \
    PRINT_DEREF(Arg, " SPACE ", SPACE);                                 \
    struct trie_scratch *ts__ = trie_ts(Arg);                          \
    (ATTRS) = (struct attrs*) checkalloc (sizeof(struct attrs));        \
    (ATTRS)->size = (ts__->attrs.cur - ts__->attrs.base);      \
    if ((ATTRS)->size > 0)  {                                           \
      (ATTRS)->attrs = (tagged_t*) checkalloc                           \
        ((ATTRS)->size * sizeof(tagged_t));                             \
      intmach_t i;                                                              \
      for (i = 0; i < (ATTRS)->size; i++)                               \
        {                                                               \
          (ATTRS)->attrs[i] = ts__->attrs.base[i];               \
        }                                                               \
    }                                                                   \
    PRINT_DEREF(Arg, " ATTR_VARS ", ATTR_VARS);                         \
    printf(" Unify with ATTRS = %d\n", (intmach_t)ATTRS);                       \
    cunify(Arg,(ATTR_VARS),PointerToTermOrZero((ATTRS)));                           \
    PRINT_DEREF(Arg, " ATTR_VARS ", ATTR_VARS);                         \
  }

#define MAKE_UNDO_PUSH_PTCP(ARG,GEN)                                    \
  {                                                                     \
    tagged_t *h;                                                        \
    args[0] = PointerToTermOrZero(GEN);                                 \
    h = Arg->heap_top;                                                  \
    HeapPush(h, functor_push_ptcp);                                     \
    HeapPush(h, args[0]);                                               \
    Arg->heap_top = h;                                                  \
    tmp_term = Tagp(STR, h-2);                                          \
    args[1] = atom_pop_ptcp;                                            \
    args[0] = tmp_term;                                                 \
    h = Arg->heap_top;                                                  \
    HeapPush(h, functor_forward_trail);                                 \
    HeapPush(h, args[0]);                                               \
    HeapPush(h, args[1]);                                               \
    Arg->heap_top = h;                                                  \
    tmp_term = Tagp(STR, h-3);                                          \
    TrailPush((ARG)->trail_top,tmp_term);                               \
  }

/* TODO: weak/slow mechanism that introduces roots unseen by GC (JF) */
#define REG_TO_SAVE 8

#if defined(TRACE_REG)
#define SAVE_REG                                \
  tagged_t save_args[REG_TO_SAVE];              \
  printf("Before \n");                          \
  for (intmach_t i = 0; i < REG_TO_SAVE; i++)           \
    {                                           \
      save_args[i] =  X(i);                     \
      printf("X(%d) ",i);                       \
      PRINT_DEREF(Arg, " ", X(i));              \
    }

#define RESTORE_REG                             \
  printf("After \n");                           \
  for (intmach_t i = 0; i < REG_TO_SAVE; i++)           \
    {                                           \
      printf("X(%d) ",i);                       \
      PRINT_DEREF(Arg, " ", X(i));              \
      X(i) = save_args[i];                      \
      printf("X(%d) ",i);                       \
      PRINT_DEREF(Arg, " ", X(i));              \
    }
  
#define PRINT_REG(TEXT)                         \
  printf(TEXT);                                 \
  for (intmach_t i = 0; i < REG_TO_SAVE; i++)           \
    {                                           \
      printf("X(%d) ",i);                       \
      PRINT_DEREF(Arg, " ", X(i));              \
    }

#define PRINT_TERM(ARG, TEXT, TERM)                   \
  {                                                   \
    printf(TEXT);                                     \
    display_term(ARG,TERM,Output_Stream_Ptr, TRUE);   \
    printf("\n");                                     \
  }                                                   

#define PRINT_DEREF(ARG, TEXT, TERM)                    \
  {                                                     \
    printf(TEXT);                                       \
    printf(" (%p)", &(TERM));                           \
    tagged_t m_i, m_j;                                  \
    m_i = TERM;                                         \
    if (IsVar(m_i))                                     \
      {                                                 \
        do                                                      \
          {                                                     \
            printf("\t");                                       \
            display_term(ARG,m_i,Output_Stream_Ptr, TRUE);      \
            printf(" (%p)", TaggedToPointer(m_i));                 \
            if (m_i == (m_j = *TaggedToPointer(m_i)))              \
              {                                                 \
                printf(" <var> ");                              \
                break;                                          \
              }                                                 \
          }                                                     \
        while (IsVar(m_i = m_j));                               \
            printf("\t");                                       \
        display_term(ARG,m_i,Output_Stream_Ptr, TRUE);          \
      }                                                         \
    else                                                        \
      display_term(ARG,m_i,Output_Stream_Ptr, TRUE);            \
    printf(" (end DEREF)\n");                                   \
  }                                                   
#else
#define SAVE_REG                                \
  tagged_t save_args[REG_TO_SAVE];              \
  for (intmach_t i = 0; i < REG_TO_SAVE; i++)           \
    {                                           \
      save_args[i] =  X(i);                     \
    }

#define RESTORE_REG                             \
  for (intmach_t i = 0; i < REG_TO_SAVE; i++)           \
    {                                           \
      X(i) = save_args[i];                      \
    }
  
#define PRINT_REG(TEXT) {}
#define PRINT_TERM(ARG, TEXT, TERM)                   \
  {                                                   \
    printf(TEXT);                                     \
    display_term(ARG,TERM,Output_Stream_Ptr, TRUE);   \
    printf("\n");                                     \
  }
#define PRINT_DEREF(ARG, TEXT, TERM) {}
#endif

#endif

#endif /* _CIAO_ENG_TABLING_H */
