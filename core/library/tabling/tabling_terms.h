#ifndef _CIAO_TABLING_TABLING_TERMS_H
#define _CIAO_TABLING_TABLING_TERMS_H

#if defined(TABLING)

////////////////////////////////////////////////////////////////////////////
/////////   GLOBAL TABLE  //////////////////////////////////////////////////
////////////////////////////////////////////////////////////////////////////

/* Tabling scheduler struct layouts.  struct gen's full definition stays private below;
   only a forward declaration is needed here (cons/l_gen reference it by pointer). */
struct gen; /* full definition below */

typedef struct trie_node_ trie_node_t;
typedef trie_node_t *TrNode;
struct trie_node_ {
  tagged_t entry;
  trie_node_t *parent;
  trie_node_t *child;
  trie_node_t *next;
};

#ifndef TrNode_entry
#define TrNode_entry(X)     ((X)->entry)
#endif
#ifndef TrNode_parent
#define TrNode_parent(X)    ((X)->parent)
#endif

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
   answer's l_ans_attr entry when attributed, NULL when plain.  32 bytes. */
struct l_ans {
  trie_node_t *node;
  struct l_ans *next;
  struct l_ans_attr *attr;
  int plen;
  short flat;
};

struct cons_list {
  intmach_t type;
  struct cons *cons;
  struct cons_list *next;
};

struct cons {
  struct sf* sf;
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

  trie_node_t *trie_ans;          //to check for repetitions.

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

  //SWAPPING structures
  intmach_t extern_cons;          //Do i have to update orig_fregs?
  struct sf* sf_priv;             //private sf of the generator.
  choice_t *answer_cp;            //choice point of last found answer
  tagged_t *answer_tr;            //trail of last found answer       
  node_tr_t *answer_node_tr;      //LastNodeTR when last answer was found.
  struct sf* swap_sf;             //copy of substitution factor for swapping execution.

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
};




#endif

#endif /* _CIAO_TABLING_TABLING_TERMS_H */
