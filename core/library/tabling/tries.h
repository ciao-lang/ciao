#ifndef _CIAO_TABLING_TRIES_H
#define _CIAO_TABLING_TRIES_H

#if defined(TABLING)
/* --------------------------- */
/*           Structs           */
/* --------------------------- */

//struct gen_list{
//  struct generator *callid;
//  struct space *space;
//  struct gen_list *sig;
//};

//struct separation_list{
//  trie_node_t *answer;
//  struct space *space;
//  int size;
//  int not_new_size;
//  int *attrs;
//  int active;
//  struct separation_list *sig;
//};

//struct answer_list{
//  struct separation_list *answer;
//  struct answer_list *sig;
//};

//struct answer_list{
//  trie_node_t *answer;
//  void *space;
//  struct answer_list *sig;
//};

//struct global_trie_stats {
//  int memory_in_use;
//  int memory_max_used;
//  int nodes_in_use;
//  int nodes_max_used;
//  int hashes_in_use;
//  int hashes_max_used;
//  int buckets_in_use;
//  int buckets_max_used;
//};
//
//#define MEMORY_IN_USE     (GLOBAL_STATS.memory_in_use)
//#define MEMORY_MAX_USED   (GLOBAL_STATS.memory_max_used)
//#define NODES_IN_USE      (GLOBAL_STATS.nodes_in_use)
//#define NODES_MAX_USED    (GLOBAL_STATS.nodes_max_used)
//#define HASHES_IN_USE     (GLOBAL_STATS.hashes_in_use)
//#define HASHES_MAX_USED   (GLOBAL_STATS.hashes_max_used)
//#define BUCKETS_IN_USE    (GLOBAL_STATS.buckets_in_use)
//#define BUCKETS_MAX_USED  (GLOBAL_STATS.buckets_max_used)

//struct local_trie_stats{
//  int entries;
//  int nodes;
//  int virtual_nodes;
//};
//
//#define TRIE_ENTRIES        (LOCAL_STATS.entries)
//#define TRIE_NODES          (LOCAL_STATS.nodes)
//#define TRIE_VIRTUAL_NODES  (LOCAL_STATS.virtual_nodes)

#define TERM_STACK_SIZE 1000
#define ATTR_STACK_SIZE 100

#ifndef TrNode_entry /* also defined in tabling_terms.h */
#define TrNode_entry(X)     ((X)->entry)
#endif
#ifndef TrNode_parent
#define TrNode_parent(X)    ((X)->parent)
#endif
#define TrNode_child(X)     ((X)->child)
#define TrNode_next(X)      ((X)->next)
#define TrNode_prev(X)      ((X)->prev)
#define TrNode_hits(X)      ((X)->hits)

typedef struct trie_hash {
  tagged_t entry;  /* for compatibility with the trie_node data structure */
  intmach_t number_of_buckets;
  intmach_t number_of_nodes;
  trie_node_t **buckets;
  struct trie_hash *next;
  struct trie_hash *prev;
} *TrHash;

#define TrHash_mark(X)         ((X)->entry)
#define TrHash_num_buckets(X)  ((X)->number_of_buckets)
#define TrHash_seed(X)         ((X)->number_of_buckets - 1)
#define TrHash_num_nodes(X)    ((X)->number_of_nodes)
#define TrHash_buckets(X)      ((X)->buckets)
#define TrHash_bucket(X,N)     ((X)->buckets + N)
#define TrHash_next(X)         ((X)->next)
#define TrHash_prev(X)         ((X)->prev)

#define TYPE_TR_NODE      trie_node_t
#define TYPE_TR_HASH      struct trie_hash
#define SIZEOF_TR_NODE    sizeof(TYPE_TR_NODE)
#define SIZEOF_TR_HASH    sizeof(TYPE_TR_HASH)
#define SIZEOF_TR_BUCKET  sizeof(TYPE_TR_NODE *)

#define AS_TR_NODE_NEXT(ADDRESS)                                        \
  (TrNode)((intmach_t)(ADDRESS) - sizeof(tagged_t) - 2 * sizeof(trie_node_t *))
#define AS_TR_HASH_NEXT(ADDRESS)                                        \
  (TrHash)((intmach_t)(ADDRESS)-sizeof(tagged_t)-2*sizeof(intmach_t)-sizeof(trie_node_t**))

/* --------------------------- */
/*           Macros            */
/* --------------------------- */

#define MkTrieVar(INDEX)          ((INDEX))

#define HASH_MARK                 ((tagged_t) MkTrieVar(TERM_STACK_SIZE))
#define BASE_HASH_BUCKETS         64
/* TODO: no impact on benchmarks, add other compactations? */
/* Enable compact representation for ','/2 as (CommaInitTag,
   conjuncts, tail, CommaEndTag) */
#define TRIE_COMPACT_COMMAS 1

#define MAX_NODES_PER_TRIE_LEVEL  8
#define MAX_NODES_PER_BUCKET      (MAX_NODES_PER_TRIE_LEVEL / 2)
#define IS_TRIE_HASH(NODE)        (TrHash_mark(NODE) == HASH_MARK)
#define HASH_TERM(TERM, SEED)  (((TERM) >> tagged__atm_offset) & (SEED))

#define STACK_NOT_EMPTY(STACK, STACK_BASE) STACK != STACK_BASE
#define POP_UP(STACK)                      *--STACK
#define POP_DOWN(STACK)                    *++STACK
/* On overflow grow/migrate the per-worker scratch (grow_scratch,
   tries.c). It rebases STACK/STACK_TOP into the heap array, so they
   are re-read after. `ts` is the local per-worker scratch pointer in
   scope at every push site. */
#define PUSH_UP(STACK, ITEM, STACK_TOP)                              \
        { if (STACK < STACK_TOP) grow_scratch(ts, STACK);            \
          *STACK = (tagged_t)(ITEM);                                 \
          STACK--;                                                   \
        }
#define PUSH_DOWN(STACK, ITEM, STACK_TOP)                            \
        { if (STACK > STACK_TOP) grow_scratch(ts, STACK);            \
          *STACK = (tagged_t)(ITEM);                                 \
          STACK++;                                                   \
        }


#define free_struct(STR)                        \
  FreeSpaceFromYap((char *) (STR))
/* Reclaim a trie node: push it onto trie_node_freelist (its `next'
   word becomes the free-list link) for reuse by new_trie_node. Hash
   headers and bucket arrays are not reclaimed this way
   (arena-only). */
#define free_trie_node(STR)  TAB_POOL_FREE(STR, trie_node_freelist, next)


#ifdef ALLOW_REMOVE_TRIE
#define TrNode_allow_remove_trie(TR_NODE, PREV)                      \
        TrNode_prev(TR_NODE) = PREV;                                 \
        TrNode_hits(TR_NODE) = 0
#else
#define TrNode_allow_remove_trie(TR_NODE, PREV)
#endif /* ALLOW_REMOVE_TRIE */

/* Allocate a trie node: reuse one from trie_node_freelist if available (freed by
   library(tries) trie_destroy; empty during pure tabling), else bump the arena.
   Wrapped in a block so it stays a single statement in every caller context. */
#define new_trie_node(TR_NODE, ENTRY, PARENT, CHILD, NEXT, PREV)     \
  { TAB_POOL_ALLOC(TR_NODE, trie_node_t*, trie_node_freelist, next, SIZEOF_TR_NODE); \
        TrNode_entry(TR_NODE) = ENTRY;                              \
        TrNode_parent(TR_NODE) = PARENT;                            \
        TrNode_child(TR_NODE) = CHILD;                              \
        TrNode_next(TR_NODE) = NEXT;                                \
        TrNode_allow_remove_trie(TR_NODE, PREV)    ; }
//        STATS_node_inc()
/* hash header + bucket-array reuse (definitions in tries.c) */
void *alloc_hash_buckets(intmach_t num_buckets);
void free_hash_buckets(void **bkt, intmach_t num_buckets);
struct trie_hash *alloc_trie_hash(void);
void free_trie_hash(struct trie_hash *h);

/* buckets from the per-class reuse list (alloc_hash_buckets, tries.c), else the arena */
#define new_hash_buckets(TR_HASH, NUM_BUCKETS)                       \
        { TrHash_buckets(TR_HASH) =                                  \
            (TYPE_TR_NODE **) alloc_hash_buckets(NUM_BUCKETS); }
//          STATS_buckets_inc(NUM_BUCKETS);

#define new_trie_hash(TR_HASH, NUM_NODES)                            \
  (TR_HASH) = alloc_trie_hash();                                     \
        TrHash_mark(TR_HASH) = HASH_MARK;                            \
        TrHash_num_buckets(TR_HASH) = BASE_HASH_BUCKETS;             \
        new_hash_buckets(TR_HASH, BASE_HASH_BUCKETS);                \
        TrHash_num_nodes(TR_HASH) = NUM_NODES;                       \
        TrHash_next(TR_HASH) = HASHES;                               \
        TrHash_prev(TR_HASH) = AS_TR_HASH_NEXT(&HASHES);             \
        if (HASHES)                                                  \
          TrHash_prev(HASHES) = TR_HASH;                             \
        HASHES = TR_HASH;                                            
//        STATS_hash_inc()

#define STATS_node_inc()                                             \
        NODES_IN_USE++;                                              \
        if (NODES_IN_USE > NODES_MAX_USED)                           \
          NODES_MAX_USED = NODES_IN_USE;                             \
        MEMORY_IN_USE += SIZEOF_TR_NODE;                             \
        if (MEMORY_IN_USE > MEMORY_MAX_USED)                         \
          MEMORY_MAX_USED = MEMORY_IN_USE
#define STATS_node_dec()                                             \
        NODES_IN_USE--;                                              \
        MEMORY_IN_USE -= SIZEOF_TR_NODE
#define STATS_hash_inc()                                             \
        HASHES_IN_USE++;                                             \
        if (HASHES_IN_USE > HASHES_MAX_USED)                         \
          HASHES_MAX_USED = HASHES_IN_USE;                           \
        MEMORY_IN_USE += SIZEOF_TR_HASH;                             \
        if (MEMORY_IN_USE > MEMORY_MAX_USED)                         \
          MEMORY_MAX_USED = MEMORY_IN_USE
#define STATS_hash_dec()                                             \
        HASHES_IN_USE--;                                             \
        MEMORY_IN_USE -= SIZEOF_TR_HASH
#define STATS_buckets_inc(N)                                         \
        BUCKETS_IN_USE += N;                                         \
        if (BUCKETS_IN_USE > BUCKETS_MAX_USED)                       \
          BUCKETS_MAX_USED = BUCKETS_IN_USE;                         \
        MEMORY_IN_USE += (N) * SIZEOF_TR_BUCKET;                     \
        if (MEMORY_IN_USE > MEMORY_MAX_USED)                         \
          MEMORY_MAX_USED = MEMORY_IN_USE
#define STATS_buckets_dec(N)                                         \
        BUCKETS_IN_USE -= N;                                         \
        MEMORY_IN_USE -= (N) * SIZEOF_TR_BUCKET

//#define INIT_SEPARATION_LIST(GLIST,SPACE,NODE,NOT_NEW_SIZE,SIZE,ATTRS)        
//  {                                                                   
//    GLIST->sig = (struct separation_list*) NODE->child;                       
//    GLIST->active = TRUE;                                             
//    NODE->child = (TrNode) GLIST;                                     
//    GLIST->answer = NODE;                                             
//    if (SIZE > 1)                                                     
//      {                                                                       
//      if (SPACE == NULL) GLIST->space = clone_space(space);           
//      else GLIST->space = SPACE;                                      
//      }                                                                       
//    else GLIST->space = NULL;                                         
//    GLIST->not_new_size = NOT_NEW_SIZE;                                       
//    GLIST->size = SIZE;                                                       
//    GLIST->attrs = ATTRS;                                             
//  }

//#define CANCELLING_ENTAILED_ANSWERS(GLIST)                    
//  {                                                           
//    struct separation_list *g_list = GLIST;                   
//    struct separation_list *prev = g_list;                    
//    g_list = g_list->sig;                                     
//    for ( ; g_list != NULL; g_list = g_list->sig)             
//      {                                                               
//      if (is_entailed_c(g_list,GLIST))                        
//        {                                                     
//          prev->sig = g_list->sig;                            
//          delete_space(g_list->space);                        
//          g_list->active = FALSE;                             
//        }                                                     
//      else prev = g_list;                                     
//      }                                                               
//  }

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
void close_trie(TrNode node);
void close_all_tries(void);
CFUN__PROTO(put_trie_entry, TrNode, TrNode node, tagged_t entry, struct sf* sf);
CFUN__PROTO(put_trie_answer, TrNode, TrNode node, struct sf* ans, struct attrs* new_attrs);
CVOID__PROTO(get_trie_answer, struct l_ans *la, struct sf *sf);
intmach_t trie_answer_plen(TrNode leaf);   /* answer trie path length n (cells = 4n+64) */
#if defined(TABLING_FLAT_LOAD)
void trie_answer_meta(TrNode leaf, int *plen, short *pflat); /* one metadata pass */
#endif
void remove_trie_entry(TrNode node);
void trie_stats(intmach_t *nodes, intmach_t *hashes, intmach_t *buckets, intmach_t *memory);
void trie_max_stats(intmach_t *nodes, intmach_t *hashes, intmach_t *buckets, intmach_t *memory);
void trie_usage(TrNode node, intmach_t *entries, intmach_t *nodes, intmach_t *virtual_nodes);
void print_trie(TrNode node);
#endif

#endif /* _CIAO_TABLING_TRIES_H */
