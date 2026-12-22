/*
 *  eng_tries.h
 *
 *  Variant-keyed term tries: nodes, hashed levels, and the insert, find and
 *  rebuild walks.  The store (arena, roots, reuse lists) is the client's,
 *  passed in as a trie_store_t.
 *
 *  See Copyright Notice in ciaoengine.pl
 */

#ifndef _CIAO_ENG_TRIES_H
#define _CIAO_ENG_TRIES_H

#if defined(USE_ENG_TRIES)

#include <ciao/mem_arena.h>
#include <ciao/mem_gapbuf.h>
#include <ciao/trie_scratch.h>

/* --------------------------------------------------------------------------- */
/* Trie tokens */

/* Trie variables and attributed variables are not Ciao terms but markers
   stored in trie nodes, built from raw tag bits (the Ciao tag scheme). */
#if tagged__size == 64
#define PairInitTag  0xC000000000000001
#define PairEndTag   0xD000000000000001
#define CommaInitTag 0xB000000000000001
#define CommaEndTag  0xF000000000000001
#define BlobInitTag  0xB000000000000002
#define BlobEndTag   0xF000000000000002
#define VarTrie      0xE000000000000001
#define AttrTrie     0xE000000000000002
#define TrieVarIndex(TERM)  (((TERM) & 0x0FFFFFFFFFFFFFFF) >> 3)
#define IsTrieVar(TERM)   (((TERM) & 0xF000000000000003) == VarTrie)
#define IsTrieAttr(TERM)  (((TERM) & 0xF000000000000003) == AttrTrie)
#elif tagged__size == 32
#define PairInitTag  0xC0000001
#define PairEndTag   0xD0000001
#define CommaInitTag 0xB0000001
#define CommaEndTag  0xF0000001
#define BlobInitTag  0xB0000002
#define BlobEndTag   0xF0000002
#define VarTrie      0xE0000001
#define AttrTrie     0xE0000002
#define TrieVarIndex(TERM)  (((TERM) & 0x0FFFFFFF) >> 3)
#define IsTrieVar(TERM)   (((TERM) & 0xF0000003) == VarTrie)
#define IsTrieAttr(TERM)  (((TERM) & 0xF0000003) == AttrTrie)
#else
#error "undefined tagged size in eng_tries.h"
#endif

/* Term construction/destruction shorthands. */
#define HeadOfTerm(TERM)   (*TaggedToPointer(TERM))
#define TailOfTerm(TERM)   (*(TaggedToPointer(TERM) + 1))
#define ArgOfTerm(A,TERM)  (*TaggedToArg(TERM,A))
#define ArityOfFunctor(FUNCTOR) (Arity(TaggedToHeadfunctor(FUNCTOR)))
#define IsPairTerm(TERM)   (TaggedIsLST(TERM))
#define IsApplTerm(TERM)   (TaggedIsSTR(TERM) && !IsNumber(TERM))

/* Ensure room for N heap cells before building terms: a pointer test,
   calling explicit_heap_overflow only when short.  Arity 0: callers ensure
   up front, before any partial term sits on the (non-root) scratch, so no
   X register needs preserving. */
#define ENSURE_HEAP_CELLS(N) \
  TEST_HEAP_OVERFLOW(w->heap_top, (N)*sizeof(tagged_t) + CONTPAD, 0)

/* --------------------------------------------------------------------------- */
/* Nodes and hashed levels */
typedef struct trie_node_ trie_node_t;
typedef trie_node_t *TrNode;
struct trie_node_ {
  tagged_t entry;
  trie_node_t *parent;
  trie_node_t *child;
  trie_node_t *next;
};

#define TrNode_entry(X)     ((X)->entry)
#define TrNode_parent(X)    ((X)->parent)
#define TrNode_child(X)     ((X)->child)
#define TrNode_next(X)      ((X)->next)

/* A leaf's child is the client's: NULL, or a mark or pointer with bit 0 set
   (native tabling's), which is not a level of the trie. */
#define TRIE_CHILD_IS_LEVEL(C) ((C) != NULL && !((uintptr_t)(C) & 1))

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

#define TERM_STACK_SIZE 1000
#define ATTR_STACK_SIZE 100

#define MkTrieVar(INDEX)          ((INDEX))
#define HASH_MARK                 ((tagged_t) MkTrieVar(TERM_STACK_SIZE))
#define BASE_HASH_BUCKETS         64
/* Compact representation for ','/2 as (CommaInitTag, conjuncts, tail,
   CommaEndTag). */
#define TRIE_COMPACT_COMMAS 1
#define MAX_NODES_PER_TRIE_LEVEL  8
#define MAX_NODES_PER_BUCKET      (MAX_NODES_PER_TRIE_LEVEL / 2)
#define IS_TRIE_HASH(NODE)        (TrHash_mark(NODE) == HASH_MARK)
#define HASH_TERM(TERM, SEED)  (((TERM) >> tagged__atm_offset) & (SEED))

#define STACK_NOT_EMPTY(STACK, STACK_BASE) STACK != STACK_BASE
#define POP_UP(STACK)                      *--STACK
#define POP_DOWN(STACK)                    ((void)*++STACK) /* (a statement: the item is dropped) */
/* On overflow, grow or migrate the scratch (trie_grow_scratch), which
   rebases STACK and STACK_TOP, so they are re-read after.  `ts' is the scratch
   pointer in scope at every push site. */
#define PUSH_UP(STACK, ITEM, STACK_TOP)                              \
        { if (STACK < STACK_TOP) trie_grow_scratch(ts, STACK);       \
          *STACK = (tagged_t)(ITEM);                                 \
          STACK--;                                                   \
        }
#define PUSH_DOWN(STACK, ITEM, STACK_TOP)                            \
        { if (STACK > STACK_TOP) trie_grow_scratch(ts, STACK);       \
          *STACK = (tagged_t)(ITEM);                                 \
          STACK++;                                                   \
        }

/* --------------------------------------------------------------------------- */
/* The per-client store: arena, roots, reuse lists */

/* Each client (native tabling, library(tries)) owns a store and passes it in:
   a shared one would hand out nodes cut from another client's arena, and
   native's abolish_all_tables would reset reuse lists holding the other's
   nodes.  The traversal scratch is shared per worker instead (trie_scratch.h):
   it is transient, and each operation resets the ends it uses.
   A hash level is a header plus a bucket array of BASE_HASH_BUCKETS<<k slots,
   both from the arena.  Headers are recycled on one free list, bucket arrays
   on a per-k list linked through slot 0 (which also takes the array a resize
   abandons).  All of it is arena memory, so trie_store_init resets the lists
   whenever the client wipes its arena.  HASHES is never walked, so nothing is
   unlinked from it. */
#define N_BUCKET_CLASSES 24

typedef struct trie_store_ {
  arena_t *arena;                          /* the CLIENT's arena */
  TrNode   TRIES;                          /* roots, threaded through next */
  TrHash   HASHES;
  TrNode   node_freelist;
  TrHash   hash_freelist;
  void   **bucket_freelist[N_BUCKET_CLASSES];
} trie_store_t;

#define TRIE_ALLOC(ST,PTR,PTR_TYPE,SIZE) \
  ARENA_ALLOC((ST)->arena,PTR,PTR_TYPE,SIZE)
#define TRIE_POOL_ALLOC(ST,PTR,PTR_TYPE,FL,LINK,SIZE) \
  POOL_ALLOC((ST)->arena,PTR,PTR_TYPE,FL,LINK,SIZE)

/* Allocate a trie node: reuse one from the store's free list if available,
   else bump its arena.  Wrapped in a block so it stays a single statement in
   every caller context. */
#define new_trie_node(ST, TR_NODE, ENTRY, PARENT, CHILD, NEXT, PREV)    \
  { TRIE_POOL_ALLOC(ST, TR_NODE, trie_node_t *, (ST)->node_freelist,   \
                    next, SIZEOF_TR_NODE);                              \
        TrNode_entry(TR_NODE) = ENTRY;                                  \
        TrNode_parent(TR_NODE) = PARENT;                                \
        TrNode_child(TR_NODE) = CHILD;                                  \
        TrNode_next(TR_NODE) = NEXT; }

/* Reclaim a trie node: push it onto the store's free list (its `next' word
   becomes the link) for reuse by new_trie_node. */
#define free_trie_node(ST, STR)  POOL_FREE(STR, (ST)->node_freelist, next)

/* buckets from the per-class reuse list, else the arena */
#define new_hash_buckets(ST, TR_HASH, NUM_BUCKETS)                      \
        { TrHash_buckets(TR_HASH) =                                     \
            (TYPE_TR_NODE **) trie_alloc_hash_buckets(ST, NUM_BUCKETS); }

#define new_trie_hash(ST, TR_HASH, NUM_NODES)                           \
  (TR_HASH) = trie_alloc_hash(ST);                                      \
        TrHash_mark(TR_HASH) = HASH_MARK;                               \
        TrHash_num_buckets(TR_HASH) = BASE_HASH_BUCKETS;                \
        new_hash_buckets(ST, TR_HASH, BASE_HASH_BUCKETS);               \
        TrHash_num_nodes(TR_HASH) = NUM_NODES;                          \
        TrHash_next(TR_HASH) = (ST)->HASHES;                            \
        TrHash_prev(TR_HASH) = AS_TR_HASH_NEXT(&(ST)->HASHES);          \
        if ((ST)->HASHES)                                               \
          TrHash_prev((ST)->HASHES) = TR_HASH;                          \
        (ST)->HASHES = TR_HASH;

/* --------------------------------------------------------------------------- */
/* API */

/* Arm a store over the client's arena, and reset its roots + reuse lists.
   Call again after wiping the arena (native's abolish_all_tables). */
void trie_store_init(trie_store_t *st, arena_t *arena);
TrNode trie_open(trie_store_t *st);
/* Free all nodes under a root, leaving the (linked) root as an empty trie. */
void trie_free_children(trie_store_t *st, TrNode root);

/* Per-worker traversal scratch (trie_scratch.h), lazily allocated. */
CFUN__PROTO(trie_ts, struct trie_scratch *);
void trie_grow_scratch(struct trie_scratch *ts, tagged_t *ovf);
void trie_grow_term_to(struct trie_scratch *ts, intmach_t index);

/* Child lookup: creating (insert) and non-creating (find). */
TrNode trie_node_check_insert(trie_store_t *st, TrNode parent, tagged_t t);
TrNode trie_node_check_find(TrNode parent, tagged_t t);

/* The walks.  trie_put creates nodes; trie_find never does (NULL on a miss);
   trie_get rebuilds a term from a leaf. */
TrNode trie_put(trie_store_t *st, struct trie_scratch *ts, TrNode node,
                tagged_t entry);
TrNode trie_find(struct trie_scratch *ts, TrNode node, tagged_t entry);
CFUN__PROTO(trie_get, tagged_t,
            struct trie_scratch *ts, TrNode node, intmach_t stack_mark,
            TrNode *cur_node);

/* Whole-term entry points: setup + restore around the walks above. */
CFUN__PROTO(trie_put_term, TrNode, trie_store_t *st, TrNode node,
            tagged_t term);

/* Substitution-factor answers: N values on a path, no head token */
void trie_answer_meta_(TrNode leaf, intmach_t *plen, bool_t *pflat);
CFUN__PROTO(trie_put_sf, TrNode, trie_store_t *st, TrNode node,
            intmach_t n, tagged_t *vals);
/* FAILS if the answer does not unify with the destination cells -- a partial
   binding must reach the WAM as a failure. */
CBOOL__PROTO(trie_get_sf, trie_store_t *st, TrNode ans_node,
             intmach_t ans_plen, bool_t ans_flat,
             intmach_t sf_size, tagged_t *sf_vars,
             intmach_t sf_attr_size, tagged_t *sf_attrs);
/* Bind a flat answer (every value a path node, leaf->root, no head token)
   into DST[0..N-1], and return from the enclosing CBOOL__PROTO function:
   FALSE at the first destination that does not unify, TRUE after the last.
   The values are ground, so no binding direction is checked, and a
   destination is usually a fresh variable, so cunify directly.  A macro
   rather than a C_AINLINE function, which compiled to one more branch per
   value, since it runs once per answer retrieved. */
#define TRIE_BIND_FLAT_RETURN(LEAF, N, DST) do {                   \
    TrNode node__ = (LEAF);                                         \
    tagged_t *dst__ = (DST);                                        \
    intmach_t i__;                                                  \
    for (i__ = (N) - 1; i__ >= 0; i__--) {                          \
      tagged_t e__; DEREF(e__, TrNode_entry(node__));               \
      if (!cunify(Arg, dst__[i__], e__)) CBOOL__FAIL;               \
      node__ = TrNode_parent(node__);                               \
    }                                                               \
    CBOOL__PROCEED;                                                 \
  } while (0)
CFUN__PROTO(trie_find_term, TrNode, TrNode node, tagged_t term);
CFUN__PROTO(trie_get_term, tagged_t, TrNode node);
CFUN__PROTO(trie_get_term_live, tagged_t, TrNode node, intmach_t live);

/* Path length leaf->root, and the heap-cell bound for rebuilding it. */
intmach_t trie_path_len(TrNode node);
intmach_t trie_ncells(TrNode node);

/* Hash level allocation (used by the macros above). */
void *trie_alloc_hash_buckets(trie_store_t *st, intmach_t num_buckets);
void trie_free_hash_buckets(trie_store_t *st, void **bkt,
                            intmach_t num_buckets);
TrHash trie_alloc_hash(trie_store_t *st);
void trie_free_hash(trie_store_t *st, TrHash h);

#endif /* USE_ENG_TRIES */

#endif /* _CIAO_ENG_TRIES_H */
