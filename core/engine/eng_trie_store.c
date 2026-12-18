/*
 *  eng_trie_store.c
 *
 *  library(tries): term-keyed sets and maps over the engine's tries.
 *
 *  See Copyright Notice in ciaoengine.pl
 */

#include <ciao/eng.h>

#if defined(USE_ENG_TRIE_STORE)
#include <ciao/eng_terms.h>
#include <ciao/eng_gc.h>
#include <ciao/eng_alloc.h>
#include <ciao/eng_registry.h>
#include <ciao/basiccontrol.h>
#include <ciao/internals.h>
#include <ciao/trie_scratch.h>
#include <stdio.h>
#include <string.h>   /* memcpy, growing an arena array */

#include <ciao/eng_tries.h>

/* This module's own stores, arenas and roots (the trie core is eng_tries.c) */
static arena_t     ts_arena;
static bool_t      ts_arena_ready = FALSE;
static trie_store_t ts_store;
/* The table store: every trie created under a client key (a table's answer
   trie, a subgoal trie), in one arena that trie_key_destroy_all/0 resets at
   once, as native tabling's abolish_all_tables does.  ts_store holds the tries
   a program makes itself ('$trie_new'/1), which survive it. */
static arena_t     ts_tab_arena;
static trie_store_t ts_tab_store;

/* --------------------------------------------------------------------------- */
/* Trie handles */

/* A handle is '$trie'(<address>, <label>), like a stream: the address boxes a
   trie_handle_t and the label is a unique small int kept in it too.
   trie_from_term validates the functor, both arguments and the label, so a
   wrong-type, unbound or stale handle fails; destroy kills the label and
   pools the struct, so a use after destroy reads a live struct and fails.
   (As with streams, a forged '$trie'(Int, Label) can point anywhere.)
   A map is two tries, keys and vals: a key leaf's child is its value's leaf
   (trie_get_term rebuilds the value on demand), the key is present iff that
   child is not NULL, and a set entry's value is `true'.  Lookups use
   trie_find_term, which never creates nodes. */
typedef struct {
  TrNode keys;
  TrNode vals;
  /* the store that owns the nodes: &ts_store or &ts_tab_store */
  trie_store_t *st;
  tagged_t label;
  /* entries[] lists every key-leaf (in insertion order) so enumeration
     ($trie_count/$trie_nth) can reconstruct each Key + Value without a trie
     walk (which the key-leaf-child value overload would otherwise make
     ambiguous) */
  TrNode *entries; /* (reserved with checkalloc, freed on destroy) */
  /* Per-entry metadata, parallel to entries[] and computed once when the key
     is inserted: the path length, negated when the key is not flat (a
     functor with atomic constant arguments, or a bare constant), so that
     retrieval does not walk the path. */
  intmach_t *emeta;
  intmach_t n_entries, cap_entries;
  /* this handle's index in id_tab, or -1 if '$trie_id'/2 never asked for it
     (so trie_id_c is O(1)) */
  intmach_t id;
  /* the client key this handle is registered under ('$trie_key_put'/2), or
     -1 (so trie_destroy_c need not scan key_tab) */
  intmach_t key;
  /* A plain table's answers are the call's skeleton, so its trie stores the
     skeleton's values, native tabling's answer format: N nodes, no head token
     (the ret/N head would be the same in every answer).  sf_arity is -1 for
     an ordinary term trie; sf_cells is the scratch the engine's SF walks bind
     through. */
  tagged_t   sf_func;
  intmach_t  sf_arity;
  tagged_t  *sf_cells;
  /* this handle's slot in ts_tab_handles, or -1 outside the table store */
  intmach_t  tab_ix;
  /* the next released handle in its store's pool (see ts_alloc_handle) */
  void      *next_free;
} trie_handle_t;

/* The registry behind '$trie_id'/2: id_tab[slot] is the handle, or NULL once
   its trie is destroyed.  A freed slot is reused, so an id carries the slot's
   generation and a stale id (same slot, older generation) fails; a slot whose
   generation counter is exhausted is retired. */
#define ID_GEN_BITS  ((tagged__num_size >= 48) ? 24 : 6)
#define ID_SLOT_BITS (tagged__num_size - 2 - ID_GEN_BITS)
#define ID_SLOT_MASK ((((intmach_t)1) << ID_SLOT_BITS) - 1)
#define ID_GEN_MAX   ((((intmach_t)1) << ID_GEN_BITS) - 1)
static trie_handle_t **id_tab = NULL;
static intmach_t *id_gen = NULL;          /* per slot: its current generation */
static intmach_t *id_free = NULL;         /* stack of reusable slots */
static intmach_t id_n = 0, id_cap = 0, id_free_n = 0;

/* client key -> trie; see the '$trie_key_*' block below.  Declared here
   because trie_destroy_c, above that block, has to drop registrations. */
static trie_handle_t **key_tab = NULL;
static intmach_t key_n = 0, key_cap = 0;

/* Every live handle in the table store, so trie_key_destroy_all_c can release
   them all before it wipes their nodes. */
static trie_handle_t **ts_tab_handles = NULL;
static intmach_t ts_tab_n = 0, ts_tab_cap = 0;
static tagged_t functor_trie_2 = (tagged_t)0;
static tagged_t atom_ret = (tagged_t)0;   /* the skeleton's functor/atom */
#if defined(USE_ENG_TABLEDCC)
/* in eng_tabledcc.h, compiled in at the end */
static void tdc_init_functors(void);
#endif
static intmach_t trie_label_ctr = 0;

/* One pass over a new key's path (leaf->root), computing its length and
   whether it is flat, as native tabling's trie_answer_meta does. */
static intmach_t trie_entry_meta(TrNode leaf) {
  intmach_t n = 0;
  for (TrNode node = leaf; TrNode_parent(node); node = TrNode_parent(node)) n++;
  /* The tokens below the head are the arguments; a bare constant (n == 1) is
     its own only token.  The head is not tested: it is a functor of arity n-1.
     (Native tabling's answer keys have no head token, so its version tests
     every node.) */
  intmach_t nargs = (n > 1) ? n - 1 : n;
  bool_t flat = TRUE;
  TrNode node = leaf;
  for (intmach_t i = 0; i < nargs; i++) {
    tagged_t e = TrNode_entry(node);
    if (e == BlobInitTag || e == BlobEndTag ||
        e == PairInitTag || e == PairEndTag ||
        e == CommaInitTag || e == CommaEndTag ||
        IsTrieVar(e) || IsTrieAttr(e)) { flat = FALSE; break; }
    tagged_t t; DEREF(t, e);
    if (!(TagOf(t) == NUM || (TagOf(t) == ATM && Arity(t) == 0))) {
      flat = FALSE;
      break;
    }
    node = TrNode_parent(node);
  }
  if (flat && n > 1) {                      /* node is now the head token */
    tagged_t hd = TrNode_entry(node);
    if (!(TaggedIsATM(hd) && Arity(hd) == (tagged_t)(n - 1))) flat = FALSE;
  }
  return flat ? n : -n;
}

/* A handle's arrays.  A table trie's live in the table arena and die with
   it, as native tabling's per-table records do; a program's own trie keeps
   malloc, since trie_destroy/1 reclaims one trie alone.  BYTES must be a whole
   number of cells (ARENA_ALLOC truncates), as every array here is. */
static C_AINLINE bool_t ts_in_tab_store(trie_handle_t *h) {
  return h->st == &ts_tab_store;
}

static void *ts_arena_arr(intmach_t bytes) {
  char *p;
  ARENA_ALLOC(&ts_tab_arena, p, char *, bytes);
  return p;
}

/* An arena cannot extend in place, so past TS_ARR_ARENA_MAX a table's arrays
   move to malloc, where checkrealloc can extend them, and ts_release_handle
   frees them as any other trie's.  Where they live follows from cap_entries,
   not from a field: the handle's hot fields have to stay together. */
#define TS_ARR_ARENA_MAX 64
static C_AINLINE bool_t ts_arr_in_arena(trie_handle_t *h) {
  return ts_in_tab_store(h) && h->cap_entries <= TS_ARR_ARENA_MAX;
}

static void *ts_arr_moved(void *old, intmach_t bytes0, intmach_t bytes1) {
  void *p = checkalloc(bytes1);
  memcpy(p, old, bytes0);                /* the arena copy is left behind */
  return p;
}

static void trie_entries_append(trie_handle_t *h, TrNode kleaf) {
  /* NOTE: checkrealloc cannot be called with a NULL pointer, use an alloc
     for the first one. */
  if (h->entries == NULL) {
    h->cap_entries = 8;
    if (ts_in_tab_store(h)) {
      h->entries = ts_arena_arr(h->cap_entries * sizeof(TrNode));
      h->emeta   = ts_arena_arr(h->cap_entries * sizeof(intmach_t));
    } else {
      h->entries = checkalloc_ARRAY(TrNode, h->cap_entries);
      h->emeta   = checkalloc_ARRAY(intmach_t, h->cap_entries);
    }
  } else if (h->n_entries == h->cap_entries) {
    intmach_t nc = h->cap_entries * 2;
    intmach_t b0e = h->cap_entries * sizeof(TrNode);
    intmach_t b1e = nc * sizeof(TrNode);
    intmach_t b0m = h->cap_entries * sizeof(intmach_t);
    intmach_t b1m = nc * sizeof(intmach_t);
    if (!ts_arr_in_arena(h)) {                /* already malloc'd: extend it */
      h->entries = checkrealloc_ARRAY(TrNode, h->cap_entries, nc, h->entries);
      h->emeta   = checkrealloc_ARRAY(intmach_t, h->cap_entries, nc, h->emeta);
    } else if (nc <= TS_ARR_ARENA_MAX) {
      void *e = ts_arena_arr(b1e); memcpy(e, h->entries, b0e); h->entries = e;
      void *m = ts_arena_arr(b1m); memcpy(m, h->emeta, b0m);   h->emeta   = m;
    } else {                                  /* outgrown the arena */
      h->entries = ts_arr_moved(h->entries, b0e, b1e);
      h->emeta   = ts_arr_moved(h->emeta, b0m, b1m);
    }
    h->cap_entries = nc;
  }
  if (h->sf_arity >= 0) {
    intmach_t n; bool_t flat;
    trie_answer_meta_(kleaf, &n, &flat); /* the engine's, as native uses */
    h->emeta[h->n_entries] = flat ? n : -n;
  } else {
    h->emeta[h->n_entries] = trie_entry_meta(kleaf);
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

/* First use arms this module's arenas (it has no startup hook); they live
   for the process. */
static void ts_ensure_init(void) {
  if (ts_arena_ready) return;
  arena_init(&ts_arena);
  ts_arena_ready = TRUE;
  trie_store_init(&ts_store, &ts_arena);
  arena_init(&ts_tab_arena);
  trie_store_init(&ts_tab_store, &ts_tab_arena);
  functor_trie_2 = deffunctor("$trie", 2);
  atom_ret       = GET_ATOM("ret");
#if defined(USE_ENG_TABLEDCC)
  tdc_init_functors();
#endif
}

static void ts_tab_handles_push(trie_handle_t *h) {
  if (ts_tab_n == ts_tab_cap) {
    intmach_t nc = ts_tab_cap ? 2 * ts_tab_cap : 1024;
    if (ts_tab_handles == NULL) {
      ts_tab_handles = checkalloc_ARRAY(trie_handle_t *, nc);
    } else {
      ts_tab_handles = checkrealloc_ARRAY(trie_handle_t *, ts_tab_cap, nc,
                                          ts_tab_handles);
    }
    ts_tab_cap = nc;
  }
  h->tab_ix = ts_tab_n;
  ts_tab_handles[ts_tab_n++] = h;
}

static void ts_tab_handles_remove(trie_handle_t *h) {
  intmach_t i = h->tab_ix;
  if (i < 0) return;
  trie_handle_t *last = ts_tab_handles[--ts_tab_n];
  ts_tab_handles[i] = last;
  last->tab_ix = i;
  h->tab_ix = -1;
}

/* Released handles, one pool per store.  A handle is reused, never freed:
   '$trie'(Addr, Label) terms and enumeration choicepoints can outlive the
   trie, and a live struct lets them fail cleanly (a term by its label, a
   choicepoint because ts_invalidate_choicepoints cleared it).  A handle
   pooled from ts_store keeps its two empty roots, nodes of that store's
   arena; one from the table store cannot, its roots dying with the table
   arena. */
static trie_handle_t *ts_pool_own = NULL;
static trie_handle_t *ts_pool_tab = NULL;
/* A fresh, unregistered handle whose nodes live in st */
static trie_handle_t *ts_alloc_handle(trie_store_t *st) {
  ts_ensure_init();
  trie_handle_t *h;
  if (st == &ts_store && ts_pool_own != NULL) {
    h = ts_pool_own;                 /* its empty roots come with it */
    ts_pool_own = h->next_free;
  } else {
    if (st == &ts_tab_store && ts_pool_tab != NULL) {
      h = ts_pool_tab;
      ts_pool_tab = h->next_free;
    } else {
      h = checkalloc_TYPE(trie_handle_t);
    }
    h->keys = trie_open(st);
    h->vals = trie_open(st);
  }
  h->next_free = NULL;
  h->st    = st;
  h->tab_ix = -1;
  if (st == &ts_tab_store) ts_tab_handles_push(h);
  h->label = MakeSmall(++trie_label_ctr);
  h->entries = NULL; h->emeta = NULL; h->n_entries = 0; h->cap_entries = 0;
  h->id = -1;                       /* unregistered until '$trie_id'/2 asks */
  h->key = -1;                      /* and until '$trie_key_put'/2 registers */
  h->sf_func = 0; h->sf_arity = -1; h->sf_cells = NULL;
  return h;
}

/* Register H under integer key K (the body of '$trie_key_put'/2). */
static void ts_key_register(intmach_t k, trie_handle_t *h) {
  if (k >= key_cap) {
    intmach_t nc = key_cap ? key_cap : 16;
    while (nc <= k) nc <<= 1;
    trie_handle_t **nt = checkalloc_ARRAY(trie_handle_t *, nc);
    for (intmach_t i = 0; i < key_n; i++) nt[i] = key_tab[i];
    for (intmach_t i = key_n; i < nc; i++) nt[i] = NULL;
    if (key_tab != NULL) checkdealloc_ARRAY(trie_handle_t *, key_cap, key_tab);
    key_tab = nt; key_cap = nc;
  }
  for (intmach_t i = key_n; i <= k; i++) key_tab[i] = NULL;
  if (k >= key_n) key_n = k + 1;
  key_tab[k] = h;
  h->key = k;
}

/* Unify OUT with the handle term '$trie'(PointerToTerm(h), h->label) --
   mirrors ptr_to_stream_noalias. */
static CBOOL__PROTO(ts_unify_handle_term, trie_handle_t *h, tagged_t out) {
  ENSURE_HEAP_CELLS(3);
  tagged_t *pt = Arg->heap_top;
  HeapPush(pt, functor_trie_2);
  HeapPush(pt, PointerToTerm(h));
  HeapPush(pt, h->label);
  Arg->heap_top = pt;
  CBOOL__LASTUNIFY(out, Tagp(STR, HeapCharOffset(pt, -3*sizeof(tagged_t))));
}

/* '$trie_new'(-Trie) */
CBOOL__PROTO(trie_new_c) {
  trie_handle_t *h = ts_alloc_handle(&ts_store);
  CBOOL__LASTCALL(ts_unify_handle_term, h, X(0));
}

/* '$trie_is'(+Trie) semidet */
CBOOL__PROTO(trie_is_c) {
  if (functor_trie_2 == (tagged_t)0) return FALSE;  /* no trie made yet */
  return (trie_from_term(X(0)) != NULL);
}

/* Release a handle to its store's pool: free its C arrays, vacate its
   registrations and kill its label, so a stale '$trie' term fails.  A
   choicepoint holding the raw pointer must have been cleared first
   (ts_invalidate_choicepoints).  Its NODES are the caller's business:
   ts_destroy_handle frees them one by one, trie_key_destroy_all_c wipes the
   table arena under all of them at once. */
static void ts_release_handle(trie_handle_t *h) {
  if (h->entries != NULL && !ts_arr_in_arena(h)) {  /* else: with the arena */
    checkdealloc_ARRAY(TrNode, h->cap_entries, h->entries);
    checkdealloc_ARRAY(intmach_t, h->cap_entries, h->emeta);
  }
  if (h->sf_cells != NULL && !ts_in_tab_store(h))
    checkdealloc_ARRAY(tagged_t, h->sf_arity, h->sf_cells);
  h->entries = NULL; h->emeta = NULL; h->n_entries = 0; h->cap_entries = 0;
  h->sf_func = 0; h->sf_arity = -1; h->sf_cells = NULL;
  /* vacate the id registry too, so a stale id fails */
  if (h->id >= 0) {
    intmach_t slot = h->id & ID_SLOT_MASK;
    id_tab[slot] = NULL;
    if (id_gen[slot] < ID_GEN_MAX) {
      id_gen[slot]++;
      id_free[id_free_n++] = slot;
    }
    h->id = -1;
  }
  if (h->key >= 0) {                     /* and its client-key registration */
    if (h->key < key_n && key_tab[h->key] == h) key_tab[h->key] = NULL;
    h->key = -1;
  }
  h->label = ERRORTAG;
  if (h->st == &ts_tab_store) {
    ts_tab_handles_remove(h);
    h->keys = NULL; h->vals = NULL;
    h->next_free = ts_pool_tab; ts_pool_tab = h;
  } else {
    h->next_free = ts_pool_own; ts_pool_own = h;
  }
}

/* Destroy one trie: reclaim its structure to its store's free lists (reused by
   new_trie_node etc.), then release the handle.  First sever every key-leaf ->
   value-leaf cross-pointer (all key-leaves are in entries[], so freeing the
   `keys' trie does not descend into `vals'); then free everything under the
   two roots, which stay with the pooled handle. */
static void ts_destroy_handle(trie_handle_t *h) {
  if (h->label == ERRORTAG) return;      /* already released */
  for (intmach_t i = 0; i < h->n_entries; i++)
    TrNode_child(h->entries[i]) = NULL;
  trie_free_children(h->st, h->keys);
  trie_free_children(h->st, h->vals);
  ts_release_handle(h);
}

static CVOID__PROTO(ts_invalidate_choicepoints, trie_handle_t *only);

/* '$trie_destroy'(+Trie) */
CBOOL__PROTO(trie_destroy_c) {
  if (functor_trie_2 == (tagged_t)0) return FALSE;
  trie_handle_t *h = trie_from_term(X(0));
  if (h == NULL) return FALSE;
  CVOID__CALL(ts_invalidate_choicepoints, h);
  ts_destroy_handle(h);
  return TRUE;
}

/* Does the dereferenced KEY fit H: always, unless H stores substitution
   factors and KEY is not of their shape. */
static C_AINLINE bool_t ts_insert_fits(trie_handle_t *h, tagged_t key) {
  return h->sf_arity < 0 ||
         (TaggedIsSTR(key) && TaggedToHeadfunctor(key) == h->sf_func);
}

/* Walk the dereferenced KEY, which fits H, into H's key trie, creating its
   path; return the key-leaf.  The leaf is an ENTRY only once it has a value
   (ts_insert_entry): every reader tests the leaf's child and every enumeration
   goes by entries[], so a path left without one -- by a client that decides
   after the walk not to store KEY -- reads as absent. */
static C_AINLINE CFUN__PROTO(ts_insert_walk, TrNode, trie_handle_t *h,
                             tagged_t key) {
  if (h->sf_arity >= 0) {
    for (intmach_t k = 0; k < h->sf_arity; k++)
      h->sf_cells[k] = *TaggedToArg(key, k + 1);
    return trie_put_sf(w, h->st, h->keys, h->sf_arity, h->sf_cells);
  }
  return trie_put_term(w, h->st, h->keys, key);
}

/* Make KLEAF, a key-leaf with no value yet, an entry of H. */
static C_AINLINE CVOID__PROTO(ts_insert_entry, trie_handle_t *h, TrNode kleaf) {
  TrNode_child(kleaf) = trie_put_term(w, h->st, h->vals, trie_true_val());
  trie_entries_append(h, kleaf);
}

/* Insert KEY into H, TRUE iff it was not already there.  The insert is the
   whole of a plain table's answer path -- native's new_answer -- so the two
   entries below differ only in how they report the verdict. */
static C_AINLINE CBOOL__PROTO(ts_insert_is_new, trie_handle_t *h,
                              tagged_t key) {
  DEREF(key, key);
  if (!ts_insert_fits(h, key)) CBOOL__FAIL;
  TrNode kleaf = CFUN__EVAL(ts_insert_walk, h, key);
  if (TrNode_child(kleaf) != NULL) CBOOL__FAIL;
  CVOID__CALL(ts_insert_entry, h, kleaf);
  CBOOL__PROCEED;
}

/* Set-insert Key into h, unifying IsNew with 1/0.  Shared by '$trie_add'/3
   and '$trie_add_id'/3, which differ only in how they name the trie. */
static CBOOL__PROTO(ts_add_to_handle, trie_handle_t *h,
                    tagged_t key, tagged_t isnew_out) {
  intmach_t isnew = CBOOL__SUCCEED(ts_insert_is_new, h, key) ? 1 : 0;
  CBOOL__LASTUNIFY(isnew_out, MakeSmall(isnew));
}

/* '$trie_add'(+Trie,+Key,-IsNew): set add, no clobber */
CBOOL__PROTO(trie_add_c) {
  if (functor_trie_2 == (tagged_t)0) return FALSE;
  trie_handle_t *h = trie_from_term(X(0));
  if (h == NULL) return FALSE;
  CBOOL__LASTCALL(ts_add_to_handle, h, X(1), X(2));
}

/* '$trie_put'(+Trie,+Key,+Value,-IsNew): map, overwrite */
CBOOL__PROTO(trie_put_c) {
  if (functor_trie_2 == (tagged_t)0) return FALSE;
  trie_handle_t *h = trie_from_term(X(0));
  if (h == NULL) return FALSE;
  DEREF(X(1), X(1));
  TrNode kleaf = trie_put_term(w, h->st, h->keys, X(1));
  intmach_t isnew = (TrNode_child(kleaf) == NULL) ? 1 : 0;
  DEREF(X(2), X(2));
  TrNode_child(kleaf) = trie_put_term(w, h->st, h->vals, X(2));
  if (isnew) trie_entries_append(h, kleaf);
  CBOOL__LASTUNIFY(X(3), MakeSmall(isnew));
}

/* Rebuild the term at LEAF and unify it with X(I), where X(0..LIVE-1) are the
   caller's arguments.  The register is read once the term is built: making
   room for it may move the heap.  (So not CBOOL__UNIFY(X(I), trie_get_term()),
   which may read X(I) first, and whose reserve keeps no register.) */
static CBOOL__PROTO(ts_unify_leaf, intmach_t i, TrNode leaf, intmach_t live) {
  tagged_t t = trie_get_term_live(Arg, leaf, live);
  CBOOL__LASTUNIFY(X(i), t);
}

/* '$trie_lookup'(+Trie,+Key,-Value) semidet */
CBOOL__PROTO(trie_lookup_c) {
  if (functor_trie_2 == (tagged_t)0) return FALSE;
  trie_handle_t *h = trie_from_term(X(0));
  if (h == NULL) return FALSE;
  DEREF(X(1), X(1));
  TrNode kleaf = trie_find_term(w, h->keys, X(1));  /* non-mutating */
  if (kleaf == NULL) return FALSE; /* absent */
  TrNode vleaf = TrNode_child(kleaf);
  if (vleaf == NULL) return FALSE; /* defensive */
  CBOOL__LASTCALL(ts_unify_leaf, 2, vleaf, 3);
}

/* '$trie_contains'(+Trie,+Key) semidet */
CBOOL__PROTO(trie_contains_c) {
  if (functor_trie_2 == (tagged_t)0) return FALSE;
  trie_handle_t *h = trie_from_term(X(0));
  if (h == NULL) return FALSE;
  DEREF(X(1), X(1));
  TrNode kleaf = trie_find_term(w, h->keys, X(1)); /* non-mutating */
  return (kleaf != NULL && TrNode_child(kleaf) != NULL);
}

/* '$trie_count'(+Trie,-N) */
CBOOL__PROTO(trie_count_c) {
  if (functor_trie_2 == (tagged_t)0) return FALSE;
  trie_handle_t *h = trie_from_term(X(0));
  if (h == NULL) return FALSE;
  CBOOL__LASTUNIFY(X(1), MakeSmall(h->n_entries));
}

/* '$trie_nth'(+Trie,+I,-Key,-Value) semidet */
CBOOL__PROTO(trie_nth_c) {
  if (functor_trie_2 == (tagged_t)0) return FALSE;
  trie_handle_t *h = trie_from_term(X(0));
  if (h == NULL) return FALSE;
  DEREF(X(1), X(1));
  if (!TaggedIsSmall(X(1))) return FALSE;
  intmach_t i = GetSmall(X(1));
  if (i < 0 || i >= h->n_entries) return FALSE;
  TrNode kleaf = h->entries[i];
  /* Bind Key into X(2) before reconstructing Value, so a GC while rebuilding
     it keeps Key alive (X(2) is live there). */
  CBOOL__CALL(ts_unify_leaf, 2, kleaf, 4);
  CBOOL__LASTCALL(ts_unify_leaf, 3, TrNode_child(kleaf), 4);
}

/* --------------------------------------------------------------------------- */
/* Integer handles: '$trie_id'/2 and '$trie_add_id'/3 */

/* For a client that keeps a trie in an integer-keyed structure and would
   otherwise rebuild '$trie'(Addr, Label) before every insert.  An id indexes
   the registry of live handles, so a stale or out-of-range id fails, as a
   stale handle term does. */

/* (declared above trie_destroy_c, which vacates slots) */

/* '$trie_id'(+Trie, -Id): register (idempotently) and return the id. */
CBOOL__PROTO(trie_id_c) {
  trie_handle_t *h = trie_from_term(X(0));
  if (h == NULL) CBOOL__FAIL;
  if (h->id >= 0) CBOOL__LASTUNIFY(MakeSmall(h->id), X(1));  /* registered */
  intmach_t slot;
  if (id_free_n > 0) {
    slot = id_free[--id_free_n];
  } else {
    if (id_n == id_cap) {
      if (id_cap > ID_SLOT_MASK) CBOOL__FAIL;             /* no slot left */
      intmach_t nc = id_cap ? id_cap * 2 : 16;
      if (id_tab == NULL) {
        id_tab  = checkalloc_ARRAY(trie_handle_t *, nc);
        id_gen  = checkalloc_ARRAY(intmach_t, nc);
        id_free = checkalloc_ARRAY(intmach_t, nc);
      } else {
        id_tab  = checkrealloc_ARRAY(trie_handle_t *, id_cap, nc, id_tab);
        id_gen  = checkrealloc_ARRAY(intmach_t, id_cap, nc, id_gen);
        id_free = checkrealloc_ARRAY(intmach_t, id_cap, nc, id_free);
      }
      id_cap = nc;
    }
    slot = id_n++;
    id_gen[slot] = 0;
  }
  id_tab[slot] = h;
  h->id = slot | (id_gen[slot] << ID_SLOT_BITS);
  CBOOL__LASTUNIFY(MakeSmall(h->id), X(1));
}

/* --------------------------------------------------------------------------- */
/* A client-key -> trie map, so that an answer insert is one call */

/* Keys are the client's, dense and non-negative; -1 marks a key with no
   trie, so trie_key_add/3 fails there: the caller must tell `no trie for this
   table' from `answer already there' (IsNew = 0).  The map is declared
   beside id_tab, above trie_destroy_c. */

/* '$trie_key_put'(+Key, +Trie): register Trie under integer Key. */
CBOOL__PROTO(trie_key_put_c) {
  tagged_t a; DEREF(a, X(0));
  if (!TaggedIsSmall(a)) CBOOL__FAIL;
  intmach_t k = GetSmall(a);
  if (k < 0) CBOOL__FAIL;
  trie_handle_t *h = trie_from_term(X(1));
  if (h == NULL) CBOOL__FAIL;
  ts_key_register(k, h);
  CBOOL__PROCEED;
}

/* '$trie_key_new'(+Key, -Trie): a fresh TABLE trie registered under Key.  It
   lives in the table store, so trie_key_destroy_all_c reclaims it with the
   arena rather than node by node. */
CBOOL__PROTO(trie_key_new_c) {
  tagged_t a; DEREF(a, X(0));
  if (!TaggedIsSmall(a)) CBOOL__FAIL;
  intmach_t k = GetSmall(a);
  if (k < 0) CBOOL__FAIL;
  trie_handle_t *h = ts_alloc_handle(&ts_tab_store);
  ts_key_register(k, h);
  CBOOL__LASTCALL(ts_unify_handle_term, h, X(1));
}

/* trie_key_add(+Key, +Term, -IsNew): set-insert into Key's trie.
   FAILS when no trie is registered for Key. */

CBOOL__PROTO(trie_key_add_c) {
  tagged_t a; DEREF(a, X(0));
  if (!TaggedIsSmall(a)) CBOOL__FAIL;
  intmach_t k = GetSmall(a);
  if (k < 0 || k >= key_n || key_tab[k] == NULL) CBOOL__FAIL;
  CBOOL__LASTCALL(ts_add_to_handle, key_tab[k], X(1), X(2));
}

/* '$trie_key_clear': forget every key->trie registration.  The tries
   themselves are the caller's to destroy; this only drops the map. */
CBOOL__PROTO(trie_key_clear_c) {
  for (intmach_t i = 0; i < key_n; i++) {
    if (key_tab[i] != NULL) key_tab[i]->key = -1;
    key_tab[i] = NULL;
  }
  key_n = 0;
  CBOOL__PROCEED;
}

/* '$trie_add_id'(+Id, +Key, -IsNew): '$trie_add'/3 without materialising the
   handle.  Fails on an id that is not live. */
CBOOL__PROTO(trie_add_id_c) {
  tagged_t a; DEREF(a, X(0));
  if (!TaggedIsSmall(a)) CBOOL__FAIL;
  intmach_t i = GetSmall(a);
  if (i < 0) CBOOL__FAIL;
  intmach_t slot = i & ID_SLOT_MASK;
  if (slot >= id_n || id_tab[slot] == NULL || id_tab[slot]->id != i)
    CBOOL__FAIL;
  CBOOL__LASTCALL(ts_add_to_handle, id_tab[slot], X(1), X(2));
}

/* '$trie_gen_nd'(+Trie, -Key, -Value): enumerate on backtracking, with the
   index in the choicepoint's x[] (as native tabling's nd_consume_answer_c).
   A snapshot: x[4] fixes the entry count at the call, so entries added
   during the walk are not seen. */

CBOOL__PROTO(nd_trie_gen_c);
static try_node_t *address_nd_trie_gen = NULL;

/* Bind entry i's key and value into X(1)/X(2).  Key first, so a GC while
   rebuilding the value keeps it alive -- as trie_nth_c does.  X(0..5) are the
   enumerator's. */
static CBOOL__PROTO(tg_yield, trie_handle_t *h, intmach_t i, bool_t want_val) {
  TrNode kleaf = h->entries[i];
  if (!want_val)                       /* set use: the value is always `true' */
    CBOOL__LASTCALL(ts_unify_leaf, 1, kleaf, 6);
  CBOOL__CALL(ts_unify_leaf, 1, kleaf, 6);
  CBOOL__LASTCALL(ts_unify_leaf, 2, TrNode_child(kleaf), 6);
}

static CBOOL__PROTO(trie_gen_nd, bool_t want_val) {
  if (functor_trie_2 == (tagged_t)0) CBOOL__FAIL;
  trie_handle_t *h = trie_from_term(X(0));
  if (h == NULL || h->n_entries == 0) CBOOL__FAIL;
  if (address_nd_trie_gen == NULL)
    address_nd_trie_gen = def_retry_c(nd_trie_gen_c, 6);
  X(3) = MakeSmall(0);
  X(4) = MakeSmall(h->n_entries);
  X(5) = MakeSmall(want_val ? 1 : 0);
  CVOID__CALL(push_choicept, address_nd_trie_gen);
  CBOOL__LASTCALL(tg_yield, h, 0, want_val);
}

CBOOL__PROTO(nd_trie_gen_c) {
  trie_handle_t *h = trie_from_term(X(0));
  tagged_t c, d, v;
  DEREF(c, X(3)); DEREF(d, X(4)); DEREF(v, X(5));
  intmach_t i = GetSmall(c) + 1, lim = GetSmall(d);
  if (h == NULL || i >= lim || i >= h->n_entries) {
    CVOID__CALL(pop_choicept);
    CBOOL__FAIL;
  }
  w->choice->x[3] = MakeSmall(i);
  CBOOL__LASTCALL(tg_yield, h, i, GetSmall(v) != 0);
}

/* '$trie_gen_unify_nd'(+Trie, ?Term): enumerate and unify, without building
   the answer on the heap first (answer tries compiled to code serve the same
   purpose: Ramakrishnan et al., JLP 1999).  The path root->leaf is prefix
   order, the order a top-down unifier wants; nodes point to their parents,
   so the path is read leaf->root.  Only a flat term is matched in place (a
   functor whose arity matches the path, with atomic arguments, or a bare
   constant); anything else is rebuilt and unified.  The shape is checked
   before any binding, so a rejected answer leaves nothing half unified. */

/* Build a flat answer as a TERM: ar+1 contiguous cells, no operand stack.  The
   tokens arrive leaf->root, i.e. in reverse, which is why the functor cell is
   filled in last.  The caller must have reserved the cells. */
static CFUN__PROTO(tu_flat_build, tagged_t, TrNode leaf, intmach_t plen) {
  if (plen == 1) { tagged_t e; DEREF(e, TrNode_entry(leaf)); return e; }
  intmach_t ar = plen - 1;
  TrNode node = leaf;
  tagged_t *hp = w->heap_top;
  for (intmach_t i = ar; i >= 1; i--) {
    tagged_t e; DEREF(e, TrNode_entry(node));
    hp[i] = e;
    node = TrNode_parent(node);
  }
  hp[0] = TrNode_entry(node);                   /* the functor token */
  w->heap_top = hp + ar + 1;
  return Tagp(STR, hp);
}

/* Unify `g' with the FLAT key whose leaf is `leaf' and whose path length is
   `plen', reading the tokens straight off the trie path.

   The path leaf->root gives a flat compound's arguments in REVERSE, so this
   walks arg `ar' down to arg 1 and meets the functor token last.  Nothing is
   built: an atomic argument either binds a variable in `g' or has to equal
   what is already there.

   Partial bindings on a mismatch are fine.  Returning FALSE from a
   nondeterministic C predicate backtracks into its own choicepoint, and that
   untrails -- the same contract every other CBOOL__FAIL here relies on. */
static CBOOL__PROTO(tu_flat_unify, TrNode leaf, intmach_t plen, tagged_t g) {
  DEREF(g, g);
  if (plen == 1) {                                /* a bare constant */
    tagged_t e; DEREF(e, TrNode_entry(leaf));
    if (IsVar(g)) return cunify(w, g, e);
    return g == e;
  }
  intmach_t ar = plen - 1;
  TrNode node = leaf;
  if (IsVar(g)) {
    ENSURE_HEAP_CELLS(ar + 2);
    return cunify(w, g, CFUN__EVAL(tu_flat_build, leaf, plen));
  }
  if (!TaggedIsSTR(g)) return FALSE;
  /* arity before any argument read: a pattern with fewer arguments than the
     key must fail here, not read past its last argument */
  if (Arity(TaggedToHeadfunctor(g)) != (tagged_t)ar) return FALSE;
  for (intmach_t i = ar; i >= 1; i--) {
    tagged_t e; DEREF(e, TrNode_entry(node));
    tagged_t a; DEREF(a, *TaggedToArg(g, i));
    if (IsVar(a)) { if (!cunify(w, a, e)) return FALSE; }
    else if (a != e) return FALSE;
    node = TrNode_parent(node);
  }
  return TaggedToHeadfunctor(g) == TrNode_entry(node);
}

/* skreg is the X register holding the skeleton and nlive the arity to
   reserve with; they differ between the enumerators, and the general arm
   re-reads the register after reserving.  checked says the caller has
   verified that X(skreg) is a STR with functor h->sf_func: invariant across
   an enumeration (the goal is bound by a yield and unbound by backtracking),
   so the entry checks and the retry does not. */
static CBOOL__PROTO(tgu_yield, trie_handle_t *h, intmach_t i,
                    intmach_t skreg, intmach_t nlive, bool_t checked) {
  TrNode kleaf = h->entries[i];
  intmach_t m = h->emeta[i];
  if (h->sf_arity >= 0) {
    tagged_t g; DEREF(g, X(skreg));
    if (!checked && (!TaggedIsSTR(g) || TaggedToHeadfunctor(g) != h->sf_func))
      CBOOL__FAIL;
    if (m > 0) {
      /* Flat answer: the values ARE the path nodes, so no heap is touched and
         there is nothing to reserve. */
      TRIE_BIND_FLAT_RETURN(kleaf, h->sf_arity, TaggedToArg(g, 1));
    }
    /* General answer: the engine's decode.  Reserve for the WHOLE of it before
       touching a register -- it reserves with ENSURE_HEAP_CELLS, whose arity is
       0, so a collection inside would preserve neither X(1) nor the values in
       sf_cells, which the GC does not know about.  X(0..4) are the
       enumerator's. */
    intmach_t plen = -m;
    TEST_HEAP_OVERFLOW(w->heap_top,
                       (4 * plen + 64) * (intmach_t)sizeof(tagged_t) + CONTPAD,
                       nlive);
    DEREF(g, X(skreg)); /* re-read: the reserve may have moved it */
    for (intmach_t k = 0; k < h->sf_arity; k++)
      h->sf_cells[k] = *TaggedToArg(g, k + 1);
    CBOOL__LASTCALL(trie_get_sf, h->st, kleaf, plen, FALSE,
                    h->sf_arity, h->sf_cells, 0, NULL);
  }
  if (m > 0) {                                    /* flat: no rebuild at all */
    /* unless X(skreg) is a variable: room for tu_flat_unify's, as above */
    TEST_HEAP_OVERFLOW(w->heap_top,
                       (m + 1) * (intmach_t)sizeof(tagged_t) + CONTPAD, nlive);
    if (CBOOL__SUCCEED(tu_flat_unify, kleaf, m, X(skreg))) CBOOL__PROCEED;
    CBOOL__FAIL;
  }
  CBOOL__LASTCALL(ts_unify_leaf, skreg, kleaf, nlive); /* general fallback */
}

static try_node_t *address_nd_trie_gen_unify = NULL;

CBOOL__PROTO(nd_trie_gen_unify_c) {
  trie_handle_t *h = trie_from_term(X(0));
  tagged_t c, d;
  DEREF(c, X(3)); DEREF(d, X(4));
  intmach_t i = GetSmall(c) + 1, lim = GetSmall(d);
  if (h == NULL || i >= lim || i >= h->n_entries) {
    CVOID__CALL(pop_choicept);
    CBOOL__FAIL;
  }
  w->choice->x[3] = MakeSmall(i);
  CBOOL__LASTCALL(tgu_yield, h, i, 1, 5, TRUE);
}

/* '$trie_gen_unify_nd'(+Trie, ?Term) */
CBOOL__PROTO(trie_gen_unify_nd_c) {
  if (functor_trie_2 == (tagged_t)0) CBOOL__FAIL;
  trie_handle_t *h = trie_from_term(X(0));
  if (h == NULL || h->n_entries == 0) CBOOL__FAIL;
  if (address_nd_trie_gen_unify == NULL)
    address_nd_trie_gen_unify = def_retry_c(nd_trie_gen_unify_c, 5);
  X(3) = MakeSmall(0);
  X(4) = MakeSmall(h->n_entries);          /* SNAPSHOT, as trie_gen_nd does */
  CVOID__CALL(push_choicept, address_nd_trie_gen_unify);
  CBOOL__LASTCALL(tgu_yield, h, 0, 1, 5, FALSE);
}

/* '$trie_key_gen_unify_nd'(+Key, ?Term): as '$trie_gen_unify_nd'/2 for the
   trie registered under Key.  The retry must reach the trie the same way --
   through the key map -- because X(0) holds the key, not a handle term.  A key
   whose trie was destroyed or cleared reads as absent (trie_destroy_c vacates
   the registration), so a retry after that ends the enumeration. */
static inline trie_handle_t *trie_from_key_i(intmach_t k) {
  if (k < 0 || k >= key_n) return NULL;
  return key_tab[k];
}

static trie_handle_t *trie_from_key(tagged_t t) {
  DEREF(t, t);
  if (!TaggedIsSmall(t)) return NULL;
  return trie_from_key_i(GetSmall(t));
}

static try_node_t *address_nd_trie_key_gen_unify = NULL;

CBOOL__PROTO(nd_trie_key_gen_unify_c) {
  trie_handle_t *h = trie_from_key(X(0));
  tagged_t c, d;
  DEREF(c, X(3)); DEREF(d, X(4));
  intmach_t i = GetSmall(c) + 1, lim = GetSmall(d);
  if (h == NULL || i >= lim || i >= h->n_entries) {
    CVOID__CALL(pop_choicept);
    CBOOL__FAIL;
  }
  w->choice->x[3] = MakeSmall(i);
  CBOOL__LASTCALL(tgu_yield, h, i, 1, 5, TRUE);
}

CBOOL__PROTO(trie_key_gen_unify_nd_c) {
  trie_handle_t *h = trie_from_key(X(0));
  if (h == NULL || h->n_entries == 0) CBOOL__FAIL;
  if (address_nd_trie_key_gen_unify == NULL)
    address_nd_trie_key_gen_unify = def_retry_c(nd_trie_key_gen_unify_c, 5);
  X(3) = MakeSmall(0);
  X(4) = MakeSmall(h->n_entries);          /* SNAPSHOT, as trie_gen_nd does */
  CVOID__CALL(push_choicept, address_nd_trie_key_gen_unify);
  CBOOL__LASTCALL(tgu_yield, h, 0, 1, 5, FALSE);
}

/* --------------------------------------------------------------------------- */
/* The call's skeleton, from the walk that finds or creates its entry */

/* A variant-tabling scheduler stores an answer as the bindings of the call's
   distinct variables, its substitution factor (Ramakrishnan et al., JLP
   1999), which are exactly what put_trie and find_trie number as they walk.
   So the walk hands them back, as ret(V1..Vn) over the caller's own variable
   cells (binding them binds the call), or the atom ret for a ground call.
   Attributed variables are only counted: a caller seeing a non-zero count
   keeps whole-answer storage.
   Heap discipline: the captured cells are plain copies, stale after a
   collection, and reserving before the restore is unsafe (the walk leaves
   marked cells holding trie sentinels).  So walk, restore and capture, then
   build; if the heap is short, grow and walk again. */

#define TKS_SMALL 16

static CFUN__PROTO(ts_walk_skel, TrNode, trie_store_t *st, TrNode node,
                   tagged_t term, bool_t insert, tagged_t *skel,
                   intmach_t *nattrs, intmach_t nlive) {
  tagged_t small[TKS_SMALL];
 again: ;
  struct trie_scratch *ts = trie_ts(w);
  ts->args.base = ts->args.cur = ts->term.buf;
  ts->vars.base = ts->vars.cur = ts->term.buf + ts->term.size - 1;
  GAPEND_HI(ts->attrs, ts->attr);

  TrNode leaf = insert ? trie_put(st, ts, node, term)
                       : trie_find(ts, node, term);

  intmach_t size = (ts->vars.base - ts->vars.cur) / 2;
  intmach_t na   = (ts->attrs.base - ts->attrs.cur) / 2;
  tagged_t *cap  = (size <= TKS_SMALL) ? small
                                       : checkalloc_ARRAY(tagged_t, size);

  /* restore the marked cells, capturing each variable on the way out --
     leaf->root order, so fill the vector backwards (put_trie_entry's idiom) */
  intmach_t i = size - 1;
  while (STACK_NOT_EMPTY(ts->vars.cur++, ts->vars.base)) {
    POP_DOWN(ts->vars.cur);
    *TaggedToPointer(*ts->vars.cur) = *ts->vars.cur;
    cap[i--] = *ts->vars.cur;
  }
  while (STACK_NOT_EMPTY(ts->attrs.cur++, ts->attrs.base)) {
    POP_DOWN(ts->attrs.cur);
    *TaggedToPointer(*ts->attrs.cur) = *ts->attrs.cur;
  }

  *nattrs = na;
  if (size == 0) { *skel = atom_ret; return leaf; }   /* ground call */

  if (HeapCharAvailable(w->heap_top) <
      (size + 1) * (intmach_t)sizeof(tagged_t) + CONTPAD) {
    if (cap != small) checkdealloc_ARRAY(tagged_t, size, cap);
    /* May collect and move the term, voiding the copies: walk again.  nlive,
       not a constant: a collection preserves only X(0..nlive-1), and the
       callers' arities differ (trie_key_skel_enter/6 has six). */
    TEST_HEAP_OVERFLOW(w->heap_top,
                       (size + 1) * (intmach_t)sizeof(tagged_t) + CONTPAD,
                       nlive);
    goto again;
  }
  { tagged_t *hp = w->heap_top;
    hp[0] = SetArity(atom_ret, size);
    for (i = 0; i < size; i++) hp[i + 1] = cap[i];
    w->heap_top = hp + size + 1;
    *skel = Tagp(STR, hp);
  }
  if (cap != small) checkdealloc_ARRAY(tagged_t, size, cap);
  return leaf;
}

/* Retry addresses of eng_tabledcc.h's enumerators, NULL unless it is compiled
   in.  ts_invalidate_choicepoints clears a choicepoint parked on either when
   its trie is destroyed, so they are defined here, before it. */
static try_node_t *address_nd_trie_key_feed = NULL;
static try_node_t *address_nd_trie_key_answers = NULL;

/* trie_key_sf(+Key, +Skel): this trie's entries are the values of Skel's
   arguments, in native tabling's answer format (N nodes, no head token).
   Called once per plain table, before any answer.  Arity 0 is refused: a
   zero-length path would make the answer the root, which the handle uses. */
CBOOL__PROTO(trie_key_sf_c) {
  trie_handle_t *h = trie_from_key(X(0));
  if (h == NULL) CBOOL__FAIL;
  tagged_t sk; DEREF(sk, X(1));
  if (!TaggedIsSTR(sk)) CBOOL__FAIL;
  tagged_t f = TaggedToHeadfunctor(sk);
  intmach_t n = (intmach_t)Arity(f);
  if (n < 1) CBOOL__FAIL;
  /* the format is fixed once */
  if (h->n_entries != 0 || h->sf_arity >= 0) CBOOL__FAIL;
  h->sf_cells = ts_in_tab_store(h) ? ts_arena_arr(n * sizeof(tagged_t))
                                   : checkalloc_ARRAY(tagged_t, n);
  h->sf_func = f;
  h->sf_arity = n;
  CBOOL__PROCEED;
}

/* 'trie_key_skel_lookup'(+Key, +Term, -Value, -Skel, -NAttrs) */
CBOOL__PROTO(trie_key_skel_lookup_c) {
  ts_ensure_init();                /* atom_ret */
  trie_handle_t *h = trie_from_key(X(0));
  if (h == NULL) CBOOL__FAIL;
  DEREF(X(1), X(1));
  tagged_t skel; intmach_t na;
  TrNode kleaf = ts_walk_skel(w, h->st, h->keys, X(1), FALSE, &skel, &na, 5);
  if (kleaf == NULL) CBOOL__FAIL;                  /* absent */
  TrNode vleaf = TrNode_child(kleaf);
  if (vleaf == NULL) CBOOL__FAIL;                  /* defensive */
  CBOOL__UNIFY(X(3), skel);
  CBOOL__UNIFY(X(4), MakeSmall(na));
  CBOOL__LASTCALL(ts_unify_leaf, 2, vleaf, 5);
}

/* trie_key_skel_enter(+Key, +Goal, -Id, -Skel, -NAttrs, -IsNew): one walk of
   the subgoal trie that finds or creates the entry (the insert walk tells
   whether the variant was there, as in native's tabled_call_c), numbering a
   new entry and creating the store on demand.  An existing entry's Id is read
   off the value leaf, not through trie_get_term, whose ENSURE_HEAP_CELLS
   (arity 0) could move `skel', live only in a C local (as in
   trie_key_ready_c). */
CBOOL__PROTO(trie_key_skel_enter_c) {
  ts_ensure_init();                /* atom_ret */
  tagged_t a; DEREF(a, X(0));
  if (!TaggedIsSmall(a)) CBOOL__FAIL;
  intmach_t k = GetSmall(a);
  if (k < 0) CBOOL__FAIL;
  trie_handle_t *h = trie_from_key(a);   /* takes the TAGGED key, not k */
  if (h == NULL) {                 /* first table since abolish_tables/0 */
    h = ts_alloc_handle(&ts_tab_store);
    ts_key_register(k, h);
  }
  DEREF(X(1), X(1));
  tagged_t skel; intmach_t na;
  TrNode kleaf = ts_walk_skel(w, h->st, h->keys, X(1), TRUE, &skel, &na, 6);
  if (kleaf == NULL) CBOOL__FAIL;
  TrNode vleaf = TrNode_child(kleaf);
  tagged_t id; intmach_t isnew;
  if (vleaf != NULL) {                              /* variant already tabled */
    /* not a one-cell value */
    if (TrNode_parent(vleaf) != h->vals) CBOOL__FAIL;
    DEREF(id, TrNode_entry(vleaf));
    if (!TaggedIsSmall(id)) CBOOL__FAIL;
    isnew = 0;
  } else {
    id = MakeSmall(h->n_entries + 1);
    TrNode_child(kleaf) = trie_put_term(w, h->st, h->vals, id);
    trie_entries_append(h, kleaf);
    isnew = 1;
  }
  CBOOL__UNIFY(X(2), id);
  CBOOL__UNIFY(X(3), skel);
  CBOOL__UNIFY(X(4), MakeSmall(na));
  CBOOL__LASTUNIFY(X(5), MakeSmall(isnew));
}

/* 'trie_key_skel_insert'(+Key, +Term, +Value, -Skel, -NAttrs) */
CBOOL__PROTO(trie_key_skel_insert_c) {
  ts_ensure_init();                /* atom_ret */
  trie_handle_t *h = trie_from_key(X(0));
  if (h == NULL) CBOOL__FAIL;
  DEREF(X(1), X(1));
  tagged_t skel; intmach_t na;
  TrNode kleaf = ts_walk_skel(w, h->st, h->keys, X(1), TRUE, &skel, &na, 5);
  intmach_t isnew = (TrNode_child(kleaf) == NULL) ? 1 : 0;
  DEREF(X(2), X(2));
  TrNode_child(kleaf) = trie_put_term(w, h->st, h->vals, X(2));
  if (isnew) trie_entries_append(h, kleaf);
  CBOOL__UNIFY(X(3), skel);
  CBOOL__LASTUNIFY(X(4), MakeSmall(na));
}

/* '$trie_key_lookup'(+Key, +Term, -Value) and '$trie_key_insert'(+Key,
   +Term, +Value): trie_lookup_c and trie_put_c through the client-key map */
CBOOL__PROTO(trie_key_lookup_c) {
  trie_handle_t *h = trie_from_key(X(0));
  if (h == NULL) CBOOL__FAIL;
  DEREF(X(1), X(1));
  TrNode kleaf = trie_find_term(w, h->keys, X(1));  /* non-mutating */
  if (kleaf == NULL) CBOOL__FAIL;                  /* absent */
  TrNode vleaf = TrNode_child(kleaf);
  if (vleaf == NULL) CBOOL__FAIL;                  /* defensive */
  CBOOL__LASTCALL(ts_unify_leaf, 2, vleaf, 3);
}

CBOOL__PROTO(trie_key_insert_c) {
  trie_handle_t *h = trie_from_key(X(0));
  if (h == NULL) CBOOL__FAIL;
  DEREF(X(1), X(1));
  TrNode kleaf = trie_put_term(w, h->st, h->keys, X(1));
  intmach_t isnew = (TrNode_child(kleaf) == NULL) ? 1 : 0;
  DEREF(X(2), X(2));
  TrNode_child(kleaf) = trie_put_term(w, h->st, h->vals, X(2));
  if (isnew) trie_entries_append(h, kleaf);
  CBOOL__PROCEED;
}

/* '$trie_key_count'(+Key, -N): trie_count_c through the client-key map. */
CBOOL__PROTO(trie_key_count_c) {
  trie_handle_t *h = trie_from_key(X(0));
  if (h == NULL) CBOOL__FAIL;
  CBOOL__LASTUNIFY(X(1), MakeSmall(h->n_entries));
}

/* Clear every live enumeration choicepoint that holds the raw pointer of
   ONLY or, when ONLY is NULL, of any trie trie_key_destroy_all_c destroys, so
   that its next retry reads NULL and ends.  Only the answer enumeration and
   the consumer feed keep the pointer (native keeps its l_ans the same way);
   the others name their trie by term or key and check it on every retry. */
static CVOID__PROTO(ts_invalidate_choicepoints, trie_handle_t *only) {
  if (address_nd_trie_key_answers == NULL &&
      address_nd_trie_key_feed == NULL) return;
  for (choice_t *b = w->choice; b != InitialChoice; b = ChoiceCont(b)) {
    intmach_t reg;
    if (b->next_alt == address_nd_trie_key_answers) reg = 2;
    else if (b->next_alt == address_nd_trie_key_feed) reg = 0;
    else continue;
    trie_handle_t *h = TermToPointerOrNull(trie_handle_t, b->x[reg]);
    if (h == NULL) continue;
    if (only != NULL ? h == only : (h->st == &ts_tab_store || h->key >= 0))
      b->x[reg] = PointerToTermOrZero(NULL);
  }
}

/* '$trie_key_destroy_all': destroy every registered trie and drop the map */
CBOOL__PROTO(trie_key_destroy_all_c) {
  CVOID__CALL(ts_invalidate_choicepoints, NULL);
  /* A program's own tries registered under a key die node by node */
  for (intmach_t i = 0; i < key_n; i++)
    if (key_tab[i] != NULL && key_tab[i]->st != &ts_tab_store)
      ts_destroy_handle(key_tab[i]);
  key_n = 0;
  /* Every table trie dies with the arena under it -- registered or not, since
     trie_key_clear/0 can have dropped the registration of one whose nodes still
     live there. */
  if (ts_arena_ready) {
    while (ts_tab_n > 0) ts_release_handle(ts_tab_handles[ts_tab_n - 1]);
    arena_reset(&ts_tab_arena);
    trie_store_init(&ts_tab_store, &ts_tab_arena);
  }
  CBOOL__PROCEED;
}

/* '$trie_gen_nd'(+Trie, -Key, -Value) and '$trie_gen_keys_nd'(+Trie, -Key).
   The key-only form skips rebuilding the value term entirely, which for a
   trie used as a SET (tabling's answer store) is always `true'. */
CBOOL__PROTO(trie_gen_nd_c) {
  CBOOL__LASTCALL(trie_gen_nd, TRUE);
}

CBOOL__PROTO(trie_gen_keys_nd_c) {
  CBOOL__LASTCALL(trie_gen_nd, FALSE);
}

#if defined(USE_ENG_TABLEDCC)
/* the copying tabling store (tab_copy/): last, after everything of this file
   it uses. */
#include <ciao/tab_copy/eng_tabledcc.h>
#endif

#endif /* USE_ENG_TRIE_STORE */
