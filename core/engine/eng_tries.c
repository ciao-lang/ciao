/*
 *  eng_tries.c
 *
 *  Variant-keyed term tries (see eng_tries.h).
 *
 *  See Copyright Notice in ciaoengine.pl
 */

#include <ciao/eng.h>

#if defined(USE_ENG_TRIES)

#include <ciao/eng_terms.h>
#include <ciao/eng_gc.h>
#include <ciao/eng_alloc.h>
#include <ciao/eng_registry.h>
#include <ciao/basiccontrol.h>
#include <ciao/internals.h>
#include <ciao/eng_tries.h>
#include <stdio.h>

/* ','/2, for the TRIE_COMPACT_COMMAS flattening.  One value for every store;
   set by the first trie_store_init. */
static tagged_t functor_comma;

/* like trie_put, with cheap cases for ATM and NUM first */
#define PUT_TRIE_SUB(NODE, TERM) do { \
  tagged_t a__; \
  DEREF(a__, (TERM)); \
  if (TagOf(a__) == ATM || TagOf(a__) == NUM) { \
    (NODE) = trie_node_check_insert(st, (NODE), a__); \
  } else { \
    (NODE) = trie_put(st, ts, (NODE), a__); \
  } \
} while(0)

static int bucket_class(intmach_t num_buckets) {
  int k = 0; intmach_t n = num_buckets;
  while (n > BASE_HASH_BUCKETS && k < N_BUCKET_CLASSES - 1) { n >>= 1; k++; }
  return k;
}
void *trie_alloc_hash_buckets(trie_store_t *st, intmach_t num_buckets) {
  int k = bucket_class(num_buckets);
  void **bkt; intmach_t i;
  if (st->bucket_freelist[k] != NULL) { bkt = st->bucket_freelist[k]; st->bucket_freelist[k] = (void **) bkt[0]; }
  else { TRIE_ALLOC(st, bkt, void **, num_buckets * sizeof(void *)); }
  for (i = 0; i < num_buckets; i++) bkt[i] = NULL;
  return bkt;
}
void trie_free_hash_buckets(trie_store_t *st, void **bkt,
                            intmach_t num_buckets) {
  int k = bucket_class(num_buckets);
  bkt[0] = (void *) st->bucket_freelist[k];
  st->bucket_freelist[k] = bkt;
}
TrHash trie_alloc_hash(trie_store_t *st) {
  TrHash h;
  TRIE_POOL_ALLOC(st, h, TrHash, st->hash_freelist, next, SIZEOF_TR_HASH);
  return h;
}
void trie_free_hash(trie_store_t *st, TrHash h) {   /* st->HASHES is never traversed -> no unlink needed */
  POOL_FREE(h, st->hash_freelist, next);
}

/* The worker's traversal scratch (struct trie_scratch, cached in a local
   ts), allocated on first use: term is a double-ended gap buffer (ends args
   and vars), attr a single-ended one (end attrs).  Both grow on overflow and
   stay at the worker's high-water mark, so term depth is not capped and a
   reconstruction reuses what an insert grew.  HASH_MARK stays
   MkTrieVar(TERM_STACK_SIZE), which no variable entry takes. */
CFUN__PROTO(trie_ts, struct trie_scratch *) {
  struct trie_scratch *ts = (struct trie_scratch *) w->misc->trie_scratch;
  if (ts == NULL) {
    ts = (struct trie_scratch *) checkalloc(sizeof(struct trie_scratch));
    GAPBUF_ALLOC(ts->term, TERM_STACK_SIZE);
    GAPBUF_ALLOC(ts->attr, ATTR_STACK_SIZE);
    w->misc->trie_scratch = (void *) ts;
  }
  return ts;
}

/* PUSH overflow (insert side): double the region, rebasing its ends (gapbuf_grow sets the new size). */
void trie_grow_scratch(struct trie_scratch *ts, tagged_t *ovf) {
  if (ovf == ts->attrs.cur) {                    /* ATTR (single-ended) */
    if (ts->attrs.base == ts->attr.buf)          /* low-anchored (idle) */
      gapbuf_grow(&ts->attr, ts->attr.size * 2, &ts->attrs, NULL);
    else                                         /* high-anchored (active) */
      gapbuf_grow(&ts->attr, ts->attr.size * 2, NULL, &ts->attrs);
  } else {                                       /* TERM (double-ended) */
    if (ts->args.base < ts->vars.base)           /* args low, vars high */
      gapbuf_grow(&ts->term, ts->term.size * 2, &ts->args, &ts->vars);
    else                                         /* vars low, args high */
      gapbuf_grow(&ts->term, ts->term.size * 2, &ts->vars, &ts->args);
  }
}

/* Reconstruction (trie_get: vars low and densely indexed, args high) needs
   the region to hold var index `index'; normally the answer's insert has
   grown it already.  Only the valid vars [0..max_index] and the args move.
   The caller recomputes vars.cur. */
void trie_grow_term_to(struct trie_scratch *ts, intmach_t index) {
  intmach_t used_hi = ts->args.base - ts->args.cur;      /* args (high) in use */
  intmach_t nsz = ts->term.size;
  while (nsz <= index + used_hi + 1) nsz *= 2;                   /* fit dense vars [0..index] + args */
  tagged_t *dst = (tagged_t *) checkalloc(nsz * sizeof(tagged_t));
  { intmach_t i; for (i = 0; i <= ts->max_index; i++) dst[i] = ts->vars.base[i]; }   /* valid vars */
  { intmach_t i; for (i = 0; i < used_hi; i++) dst[nsz-1-i] = ts->args.base[-i]; }   /* args (high) */
  checkdealloc((char *) ts->term.buf, ts->term.size * sizeof(tagged_t));
  ts->term.buf = dst; ts->term.size = nsz;
  ts->vars.base = dst;
  ts->args.base = dst + nsz - 1;
  ts->args.cur = ts->args.base - used_hi;
}

/* One level's lookup: the child of `parent' whose entry is `t', or NULL,
   shared by insert and find.  On a hit (a call to an existing table, a
   duplicate answer) it is all an insert walk does, so it is forced inline and
   the creating half is kept out of line (trie_node_insert_miss). */
static C_AINLINE TrNode trie_node_lookup(TrNode parent, tagged_t t) {
  TrNode child = TrNode_child(parent);
  if (child == NULL) return NULL;
  if (! IS_TRIE_HASH(child)) {
    do { if (TrNode_entry(child) == t) return child; child = TrNode_next(child); } while (child);
    return NULL;
  } else {
    TrHash hash = (TrHash) child;
    TrNode *bucket = TrHash_bucket(hash, HASH_TERM(t, TrHash_seed(hash)));
    child = *bucket;
    while (child) { if (TrNode_entry(child) == t) return child; child = TrNode_next(child); }
    return NULL;
  }
}

/* The creating half, reached when trie_node_lookup missed: the scans below
   find no match and only count the level for its growth test. */
static C_NOINLINE TrNode trie_node_insert_miss(trie_store_t *st, TrNode parent,
                                               tagged_t t) {
  TrNode child;

  child = TrNode_child(parent);
  if (child == NULL) 
    {
      new_trie_node(st, child, t, parent, NULL, NULL, NULL);
      TrNode_child(parent) = child;
      return child;
    } else if (! IS_TRIE_HASH(child))
      {
        intmach_t count = 0;
        do
          {
            if (TrNode_entry(child) == t) { return child; }
            count++;
            child = TrNode_next(child);
          }
        while (child);
        new_trie_node(st, child, t, parent, NULL, TrNode_child(parent), NULL);
        if (++count > MAX_NODES_PER_TRIE_LEVEL)
          {
            // alloc a new trie hash
            TrHash hash;
            TrNode chain, next, *bucket;
            new_trie_hash(st, hash, count);
            chain = child;
            do 
              {
                bucket = TrHash_bucket(hash, HASH_TERM(TrNode_entry(chain), 
                                                       BASE_HASH_BUCKETS - 1));
                next = TrNode_next(chain);
                TrNode_next(chain) = *bucket;
                *bucket = chain;
                chain = next;
              } 
            while (chain);
            TrNode_child(parent) = (TrNode) hash;
          } else 
            {
              TrNode_child(parent) = child;
            }
        return child;
      } else 
        {
          // is trie hash 
          TrHash hash;
          TrNode *bucket;
          intmach_t count;
          hash = (TrHash) child;
          bucket = TrHash_bucket(hash, HASH_TERM(t, TrHash_seed(hash)));
          child = *bucket;
          count = 0;
          while (child)
            {
              if (TrNode_entry(child) == t) { return child; }
              count++;
              child = TrNode_next(child);
            }
          while (child);
          TrHash_num_nodes(hash)++;
          new_trie_node(st, child, t, parent, NULL, *bucket,
                        AS_TR_NODE_NEXT(bucket));
          *bucket = child;
          if (count > MAX_NODES_PER_BUCKET &&
              TrHash_num_nodes(hash) > TrHash_num_buckets(hash))
            {
              // expand trie hash
              TrNode chain, next, *first_bucket, *new_bucket;
              intmach_t seed;
              first_bucket = TrHash_buckets(hash);
              bucket = first_bucket + TrHash_num_buckets(hash);
              TrHash_num_buckets(hash) *= 2;
              new_hash_buckets(st, hash, TrHash_num_buckets(hash));
              seed = TrHash_num_buckets(hash) - 1;
              do 
                {
                  if (*--bucket) 
                    {
                      chain = *bucket;
                      do 
                        {
                          new_bucket = TrHash_bucket
                            (hash, HASH_TERM(TrNode_entry(chain), seed));
                          next = TrNode_next(chain);
                          TrNode_next(chain) = *new_bucket;
                          *new_bucket = chain;
                          chain = next;
                        } 
                      while (chain);
                    }
                }
              while (bucket != first_bucket);
              /* the drained OLD array (half the current size) is now free -> recycle it
                 (was leaked until abolish_all) */
              trie_free_hash_buckets(st, (void **)first_bucket, TrHash_num_buckets(hash) / 2);
            }
          return child;
        }
}

TrNode trie_node_check_insert(trie_store_t *st, TrNode parent, tagged_t t) {
  TrNode child = trie_node_lookup(parent, t);
  if (child != NULL) return child;
  return trie_node_insert_miss(st, parent, t);
}

/* -------------------------- */
/*            API             */     
/* -------------------------- */

void trie_store_init(trie_store_t *st, arena_t *arena)
{
  st->arena = arena;
  if (functor_comma == (tagged_t)0) functor_comma = SetArity(GET_ATOM(","), 2);
  st->TRIES = NULL;
  st->HASHES = NULL;
  st->node_freelist = NULL;  /* its nodes lived in the arena abolish just freed */
  { int k; for (k = 0; k < N_BUCKET_CLASSES; k++) st->bucket_freelist[k] = NULL; }
  st->hash_freelist = NULL;  /* hash headers + bucket arrays likewise lived in it */

//  MEMORY_IN_USE = 0;
//  MEMORY_MAX_USED = 0;
//  NODES_IN_USE = 0;
//  NODES_MAX_USED = 0;
//  HASHES_IN_USE = 0;
//  HASHES_MAX_USED = 0;
//  BUCKETS_IN_USE = 0;
//  BUCKETS_MAX_USED = 0;

  return;
}

TrNode trie_open(trie_store_t *st)
{
  TrNode new_node;

  new_trie_node(st, new_node, 0, NULL, NULL, st->TRIES,
                AS_TR_NODE_NEXT(&st->TRIES));
  st->TRIES = new_node;
  return new_node;
}

/* --------------------------------------------------------------------------- */
/* Freeing nodes (library(tries)) */

/* Free a trie's structure to the store's reuse lists: nodes to
   node_freelist, each level's header and bucket array to their size-class
   lists.  The caller first severs cross-trie leaf->child pointers (a key
   leaf's value leaf), or the walk would free the other trie.

   A trie is as deep as its longest term (a list of N elements has more than N
   levels), so the walk is not recursive.  The sibling chains still to be freed
   are linked through the `parent' of their first nodes, which nobody reads any
   more: no memory is needed, whatever the shape of the trie. */

/* Add to CHAINS those of a child level, and return the new CHAINS.  LEVEL is
   either a sibling chain or a TrHash, with a chain per bucket, whose bucket
   array and header are freed here. */
static C_AINLINE TrNode trie_free_push_level(trie_store_t *st, TrNode level,
                                             TrNode chains) {
  if (IS_TRIE_HASH(level)) {
    TrHash hash = (TrHash)level;
    TrNode *bucket = TrHash_buckets(hash);
    intmach_t nb = TrHash_num_buckets(hash);
    intmach_t i;
    for (i = 0; i < nb; i++) {
      TrNode n = bucket[i];
      if (n != NULL) { TrNode_parent(n) = chains; chains = n; }
    }
    trie_free_hash_buckets(st, (void **)bucket, nb);
    trie_free_hash(st, hash);
    return chains;
  } else {
    TrNode_parent(level) = chains;
    return level;
  }
}

/* Free all nodes under a trie root, leaving the root itself (it is linked into
   the global tries list) as a now-empty trie. */
void trie_free_children(trie_store_t *st, TrNode root) {
  TrNode chains = NULL;
  TrNode child = TrNode_child(root);
  if (TRIE_CHILD_IS_LEVEL(child)) chains = trie_free_push_level(st, child, chains);
  TrNode_child(root) = NULL;
  while (chains != NULL) {
    TrNode n = chains;
    chains = TrNode_parent(n);
    while (n != NULL) {
      TrNode next = TrNode_next(n);        /* free_trie_node overwrites it */
      child = TrNode_child(n);
      if (TRIE_CHILD_IS_LEVEL(child)) chains = trie_free_push_level(st, child, chains);
      free_trie_node(st, n);
      n = next;
    }
  }
}

TrNode trie_put(trie_store_t *st, struct trie_scratch *ts, TrNode node, tagged_t entry)
{
  tagged_t t;
  intmach_t i;
  DEREF(t,entry);
 again:
  switch(TagOf(t))
    {
    case STR:
      if (IsTrieVar(t) || IsTrieAttr(t)) { return trie_node_check_insert(st, node, t); }
      /* Boxed number (bignum or float): both are blobs -- STR to a heap region
         [functor][data..][functor] whose functor encodes the word count.  Store
         the whole blob verbatim; trie_get copies it back verbatim (no float
         re-boxing, one BlobInit/BlobEnd tag pair for both).  n = LargeArity+1 =
         functor + data + trailing functor (the generic blob footprint, same as
         the engine's compile_large / make_blob). */
      if (STRIsLarge(t))
        {
          tagged_t *p = TaggedToPointer(t);
          intmach_t n = LargeArity(*p) + 1;
          node = trie_node_check_insert(st, node, BlobInitTag);
          for (i = n - 1; i >= 0; i--)
            node = trie_node_check_insert(st, node, *(p + i));
          return trie_node_check_insert(st, node, BlobEndTag);
        }
#if defined(TRIE_COMPACT_COMMAS)
      /* Flatten a conjunction ','/2 */
      if (TaggedToHeadfunctor(t) == functor_comma) {
        node = trie_node_check_insert(st, node, CommaInitTag);
        do {
          PUT_TRIE_SUB(node, ArgOfTerm(1, t));
          DEREF(t,ArgOfTerm(2, t));
        } while (IsApplTerm(t) && TaggedToHeadfunctor(t) == functor_comma);
        node = trie_put(st, ts, node, t);
        return trie_node_check_insert(st, node, CommaEndTag);
      }
#endif /* TRIE_COMPACT_COMMAS */

      intmach_t i;
      intmach_t ar = ArityOfFunctor(t);
      node = trie_node_check_insert(st, node, *TaggedToPointer(t));
      if (ar == 0) return node;
      for (i = 1; i < ar; i++)
        {
          PUT_TRIE_SUB(node, ArgOfTerm(i, t));
        }
      DEREF(t, ArgOfTerm(ar, t));   /* last argument: iterate, do not recurse */
      goto again;
    case ATM:
      return trie_node_check_insert(st, node, t);
    case NUM:
      return trie_node_check_insert(st, node, t);
    case CVA:
      node = trie_node_check_insert
        (st, node, AttrTrie | ((ts->attrs.base - ts->attrs.cur) << 2));
      *TaggedToPointer(t) = AttrTrie | ((ts->attrs.base - ts->attrs.cur) << 2);
      PUSH_UP(ts->attrs.cur, t, ts->attr.buf);
      PUSH_UP(ts->attrs.cur, ts->attrs.cur, ts->attr.buf);
      return node;
    case HVA:
    case SVA:
    case UBV:
      node = trie_node_check_insert
        (st, node, VarTrie | ((ts->vars.base - ts->vars.cur) << 2));
      *TaggedToPointer(t) = VarTrie | ((ts->vars.base - ts->vars.cur) << 2);
      PUSH_UP(ts->vars.cur, t, ts->args.cur);
      PUSH_UP(ts->vars.cur, ts->vars.cur, ts->args.cur);
      return node;
    case LST:
      node = trie_node_check_insert(st, node, PairInitTag);
      do
        {
          PUT_TRIE_SUB(node, HeadOfTerm(t));
          DEREF(t,TailOfTerm(t));
        } 
      while (IsPairTerm(t));
      node = trie_put(st, ts, node, t);
      return trie_node_check_insert(st, node, PairEndTag);
    default:
      fprintf(stderr, "\nTries module: unknown type tag I\n");
    }
  return node;
}

// CFUN__PROTO(get_trie_answer, struct subs_factor*, struct separation_list *answerG, tagged_t *attr_vars)

/* The length n of the answer path at leaf `node' (leaf->root).  trie_get
   needs at most 4n+64 heap cells to rebuild the answer, about two per node
   (its value and its slot in the parent).  The bound is computed once at
   insertion and stored on l_ans, so that the heap is reserved once before a
   rebuild and no collection happens in the middle of one: ts->term.buf holds
   partial terms and is not a GC root. */
intmach_t trie_path_len(TrNode node) {
  intmach_t n = 0;
  while (TrNode_parent(node)) { n++; node = TrNode_parent(node); }
  return n;
}
intmach_t trie_ncells(TrNode node) {
  return 4 * trie_path_len(node) + 64;
}

/* `stack_mark` is the args DEPTH (ts->args.base - ts->args.cur) at entry, not a raw
   pointer: a PUSH_UP below may grow the scratch, and gapbuf_grow reallocates the
   region and rebases ts->args.{base,cur} -- a saved pointer would then dangle into
   the freed buffer. The depth survives the rebase; recover the pointer on use. */
CFUN__PROTO(trie_get, tagged_t,
            struct trie_scratch *ts, TrNode node, intmach_t stack_mark, TrNode *cur_node) {
  tagged_t t = (tagged_t)0; /* (set by the loop, for a node below the root) */
  while (TrNode_parent(node))
    {
      t = TrNode_entry(node);
//      if (IsTrieAttr(t)) 
//      {
//        int index = TrieVarIndex(t);
//        if (index > ts->max_index) 
//          {
//            int i;
//            ts->vars.cur = ts->vars.base + index + 1;
//            if (ts->vars.cur > ts->args.cur + 1)
//              fprintf(stderr, "\nTries module: ts->term.buf full");
//            for (i = index; i > ts->max_index; i--)
//              ts->vars.base[i] = 0;
//            ts->max_index = index;
//          }
//        if (ts->vars.base[index]) 
//          {
//            t = ts->vars.base[index];
//          } 
//        else 
//          {
//            t = MkVarTerm();
//            *TaggedToPointer(t) = Tagp(CVA,TaggedToPointer(MkVarTerm()));          
//            ts->vars.base[index] = t;
//          }
//        PUSH_UP(ts->args.cur, t, ts->vars.cur);
//      }
//      else if (IsTrieVar(t)) 
      if (IsTrieVar(t))
        {
          intmach_t index = TrieVarIndex(t);
          if (index > ts->max_index)
            {
              intmach_t i;
              ts->vars.cur = &ts->vars.base[index + 1];
              if (ts->vars.cur > ts->args.cur + 1) {
                trie_grow_term_to(ts, index);                    /* grow the region to fit the var index, rebase */
                ts->vars.cur = &ts->vars.base[index + 1]; /* recompute after rebase */
              }
              for (i = index; i > ts->max_index; i--)
                ts->vars.base[i] = 0;
              ts->max_index = index;
            }
          if (ts->vars.base[index]) 
            {
              t = ts->vars.base[index];
            } 
          else 
            {
              LoadHVA(t, Arg->heap_top);
              ts->vars.base[index] = t;
            }
          PUSH_UP(ts->args.cur, t, ts->vars.cur);
        } 
      else if (IsTrieAttr(t))
        {
          intmach_t index = TrieVarIndex(t);
          if (index > ts->max_index_attr)
            {
              intmach_t i;
              ts->attrs.cur = ts->attrs.base + index + 1;
              for (i = index; i > ts->max_index_attr; i--)
                ts->attrs.base[i] = 0;
              ts->max_index_attr = index;
            }
          if (ts->attrs.base[index]) 
            {
              t = ts->attrs.base[index];
            } 
          else 
            {
              LoadHVA(t, Arg->heap_top);
              ts->attrs.base[index] = t;
            }
          PUSH_UP(ts->args.cur, t, ts->vars.cur);
        } 
      else
        {
          DEREF(t,t);
          intmach_t end = 1;
          tagged_t t2;
          tagged_t *stack_aux;
          tagged_t *p;
          switch(t)
            {
            case BlobInitTag:
              break;
            case BlobEndTag:
              /* Rebuild the blob (bignum or float) on the heap verbatim: copy
                 its words leaf->root until BlobInitTag, then tag as STR. */
              {
                tagged_t *h = w->heap_top;
                p = h;
                while (TrNode_entry(node) != BlobInitTag) {
                  node = TrNode_parent(node);
                  *p++ = TrNode_entry(node);
                }
                w->heap_top = p;
                /* Assign `t' as well as pushing: trie_get returns `t' at the
                   root, so a blob that is the whole term would otherwise
                   return the raw BlobEndTag sentinel (a nested blob is set
                   by its enclosing functor's case). */
                t = Tagp(STR, h);
                PUSH_UP(ts->args.cur, t, ts->vars.cur);
              }
              break;
#if defined(TRIE_COMPACT_COMMAS)
            case CommaEndTag:
              node = TrNode_parent(node);
              t = trie_get(Arg, ts, node, ts->args.base - ts->args.cur, &node);
              PUSH_UP(ts->args.cur, t, ts->vars.cur);
              break;
            case CommaInitTag:
              stack_aux = ts->args.base - stack_mark;
              stack_aux--;
              while (STACK_NOT_EMPTY(stack_aux, ts->args.cur)) 
                {
                  {
                    tagged_t *h = Arg->heap_top;
                    HeapPush(h, functor_comma);
                    HeapPush(h, stack_aux[0]);
                    HeapPush(h, stack_aux[1]);
                    Arg->heap_top = h;
                    t = Tagp(STR, h - 3);
                  }
                  *stack_aux = t;
                  stack_aux--;
                }
              ts->args.cur = ts->args.base - stack_mark;
              *cur_node = node;
              return t;
#endif /* TRIE_COMPACT_COMMAS */
            /* Decoder for the flat list format written by trie_put's LST arm. */
            case PairEndTag:
              node = TrNode_parent(node);
              t = trie_get(Arg, ts, node, ts->args.base - ts->args.cur, &node);
              PUSH_UP(ts->args.cur, t, ts->vars.cur);
              break;
            case PairInitTag:
              stack_aux = ts->args.base - stack_mark;
              t = *stack_aux--;
              while (STACK_NOT_EMPTY(stack_aux, ts->args.cur)) 
                {
                  t2 = *stack_aux--;
                  MakeLST(t, t2, t);
                }
              ts->args.cur = ts->args.base - stack_mark;
              *cur_node = node;
              return t;
            default:
              end = 0;
            }
          if (!end)
            {
              intmach_t arity;
              switch(TagOf(t))
                {
                case ATM:
                  arity = Arity(t);
                  if (arity == 0)
                    {
                      PUSH_UP(ts->args.cur, t, ts->vars.cur);
                    }
                  else
                    {
                      {
                        tagged_t *h = Arg->heap_top;
                        intmach_t i;
                        HeapPush(h, t);
                        for (i = 0; i < arity; i++) HeapPush(h, (ts->args.cur + 1)[i]);
                        Arg->heap_top = h;
                        t = Tagp(STR, h - arity - 1);
                      }
                      ts->args.cur += arity;
                      PUSH_UP(ts->args.cur, t, ts->vars.cur);
                    }
                  break;
                case NUM:
                  PUSH_UP(ts->args.cur, t, ts->vars.cur);
                  break;
                default:
                  break;
                }
            } 
        }
      node = TrNode_parent(node);
    }
  *cur_node = node;

  return t;
}

CFUN__PROTO(trie_put_term, TrNode, trie_store_t *st, TrNode node, tagged_t term)
{
  struct trie_scratch *ts = trie_ts(w);
  GAPEND_LO(ts->args, ts->term);
  GAPEND_HI(ts->vars, ts->term);
  GAPEND_HI(ts->attrs, ts->attr);

  node = trie_put(st, ts, node, term);

  while (STACK_NOT_EMPTY(ts->vars.cur++, ts->vars.base)) 
    {
      POP_DOWN(ts->vars.cur);
      *TaggedToPointer(*ts->vars.cur) = *ts->vars.cur;
    }

  while (STACK_NOT_EMPTY(ts->attrs.cur++, ts->attrs.base)) 
    {
      POP_DOWN(ts->attrs.cur);
      *TaggedToPointer(*ts->attrs.cur) = *ts->attrs.cur;
    }

  return node;
}

/* --------------------------------------------------------------------------- */
/* Non-mutating find (library(tries)) */

/* Walk exactly as trie_put but never create nodes: the leaf iff the term's
   whole token path is present, else NULL.  Query-term var/attr cells are
   numbered and restored as in trie_put_term, so find matches insert for
   variant keys. */
TrNode trie_find(struct trie_scratch *ts, TrNode node, tagged_t entry);

/* find-only child lookup: the non-creating half of trie_node_check_insert. */
TrNode trie_node_check_find(TrNode parent, tagged_t t) {
  return trie_node_lookup(parent, t);
}

#define FIND_TRIE_SUB(NODE, TERM) do { \
  tagged_t a__; \
  DEREF(a__, (TERM)); \
  if (TagOf(a__) == ATM || TagOf(a__) == NUM) { (NODE) = trie_node_check_find((NODE), a__); } \
  else { (NODE) = trie_find(ts, (NODE), a__); } \
  if ((NODE) == NULL) return NULL; \
} while(0)

TrNode trie_find(struct trie_scratch *ts, TrNode node, tagged_t entry) {
  tagged_t t;
  intmach_t i;
  DEREF(t, entry);
 again:
  switch (TagOf(t)) {
  case STR:
    if (IsTrieVar(t) || IsTrieAttr(t)) { return trie_node_check_find(node, t); }
    if (STRIsLarge(t)) {
      tagged_t *p = TaggedToPointer(t);
      intmach_t n = LargeArity(*p) + 1;
      node = trie_node_check_find(node, BlobInitTag); if (node == NULL) return NULL;
      for (i = n - 1; i >= 0; i--) { node = trie_node_check_find(node, *(p + i)); if (node == NULL) return NULL; }
      return trie_node_check_find(node, BlobEndTag);
    }
#if defined(TRIE_COMPACT_COMMAS)
    if (TaggedToHeadfunctor(t) == functor_comma) {
      node = trie_node_check_find(node, CommaInitTag); if (node == NULL) return NULL;
      do { FIND_TRIE_SUB(node, ArgOfTerm(1, t)); DEREF(t, ArgOfTerm(2, t)); }
      while (IsApplTerm(t) && TaggedToHeadfunctor(t) == functor_comma);
      node = trie_find(ts, node, t); if (node == NULL) return NULL;
      return trie_node_check_find(node, CommaEndTag);
    }
#endif
    {
      intmach_t ar = ArityOfFunctor(t);
      node = trie_node_check_find(node, *TaggedToPointer(t)); if (node == NULL) return NULL;
      if (ar == 0) return node;
      for (i = 1; i < ar; i++) { FIND_TRIE_SUB(node, ArgOfTerm(i, t)); }
      DEREF(t, ArgOfTerm(ar, t));
      goto again;
    }
  case ATM: return trie_node_check_find(node, t);
  case NUM: return trie_node_check_find(node, t);
  case CVA:
    /* number+push the attr var (restored by trie_find_term), even on a miss */
    node = trie_node_check_find(node, AttrTrie | ((ts->attrs.base - ts->attrs.cur) << 2));
    *TaggedToPointer(t) = AttrTrie | ((ts->attrs.base - ts->attrs.cur) << 2);
    PUSH_UP(ts->attrs.cur, t, ts->attr.buf);
    PUSH_UP(ts->attrs.cur, ts->attrs.cur, ts->attr.buf);
    return node;
  case HVA: case SVA: case UBV:
    node = trie_node_check_find(node, VarTrie | ((ts->vars.base - ts->vars.cur) << 2));
    *TaggedToPointer(t) = VarTrie | ((ts->vars.base - ts->vars.cur) << 2);
    PUSH_UP(ts->vars.cur, t, ts->args.cur);
    PUSH_UP(ts->vars.cur, ts->vars.cur, ts->args.cur);
    return node;
  case LST:
    node = trie_node_check_find(node, PairInitTag); if (node == NULL) return NULL;
    do { FIND_TRIE_SUB(node, HeadOfTerm(t)); DEREF(t, TailOfTerm(t)); } while (IsPairTerm(t));
    node = trie_find(ts, node, t); if (node == NULL) return NULL;
    return trie_node_check_find(node, PairEndTag);
  default:
    fprintf(stderr, "\nTries module: unknown type tag I (find)\n");
  }
  return node;
}

/* trie_find_term: setup + restore mirror trie_put_term (the restore runs even
   on a miss, so the query term's vars are always put back). */
CFUN__PROTO(trie_find_term, TrNode, TrNode node, tagged_t term) {
  struct trie_scratch *ts = trie_ts(w);
  TrNode leaf;
  ts->args.base  = ts->args.cur  = ts->term.buf;
  ts->vars.base  = ts->vars.cur  = ts->term.buf + ts->term.size - 1;
  GAPEND_HI(ts->attrs, ts->attr);
  leaf = trie_find(ts, node, term);
  while (STACK_NOT_EMPTY(ts->vars.cur++, ts->vars.base)) {
    POP_DOWN(ts->vars.cur);
    *TaggedToPointer(*ts->vars.cur) = *ts->vars.cur;
  }
  while (STACK_NOT_EMPTY(ts->attrs.cur++, ts->attrs.base)) {
    POP_DOWN(ts->attrs.cur);
    *TaggedToPointer(*ts->attrs.cur) = *ts->attrs.cur;
  }
  return leaf;
}

CFUN__PROTO(trie_get_term, tagged_t, TrNode node)
{
  return trie_get_term_live(Arg, node, 0);
}

/* As trie_get_term, for a caller that holds terms in X(0..live-1): they
   survive the collection, or the move of the heap, that reserving the room
   may take.  The caller reads them after the call, not before. */
CFUN__PROTO(trie_get_term_live, tagged_t, TrNode node, intmach_t live)
{
  struct trie_scratch *ts = trie_ts(w);
  GAPEND_LO(ts->vars, ts->term);
  GAPEND_HI(ts->args, ts->term);
  GAPEND_LO(ts->attrs, ts->attr);
  ts->max_index = -1;
  ts->max_index_attr = - 1;

  tagged_t term;

  TEST_HEAP_OVERFLOW(w->heap_top,
                     trie_ncells(node)*sizeof(tagged_t) + CONTPAD, live);
  term = trie_get(Arg, ts, node, ts->args.base - ts->args.cur, &node);

  return term;
}

/* --------------------------------------------------------------------------- */
/* Substitution-factor answers */

/* The answer format both clients use: N values on a path, no head token
   (native tabling's trie_answer_meta and trie_get_sf, taking a node, a path
   length and a flatness flag rather than a struct l_ans). */

void trie_answer_meta_(TrNode leaf, intmach_t *plen, bool_t *pflat) {
  TrNode node = leaf;
  intmach_t n = 0;
  bool_t flat = TRUE;
  while (TrNode_parent(node)) {
    if (flat) {                                        /* stop checking once non-flat */
      tagged_t e = TrNode_entry(node);
      if (e == BlobInitTag || e == BlobEndTag ||       /* sentinels first (blob raw words) */
          e == PairInitTag || e == PairEndTag
#if defined(TRIE_COMPACT_COMMAS)
          || e == CommaInitTag || e == CommaEndTag
#endif
          || IsTrieVar(e) || IsTrieAttr(e)) flat = FALSE;
      else { tagged_t t; DEREF(t, e);
             if (!(TagOf(t) == NUM || (TagOf(t) == ATM && Arity(t) == 0))) flat = FALSE; }
    }
    n++;
    node = TrNode_parent(node);
  }
  *plen = n;
  *pflat = flat ? 1 : 0;
}

/* Insert a substitution factor: N values on one node chain, no head token,
   so that every level discriminates (native tabling's PUT_TRIE_SUB loop).
   The caller owns any attribute set-up (ts->attrs is untouched). */
CFUN__PROTO(trie_put_sf, TrNode, trie_store_t *st, TrNode node,
            intmach_t n, tagged_t *vals)
{
  struct trie_scratch *ts = trie_ts(w);
  GAPEND_LO(ts->args, ts->term);
  GAPEND_HI(ts->vars, ts->term);

  for (intmach_t index = 0; index < n; index++)
    {
      PUT_TRIE_SUB(node, vals[index]);
    }

  while (STACK_NOT_EMPTY(ts->vars.cur++, ts->vars.base))
    {
      POP_DOWN(ts->vars.cur);
      *TaggedToPointer(*ts->vars.cur) = *ts->vars.cur;
    }

  return node;
}

CBOOL__PROTO(trie_get_sf, trie_store_t *st, TrNode ans_node,
             intmach_t ans_plen, bool_t ans_flat,
             intmach_t sf_size, tagged_t *sf_vars,
             intmach_t sf_attr_size, tagged_t *sf_attrs) {
  struct trie_scratch *ts = trie_ts(w);
#if defined(TABLING_FLAT_LOAD)
  /* Flat plain tuple: bind sf_vars directly, in one pass -- skip the
     operand-stack round-trip through get_trie, the per-answer heap ensure
     (atoms/nums allocate nothing), and the attr setup (flat => no attrs). */
  if (ans_flat && ans_plen == sf_size && sf_attr_size == 0)
    TRIE_BIND_FLAT_RETURN(ans_node, sf_size, sf_vars);
#endif
  GAPEND_LO(ts->vars, ts->term);
  GAPEND_HI(ts->args, ts->term);
  GAPEND_LO(ts->attrs, ts->attr);
  ts->max_index = -1;
  ts->max_index_attr = sf_attr_size - 1;

  intmach_t i;
  for (i = 0; i < sf_attr_size; i++)
    {
      ts->attrs.base[i] = sf_attrs[i];
    }
  ts->attrs.cur = ts->attrs.base + i;

  ENSURE_HEAP_CELLS(4 * ans_plen + 64);
  { TrNode node = ans_node;
    trie_get(Arg, ts, node, ts->args.base - ts->args.cur, &node);
  }

//  for (i = answerG->not_new_size - 1; i <= ts->max_index; i++)
//    {
//      if ((ts->vars.base[i]) && TaggedIsCVA(*TaggedToPointer(ts->vars.base[i])))
//      {       
//        *TaggedToPointer(ts->vars.base[i]) = ts->vars.base[i];
//        tagged_t id[2];
//        id[0] = MkIntTerm(new_diff_var_space(space));
//        id[1] = ts->vars.base[i];
//        id[0] = MkApplTerm("$separation_id", 2, id);
//        bu2_attach_attribute(Arg,ts->vars.base[i],id[0]);
//      }
//    }

  intmach_t index;
  ts->args.cur++;
  for (index = 0; index < sf_size; index++)
    {
      /* A failure here has already bound part of the destination, so it must
         reach the WAM as a failure (the caller fails, and backtracking undoes
         the bindings): consuming the answer would run on a half-unified
         state. */
      if (!cunify(Arg, sf_vars[index], *ts->args.cur++)) CBOOL__FAIL;
    }
  CBOOL__PROCEED;
}

#endif /* USE_ENG_TRIES */
