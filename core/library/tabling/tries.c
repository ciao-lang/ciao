#if defined(TABLING)
struct trie_scratch;
static TrNode put_trie(struct trie_scratch *ts, TrNode node, tagged_t entry);

/* like put_trie, with cheap cases for ATM and NUM first */
#define PUT_TRIE_SUB(NODE, TERM) do { \
  tagged_t a__; \
  DEREF(a__, (TERM)); \
  if (TagOf(a__) == ATM || TagOf(a__) == NUM) { \
    (NODE) = trie_node_check_insert((NODE), a__); \
  } else { \
    (NODE) = put_trie(ts, (NODE), a__); \
  } \
} while(0)

static CFUN__PROTO(get_trie, tagged_t,
                   struct trie_scratch *ts, TrNode node, intmach_t stack_mark, TrNode *cur_node);
//static void free_child_nodes(TrNode node);
//static void traverse_trie_usage(TrNode node, int depth);

/* -------------------------- */
/*       Local Variables      */
/* -------------------------- */

//static struct global_trie_stats GLOBAL_STATS;
//static struct local_trie_stats LOCAL_STATS;
TrNode TRIES;
TrHash HASHES;
/* Reuse list for freed TrNode */
TrNode trie_node_freelist = NULL;

/* Reuse lists, per size-class, for trie HASH structures */
/* Per-size-class reuse list for TrHash.
   A hash level is a header (fixed SIZEOF_TR_HASH) plus a bucket array
   of BASE_HASH_BUCKETS<<k slots, both arena-allocated (so cannot go
   back to the bump arena). Recycle the header on one free list, the
   bucket array on a per-k free list (linked through its own slot 0);
   also recycles the OLD array a hash resize abandons.  All hold arena
   memory -> reset by init_tries_module when abolish_all wipes the
   arena.  HASHES (the header list) is never walked, so no unlink is
   needed. */
#define N_BUCKET_CLASSES 24
static void **bucket_freelist[N_BUCKET_CLASSES];
static TrHash trie_hash_freelist = NULL;

static int bucket_class(intmach_t num_buckets) {
  int k = 0; intmach_t n = num_buckets;
  while (n > BASE_HASH_BUCKETS && k < N_BUCKET_CLASSES - 1) { n >>= 1; k++; }
  return k;
}
void *alloc_hash_buckets(intmach_t num_buckets) {
  int k = bucket_class(num_buckets);
  void **bkt; intmach_t i;
  if (bucket_freelist[k] != NULL) { bkt = bucket_freelist[k]; bucket_freelist[k] = (void **) bkt[0]; }
  else { ALLOC_GLOBAL_TABLE(bkt, void **, num_buckets * sizeof(void *)); }
  for (i = 0; i < num_buckets; i++) bkt[i] = NULL;
  return bkt;
}
void free_hash_buckets(void **bkt, intmach_t num_buckets) {
  int k = bucket_class(num_buckets);
  bkt[0] = (void *) bucket_freelist[k];
  bucket_freelist[k] = bkt;
}
TrHash alloc_trie_hash(void) {
  TrHash h;
  TAB_POOL_ALLOC(h, TrHash, trie_hash_freelist, next, SIZEOF_TR_HASH);
  return h;
}
void free_trie_hash(TrHash h) {   /* HASHES is never traversed -> no unlink needed */
  TAB_POOL_FREE(h, trie_hash_freelist, next);
}

/* Per-worker term-traversal scratch for find_trie/put_trie (numbervars-style), in a
   `struct trie_scratch` off w->misc (cached in a local `ts`):
    - `term` is a double-ended gap buffer (ends `args` / `vars`)
    - `attr` a single-ended one (end `attrs`)

   Both grow on overflow and are retained at the worker's high-water
   mark, so a reconstruction reuses what an insert grew -- no hard cap
   on term depth. HASH_MARK stays MkTrieVar(TERM_STACK_SIZE): a tagged
   sentinel var entries (0xE... tag) never hit.
 */
#include <ciao/mem_gapbuf.h>
struct trie_scratch {
  gapbuf_t term;          /* the double-ended term region */
  gapend_t args, vars;    /*   its two ends                */
  gapbuf_t attr;          /* the single-ended attr region  */
  gapend_t attrs;         /*   its one end                 */
  intmach_t max_index, max_index_attr;
};

/* Fetch the worker's scratch, lazily allocating it on first use. */
static CFUN__PROTO(trie_ts, struct trie_scratch *) {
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
static void grow_scratch(struct trie_scratch *ts, tagged_t *ovf) {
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

/* Reconstruction (get_trie, orientation B: vars low + dense-indexed, args high) needs the region
   to hold var index `index`.  In practice it already does (the answer's insert grew it), but grow
   it here to stay uncapped: only the VALID dense vars [0..max_index] and the args are moved (not
   [0..index], which is not written yet). Caller recomputes vars.cur afterwards. */
static void grow_term_to(struct trie_scratch *ts, intmach_t index) {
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


#if defined(TABLING_SUBSUMPTIVE)
/* Structural call subsumption is missing.
 *
 * Required implementation:
 *   - separate subsumptive call lookup; do not relax the entry equality test
 *   - at hashed levels, search trie-var alternatives beyond HASH_TERM(t)
 *   - maintain trie-var -> query-subterm bindings
 *   - classify result: variant producer / proper subsumer / new producer
 *   - for proper subsumers, build answer template and subsumed-consumer state
 *
 * TCLP is separate:
 *   - constraint subsumption after variant indexing
 *   - lookup_trie()/put_trie_entry(): structural variant key
 *   - lookup_attr_call_c()/new_answer_attr_c(): solver entailment on stores
 *     (TPLP Mod TCLP)
 */
#error "not implemented"
#endif

static inline
TrNode trie_node_check_insert(TrNode parent, tagged_t t) {
  TrNode child;

  child = TrNode_child(parent);
  if (child == NULL) 
    {
      new_trie_node(child, t, parent, NULL, NULL, NULL);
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
        new_trie_node(child, t, parent, NULL, TrNode_child(parent), NULL);
        if (++count > MAX_NODES_PER_TRIE_LEVEL)
          {
            // alloc a new trie hash
            TrHash hash;
            TrNode chain, next, *bucket;
            new_trie_hash(hash, count);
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
          new_trie_node(child, t, parent, NULL, *bucket,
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
              new_hash_buckets(hash, TrHash_num_buckets(hash)); 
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
              free_hash_buckets((void **)first_bucket, TrHash_num_buckets(hash) / 2);
            }
          return child;
        }
}

/* -------------------------- */
/*            API             */     
/* -------------------------- */

void init_tries_module(void) 
{
  TRIES = NULL;
  HASHES = NULL;
  trie_node_freelist = NULL;  /* its nodes lived in the arena abolish just freed */
  { int k; for (k = 0; k < N_BUCKET_CLASSES; k++) bucket_freelist[k] = NULL; }
  trie_hash_freelist = NULL;  /* hash headers + bucket arrays likewise lived in it */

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


TrNode open_trie(void) 
{
  TrNode new_node;

  new_trie_node(new_node, 0, NULL, NULL, TRIES, AS_TR_NODE_NEXT(&TRIES));
  TRIES = new_node;
  return new_node;
}

/* --- Node freeing (library(tries) support) -------------------------------------
   Free a trie's structure to the reuse free lists:

    - fixed-size nodes to trie_node_freelist (free_trie_node)
    - each level's TrHash header + bucket array to their size-class
      free lists (free_trie_hash / free_hash_buckets).

   The caller must first sever any cross-trie leaf->child pointers
   (e.g. key-leaf -> value-leaf), or the walk descends into and frees
   another trie. */

/* Free every node at and below a child level:
    - `x' is either a sibling-list head or a TrHash (its buckets hold sibling-list heads).
    - next is read before the node is freed, since free_trie_node
      overwrites it.
*/
static void free_trie_level(TrNode x) {
  if (IS_TRIE_HASH(x)) {
    TrHash hash = (TrHash)x;
    TrNode *bucket = TrHash_buckets(hash);
    intmach_t nb = TrHash_num_buckets(hash);
    intmach_t i;
    for (i = 0; i < nb; i++) {
      TrNode n = bucket[i];
      while (n != NULL) {
        TrNode next = TrNode_next(n);
        if (TrNode_child(n) != NULL) free_trie_level(TrNode_child(n));
        free_trie_node(n);
        n = next;
      }
    }
    free_hash_buckets((void **)bucket, nb);   /* recycle bucket array + header (was arena-leaked) */
    free_trie_hash(hash);
  } else {
    TrNode n = x;
    while (n != NULL) {
      TrNode next = TrNode_next(n);
      if (TrNode_child(n) != NULL) free_trie_level(TrNode_child(n));
      free_trie_node(n);
      n = next;
    }
  }
}

/* Free all nodes under a trie root, leaving the root itself (it is linked into
   the global tries list) as a now-empty trie. */
void free_trie_children(TrNode root) {
  TrNode child = TrNode_child(root);
  if (child != NULL) {
    free_trie_level(child);
    TrNode_child(root) = NULL;
  }
}

CFUN__PROTO(put_trie_entry, TrNode, TrNode node, tagged_t entry, struct sf* sf)
{
  struct trie_scratch *ts = trie_ts(w);
  GAPEND_LO(ts->args, ts->term);
  GAPEND_HI(ts->vars, ts->term);
  GAPEND_HI(ts->attrs, ts->attr);

  //  printf("Enter put_trie_entry\n");
  node = put_trie(ts, node, entry);

  //I cannot use stacks here because a consumer can read
  //all its answers (from a complete generator) and this not
  //chronological

  /* TODO: add a macro next to checkalloc_sf; use flexible like choice points (JFMC) */
  sf->size = (ts->vars.base - ts->vars.cur) / 2;
  sf->attr_size = (ts->attrs.base - ts->attrs.cur) / 2;
  {
    intmach_t total__ = sf->size + sf->attr_size;
    tagged_t *blk__ = total__ ?
      (tagged_t*) checkalloc(total__ * sizeof(tagged_t)) : NULL;
    sf->vars  = blk__;
    sf->attrs = blk__ ? blk__ + sf->size : NULL;
  }
 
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

//struct separation_list* put_trie_answer(TrNode node, struct subs_factor* answer)
//{
//  GAPEND_LO(ts->args, ts->term);
//  GAPEND_HI(ts->vars, ts->term);
//  int attr_size = answer->attr_size;
//  int *new_attr = (int*) malloc (attr_size * sizeof(int));
//
//  int index;
//
//  //FROM index = 1 because attr_vars[0] is the dummy variable for different constraints.
//  for (index = 1; index < attr_size; index++)
//    {
//      tagged_t t = answer->attr_vars[index];
//      *TaggedToPointer(t) = AttrTrie | ((ts->vars.base - ts->vars.cur) << 2);
//      PUSH_UP(ts->vars.cur, t, ts->args.cur);
//      PUSH_UP(ts->vars.cur, ts->vars.cur, ts->args.cur);
//    }
//
//  for (index = 0; index < answer->size; index++)
//    node = put_trie(ts, node, answer->vars[index],&attr_size);
//
//  //Recovering original values
//  int index_attr = attr_size - 1;
//  while (STACK_NOT_EMPTY(ts->vars.cur++, ts->vars.base)) 
//    {
//      POP_DOWN(ts->vars.cur);
//      *TaggedToPointer(*ts->vars.cur) = *ts->vars.cur;
//      if (TaggedIsCVA(*ts->vars.cur))
//      {
//        tagged_t attr = fu1_get_attribute(NULL,*ts->vars.cur);
//        DEREF(attr,ArgOfTerm(1, attr));
//        new_attr[index_attr--] = IntOfTerm(attr);
//      }
//    }
//  new_attr[0] = 0;
//
//  struct separation_list *separation_list = (struct separation_list*) node->child;
//  separation_list = (struct separation_list*) get_more_general_answer_c(separation_list,attr_size,new_attr);
//
//  if (separation_list == NULL)
//    {
//      separation_list = (struct separation_list*) malloc (sizeof(struct separation_list));
//      INIT_SEPARATION_LIST(separation_list,NULL,node,answer->attr_size,attr_size,new_attr);
//
//      //Cancelling entailed answers
////      CANCELLING_ENTAILED_ANSWERS(separation_list);
//      return separation_list;
//    }
//  free(new_attr);
//  return NULL;
//}

CFUN__PROTO(put_trie_answer, TrNode, TrNode node, struct sf* ans, struct attrs* new_attrs)
{
  struct trie_scratch *ts = trie_ts(w);
  GAPEND_LO(ts->args, ts->term);
  GAPEND_HI(ts->vars, ts->term);
  GAPEND_HI(ts->attrs, ts->attr);


  intmach_t index;
  tagged_t t;
  for (index = 0; index < ans->attr_size; index++)
    {
      t = ans->attrs[index];
      DEREF(t,t);
#if defined(DEBUG_ALL)
      /* printf("\nT = %lx value %lx\n",t,*TaggedToPointer(t)); */
      /* attr = fu1_get_attribute(NULL,t); */
      /* DEREF(attr,ArgOfTerm(1, attr)); */
      /* printf("\nIN put_trie_answer %lx = %li\n",t,IntOfTerm(attr)); */
#endif
      if (TagOf(t) == CVA)
        *TaggedToPointer(t) = AttrTrie | ((ts->attrs.base - ts->attrs.cur) << 2);
      PUSH_UP(ts->attrs.cur, t, ts->attr.buf);
      PUSH_UP(ts->attrs.cur, ts->attrs.cur, ts->attr.buf);
    }

  for (index = 0; index < ans->size; index++)
    {
      PUT_TRIE_SUB(node, ans->vars[index]);
    }

  while (STACK_NOT_EMPTY(ts->vars.cur++, ts->vars.base)) 
    {
      POP_DOWN(ts->vars.cur);
      *TaggedToPointer(*ts->vars.cur) = *ts->vars.cur;
    }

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
#if defined(DEBUG_ALL)
      /* tagged_t term; */
      /* DEREF(term,*ts->attrs.cur); */
      /* printf("\nTRIES 2 %lx %lx\n",term,*ts->attrs.cur); */
      /* attr = fu1_get_attribute(NULL,new_attrs->attrs[index+1]); */
      /* DEREF(attr,ArgOfTerm(1, attr)); */
      /* printf("\nOUT %d put_trie_answer %lx = %li\n", */
      /*             index+1,new_attrs->attrs[index+1],IntOfTerm(attr)); */
#endif
    }

  return node;
//  new_attr[0] = 0;

//  struct separation_list *separation_list = (struct separation_list*) node->child;
//  separation_list = (struct separation_list*) get_more_general_answer_c(separation_list,attr_size,new_attr);
//
//  if (separation_list == NULL)
//    {
//      separation_list = (struct separation_list*) malloc (sizeof(struct separation_list));
//      INIT_SEPARATION_LIST(separation_list,NULL,node,answer->attr_size,attr_size,new_attr);
//      //Cancelling entailed answers
//      CANCELLING_ENTAILED_ANSWERS(separation_list);
//
//      return separation_list;
//    }
//  free(new_attr);
//  return NULL;
}

static
TrNode put_trie(struct trie_scratch *ts, TrNode node, tagged_t entry)
{
  tagged_t t;
  intmach_t i;
  DEREF(t,entry);
 again:
  switch(TagOf(t))
    {
    case STR:
      if (IsTrieVar(t) || IsTrieAttr(t)) { return trie_node_check_insert(node, t); }
      /* Boxed number (bignum or float): both are blobs -- STR to a heap region
         [functor][data..][functor] whose functor encodes the word count.  Store
         the whole blob verbatim; get_trie copies it back verbatim (no float
         re-boxing, one BlobInit/BlobEnd tag pair for both).  n = LargeArity+1 =
         functor + data + trailing functor (the generic blob footprint, same as
         the engine's compile_large / make_blob). */
      if (STRIsLarge(t))
        {
          tagged_t *p = TaggedToPointer(t);
          intmach_t n = LargeArity(*p) + 1;
          node = trie_node_check_insert(node, BlobInitTag);
          for (i = n - 1; i >= 0; i--)
            node = trie_node_check_insert(node, *(p + i));
          return trie_node_check_insert(node, BlobEndTag);
        }
#if defined(TRIE_COMPACT_COMMAS)
      /* Flatten a conjunction ','/2 */
      if (TaggedToHeadfunctor(t) == functor_comma) {
        node = trie_node_check_insert(node, CommaInitTag);
        do {
          PUT_TRIE_SUB(node, ArgOfTerm(1, t));
          DEREF(t,ArgOfTerm(2, t));
        } while (IsApplTerm(t) && TaggedToHeadfunctor(t) == functor_comma);
        node = put_trie(ts, node, t);
        return trie_node_check_insert(node, CommaEndTag);         
      }
#endif /* TRIE_COMPACT_COMMAS */

      intmach_t i;
      intmach_t ar = ArityOfFunctor(t);
      node = trie_node_check_insert(node, *TaggedToPointer(t));
      if (ar == 0) return node;
      for (i = 1; i < ar; i++)
        {
          PUT_TRIE_SUB(node, ArgOfTerm(i, t));
        }
      DEREF(t, ArgOfTerm(ar, t));   /* last argument: iterate, do not recurse */
      goto again;
    case ATM:
      return trie_node_check_insert(node, t);
    case NUM:
      return trie_node_check_insert(node, t);
    case CVA:
      node = trie_node_check_insert
        (node, AttrTrie | ((ts->attrs.base - ts->attrs.cur) << 2));
      *TaggedToPointer(t) = AttrTrie | ((ts->attrs.base - ts->attrs.cur) << 2);
      PUSH_UP(ts->attrs.cur, t, ts->attr.buf);
      PUSH_UP(ts->attrs.cur, ts->attrs.cur, ts->attr.buf);
      return node;
    case HVA:
    case SVA:
    case UBV:
      node = trie_node_check_insert
        (node, VarTrie | ((ts->vars.base - ts->vars.cur) << 2));
      *TaggedToPointer(t) = VarTrie | ((ts->vars.base - ts->vars.cur) << 2);
      PUSH_UP(ts->vars.cur, t, ts->args.cur);
      PUSH_UP(ts->vars.cur, ts->vars.cur, ts->args.cur);
      return node;
    case LST:
      node = trie_node_check_insert(node, PairInitTag);
      do
        {
          PUT_TRIE_SUB(node, HeadOfTerm(t));
          DEREF(t,TailOfTerm(t));
        } 
      while (IsPairTerm(t));
      node = put_trie(ts, node, t);
      return trie_node_check_insert(node, PairEndTag);
    default:
      fprintf(stderr, "\nTries module: unknown type tag I\n");
    }
  return node;
}

// CFUN__PROTO(get_trie_answer, struct subs_factor*, struct separation_list *answerG, tagged_t *attr_vars)
/* Upper bound on the heap cells get_trie needs to reconstruct the answer whose
   leaf is `node`.  get_trie walks leaf->root (the comma/list recursion stays on
   the same parent chain), producing at most ~2 heap cells per node (its own
   value + its slot in the parent).  4*nodes + slack is an unassailable bound
   (bignum words / floats are one node each, well under 4x).  Computed once at
   answer insertion and stored on l_ans; used to ensure the heap ONCE before
   reconstruction, so no ciao_ensure_heap fires mid-reconstruction (ts->term.buf
   holds partial terms and is NOT a GC root). */
/* answer trie path length n (leaf->root); heap-cell reconstruction bound is 4n+64. */
intmach_t trie_answer_plen(TrNode node) {
  intmach_t n = 0;
  while (TrNode_parent(node)) { n++; node = TrNode_parent(node); }
  return n;
}
intmach_t trie_answer_ncells(TrNode node) { return 4 * trie_answer_plen(node) + 64; }



#if defined(TABLING_FLAT_LOAD)
/* ONE metadata pass over the answer path (leaf->root), computing both:
   - *cells: the heap-cell upper bound (identical to trie_answer_ncells, 4n+64);
   - *flat_len: path length IF a flat tuple of plain atoms/nums (no nesting/var/attr/
     blob), else -1 -- such answers reconstruct with a single direct-bind pass
     (get_trie_answer fast path): no operand stack, no heap.
   Replaces the two separate parent-walks (ncells + flat detection) at answer creation. */
void trie_answer_meta(TrNode leaf, int *plen, short *pflat) {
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
#endif

CVOID__PROTO(get_trie_answer, struct l_ans *la, struct sf *sf) {
  struct trie_scratch *ts = trie_ts(w);
#if defined(TABLING_FLAT_LOAD)
  /* Flat plain tuple: bind sf->vars directly, leaf->root, in ONE pass -- skip the
     operand-stack round-trip through get_trie, the per-answer heap ensure (atoms/nums
     allocate nothing), and the attr setup (flat => no attrs).  RHS is ground, so the
     bind cannot fail and needs no younger/older direction check. */
  if (la->flat && la->plen == sf->size && sf->attr_size == 0) {
    TrNode node = la->node;
    intmach_t i;
    for (i = sf->size - 1; i >= 0; i--) {
      tagged_t e; DEREF(e, TrNode_entry(node));
      cunify(Arg, sf->vars[i], e);
      node = TrNode_parent(node);
    }
    return;
  }
#endif
  GAPEND_LO(ts->vars, ts->term);
  GAPEND_HI(ts->args, ts->term);
  GAPEND_LO(ts->attrs, ts->attr);
  ts->max_index = -1;
  ts->max_index_attr = sf->attr_size - 1;


  intmach_t i;
  for (i = 0; i < sf->attr_size; i++)
    {
      ts->attrs.base[i] = sf->attrs[i];
    }
  ts->attrs.cur = ts->attrs.base + i;

  ENSURE_HEAP_CELLS(4 * la->plen + 64);
  { TrNode node = la->node;
    get_trie(Arg, ts, node, ts->args.base - ts->args.cur, &node);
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
  for (index = 0; index < sf->size; index++)
    {
      cunify(Arg, sf->vars[index], *ts->args.cur++);
    }
}


static
/* `stack_mark` is the args DEPTH (ts->args.base - ts->args.cur) at entry, not a raw
   pointer: a PUSH_UP below may grow the scratch, and gapbuf_grow reallocates the
   region and rebases ts->args.{base,cur} -- a saved pointer would then dangle into
   the freed buffer. The depth survives the rebase; recover the pointer on use. */
CFUN__PROTO(get_trie, tagged_t,
            struct trie_scratch *ts, TrNode node, intmach_t stack_mark, TrNode *cur_node) {
  tagged_t t;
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
                grow_term_to(ts, index);                    /* grow the region to fit the var index, rebase */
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
                PUSH_UP(ts->args.cur, Tagp(STR, h), ts->vars.cur);
              }
              break;
#if defined(TRIE_COMPACT_COMMAS)
            case CommaEndTag:
              node = TrNode_parent(node);
              t = get_trie(Arg, ts, node, ts->args.base - ts->args.cur, &node);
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
            /* Decoder for the flat list format written by put_trie's LST arm. */
            case PairEndTag:
              node = TrNode_parent(node);
              t = get_trie(Arg, ts, node, ts->args.base - ts->args.cur, &node);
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


CFUN__PROTO(put_trie_term, TrNode, TrNode node, tagged_t term)
{
  struct trie_scratch *ts = trie_ts(w);
  GAPEND_LO(ts->args, ts->term);
  GAPEND_HI(ts->vars, ts->term);
  GAPEND_HI(ts->attrs, ts->attr);

  //  printf("Enter put_trie_term\n");
  node = put_trie(ts, node, term);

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

/* ---- Non-mutating find (library(tries)) --------------------------
   Walk exactly like put_trie but never create nodes: return the leaf iff the
   term's whole token path is present, else NULL. Query-term var/attr cells are
   numbered and restored identically to put_trie_term, so find matches insert
   for variant keys. */
static TrNode find_trie(struct trie_scratch *ts, TrNode node, tagged_t entry);

/* find-only child lookup: the non-creating half of trie_node_check_insert. */
static TrNode trie_node_check_find(TrNode parent, tagged_t t) {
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

#define FIND_TRIE_SUB(NODE, TERM) do { \
  tagged_t a__; \
  DEREF(a__, (TERM)); \
  if (TagOf(a__) == ATM || TagOf(a__) == NUM) { (NODE) = trie_node_check_find((NODE), a__); } \
  else { (NODE) = find_trie(ts, (NODE), a__); } \
  if ((NODE) == NULL) return NULL; \
} while(0)

static TrNode find_trie(struct trie_scratch *ts, TrNode node, tagged_t entry) {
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
      node = find_trie(ts, node, t); if (node == NULL) return NULL;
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
    /* number+push the attr var (restored by find_trie_term), even on a miss */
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
    node = find_trie(ts, node, t); if (node == NULL) return NULL;
    return trie_node_check_find(node, PairEndTag);
  default:
    fprintf(stderr, "\nTries module: unknown type tag I (find)\n");
  }
  return node;
}

/* find_trie_term: setup + restore mirror put_trie_term (the restore runs even on
   a miss, so the query term's vars are always put back). */
static CFUN__PROTO(find_trie_term, TrNode, TrNode node, tagged_t term) {
  struct trie_scratch *ts = trie_ts(w);
  TrNode leaf;
  ts->args.base  = ts->args.cur  = ts->term.buf;
  ts->vars.base  = ts->vars.cur  = ts->term.buf + ts->term.size - 1;
  GAPEND_HI(ts->attrs, ts->attr);
  leaf = find_trie(ts, node, term);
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

CFUN__PROTO(get_trie_term, tagged_t, TrNode node)
{
  struct trie_scratch *ts = trie_ts(w);
  GAPEND_LO(ts->vars, ts->term);
  GAPEND_HI(ts->args, ts->term);
  GAPEND_LO(ts->attrs, ts->attr);
  ts->max_index = -1;
  ts->max_index_attr = - 1;

  tagged_t term;

  ENSURE_HEAP_CELLS(trie_answer_ncells(node));
  term = get_trie(Arg, ts, node, ts->args.base - ts->args.cur, &node);

  return term;
}


#endif
