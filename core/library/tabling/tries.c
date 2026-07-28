#if defined(TABLING)
static TrNode put_trie(TrNode node, tagged_t entry);

/* like put_trie, with cheap cases for ATM and NUM first */
#define PUT_TRIE_SUB(NODE, TERM) do { \
  tagged_t a__; \
  DEREF(a__, (TERM)); \
  if (TagOf(a__) == ATM || TagOf(a__) == NUM) { \
    (NODE) = trie_node_check_insert((NODE), a__); \
  } else { \
    (NODE) = put_trie((NODE), a__); \
  } \
} while(0)

static CFUN__PROTO(get_trie, tagged_t,
                   TrNode node, tagged_t *stack_list, TrNode *cur_node);
//static void free_child_nodes(TrNode node);
//static void traverse_trie_usage(TrNode node, int depth);

/* -------------------------- */
/*       Local Variables      */
/* -------------------------- */

//static struct global_trie_stats GLOBAL_STATS;
//static struct local_trie_stats LOCAL_STATS;
TrNode TRIES;
TrHash HASHES;
static tagged_t TERM_STACK[TERM_STACK_SIZE];
static tagged_t ATTR_STACK[ATTR_STACK_SIZE];
static tagged_t *stack_args, *stack_args_base;
static tagged_t *stack_vars, *stack_vars_base;
static tagged_t *stack_attrs, *stack_attrs_base;
static intmach_t max_index;
static intmach_t max_index_attr;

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

TrNode put_trie_entry(TrNode node, tagged_t entry, struct sf* sf) 
{
  stack_args_base = stack_args = TERM_STACK;
  stack_vars_base = stack_vars = TERM_STACK + TERM_STACK_SIZE - 1;
  stack_attrs_base = stack_attrs = ATTR_STACK + ATTR_STACK_SIZE - 1;

  //  printf("Enter put_trie_entry\n");
  node = put_trie(node, entry);

  //I cannot use stacks here because a consumer can read
  //all its answers (from a complete generator) and this not
  //chronological

  /* TODO: add a macro next to checkalloc_sf; use flexible like choice points (JFMC) */
  sf->size = (stack_vars_base - stack_vars) / 2;
  sf->attr_size = (stack_attrs_base - stack_attrs) / 2;
  {
    intmach_t total__ = sf->size + sf->attr_size;
    tagged_t *blk__ = total__ ?
      (tagged_t*) checkalloc(total__ * sizeof(tagged_t)) : NULL;
    sf->vars  = blk__;
    sf->attrs = blk__ ? blk__ + sf->size : NULL;
  }
 
  intmach_t index = sf->size - 1;
  while (STACK_NOT_EMPTY(stack_vars++, stack_vars_base)) 
    {
      POP_DOWN(stack_vars);
      *TaggedToPointer(*stack_vars) = *stack_vars;
      sf->vars[index--] = *stack_vars;
    }

  index = sf->attr_size - 1;
  while (STACK_NOT_EMPTY(stack_attrs++, stack_attrs_base)) 
    {
      POP_DOWN(stack_attrs);
      *TaggedToPointer(*stack_attrs) = *stack_attrs;
#if defined(DEBUG_ALL)
      tagged_t term;
      DEREF(term,*stack_attrs);
      printf("\nTRIES %p %p\n",(void*)term,(void*)*stack_attrs);
#endif
      sf->attrs[index--] = *stack_attrs;
    }

  return node;
}

//struct separation_list* put_trie_answer(TrNode node, struct subs_factor* answer)
//{
//  stack_args_base = stack_args = TERM_STACK;
//  stack_vars_base = stack_vars = TERM_STACK + TERM_STACK_SIZE - 1;
//  int attr_size = answer->attr_size;
//  int *new_attr = (int*) malloc (attr_size * sizeof(int));
//
//  int index;
//
//  //FROM index = 1 because attr_vars[0] is the dummy variable for different constraints.
//  for (index = 1; index < attr_size; index++)
//    {
//      tagged_t t = answer->attr_vars[index];
//      *TaggedToPointer(t) = AttrTrie | ((stack_vars_base - stack_vars) << 2);
//      PUSH_UP(stack_vars, t, stack_args);
//      PUSH_UP(stack_vars, stack_vars, stack_args);
//    }
//
//  for (index = 0; index < answer->size; index++)
//    node = put_trie(node, answer->vars[index],&attr_size);
//
//  //Recovering original values
//  int index_attr = attr_size - 1;
//  while (STACK_NOT_EMPTY(stack_vars++, stack_vars_base)) 
//    {
//      POP_DOWN(stack_vars);
//      *TaggedToPointer(*stack_vars) = *stack_vars;
//      if (TaggedIsCVA(*stack_vars))
//      {
//        tagged_t attr = fu1_get_attribute(NULL,*stack_vars);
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

TrNode put_trie_answer(TrNode node, struct sf* ans, struct attrs* new_attrs)
{
  stack_args_base = stack_args = TERM_STACK;
  stack_vars_base = stack_vars = TERM_STACK + TERM_STACK_SIZE - 1;
  stack_attrs_base = stack_attrs = ATTR_STACK + ATTR_STACK_SIZE - 1;


  intmach_t index;
  tagged_t t;
  tagged_t attr;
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
        *TaggedToPointer(t) = AttrTrie | ((stack_attrs_base - stack_attrs) << 2);
      PUSH_UP(stack_attrs, t, ATTR_STACK);
      PUSH_UP(stack_attrs, stack_attrs, ATTR_STACK);
    }

  for (index = 0; index < ans->size; index++)
    {
      PUT_TRIE_SUB(node, ans->vars[index]);
    }

  while (STACK_NOT_EMPTY(stack_vars++, stack_vars_base)) 
    {
      POP_DOWN(stack_vars);
      *TaggedToPointer(*stack_vars) = *stack_vars;
    }

  if (new_attrs != NULL)
    {
      new_attrs->size = (stack_attrs_base - stack_attrs) / 2;
      ALLOC_TABLING_STK(new_attrs->attrs, tagged_t*, 
                        new_attrs->size * sizeof(tagged_t));
      index = new_attrs->size - 1;
    }

  while (STACK_NOT_EMPTY(stack_attrs++, stack_attrs_base)) 
    {
      POP_DOWN(stack_attrs);
      if (IsVar(*stack_attrs) && IsTrieAttr(*TaggedToPointer(*stack_attrs)))
        {
          *TaggedToPointer(*stack_attrs) = *stack_attrs;
        }
      new_attrs->attrs[index--] = *stack_attrs;
#if defined(DEBUG_ALL)
      /* tagged_t term; */
      /* DEREF(term,*stack_attrs); */
      /* printf("\nTRIES 2 %lx %lx\n",term,*stack_attrs); */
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
TrNode put_trie(TrNode node, tagged_t entry) 
{
  tagged_t t;
  intmach_t len, i;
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
        node = put_trie(node, t);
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
        (node, AttrTrie | ((stack_attrs_base - stack_attrs) << 2));
      *TaggedToPointer(t) = AttrTrie | ((stack_attrs_base - stack_attrs) << 2);
      PUSH_UP(stack_attrs, t, ATTR_STACK);
      PUSH_UP(stack_attrs, stack_attrs, ATTR_STACK);
      return node;
    case HVA:
    case SVA:
    case UBV:
      node = trie_node_check_insert
        (node, VarTrie | ((stack_vars_base - stack_vars) << 2));
      *TaggedToPointer(t) = VarTrie | ((stack_vars_base - stack_vars) << 2);
      PUSH_UP(stack_vars, t, stack_args);
      PUSH_UP(stack_vars, stack_vars, stack_args);
      return node;
    case LST:
      node = trie_node_check_insert(node, PairInitTag);
      do
        {
          PUT_TRIE_SUB(node, HeadOfTerm(t));
          DEREF(t,TailOfTerm(t));
        } 
      while (IsPairTerm(t));
      node = put_trie(node, t);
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
   reconstruction, so no ciao_ensure_heap fires mid-reconstruction (TERM_STACK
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
  stack_vars_base = stack_vars = TERM_STACK;
  stack_args_base = stack_args = TERM_STACK + TERM_STACK_SIZE - 1;
  stack_attrs_base = stack_attrs = ATTR_STACK;
  max_index = -1;
  max_index_attr = sf->attr_size - 1;


  intmach_t i;
  for (i = 0; i < sf->attr_size; i++)
    {
      stack_attrs_base[i] = sf->attrs[i];
    }
  stack_attrs = stack_attrs_base + i;

  ENSURE_HEAP_CELLS(4 * la->plen + 64);
  { TrNode node = la->node;
    get_trie(Arg, node, stack_args, &node);
  }

//  for (i = answerG->not_new_size - 1; i <= max_index; i++)
//    {
//      if ((stack_vars_base[i]) && TaggedIsCVA(*TaggedToPointer(stack_vars_base[i])))
//      {       
//        *TaggedToPointer(stack_vars_base[i]) = stack_vars_base[i];
//        tagged_t id[2];
//        id[0] = MkIntTerm(new_diff_var_space(space));
//        id[1] = stack_vars_base[i];
//        id[0] = MkApplTerm("$separation_id", 2, id);
//        bu2_attach_attribute(Arg,stack_vars_base[i],id[0]);
//      }
//    }

  intmach_t index;
  stack_args++;
  for (index = 0; index < sf->size; index++)
    {
      cunify(Arg, sf->vars[index], *stack_args++);
    }
}


static
CFUN__PROTO(get_trie, tagged_t,
            TrNode node, tagged_t *stack_mark, TrNode *cur_node) {
  tagged_t t;
  while (TrNode_parent(node))
    {
      t = TrNode_entry(node);
//      if (IsTrieAttr(t)) 
//      {
//        int index = TrieVarIndex(t);
//        if (index > max_index) 
//          {
//            int i;
//            stack_vars = stack_vars_base + index + 1;
//            if (stack_vars > stack_args + 1)
//              fprintf(stderr, "\nTries module: TERM_STACK full");
//            for (i = index; i > max_index; i--)
//              stack_vars_base[i] = 0;
//            max_index = index;
//          }
//        if (stack_vars_base[index]) 
//          {
//            t = stack_vars_base[index];
//          } 
//        else 
//          {
//            t = MkVarTerm();
//            *TaggedToPointer(t) = Tagp(CVA,TaggedToPointer(MkVarTerm()));          
//            stack_vars_base[index] = t;
//          }
//        PUSH_UP(stack_args, t, stack_vars);
//      }
//      else if (IsTrieVar(t)) 
      if (IsTrieVar(t))
        {
          intmach_t index = TrieVarIndex(t);
          if (index > max_index)
            {
              intmach_t i;
              stack_vars = &stack_vars_base[index + 1];
              if (stack_vars > stack_args + 1)
                SERIOUS_FAULT("tabling trie term stack exhausted");
              for (i = index; i > max_index; i--)
                stack_vars_base[i] = 0;
              max_index = index;
            }
          if (stack_vars_base[index]) 
            {
              t = stack_vars_base[index];
            } 
          else 
            {
              LoadHVA(t, Arg->heap_top);
              stack_vars_base[index] = t;
            }
          PUSH_UP(stack_args, t, stack_vars);
        } 
      else if (IsTrieAttr(t))
        {
          intmach_t index = TrieVarIndex(t);
          if (index > max_index_attr)
            {
              intmach_t i;
              stack_attrs = stack_attrs_base + index + 1;
              for (i = index; i > max_index_attr; i--)
                stack_attrs_base[i] = 0;
              max_index_attr = index;
            }
          if (stack_attrs_base[index]) 
            {
              t = stack_attrs_base[index];
            } 
          else 
            {
              LoadHVA(t, Arg->heap_top);
              stack_attrs_base[index] = t;
            }
          PUSH_UP(stack_args, t, stack_vars);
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
                PUSH_UP(stack_args, Tagp(STR, h), stack_vars);
              }
              break;
#if defined(TRIE_COMPACT_COMMAS)
            case CommaEndTag:
              node = TrNode_parent(node);
              t = get_trie(Arg, node, stack_args, &node);
              PUSH_UP(stack_args, t, stack_vars);
              break;
            case CommaInitTag:
              stack_aux = stack_mark;
              stack_aux--;
              while (STACK_NOT_EMPTY(stack_aux, stack_args)) 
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
              stack_args = stack_mark;
              *cur_node = node;
              return t;
#endif /* TRIE_COMPACT_COMMAS */
            /* Decoder for the flat list format written by put_trie's LST arm. */
            case PairEndTag:
              node = TrNode_parent(node);
              t = get_trie(Arg, node, stack_args, &node);
              PUSH_UP(stack_args, t, stack_vars);
              break;
            case PairInitTag:
              stack_aux = stack_mark;
              t = *stack_aux--;
              while (STACK_NOT_EMPTY(stack_aux, stack_args)) 
                {
                  t2 = *stack_aux--;
                  MakeLST(t, t2, t);
                }
              stack_args = stack_mark;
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
                      PUSH_UP(stack_args, t, stack_vars);
                    }
                  else
                    {
                      {
                        tagged_t *h = Arg->heap_top;
                        intmach_t i;
                        HeapPush(h, t);
                        for (i = 0; i < arity; i++) HeapPush(h, (stack_args + 1)[i]);
                        Arg->heap_top = h;
                        t = Tagp(STR, h - arity - 1);
                      }
                      stack_args += arity;
                      PUSH_UP(stack_args, t, stack_vars);
                    }
                  break;
                case NUM:
                  PUSH_UP(stack_args, t, stack_vars);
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


TrNode put_trie_term(TrNode node, tagged_t term)
{
  stack_args_base = stack_args = TERM_STACK;
  stack_vars_base = stack_vars = TERM_STACK + TERM_STACK_SIZE - 1;
  stack_attrs_base = stack_attrs = ATTR_STACK + ATTR_STACK_SIZE - 1;

  //  printf("Enter put_trie_term\n");
  node = put_trie(node, term);

  while (STACK_NOT_EMPTY(stack_vars++, stack_vars_base)) 
    {
      POP_DOWN(stack_vars);
      *TaggedToPointer(*stack_vars) = *stack_vars;
    }

  while (STACK_NOT_EMPTY(stack_attrs++, stack_attrs_base)) 
    {
      POP_DOWN(stack_attrs);
      *TaggedToPointer(*stack_attrs) = *stack_attrs;
    }

  return node;
}

CFUN__PROTO(get_trie_term, tagged_t, TrNode node)
{
  stack_vars_base = stack_vars = TERM_STACK;
  stack_args_base = stack_args = TERM_STACK + TERM_STACK_SIZE - 1;
  stack_attrs_base = stack_attrs = ATTR_STACK;
  max_index = -1;
  max_index_attr = - 1;

  tagged_t term;

  ENSURE_HEAP_CELLS(trie_answer_ncells(node));
  term = get_trie(Arg, node, stack_args, &node);

  return term;
}


#endif
