/*
 *  rt_exp.c
 *
 *  Copyright (C) 1996-2002 UPM-CLIP
 *  Copyright (C) 2020 The Ciao Development Team
 */

#include <string.h>

#include <ciao/eng.h>
#include <ciao/eng_registry.h>
#include <ciao/internals.h>
#include <ciao/dynamic_rt.h>
#include <ciao/rt_exp.h>
#include <ciao/eng_gc.h>
#include <ciao/eng_profile.h>
#include <ciao/basiccontrol.h>

/* ------------------------------------------------------------------
   THE BUILTIN C-PREDICATE       CURRENT_PREDICATE/2
   -----------------------------------------------------------------------*/

CBOOL__PROTO(current_predicate)
{
  DEREF(X(0),X(0));
  DEREF(X(1),X(1));
  if (!IsVar(X(1))) {
    tagged_t *junk;
    definition_t *d =
      find_definition(predicates_location,X(1),&junk,FALSE);

    if (d==NULL || d->predtyp==ENTER_UNDEFINED /*  || d->properties.public */)
      return FALSE;
    CBOOL__UnifyCons(d->printname,X(0));
    return TRUE;
  }

  X(2) = MakeSmall(HASHTAB_SIZE(*predicates_location));
  X(3) = PointerToTerm(*predicates_location);
  push_choicept(Arg,address_nd_current_predicate);
  return nd_current_predicate(Arg);
}

CBOOL__PROTO(nd_current_predicate)
{
  hashtab_t *table = TermToPointer(hashtab_t, X(3));
  hashtab_node_t *keyval;
  intmach_t j = GetSmall(X(2));
  definition_t *d;
  tagged_t mask = (IsVar(X(0)) ? 0 : INDEXMASK);

  for (--j; j>=0; --j) {
    keyval = &table->node[j];
    if ((keyval->key & mask) == (X(0) & mask) &&
        (d = keyval->value.def) &&
        d->predtyp != ENTER_UNDEFINED /*  && !d->properties.public */ ){
      if (j==0)
        pop_choicept(Arg);
      else
        w->choice->x[2] = MakeSmall(j);
      CBOOL__UnifyCons(d->printname,X(0));
      CBOOL__LASTUNIFY(make_structure(Arg,SetArity(d->printname,d->arity)), X(1));
    }
  }
  pop_choicept(Arg);
  return FALSE;
}



/* ------------------------------------------------------------------
   THE BUILTIN C-PREDICATE       PREDICATE_PROPERTY/2
   -----------------------------------------------------------------------*/

 /* See dummy.pl (MCL) */

static unsigned int predicate_property_bits(definition_t *d) {
  return
      (d->properties.concurrent ?  0x1 : 0)
    | (d->properties.dynamic    ?  0x2 : 0)
    | (d->properties.wait       ?  0x4 : 0)
    | (d->properties.multifile  ?  0x8 : 0)
    | (d->properties.exported   ? 0x10 : 0)
    ;
}

CBOOL__PROTO(predicate_property)
{
  DEREF(X(0),X(0));
  if (! IsVar(X(0))) {
    tagged_t *junk;
    definition_t *d =
      find_definition(predicates_location,X(0),&junk,FALSE);

    if (d==NULL || d->predtyp==ENTER_UNDEFINED)
      return FALSE;
    CBOOL__UnifyCons(MakeSmall(d->predtyp),X(1));
    CBOOL__UnifyCons(MakeSmall(predicate_property_bits(d)),X(2));
    return TRUE;
  }

  X(3) = MakeSmall(HASHTAB_SIZE(*predicates_location));
  X(4) = PointerToTerm(*predicates_location);
  push_choicept(Arg,address_nd_predicate_property);
  return nd_predicate_property(Arg);
}

CBOOL__PROTO(nd_predicate_property)
{
  hashtab_t *table = TermToPointer(hashtab_t, X(4));
  intmach_t j = GetSmall(X(3));
  hashtab_node_t *keyval;
  definition_t *d;

  for (--j; j>=0; --j)
    {
      keyval = &table->node[j];
      if ((d = keyval->value.def) &&
          d->predtyp != ENTER_UNDEFINED)
        {
          if (j==0)
            pop_choicept(Arg);
          else
            w->choice->x[3] = MakeSmall(j);
          CBOOL__UnifyCons(MakeSmall(d->predtyp),X(1));
          CBOOL__UnifyCons(MakeSmall(predicate_property_bits(d)),X(2));
          CBOOL__LASTUNIFY(make_structure(Arg,SetArity(d->printname,d->arity)), X(0));
        }
    }
  pop_choicept(Arg);
  return FALSE;
}

/* ------------------------------------------------------------------
   CACHE OF THE RUN-TIME MODULE EXPANSION
   -----------------------------------------------------------------------*/

/* At run time, the module expansion (mexpand.pl, included in
   internals.pl) of a goal of F/A from a module M looks up the
   predicate that F/A refers to among the clauses of '$defines',
   '$multifile' and '$imports' of M, which are indexed on M only.  The
   results are kept here, per module (as local_cache in optim-comp's
   modload.c), as the name MF of the predicate (e.g., 'lists:append'),
   in three tables:

    - atoms: F/A with no qualification (mexpand.pl atom_expansion/7);
    - quals: QM:F/A, a table per qualifier QM, also for the first
      import of F/A from any module (QM = '');
    - goals: the whole run-time expansion of a goal (rt_module_exp/6 in
      internals.pl), when it is only a call to MF with the same
      arguments (the table key is F/(A+N) for N more arguments).

   The tables of a module are emptied when its data change: its
   imports, multifile and meta predicates, goal translations
   ('$rtexp_cache_empty'/1). */

typedef struct rtexp_mod_ rtexp_mod_t;
struct rtexp_mod_ {
  hashtab_t *atoms;  /* F/A -> MF */
  hashtab_t *quals;  /* QM -> (hashtab_t *: F/A -> MF) */
  hashtab_t *goals;  /* F/(A+N) -> MF */
};

SLOCK rtexp_cache_l;
static hashtab_t *rtexp_modules = NULL;  /* M -> rtexp_mod_t * (Shared) */

static tagged_t rtexp_atom_dash = (tagged_t)0;  /* '-' */
static tagged_t rtexp_atom_any = (tagged_t)0;   /* '' (any import) */
static void rtexp_init_atoms(void) {
  if (rtexp_atom_dash == (tagged_t)0) {
    rtexp_atom_any = GET_ATOM("");
    rtexp_atom_dash = GET_ATOM("-");
  }
}

#define RTEXP_ATOMS 0
#define RTEXP_QUALS 1
#define RTEXP_GOALS 2

/* The key of the module M in rtexp_modules (Base/1 for user(Base)), or
   0 if M is not a module name */
static tagged_t rtexp_module_key(tagged_t m) {
  DEREF(m, m);
  if (TaggedIsATM(m)) return m;
  if (TaggedIsSTR(m) && TaggedToHeadfunctor(m) == SetArity(atom_user,1)) {
    tagged_t b;
    DerefArg(b, m, 1);
    if (TaggedIsATM(b)) return SetArity(b,1);
  }
  return (tagged_t)0;
}

/* The functor F/(A+N) of the goal G with N more arguments, or 0 */
static tagged_t rtexp_goal_key(tagged_t g, intmach_t n) {
  DEREF(g, g);
  if (TaggedIsATM(g)) return SetArity(g, (n));
  if (TaggedIsSTR(g)) {
    tagged_t f = TaggedToHeadfunctor(g);
    if (Arity(f) + n >= MAXARITY1) return (tagged_t)0;
    return SetArity(f, (Arity(f) + n));
  }
  return (tagged_t)0; /* (also lists) */
}

/* The table of kind K of module MKey (for QM, if K is RTEXP_QUALS), or
   NULL; created if Create (with rtexp_cache_l held) */
static hashtab_t **rtexp_table(tagged_t mkey, int k, tagged_t qm, bool_t create) {
  hashtab_node_t *n;
  rtexp_mod_t *mod;
  if (rtexp_modules == NULL) {
    if (!create) return NULL;
    rtexp_modules = new_switch_on_key(4, NULL);
  }
  if (create) {
    n = hashtab_lookup(&rtexp_modules, mkey);
  } else {
    n = hashtab_get(rtexp_modules, mkey);
    if (!n->key) return NULL;
  }
  mod = (rtexp_mod_t *)n->value.as_ptr;
  if (mod == NULL) {
    if (!create) return NULL;
    mod = checkalloc_TYPE(rtexp_mod_t);
    mod->atoms = NULL; mod->quals = NULL; mod->goals = NULL;
    n->value.as_ptr = mod;
  }
  switch (k) {
  case RTEXP_ATOMS: break;
  case RTEXP_GOALS: break;
  default: /* RTEXP_QUALS */
    if (mod->quals == NULL) {
      if (!create) return NULL;
      mod->quals = new_switch_on_key(4, NULL);
    }
    if (create) {
      n = hashtab_lookup(&mod->quals, qm);
    } else {
      n = hashtab_get(mod->quals, qm);
      if (!n->key) return NULL;
    }
    if (n->value.as_ptr == NULL) {
      if (!create) return NULL;
      n->value.as_ptr = new_switch_on_key(4, NULL);
    }
    return (hashtab_t **)&n->value.as_ptr;
  }
  {
    hashtab_t **t = (k == RTEXP_ATOMS) ? &mod->atoms : &mod->goals;
    if (*t == NULL) {
      if (!create) return NULL;
      *t = new_switch_on_key(4, NULL);
    }
    return t;
  }
}

/* MF for (M, K, QM, FA), or 0 */
static tagged_t rtexp_get(tagged_t m, int k, tagged_t qm, tagged_t fa) {
  tagged_t mkey = rtexp_module_key(m);
  tagged_t mf = (tagged_t)0;
  hashtab_t **t;
  if (mkey == (tagged_t)0 || fa == (tagged_t)0) return (tagged_t)0;
  Wait_Acquire_slock(rtexp_cache_l);
  t = rtexp_table(mkey, k, qm, FALSE);
  if (t != NULL) {
    hashtab_node_t *n = hashtab_get(*t, fa);
    if (n->key) mf = n->value.as_tagged;
  }
  Release_slock(rtexp_cache_l);
  return mf;
}

static void rtexp_put(tagged_t m, int k, tagged_t qm, tagged_t fa, tagged_t mf) {
  tagged_t mkey = rtexp_module_key(m);
  hashtab_t **t;
  if (mkey == (tagged_t)0 || fa == (tagged_t)0) return;
  Wait_Acquire_slock(rtexp_cache_l);
  t = rtexp_table(mkey, k, qm, TRUE);
  hashtab_lookup(t, fa)->value.as_tagged = mf;
  Release_slock(rtexp_cache_l);
}

/* NA is the goal G with the name MF (on the heap; G has arity > 0) */
static CFUN__PROTO(rtexp_rename, tagged_t, tagged_t g, tagged_t mf) {
  tagged_t f, *h, *pt;
  intmach_t i, ar;
  f = TaggedToHeadfunctor(g);
  ar = Arity(f);
  h = G->heap_top;
  pt = TaggedToArg(g, 1);
  g = Tagp(STR, h);
  HeapPush(h, SetArity(mf, ar));
  for (i = 0; i < ar; i++) {
    tagged_t a;
    RefHeapNext(a, pt);
    HeapPush(h, a);
  }
  G->heap_top = h;
  CFUN__PROCEED(g);
}

/* (the goal of X(I) renamed to MF, in X(J); X(I) may move) */
#define RTEXP_UNIFY_RENAMED(I, J, MF, LIVE) ({ \
  tagged_t g_; \
  DEREF(g_, X(I)); \
  if (TaggedIsATM(g_)) CBOOL__LASTUNIFY((MF), X(J)); \
  TEST_HEAP_OVERFLOW(G->heap_top, \
                     (Arity(TaggedToHeadfunctor(g_)) + 1)*sizeof(tagged_t)+CONTPAD, \
                     (LIVE)); \
  DEREF(g_, X(I)); \
  CBOOL__LASTUNIFY(CFUN__EVAL(rtexp_rename, g_, (MF)), X(J)); \
})

/* The qualifier QM as a key (an atom), or 0 */
static tagged_t rtexp_qual_key(tagged_t qm) {
  DEREF(qm, qm);
  return TaggedIsATM(qm) ? qm : (tagged_t)0;
}

/* '$rtexp_cached_goal'(+M, +G, -NG): NG is the expansion of the goal G
   called from M, if it is in the cache: G with the name MF */
CBOOL__PROTO(rtexp_cached_goal) {
  tagged_t mf = rtexp_get(X(0), RTEXP_GOALS, 0, rtexp_goal_key(X(1), 0));
  if (mf == (tagged_t)0) return FALSE;
  RTEXP_UNIFY_RENAMED(1, 2, mf, 3);
}

/* '$rtexp_cached_name'(+M, +G, +N, -MF): MF is the name of the
   predicate of the goal G with N more arguments called from M, if it
   is in the cache */
CBOOL__PROTO(rtexp_cached_name) {
  tagged_t mf, n;
  DEREF(n, X(2));
  if (!TaggedIsSmall(n)) return FALSE;
  mf = rtexp_get(X(0), RTEXP_GOALS, 0, rtexp_goal_key(X(1), GetSmall(n)));
  if (mf == (tagged_t)0) return FALSE;
  CBOOL__LASTUNIFY(mf, X(3));
}

/* '$rtexp_cache_put'(+M, +G, +N, +MF): the predicate of the goal G with
   N more arguments called from M is the one of name MF */
CBOOL__PROTO(rtexp_cache_put) {
  tagged_t n, mf;
  DEREF(n, X(2));
  DEREF(mf, X(3));
  if (!TaggedIsSmall(n) || !TaggedIsATM(mf)) return TRUE;
  rtexp_put(X(0), RTEXP_GOALS, 0, rtexp_goal_key(X(1), GetSmall(n)), mf);
  return TRUE;
}

/* '$mexp_cached'(+M, +QM, +A, -NA, -MF): the atom A (a goal) from M,
   qualified with QM ('-' for none), refers to the predicate of name MF;
   NA is A with that name */
CBOOL__PROTO(mexp_cached) {
  tagged_t qm, mf;
  rtexp_init_atoms();
  DEREF(qm, X(1));
  if (qm == rtexp_atom_dash) {
    mf = rtexp_get(X(0), RTEXP_ATOMS, 0, rtexp_goal_key(X(2), 0));
  } else {
    tagged_t q = rtexp_qual_key(qm);
    if (q == (tagged_t)0) return FALSE;
    mf = rtexp_get(X(0), RTEXP_QUALS, q, rtexp_goal_key(X(2), 0));
  }
  if (mf == (tagged_t)0) return FALSE;
  CBOOL__UnifyCons(mf, X(4));
  RTEXP_UNIFY_RENAMED(2, 3, mf, 5);
}

/* '$mexp_cache_put'(+M, +QM, +A, +MF) (see '$mexp_cached'/5) */
CBOOL__PROTO(mexp_cache_put) {
  tagged_t qm, mf;
  rtexp_init_atoms();
  DEREF(qm, X(1));
  DEREF(mf, X(3));
  if (!TaggedIsATM(mf)) return TRUE;
  if (qm == rtexp_atom_dash) {
    rtexp_put(X(0), RTEXP_ATOMS, 0, rtexp_goal_key(X(2), 0), mf);
  } else {
    tagged_t q = rtexp_qual_key(qm);
    if (q != (tagged_t)0)
      rtexp_put(X(0), RTEXP_QUALS, q, rtexp_goal_key(X(2), 0), mf);
  }
  return TRUE;
}

/* '$mexp_import_cached'(+M, +F, +N, -EM): the first import of F/N in M
   (any module) is from EM */
CBOOL__PROTO(mexp_import_cached) {
  tagged_t f, n, em;
  rtexp_init_atoms();
  DEREF(f, X(1));
  DEREF(n, X(2));
  if (!TaggedIsATM(f) || !TaggedIsSmall(n) || GetSmall(n) >= MAXARITY1) return FALSE;
  em = rtexp_get(X(0), RTEXP_QUALS, rtexp_atom_any, SetArity(f, (GetSmall(n))));
  if (em == (tagged_t)0) return FALSE;
  CBOOL__LASTUNIFY(em, X(3));
}

/* '$mexp_import_put'(+M, +F, +N, +EM) */
CBOOL__PROTO(mexp_import_put) {
  tagged_t f, n, em;
  rtexp_init_atoms();
  DEREF(f, X(1));
  DEREF(n, X(2));
  DEREF(em, X(3));
  if (!TaggedIsATM(f) || !TaggedIsSmall(n) || GetSmall(n) >= MAXARITY1 || !TaggedIsATM(em)) return TRUE;
  rtexp_put(X(0), RTEXP_QUALS, rtexp_atom_any, SetArity(f, (GetSmall(n))), em);
  return TRUE;
}

static void rtexp_free_table(hashtab_t *t) {
  if (t != NULL)
    checkdealloc_FLEXIBLE(hashtab_t, hashtab_node_t, HASHTAB_SIZE(t), t);
}

static void rtexp_free_mod(rtexp_mod_t *mod) {
  rtexp_free_table(mod->atoms);
  rtexp_free_table(mod->goals);
  if (mod->quals != NULL) {
    intmach_t i, size = HASHTAB_SIZE(mod->quals);
    for (i = 0; i < size; i++) {
      hashtab_node_t *n = &mod->quals->node[i];
      if (n->key) rtexp_free_table((hashtab_t *)n->value.as_ptr);
    }
    rtexp_free_table(mod->quals);
  }
  checkdealloc_TYPE(rtexp_mod_t, mod);
}

/* '$rtexp_cache_empty'(+M): empty the tables of M (of every module if M
   is a variable) */
CBOOL__PROTO(rtexp_cache_empty) {
  tagged_t m, mkey;
  DEREF(m, X(0));
  Wait_Acquire_slock(rtexp_cache_l);
  if (rtexp_modules != NULL) {
    if (IsVar(m)) {
      intmach_t i, size = HASHTAB_SIZE(rtexp_modules);
      for (i = 0; i < size; i++) {
        hashtab_node_t *n = &rtexp_modules->node[i];
        if (n->key && n->value.as_ptr != NULL) {
          rtexp_free_mod((rtexp_mod_t *)n->value.as_ptr);
          n->value.as_ptr = NULL;
        }
      }
    } else if ((mkey = rtexp_module_key(m)) != (tagged_t)0) {
      hashtab_node_t *n = hashtab_get(rtexp_modules, mkey);
      if (n->key && n->value.as_ptr != NULL) {
        rtexp_free_mod((rtexp_mod_t *)n->value.as_ptr);
        n->value.as_ptr = NULL;
      }
    }
  }
  Release_slock(rtexp_cache_l);
  return TRUE;
}
