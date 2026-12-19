/*
 *  terms_check.c
 *
 *  Copyright (C) 1996-2002 UPM-CLIP
 *  Copyright (C) 2020-2024 The Ciao Development Team
 */

#include <ciao/eng.h>
#if !defined(OPTIM_COMP)
#include <ciao/basiccontrol.h>
#include <ciao/eng_gc.h>
#endif

/* ------------------------------------------------------------------------- */
/* instance/2, subsumes_term/2, and variant/2 */
/* TODO: port to improlog, make it work with cyclic terms */

/* Both compare a term x with a more general one, y.  A variable of y is
   bound, during the check, to a record with the term it stands for.  If
   it occurs in x too, the record is there just that variable: thus y is
   seen as renamed apart from x, with no copy.

   The records are on the heap, above its top (nothing else is created).
   The first word is a structure pointer to itself, so that the 'functor'
   of a record is different from that of any term or other record. */
typedef struct var_rec_ {
  tagged_t mark; /* VarRecMark of this record */
  tagged_t value; /* subterm of x */
  tagged_t var; /* variable of y (bound to mark) */
} var_rec_t;

#define VarRecMark(R) Tagp(STR, (tagged_t *)(R))
#define IsVarRecMark(X) (TaggedToHeadfunctor((X)) == (X)) /* (X an STR) */
#define VarRec(X) ((var_rec_t *)TaggedToPointer((X)))

typedef struct match_ {
  var_rec_t *top; /* next record */
  var_rec_t *end; /* end of the space for records */
  bool_t no_space; /* (the check failed because of it) */
  bool_t bound; /* a variable of y stands for another term */
  bool_t subsumes; /* for subsumes_term/2 */
  bool_t variant; /* for variant/2 */
} match_t;

#if defined(OPTIM_COMP)
#define BLOB_EQ(X,Y) compare_blob(TagpPtr(STR, (X)), TagpPtr(STR, (Y)))
#else
static inline bool_t blob_eq(tagged_t x, tagged_t y) {
  for (intmach_t i = LargeArity(TaggedToHeadfunctor(x))-1; i>0; i--) {
    if (*TaggedToArg(x,i) != *TaggedToArg(y,i)) return FALSE;
  }
  return TRUE;
}
#define BLOB_EQ(X,Y) blob_eq((X),(Y))
#endif

/* (to skip the calls for these, the most common arguments) */
#define IsSimple(X) (TaggedIsATM((X)) || TaggedIsSmall((X)))

/* For x and y with the same tag: PT1, PT2 and ARITY of their arguments;
   returns if they have none, or if their functors are different */
#define ARGS_OR_RETURN(X, Y, PT1, PT2, ARITY) \
  Sw_NUMorATM_LST_STR((X), { \
    CBOOL__LASTTEST((X) == (Y)); \
  }, { \
    (ARITY) = 2; \
    (PT1) = TaggedToCar((X)); \
    (PT2) = TaggedToCar((Y)); \
  }, { \
    tagged_t f_ = TaggedToHeadfunctor((X)); \
    CBOOL__TEST(f_ == TaggedToHeadfunctor((Y))); \
    if (FunctorIsBlob(f_)) CBOOL__LASTTEST(BLOB_EQ((X), (Y))); \
    (ARITY) = Arity(f_); \
    (PT1) = TaggedToArg((X),1); \
    (PT2) = TaggedToArg((Y),1); \
  })

/* x and y are identical */
static CBOOL__PROTO(same_term, tagged_t x, tagged_t y) {
  tagged_t *pt1;
  tagged_t *pt2;
  arity_t arity;

 in:
  DEREF(x, x);
  DEREF(y, y);
  if (x == y) CBOOL__PROCEED; /* (also variables and records) */
  CBOOL__TEST(!IsVar(x) && !IsVar(y) && TaggedSameTag(x, y));
  ARGS_OR_RETURN(x, y, pt1, pt2, arity);
  for (; arity>1; --arity) {
    if (!(*pt1 == *pt2 && IsSimple(*pt1))) CBOOL__CALL(same_term, *pt1, *pt2);
    pt1 = HeapCharOffset(pt1, sizeof(tagged_t));
    pt2 = HeapCharOffset(pt2, sizeof(tagged_t));
  }
  x = *pt1;
  y = *pt2;
  goto in;
}

/* x is an instance of y */
static CBOOL__PROTO(match_term, tagged_t x, tagged_t y, match_t *m) {
  tagged_t *pt1;
  tagged_t *pt2;
  arity_t arity;

 in:
  DEREF(x, x);
  DEREF(y, y);
  if (IsVar(y)) {
    var_rec_t *r = m->top;
    /* CVAs stand for themselves (but for variant/2, as any other) */
    CBOOL__TEST(x == y || !TaggedIsCVA(y) || m->variant);
    if (r+1 > m->end) {
      m->no_space = TRUE;
      CBOOL__FAIL;
    }
    m->top++;
    r->mark = VarRecMark(r);
    r->value = x;
    r->var = y;
    *TaggedToPointer(y) = r->mark;
    if (x != y) m->bound = TRUE;
    CBOOL__PROCEED;
  }
  if (TaggedIsSTR(y) && IsVarRecMark(y)) {
    CBOOL__LASTCALL(same_term, x, VarRec(y)->value);
  }
  /* (their variables must be seen for instance/2; for subsumes_term/2,
     no_bound_vars() sees them) */
  if (x == y && m->subsumes) CBOOL__PROCEED;
  CBOOL__TEST(!IsVar(x) && TaggedSameTag(x, y));
  ARGS_OR_RETURN(x, y, pt1, pt2, arity);
  for (; arity>1; --arity) {
    if (!(*pt1 == *pt2 && IsSimple(*pt1))) CBOOL__CALL(match_term, *pt1, *pt2, m);
    pt1 = HeapCharOffset(pt1, sizeof(tagged_t));
    pt2 = HeapCharOffset(pt2, sizeof(tagged_t));
  }
  x = *pt1;
  y = *pt2;
  goto in;
}

/* No variable in x stands for another term (see match_term()) */
static CBOOL__PROTO(no_bound_vars, tagged_t x) {
  tagged_t *pt;
  arity_t arity;

 in:
  DEREF(x, x);
  if (IsVar(x)) CBOOL__PROCEED;
  Sw_NUMorATM_LST_STR(x, {
    CBOOL__PROCEED;
  }, {
    arity = 2;
    pt = TaggedToCar(x);
  }, {
    tagged_t f = TaggedToHeadfunctor(x);
    if (f == x) { /* a record */
      tagged_t v;
      DEREF(v, VarRec(x)->value);
      CBOOL__LASTTEST(v == x);
    }
    if (FunctorIsBlob(f)) CBOOL__PROCEED;
    arity = Arity(f);
    pt = TaggedToArg(x,1);
  });
  for (; arity>1; --arity) {
    if (!IsSimple(*pt)) CBOOL__CALL(no_bound_vars, *pt);
    pt = HeapCharOffset(pt, sizeof(tagged_t));
  }
  x = *pt;
  goto in;
}

/* X(0) is an instance of X(1) or, if rev, X(1) of X(0); for
   subsumes_term(X(0), X(1)) if subsumes; for variant/2 if variant */
static CBOOL__PROTO(check_instance, bool_t rev, bool_t subsumes, bool_t variant) {
  while (1) {
    var_rec_t *r = (var_rec_t *)G->heap_top;
    match_t m = {
      .top = r,
      .end = (var_rec_t *)Heap_End,
      .no_space = FALSE,
      .bound = FALSE,
      .subsumes = subsumes,
      .variant = variant
    };
    tagged_t x = rev ? X(1) : X(0);
    tagged_t y = rev ? X(0) : X(1);
    bool_t ok = CBOOL__SUCCEED(match_term, x, y, &m);
    if (ok && subsumes && m.bound) ok = CBOOL__SUCCEED(no_bound_vars, x);
    /* unbind the variables */
    for (; r < m.top; r++) {
      *TaggedToPointer(r->var) = r->var;
    }
    if (!m.no_space) CBOOL__LASTTEST(ok);
    /* more space and again */
    CVOID__CALL(explicit_heap_overflow, 2*HeapCharDifference(G->heap_top, m.top)+CALLPAD, 2);
  }
}

/* instance(X(0), X(1)): X(0) is an instance of X(1), whatever the names
   of their variables are */
CBOOL__PROTO(cinstance) {
  CBOOL__LASTCALL(check_instance, FALSE, FALSE, FALSE);
}

/* subsumes_term(X(0), X(1)) (ISO Cor.2 8.2.4): a substitution makes X(0)
   identical to X(1), and leaves X(1) as it is: none of the variables of
   X(0) that stand for another term is in X(1) */
CBOOL__PROTO(csubsumes) {
  CBOOL__LASTCALL(check_instance, TRUE, TRUE, FALSE);
}

/* variant(X(0), X(1)): each one is an instance of the other */
CBOOL__PROTO(cvariant) {
  CBOOL__CALL(check_instance, FALSE, FALSE, TRUE);
  CBOOL__LASTCALL(check_instance, TRUE, FALSE, TRUE);
}
