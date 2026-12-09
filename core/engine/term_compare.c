/*
 *  term_compare.c
 *
 *  Copyright (C) 1996-2002 UPM-CLIP
 *  Copyright (C) 2020-2024 The Ciao Development Team
 */

#include <string.h>

#include <ciao/eng.h>
#if !defined(OPTIM_COMP)
#include <ciao/eng_bignum.h>
#include <ciao/eng_gc.h>
#endif

static CFUN__PROTO(compare__1, int, tagged_t x1, tagged_t x2);

CBOOL__PROTO(bu2_lexeq, tagged_t x0, tagged_t x1) {
  CBOOL__LASTTEST(x0==x1 || CFUN__EVAL(compare__1,x0,x1)==0);
}

CBOOL__PROTO(bu2_lexne, tagged_t x0, tagged_t x1) {
  CBOOL__LASTTEST(x0!=x1 && CFUN__EVAL(compare__1,x0,x1)!=0);
}

CBOOL__PROTO(bu2_lexlt, tagged_t x0, tagged_t x1) {
  CBOOL__LASTTEST(x0!=x1 && CFUN__EVAL(compare__1,x0,x1)<0);
}

CBOOL__PROTO(bu2_lexle, tagged_t x0, tagged_t x1) {
  CBOOL__LASTTEST(x0==x1 || CFUN__EVAL(compare__1,x0,x1)<=0);
}

CBOOL__PROTO(bu2_lexgt, tagged_t x0, tagged_t x1) {
  CBOOL__LASTTEST(x0!=x1 && CFUN__EVAL(compare__1,x0,x1)>0);
}

CBOOL__PROTO(bu2_lexge, tagged_t x0, tagged_t x1) {
  CBOOL__LASTTEST(x0==x1 || CFUN__EVAL(compare__1,x0,x1)>=0);
}

CFUN__PROTO(fu2_compare, tagged_t, tagged_t x1, tagged_t x2) {
  if (x1==x2) {
    CFUN__PROCEED(atom_equal);
  } else {
    int i = CFUN__EVAL(compare__1,x1,x2);
    if (i < 0) {
      CFUN__PROCEED(atom_lessthan);
    } else if (i > 0) {
      CFUN__PROCEED(atom_greaterthan);
    } else {
      CFUN__PROCEED(atom_equal);
    }
  }
}

static CFUN__PROTO(compare__2, int, tagged_t x1, tagged_t x2);
static CFUN__PROTO(compare__args, int,
                   arity_t arity,
                   tagged_t *pt1, tagged_t *pt2,
                   tagged_t *x1, tagged_t *x2);

/* help function for builtin compare/3
 * returns -1 if u @< v
 * returns  0 if u == v
 * returns +1 if u @> v
 */
static CFUN__PROTO(compare__1, int, tagged_t x1, tagged_t x2) {
  int result = CFUN__EVAL(compare__2,x1,x2);
  VALUETRAIL__UNDO();
  CFUN__PROCEED(result);
}

/* FLO=1, INT=2, ATM=3, COMPLEX=4 */
#define GetRank(u, urank) \
  SwTagC(u, f, { /* NUM */ \
    urank = 2; \
  },{ /* ATM */ \
    urank = 3; \
  },{ /* LST */ \
    urank = 4; \
  },{ /* STR(blob(float)) */ \
    urank = 1; \
  },{ /* STR(blob(bignum)) */ \
    urank = 2; \
  },{ /* STR(struct) */ \
    urank = 4; \
  })

static CFUN__PROTO(compare__2, int, tagged_t x1, tagged_t x2) {
  tagged_t u;
  tagged_t v;
  tagged_t *pt1;
  tagged_t *pt2;
  int i, j, urank, vrank;

 in:
  u=x1;
  v=x2;
  DerefSw_HVAorCVAorSVA_Other(u,{ goto var_x; },{});
  DerefSw_HVAorCVAorSVA_Other(v,{ CFUN__PROCEED(1); },{});
  if (u==v) return 0;
  if (TaggedIsSmall(u) && TaggedIsSmall(v)) goto var_var;

  GetRank(u, urank);
  GetRank(v, vrank);

  if (urank<vrank) CFUN__PROCEED(-1);
  if (urank>vrank) CFUN__PROCEED(1);
  /* same rank */
  switch (urank) {
  case 1: /* FLO, FLO */
    {
      flt64_t f1 = TaggedToFloat(u);
      flt64_t f2 = TaggedToFloat(v);

      if (f1<f2) {
        CFUN__PROCEED(-1);
      } else if (f1>f2) {
        CFUN__PROCEED(1);
      } else {
        /* otherwise, compare bits (this is lexicographical ordering) */
        union {
          flt64_t f;
          tagged_t p[sizeof(flt64_t)/sizeof(tagged_t)];
        } u1, u2;
        u1.f = f1;
        u2.f = f2;
        //
        u1.f = -u1.f;
        u2.f = -u2.f;
#if LOG2_bignum_size == 5
        if (u1.p[0] == u2.p[0]) {
          CFUN__PROCEED(u1.p[1] < u2.p[1] ? -1 : u1.p[1] > u2.p[1] ? 1 : 0);
        } else {
          CFUN__PROCEED(u1.p[0] < u2.p[0] ? -1 : /*u1.p[0] > u2.p[0] ?*/ 1 /*: 0*/);
        }
#elif LOG2_bignum_size == 6
        CFUN__PROCEED(u1.p[0] < u2.p[0] ? -1 : u1.p[0] > u2.p[0] ? 1 : 0);
#endif
      }
    }
  case 2: /* INT, INT */
    {
      if (TaggedIsSmall(u)&&TaggedIsSmall(v)) {
        CFUN__PROCEED(u<v ? -1 : u>v);
      } else if (TaggedIsSmall(u)) {
        CFUN__PROCEED(bn_positive(TaggedToBignum(v)) ? -1 : 1);
      } else if (TaggedIsSmall(v)) {
        CFUN__PROCEED(bn_positive(TaggedToBignum(u)) ? 1 : -1);
      } else {
        CFUN__PROCEED(bn_compare(TaggedToBignum(u),TaggedToBignum(v)));
      }
    }
  case 3: /* ATM, ATM */
    goto compare_uv;
  case 4: /* COMPLEX, COMPLEX */
    DecompComplex(u, pt1, i);
    DecompComplex(v, pt2, j);
    if (u==v) {
      int result = CFUN__EVAL(compare__args,i,pt1,pt2,&x1,&x2);
      if (result != 0) CFUN__PROCEED(result);
      goto in;
    } else if (i!=j) {
      CFUN__PROCEED(i<j ? -1 : 1);
    } else {
      goto compare_uv;
    }
  }

 compare_uv:
  {
    /* compare u and v atoms (or functor) names: bytes (for valid
       UTF-8, the order of the codes), then length */
    uintmach_t ul = GetAtomLen(u);
    uintmach_t vl = GetAtomLen(v);
    int c = memcmp(GetString(u), GetString(v), ul < vl ? ul : vl);

    if (c != 0) CFUN__PROCEED(c < 0 ? -1 : 1);
    CFUN__PROCEED(ul < vl ? -1 : ul > vl ? 1 : 0);
  }

 var_x:
  DerefSw_HVAorCVAorSVA_Other(v, {
    goto var_var;
  },{
    CFUN__PROCEED(-1);
  });
 var_var:
  CFUN__PROCEED(u<v ? -1 : u>v ? 1 : 0);
}

static CFUN__PROTO(compare__args, int,
                   arity_t arity,
                   tagged_t *pt1, tagged_t *pt2,
                   tagged_t *x1, tagged_t *x2) {
  int result;
  tagged_t t1 = ~0; /* Avoid compiler complaints */
  tagged_t t2 = ~0;
  
  /* Adapted from terminating unification of complex structures:
     See cunify_args(). */

#if defined(OPTIM_COMP)
  VALUETRAIL__TEST_OVERFLOW(CHOICEPAD); // TODO:[oc-merge] why?
#else
  VALUETRAIL__TEST_OVERFLOW(2*CHOICEPAD);
#endif
  for (result=0; !result && arity>0; --arity) {
    t1 = *pt1;
    t2 = *pt2;
    /* TODO: share with code from unify_args_loop in engine/absmach_def.pl */
    if (t1 != t2) {
#if defined(OPTIM_COMP) // TODO:[oc-merge] can this be a SVA?
      HeapDerefSw_HVAorCVA_Other(t1, { goto noforward; }, {});
      HeapDerefSw_HVAorCVA_Other(t2, { goto noforward; }, {});
#else
      DerefSw_HVAorCVAorSVA_Other(t1, { goto noforward; }, {});
      DerefSw_HVAorCVAorSVA_Other(t2, { goto noforward; }, {});
#endif
      if (t1 == t2) {
        goto noforward;
      } else {
        Sw_2xLSTorSTR_Other(t1, t2, { 
          /* replace smaller value by larger value, using choice stack as value trail */
          if (t1>t2) {
            VALUETRAIL__SET(pt1, t2);
          } else {
            VALUETRAIL__SET(pt2, t1);
          }
        }, { goto noforward; });
      }
    noforward:
      if (arity>1 && t1!=t2) result = CFUN__EVAL(compare__2,t1,t2);
    }
    pt1++;
    pt2++;
  }
  
  if (!result) {
    *x1 = t1;
    *x2 = t2;
  }

#if defined(OPTIM_COMP)
  /* TODO: remove.. it seems to be unnecessary */
  // VALUETRAIL__TEST_OVERFLOW(CHOICEPAD); /* TODO: was equiv to CHOICEPAD/2... why???? */
#else
  VALUETRAIL__TEST_OVERFLOW(CHOICEPAD);
#endif

  CFUN__PROCEED(result);
}

/* --------------------------------------------------------------------------- */
/* C sort/2 and keysort/2: read the list into a C array, sort it,
   rebuild the list on the heap. keysort orders by key K from K-V
   pairs; sort/2 by whole element in standard order, then drops
   duplicates.

   Using Powersort algorithm (https://en.wikipedia.org/wiki/Powersort).
   An adaptive stable merge sort. The algorithm split into natural
   runs (descending runs reversed in place), extend short runs to
   MIN_RUN by binary insertion, merge under the node-power policy with
   a galloping merge.

   For key caching, ka[] holds the compared sort keys. The elements
   a[] move with them so keysort never re-derives the '-'/2 key. For
   sort/2 the key is the element (so ka==a/kb==b). */

/* (fast path comparator, kept small so it stays inlined */
static CFUN__PROTO(sort_cmp, int, tagged_t x, tagged_t y) {
  if (x == y) CFUN__PROCEED(0); /* identical */
  if ((TaggedIsSmall(x) && TaggedIsSmall(y)) || (IsVar(x) && IsVar(y))) { /* both small ints or vars */
    CFUN__PROCEED(x < y ? -1 : 1);
  }
  CFUN__PROCEED(CFUN__EVAL(compare__1, x, y));
}

#define SORT_MIN_RUN 32 /* run-length threshold; minrun in [SORT_MIN_RUN/2, SORT_MIN_RUN) */
#define SORT_MIN_GALLOP 7
#define SORT_STACK 90 /* >= ceil(lg n)+1 for any n (bound is ~65 at 2^64) */

/* Section-local helpers (assume the array convention: a[]/ka[] are the main
   element/key arrays, b[]/kb[] the scratch ones, keymode = keys travel too):
   KCMP compares two keys; MV_<D><S> moves one slot D<-S (A=main, B=scratch),
   moving the key iff keymode; SWAP_AA swaps two main slots. */
#define KCMP(x, y)    CFUN__EVAL(sort_cmp, (x), (y))
#define MV_AA(d, s)   do { a[d] = a[s]; if (keymode) ka[d] = ka[s]; } while(0)
#define MV_AB(d, s)   do { a[d] = b[s]; if (keymode) ka[d] = kb[s]; } while(0)
#define MV_BA(d, s)   do { b[d] = a[s]; if (keymode) kb[d] = ka[s]; } while(0)
#define SWAP_AA(i, j) do { tagged_t e_ = a[i]; a[i] = a[j]; a[j] = e_; \
                           if (keymode) { tagged_t k_ = ka[i]; ka[i] = ka[j]; ka[j] = k_; } } while(0)

/* node power of the boundary between run1 (start s1, len n1) and
   adjacent run2 (len n2) in an array of length n. */
static int sort_power(intmach_t s1, intmach_t n1, intmach_t n2, intmach_t n) {
  int p = 0;
  intmach_t a = 2*s1 + n1;
  intmach_t b = a + n1 + n2;
  for (;;) {
    p++;
    if (a >= n) { a -= n; b -= n; }
    else if (b >= n) break;
    a <<= 1; b <<= 1;
  }
  return p;
}

/* count of leading keys in ka[base..base+len) satisfying (incl ? <= :
   <) key0: exponential gallop from the low end, then binary search ->
   O(log result), so the merges stay linear when runs interleave. */
static CFUN__PROTO(sort_gallop, intmach_t,
                   tagged_t key0, tagged_t *ka, intmach_t base, intmach_t len, int incl) {
  intmach_t lo = 0, hi = len, ofs = 1;
  while (ofs < len) { /* exponential: bracket the boundary */
    int c = KCMP(ka[base + ofs], key0);
    if (incl ? (c <= 0) : (c < 0)) { /* ka[ofs] wins -> boundary > ofs */
      lo = ofs + 1; ofs <<= 1; 
    } else { /* ka[ofs] loses -> boundary <= ofs */
      hi = ofs;
      break;
    }
  }
  while (lo < hi) { /* binary search within [lo,hi) */
    intmach_t mid = lo + ((hi - lo) >> 1);
    int c = KCMP(ka[base + mid], key0);
    if (incl ? (c <= 0) : (c < 0)) lo = mid + 1; else hi = mid;
  }
  CFUN__PROCEED(lo);
}

/* stable in-place galloping merge of adjacent runs a[l..m) and
   a[m..r) by keys ka[]: merge_lo/merge_hi copy the smaller run to
   scratch and merge directionally into the vacated space. */

/* na <= nb: copy A (elements a[la..], keys ka[la..]) to scratch
   b[0..na)/kb[0..na), then merge upward into a[la..]; dest <= B read
   pointer ib -> B never clobbered. */
static CVOID__PROTO(sort_merge_lo, tagged_t *a, tagged_t *b, tagged_t *ka, tagged_t *kb,
                    intmach_t la, intmach_t na, intmach_t mb, intmach_t nb, int keymode) {
  intmach_t t, ia = 0, aend = na, ib = mb, bend = mb + nb, dest = la;
  int cl = 0, cr = 0;
  for (t = 0; t < na; t++) MV_BA(t, la + t);   /* copy A to scratch */
  for (;;) {
    if (KCMP(ka[ib], kb[ia]) < 0) { /* B < A -> take B */
      MV_AA(dest, ib);
      dest++; ib++; cr++; cl = 0;
      if (ib >= bend) goto drainA;
    } else { /* A <= B -> take A (from scratch) */
      MV_AB(dest, ia);
      dest++; ia++; cl++; cr = 0;
      if (ia >= aend) goto done;
    }
    if (cl >= SORT_MIN_GALLOP || cr >= SORT_MIN_GALLOP) {
      for (;;) {
        intmach_t gl, gr, u;
        gl = CFUN__EVAL(sort_gallop, ka[ib], kb, ia, aend - ia, 1); /* A keys <= B key */
        for (u = 0; u < gl; u++) { MV_AB(dest, ia); dest++; ia++; }
        if (ia >= aend) goto done;
        gr = CFUN__EVAL(sort_gallop, kb[ia], ka, ib, bend - ib, 0); /* B keys < A key */
        for (u = 0; u < gr; u++) { MV_AA(dest, ib); dest++; ib++; }
        if (ib >= bend) goto drainA;
        if (gl < SORT_MIN_GALLOP && gr < SORT_MIN_GALLOP) break;
      }
      cl = cr = 0;
    }
  }
drainA:
  while (ia < aend) { MV_AB(dest, ia); dest++; ia++; }
done:
  CVOID__PROCEED;
}

/* nb < na: copy B (elements b[0..nb), keys kb[0..nb)) then merge DOWNWARD into
   a[..mb+nb); dest >= A read pointer ia -> A never clobbered. */
static CVOID__PROTO(sort_merge_hi, tagged_t *a, tagged_t *b, tagged_t *ka, tagged_t *kb,
                    intmach_t la, intmach_t na, intmach_t mb, intmach_t nb, int keymode) {
  intmach_t t, ia = mb - 1, ib = nb - 1, dest = mb + nb - 1;
  int cl = 0, cr = 0;
  for (t = 0; t < nb; t++) MV_BA(t, mb + t);   /* copy B to scratch */
  for (;;) { 
    if (KCMP(kb[ib], ka[ia]) < 0) { /* B < A -> take A (larger) to top */
      MV_AA(dest, ia);
      dest--; ia--; cl++; cr = 0;
      if (ia < la) goto drainB;
    } else { /* A <= B -> take B (from scratch) */
      MV_AB(dest, ib);
      dest--; ib--; cr++; cl = 0;
      if (ib < 0) goto done;
    }
    if (cl >= SORT_MIN_GALLOP || cr >= SORT_MIN_GALLOP) {
      for (;;) {
        intmach_t ga, gb, u, len, cnt;
        len = ia - la + 1;
        cnt = CFUN__EVAL(sort_gallop, kb[ib], ka, la, len, 1);   /* A keys <= B key stay low */
        ga = len - cnt;
        for (u = 0; u < ga; u++) { MV_AA(dest, ia); dest--; ia--; }
        if (ia < la) goto drainB;
        len = ib + 1;
        cnt = CFUN__EVAL(sort_gallop, ka[ia], kb, 0, len, 0);    /* B keys < A key stay low */
        gb = len - cnt;
        for (u = 0; u < gb; u++) { MV_AB(dest, ib); dest--; ib--; }
        if (ib < 0) goto done;
        if (ga < SORT_MIN_GALLOP && gb < SORT_MIN_GALLOP) break;
      }
      cl = cr = 0;
    }
  }
drainB:
  while (ib >= 0) { MV_AB(dest, ib); dest--; ib--; }
done:
  CVOID__PROCEED;
}

/* trim A's already-placed prefix and B's already-placed suffix by galloping, then
   merge the smaller remaining run. */
static CVOID__PROTO(sort_merge2, tagged_t *a, tagged_t *b, tagged_t *ka, tagged_t *kb,
                    intmach_t l, intmach_t m, intmach_t r, int keymode) {
  intmach_t na = m - l, nb = r - m, k;
  k = CFUN__EVAL(sort_gallop, ka[m], ka, l, na, 1);              /* A <= B[0]: already placed */
  l += k; na -= k;
  if (na == 0) CVOID__PROCEED;
  nb = CFUN__EVAL(sort_gallop, ka[l + na - 1], ka, m, nb, 0);    /* B < A[last]: rest placed */
  if (nb == 0) CVOID__PROCEED;
  if (na <= nb) {
    CVOID__CALL(sort_merge_lo, a, b, ka, kb, l, na, m, nb, keymode);
  } else { 
    CVOID__CALL(sort_merge_hi, a, b, ka, kb, l, na, m, nb, keymode);
  }
  CVOID__PROCEED;
}

/* length of the ascending run at a[lo..n) by key ka; strictly-descending runs reversed
   in place (both elements a[] and keys ka[]) */
static CFUN__PROTO(sort_count_run, intmach_t, tagged_t *a, tagged_t *ka,
                   intmach_t lo, intmach_t n, int keymode) {
  intmach_t hi = lo + 1;
  if (hi >= n) CFUN__PROCEED(1);
  if (KCMP(ka[lo], ka[lo+1]) > 0) {                            /* strictly descending */
    hi++;
    while (hi < n && KCMP(ka[hi-1], ka[hi]) > 0) hi++;
    { intmach_t x = lo, y = hi - 1;                            /* reverse -> ascending */
      while (x < y) { SWAP_AA(x, y); x++; y--; }
    }
  } else {                                                     /* ascending / non-decreasing */
    hi++;
    while (hi < n && KCMP(ka[hi-1], ka[hi]) <= 0) hi++;
  }
  CFUN__PROCEED(hi - lo);
}

/* stable binary insertion sort of a[lo..hi) by key ka; a[lo..start) already sorted */
static CVOID__PROTO(sort_binsort, tagged_t *a, tagged_t *ka,
                    intmach_t lo, intmach_t hi, intmach_t start, int keymode) {
  intmach_t i;
  if (start <= lo) start = lo + 1;
  for (i = start; i < hi; i++) {
    tagged_t pivot = a[i], kpivot = ka[i];
    intmach_t left = lo, right = i;
    while (left < right) {
      intmach_t mid = left + ((right - left) >> 1);
      if (KCMP(kpivot, ka[mid]) < 0) right = mid; else left = mid + 1; /* stable */
    }
    { intmach_t s;
      for (s = i; s > left; s--) MV_AA(s, s-1);
    }
    a[left] = pivot; if (keymode) ka[left] = kpivot;
  }
  CVOID__PROCEED;
}

static intmach_t sort_min_run(intmach_t n) {
  intmach_t r = 0;
  while (n >= SORT_MIN_RUN) { r |= (n & 1); n >>= 1; }
  return n + r;
}

static CVOID__PROTO(sort_msort, tagged_t *a, tagged_t *b, tagged_t *ka, tagged_t *kb, intmach_t n, int keymode) {
  if (n < 2) CVOID__PROCEED;
  intmach_t minrun = sort_min_run(n);
  intmach_t sbase[SORT_STACK], slen[SORT_STACK]; int spow[SORT_STACK]; int sp = 0;
  intmach_t b1 = 0, l1 = CFUN__EVAL(sort_count_run, a, ka, 0, n, keymode);
  if (l1 < minrun) {
    intmach_t f = (n < minrun) ? n : minrun;
    CVOID__CALL(sort_binsort, a, ka, 0, f, l1, keymode);
    l1 = f;
  }
  while (b1 + l1 < n) {
    intmach_t b2 = b1 + l1;
    intmach_t l2 = CFUN__EVAL(sort_count_run, a, ka, b2, n, keymode);
    if (l2 < minrun) {
      intmach_t f = (n - b2 < minrun) ? (n - b2) : minrun;
      CVOID__CALL(sort_binsort, a, ka, b2, b2 + f, b2 + l2, keymode);
      l2 = f;
    }
    int P = sort_power(b1, l1, l2, n);
    while (sp > 0 && spow[sp-1] > P) {         /* deeper nodes merge first */
      sp--;
      CVOID__CALL(sort_merge2, a, b, ka, kb, sbase[sp], b1, b1 + l1, keymode);
      b1 = sbase[sp]; l1 += slen[sp];
    }
    sbase[sp] = b1; slen[sp] = l1; spow[sp] = P; sp++;
    b1 = b2; l1 = l2;
  }
  while (sp > 0) {                            /* fold the remaining stack into the last run */
    sp--;
    CVOID__CALL(sort_merge2, a, b, ka, kb, sbase[sp], b1, b1 + l1, keymode);
    b1 = sbase[sp]; l1 += slen[sp];
  }
  CVOID__PROCEED;
}

/* small sorts use a C-stack scratch array (per-call frame, no malloc): 2n for sort/2,
   4n for keysort; larger lists fall back to checkalloc. */
#define SORT_STACK_N 256   /* tagged_t == 2 KB on the C stack; sort/2 n<=128, keysort n<=64 */
#define SORT_ALLOC(sz)   (((sz) <= SORT_STACK_N) ? stackbuf : checkalloc_ARRAY(tagged_t, (sz)))
#define SORT_FREE(sz, p) do { if ((p) != stackbuf) checkdealloc_ARRAY(tagged_t, (sz), (p)); } while(0)

static CBOOL__PROTO(sort_common, int keymode) {
  tagged_t list, car, result;
  intmach_t n, nalloc, i;
  tagged_t *a, *b;
  tagged_t stackbuf[SORT_STACK_N];   /* C-stack scratch for small sorts */

  DEREF(list, X(0));
  { tagged_t p = list; n = 0;
    while (TaggedIsLST(p)) {
      DerefCar(car, p);
      if (keymode && !(TaggedIsSTR(car) && TaggedToHeadfunctor(car) == functor_minus))
        CBOOL__FAIL; /* not a K-V pair -> let Prolog wrapper raise the error */
      DerefCdr(p, p); n++;
    }
    if (p != atom_nil) CBOOL__FAIL; /* improper list / var tail */
  }
  if (n == 0) { CBOOL__LASTUNIFY(atom_nil, X(1)); }

  /* Roots: X(0) (the list), X(1). */
  TEST_HEAP_OVERFLOW(G->heap_top, (2*n + 2)*sizeof(tagged_t) + CONTPAD, 2); /* reserve result */
  DEREF(list, X(0));

  nalloc = n;
  { tagged_t *ka, *kb, p = list;   /* elements a[], cached keys ka[] carried together */
    if (keymode) { /* keysort: 4n (a, b, ka, kb); derive key once */
      a = SORT_ALLOC(4*nalloc); b = a + nalloc; ka = a + 2*nalloc; kb = a + 3*nalloc;
      for (i = 0; i < n; i++) {
        DerefCar(car, p);
        a[i] = car;
        DEREF(ka[i], *TaggedToArg(car, 1)); /* deref the key: bound-var keys sort by value, not cell address */
        DerefCdr(p, p);
      }
    } else { /* sort/2: key IS the element -> ka=a, kb=b (2n) */
      a = SORT_ALLOC(2*nalloc); b = a + nalloc; ka = a; kb = b;
      for (i = 0; i < n; i++) {
        DerefCar(car, p);
        a[i] = car;
        DerefCdr(p, p);
      }
    }
    CVOID__CALL(sort_msort, a, b, ka, kb, n, keymode);
  }

  if (!keymode) { /* sort/2 removes duplicates */
    intmach_t m = 1;
    for (i = 1; i < n; i++)
      if (KCMP(a[i], a[m-1]) != 0) a[m++] = a[i];
    n = m;
  }

  { tagged_t *h = G->heap_top;
    result = atom_nil;
    for (i = n - 1; i >= 0; i--) { h[0] = a[i]; h[1] = result; result = Tagp(LST, h); h += 2; }
    G->heap_top = h;
  }

  SORT_FREE(keymode ? 4*nalloc : 2*nalloc, a);
  CBOOL__LASTUNIFY(result, X(1));
}

#undef KCMP
#undef MV_AA
#undef MV_AB
#undef MV_BA
#undef SWAP_AA

CBOOL__PROTO(prolog_keysort_c) { CBOOL__LASTCALL(sort_common, 1); }
CBOOL__PROTO(prolog_sort_c) { CBOOL__LASTCALL(sort_common, 0); }
