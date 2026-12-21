#include <stdlib.h>

#include <ciao/eng.h>
#include <ciao/eng_bignum.h>
#include <ciao/eng_gc.h>


/*

 In Numerical Recipes in C: The Art of Scientific Computing (William H.
 Press, Brian P. Flannery, Saul A. Teukolsky, William T.  Vetterling; New
 York: Cambridge University Press, 1990 (1st ed, p. 207)), the following
 comments are made:
  
   "If you want to generate a random integer between 1 and 10, you should
   always do it by

                  j=1+(int) (10.0*rand()/(RAND_MAX+1.0));

   and never by anything resembling
                                      
                     j=1+((int) (1000000.0*rand()) % 10);
                                      
   (which uses lower-order bits)."

*/

#if defined(Solaris)
long random(void);
void srandom(unsigned seed);
#endif


/* random() gives RANDOM_BITS uniform bits: the units of the integers
   drawn are made of them (no more bits must be declared than given,
   or the bits would overlap) */
#if defined(_WIN32) || defined(_WIN64) /* MinGW */
/* No random() and srandom(): from rand() and srand(), whose rand()
   gives the bits of RAND_MAX */
#define srandom srand
#if RAND_MAX == 0x7fff
/* two values of 15 bits (in a long of 32 bits) */
static long win32_random(void) {
  long high = rand();
  return high * (RAND_MAX + 1L) + rand();
}
#define random win32_random
#define RANDOM_BITS 30
#elif RAND_MAX == 0x7fffffff
#define random rand
#define RANDOM_BITS 31
#else
#error "random.c: RAND_MAX is not 2^15-1 nor 2^31-1"
#endif
#else
#define RANDOM_BITS 31 /* the range of random() is [0, 2^31-1] (POSIX) */
#endif
#define RANDOM_MAX (((int64_t)1 << RANDOM_BITS) - 1) /* (a long may have 32 bits) */

/* This is for RANDOM in [0 1)
#define RANDOM ((flt64_t) -random()/(-RANDOM_MAX-1))
*/

/* This is for RANDOM in [0 1] */
#define RANDOM ((flt64_t)random()/RANDOM_MAX)

CBOOL__PROTO(prolog_random) {
  ERR__FUNCTOR("random:random", 1);
  DEREF(X(0),X(0));

  if (!IsVar(X(0))) {
    BUILTIN_ERROR(ERR_instantiation_error,atom_nil,1);
  }

  CBOOL__LASTUNIFY(BoxFloat(RANDOM),X(0));
}

/* A random bignum unit */
static bignum_t random_unit(void) {
  bignum_t u = 0;
  for (int got = 0; got < (int)(8*sizeof(bignum_t)); got += RANDOM_BITS) {
    u = (u << RANDOM_BITS) | (bignum_t)random();
  }
  return u;
}

/* random/3 with integer bounds X(0) and X(1), one of them a bignum:
   v in [0, X(1)-X(0)] is drawn as for small bounds, with the bn_*
   functions for the subtraction and the addition.  As the arithmetic
   does, they work above the heap top: the result of the addition at
   the heap top (closed by bn_finish), then the difference and v as
   temporaries; room for the three is made first (the bounds stay in
   X(0) and X(1), which are roots if the heap is collected) */
static CBOOL__PROTO(random3_bignum) {
  DECL_BIGNUM_FOR_INTVAL(lb);
  DECL_BIGNUM_FOR_INTVAL(ub);
  bignum_t *low, *up;
  ENSURE_BIGNUM(X(0), lb, low);
  ENSURE_BIGNUM(X(1), ub, up);
  intmach_t n = BignumLength(low);
  if (BignumLength(up) > n) n = BignumLength(up);
  /* bytes of each of the three: the difference has at most n+1 units,
     v one more, and their sum one more than that; the bn_* functions
     ask for room for the header twice (bn_finish copies it after the
     units) */
  size_t bytes = sizeof(functor_t) + (n+4)*sizeof(bignum_t);
  bytes = (bytes + sizeof(tagged_t) - 1) / sizeof(tagged_t) * sizeof(tagged_t);
  if (HeapCharAvailable(G->heap_top) < (intmach_t)(3*bytes + CONTPAD)) {
    CVOID__CALL(explicit_heap_overflow, (3*bytes + CONTPAD)*2, 3);
    ENSURE_BIGNUM(X(0), lb, low);
    ENSURE_BIGNUM(X(1), ub, up);
  }
  char *h = (char *)G->heap_top;
  bignum_t *range = (bignum_t *)(h + bytes);
  bignum_t *v = (bignum_t *)(h + 2*bytes);
  if (bn_subtract(up, low, range, v) != 0) {
    SERIOUS_FAULT("random/3: miscalculated size of bignum");
  }
  intmach_t rl = BignumLength(range);
  if ((signed_bignum_t)Bn(range, rl) < 0) CBOOL__FAIL; /* up < low */
  /* t: the top nonzero unit of the range (0 if the range is 0) */
  intmach_t t = rl;
  while (t > 0 && Bn(range, t) == 0) t--;
  /* v: units 1..t random (unit t with the bits of the range's), and a
     0 unit above (positive), drawn again while v > range */
  bignum_t topmask = 0;
  if (t > 0) {
    int lz = __builtin_clzll((unsigned long long)Bn(range, t)) - (64 - 8*(int)sizeof(bignum_t));
    topmask = (lz == 0) ? ~(bignum_t)0 : (((bignum_t)1 << (8*sizeof(bignum_t) - lz)) - 1);
  }
  for (;;) {
    for (intmach_t i = 1; i <= t; i++) Bn(v, i) = random_unit();
    if (t > 0) Bn(v, t) &= topmask;
    Bn(v, t+1) = 0;
    BignumSetLength(v, t+1);
    /* v <= range? (from the top unit) */
    intmach_t i = t;
    while (i > 0 && Bn(v, i) == Bn(range, i)) i--;
    if (i == 0 || Bn(v, i) < Bn(range, i)) break;
  }
  /* low+v at the heap top, below the temporaries */
  if (bn_add(low, v, (bignum_t *)h, range) != 0) {
    SERIOUS_FAULT("random/3: miscalculated size of bignum");
  }
  CBOOL__LASTUNIFY(CFUN__EVAL(bn_finish), X(2));
}

CBOOL__PROTO(prolog_random3)
{
  ERR__FUNCTOR("random:random", 3);
  DEREF(X(0),X(0));
  if (!IsNumber(X(0))) {
    ERROR_IN_ARG(X(0),1,ERR_type_error(number));
  }

  DEREF(X(1),X(1));
  if (!IsNumber(X(1))) {
    ERROR_IN_ARG(X(1),2,ERR_type_error(number));
  }

  if (IsInteger(X(0)) && IsInteger(X(1))) {
    if (!TaggedIsSmall(X(0)) || !TaggedIsSmall(X(1))) {
      CBOOL__LASTCALL(random3_bignum);
    }
    intmach_t low = GetSmall(X(0));
    intmach_t up  = GetSmall(X(1));
    if (up < low) CBOOL__FAIL;
    /* a uniform v in [0, up-low]: as many random bits as up-low has,
       drawn again while v > up-low (less than 2 draws on average) */
    uint64_t range = (uint64_t)up - (uint64_t)low;
    uint64_t v = 0;
    if (range > 0) {
      int b = 64 - __builtin_clzll(range);
      uint64_t mask = (b == 64) ? ~(uint64_t)0 : (((uint64_t)1 << b) - 1);
      do {
        v = 0;
        for (int got = 0; got < b; got += RANDOM_BITS) {
          v = (v << RANDOM_BITS) | (uint64_t)random();
        }
        v &= mask;
      } while (v > range);
    }
    CBOOL__LASTUNIFY(IntvalToTagged(low + (intmach_t)v), X(2));
  } else{
    flt64_t low = TaggedToFloat(X(0));
    flt64_t up  = TaggedToFloat(X(1));
    flt64_t r = low+RANDOM*(up-low);
    CBOOL__LASTUNIFY(BoxFloat(r), X(2));
  }
}

CBOOL__PROTO(prolog_srandom) {
  ERR__FUNCTOR("random:srandom", 1);
  DEREF(X(0),X(0));

  if (IsVar(X(0))) {
    srandom(1);
  } else if (IsInteger(X(0))) {
    srandom((int)GetSmall(X(0)));
  } else {
    ERROR_IN_ARG(X(0),1,ERR_type_error(integer));
  }

  return TRUE;
}

