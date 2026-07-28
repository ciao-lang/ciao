#ifndef _CIAO_TABLING_ENGINE_H
#define _CIAO_TABLING_ENGINE_H

#if defined(TABLING)
/* -------------------------- */
/*          Includes          */
/* -------------------------- */

/* -------------- */
/*      Tags      */
/* -------------- */
/* WARNING: these macros need Ciao tag scheme */

#if tagged__size == 64
#define PairInitTag  0xC000000000000001  //to mark the begining of a list in trie.c
#define PairEndTag   0xD000000000000001  //to mark the end of a list in trie.c

#define CommaInitTag 0xB000000000000001  //to mark the begining of comma functor
#define CommaEndTag  0xF000000000000001  //to mark the end of comma functor in trie.c

#define BlobInitTag  0xB000000000000002  // begin a blob (bignum or float) in trie.c
#define BlobEndTag   0xF000000000000002  // end a blob (bignum or float) in trie.c

#define VarTrie      0xE000000000000001  //ID of trie vars
#define AttrTrie     0xE000000000000002  //ID of trie attrs
#define TrieVarIndex(TERM)  (((TERM) & 0x0FFFFFFFFFFFFFFF) >> 3)


#elif tagged__size == 32

#define PairInitTag  0xC0000001  //to mark the begining of a list in trie.c
#define PairEndTag   0xD0000001  //to mark the end of a list in trie.c

#define CommaInitTag 0xB0000001  //to mark the begining of comma functor
#define CommaEndTag  0xF0000001  //to mark the end of comma functor in trie.c

#define BlobInitTag  0xB0000002  // begin a blob (bignum or float) in trie.c
#define BlobEndTag   0xF0000002  // end a blob (bignum or float) in trie.c

#define VarTrie      0xE0000001  //ID of trie vars
#define AttrTrie     0xE0000002  //ID of trie attrs
#define TrieVarIndex(TERM)  (((TERM) & 0x0FFFFFFF) >> 3)

#else
#error "undefined tagged size in tabling/engine.h"
#endif

#define NOEXECUTING  atom_off

/* ------------------------- */
/*      Construct Terms      */
/* ------------------------- */
/* Term construction is unfolded at the call sites using engine primitives:
   variables -> LoadHVA, lists -> MakeLST, scalars -> IntvalToTagged/BoxFloat,
   aligned pointers -> PointerToTerm, structures -> grab heap_top, HeapPush the
   functor + args, then Tagp(STR, base). */

/* Ensure room for N heap cells before building terms below.  Inlines
   ciao_ensure_heap's body (the engine's TEST_HEAP_OVERFLOW idiom): a cheap
   HeapCharAvailable pointer test, calling explicit_heap_overflow ONLY when the
   heap is actually short -- avoiding the cross-dylib ciao_ensure_heap() call +
   PLT stub on the hot per-answer retrieval path.  ARITY 0: callers ensure UP
   FRONT, before any partial term sits on the (non-GC-root) TERM_STACK, so no
   live X regs need preserving. */
#define ENSURE_HEAP_CELLS(N) \
  TEST_HEAP_OVERFLOW(w->heap_top, (N)*sizeof(tagged_t) + CONTPAD, 0)
          

/* ------------------------ */
/*      Destruct Terms      */
/* ------------------------ */
#define IntOfTerm(TERM) (TaggedToIntmach(TERM)) 
#define FloatOfTerm(TERM) (TaggedToFloat(TERM)) 
#define AtomName(ATOM) (((atom_t *)TaggedToAtom(ATOM))->name)
#define HeadOfTerm(TERM) (*TaggedToPointer(TERM))
#define TailOfTerm(TERM) (*(TaggedToPointer(TERM) + 1))
#define ArgOfTerm(A,TERM) (*TaggedToArg(TERM,A))
#define NameOfFunctor(FUNCTOR) (((atom_t *)TaggedToAtom(SetArity(TaggedToHeadfunctor(FUNCTOR),0)))->name)
#define ArityOfFunctor(FUNCTOR)(Arity(TaggedToHeadfunctor(FUNCTOR)))

/* -------------------- */
/*      Test Terms      */
/* -------------------- */
#define IsAtomTerm(TERM) (TaggedIsATM(TERM)) 
#define IsPairTerm(TERM) (TaggedIsLST(TERM)) 
#define IsApplTerm(TERM) (TaggedIsSTR(TERM) && !IsNumber(TERM))
#define IsVarTerm(TERM) (IsVar(TERM))
#define IsNonVarTerm(TERM) (!IsVar(TERM))
#define IsFreeVar(X) (IsVar(X) && ((X) == *TaggedToPointer(X)))

/* NOTE: Trie variables and attributed variables are not Ciao terms: they are
   markers stored in trie nodes */
#if tagged__size == 64
#define IsTrieVar(TERM)   (((TERM) & 0xF000000000000003) == VarTrie)
#define IsTrieAttr(TERM)  (((TERM) & 0xF000000000000003) == AttrTrie)
#elif tagged__size == 32
#define IsTrieVar(TERM)   (((TERM) & 0xF0000003) == VarTrie)
#define IsTrieAttr(TERM)  (((TERM) & 0xF0000003) == AttrTrie)
#else
#error "undefined tagged size in tabling/engine.h"
#endif

#endif

#endif /* _CIAO_TABLING_ENGINE_H */
