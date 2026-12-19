/*
 *  atomic_basic.c
 *
 *  See Copyright Notice in ciaoengine.pl
 */

#include <ciao/eng.h>
#if !defined(OPTIM_COMP)
#include <ciao/eng_bignum.h> /* for StringToInt,StringToInt_nogc */
#include <ciao/eng_gc.h>
#include <ciao/eng_registry.h>
#include <ciao/dtoa_ryu.h>
#include <ciao/atomic_basic.h>
#endif
#include <ciao/io_basic.h> /* isValidRune */

#include <stdlib.h> /* atof() */
#include <string.h>
#include <math.h> /* NAN, INFINITY */

static CBOOL__PROTO(prolog_constant_codes,
                    bool_t atomp,
                    bool_t numberp,
                    int ci,
                    bool_t chars);

CBOOL__PROTO(prolog_name) {
  // ERR__FUNCTOR("atomic_basic:name", 2);
  CBOOL__LASTCALL(prolog_constant_codes,TRUE,TRUE,1,FALSE);
}

CBOOL__PROTO(prolog_atom_codes) {
  // ERR__FUNCTOR("atomic_basic:atom_codes", 2);
  CBOOL__LASTCALL(prolog_constant_codes,TRUE,FALSE,1,FALSE);
}

CBOOL__PROTO(prolog_number_codes_2) {
  // ERR__FUNCTOR("atomic_basic:number_codes", 2);
  CBOOL__LASTCALL(prolog_constant_codes,FALSE,TRUE,1,FALSE);
}

CBOOL__PROTO(prolog_number_codes_3) {
  // ERR__FUNCTOR("atomic_basic:number_codes", 3);
  CBOOL__LASTCALL(prolog_constant_codes,FALSE,TRUE,2,FALSE);
}

CBOOL__PROTO(prolog_atom_chars) {
  // ERR__FUNCTOR("atomic_basic:atom_chars", 2);
  CBOOL__LASTCALL(prolog_constant_codes,TRUE,FALSE,1,TRUE);
}

CBOOL__PROTO(prolog_number_chars) {
  // ERR__FUNCTOR("atomic_basic:number_chars", 2);
  CBOOL__LASTCALL(prolog_constant_codes,FALSE,TRUE,1,TRUE);
}

CBOOL__PROTO(prolog_char_code) {
  ERR__FUNCTOR("atomic_basic:char_code", 2);
  c_rune_t r;

  DEREF(X(0),X(0));
  DEREF(X(1),X(1));
  if (IsVar(X(0))) {
    if (IsVar(X(1))) {
      BUILTIN_ERROR(ERR_instantiation_error,X(0),1);
    }
    if (!IsInteger(X(1))) {
      BUILTIN_ERROR(ERR_type_error(integer),X(1),2);
    }
    if (!TaggedIsSmall(X(1)) || !isValidRune(GetSmall(X(1)))) {
      BUILTIN_ERROR(ERR_representation_error(character_code),X(1),2);
    }
    CBOOL__LASTUNIFY(X(0),rune_char_atom(GetSmall(X(1))));
  }
  if (!atom_char_rune(X(0),&r)) {
    BUILTIN_ERROR(ERR_type_error(character),X(0),1);
  }
  if (!IsVar(X(1))) {
    if (!IsInteger(X(1))) {
      BUILTIN_ERROR(ERR_type_error(integer),X(1),2);
    }
    if (!TaggedIsSmall(X(1)) || GetSmall(X(1)) < 0) {
      BUILTIN_ERROR(ERR_representation_error(character_code),X(1),2);
    }
  }
  CBOOL__LASTUNIFY(X(1),MakeSmall(r));
}

static inline bool_t is_digit10(char c) {
  return c >= '0' && c <= '9';
}

static inline bool_t str_to_flt64(char *AtBuf, int base, flt64_t *rnum) {
  char *s = AtBuf;

  if (base != 10) return FALSE;

  /* first pass to check syntax */
  char c;
  c = *s++;
  /* skip sign */
  if (c=='-') c = *s++;
  /* skip AAA in AAA.BBB */
  while(is_digit10(c)) { c = *s++; };
  /* skip '.' */
  if (c!='.') return FALSE;
  c = *s++;
  /* skip BBB in AAA.BBB */
  if (!is_digit10(c)) return FALSE;
  c = *s++;
  while(is_digit10(c)) { c = *s++; };
  /* skip exponent */
  if (c=='e' || c=='E') {
    c = *s++;
    if (c=='+' || c=='-') c = *s++;
    if (!is_digit10(c)) return FALSE;
    c = *s++;
    while(is_digit10(c)) { c = *s++; };
  }
  if (c!='\0') return FALSE;
  /* convert, asumming no errors */ 
  *rnum = atof(AtBuf);
  return TRUE;
}

 /* INTEGER :== [minus]{digit} */
 /* FLOAT :== [minus]{digit}.{digit}[exp[sign]{digit}] */
 /* ATOM :== {char} */

/* --------------------------------------------------------------------------- */
/* Characters in UTF-8 (atom names, Atom_Buffer; see rune.h) */

/* The number of runes in the N bytes at S */
intmach_t utf8_rune_count(const char *s, intmach_t n) {
  intmach_t i = 0, count = 0;
  c_rune_t r;
  while (i < n) {
    i += rune_utf8_decode((const unsigned char *)s+i, n-i, &r);
    count++;
  }
  return count;
}

/* The list of the runes in the N bytes at S (heap for utf8_rune_count
   cells ensured by the caller) */
CFUN__PROTO(utf8_to_list, tagged_t, const char *s, intmach_t n) {
  tagged_t l = atom_nil;
  tagged_t *last = NULL;
  intmach_t i = 0;
  c_rune_t r;
  while (i < n) {
    tagged_t cell;
    i += rune_utf8_decode((const unsigned char *)s+i, n-i, &r);
    MakeLST(cell, MakeSmall(r), atom_nil);
    if (last == NULL) l = cell; else *last = cell;
    last = G->heap_top - 1; /* (the cdr of cell) */
  }
  CFUN__PROCEED(l);
}

/* The one-character atom of the rune R */
tagged_t rune_char_atom(c_rune_t r) {
  unsigned char buf[5];
  int n = rune_utf8_encode(r, buf);
  buf[n] = '\0';
  return GET_ATOM_L((char *)buf, n); /* (also for the NUL character) */
}

/* T is a one-character atom, of the rune *R */
bool_t atom_char_rune(tagged_t t, c_rune_t *r) {
  intmach_t n;
  if (!TaggedIsATM(t)) return FALSE;
  n = GetAtomLen(t);
  return n > 0 &&
    rune_utf8_decode((const unsigned char *)GetString(t), n, r) == n;
}

/* The list of the one-character atoms of the runes in the N bytes at
   S (heap for utf8_rune_count cells ensured by the caller) */
CFUN__PROTO(utf8_to_char_list, tagged_t, const char *s, intmach_t n) {
  tagged_t l = atom_nil;
  tagged_t *last = NULL;
  intmach_t i = 0;
  c_rune_t r;
  while (i < n) {
    tagged_t cell;
    i += rune_utf8_decode((const unsigned char *)s+i, n-i, &r);
    MakeLST(cell, rune_char_atom(r), atom_nil);
    if (last == NULL) l = cell; else *last = cell;
    last = G->heap_top - 1; /* (the cdr of cell) */
  }
  CFUN__PROCEED(l);
}

/* The number of characters in the name of the atom A */
#define AtomRuneLen(A) (TaggedToAtom((A))->is_ascii ? GetAtomLen((A)) : \
                        utf8_rune_count(GetString((A)), GetAtomLen((A))))

/* The offset in the N bytes at S of the character K (from 0; K at most
   the number of characters) */
static intmach_t utf8_offset(const char *s, intmach_t n, intmach_t k) {
  intmach_t i = 0;
  c_rune_t r;
  while (k > 0) {
    i += rune_utf8_decode((const unsigned char *)s+i, n-i, &r);
    k--;
  }
  return i;
}

/* The offset in the name of the atom A of its character K */
#define AtomRuneOffset(A, K) (TaggedToAtom((A))->is_ascii ? (K) : \
                              utf8_offset(GetString((A)), GetAtomLen((A)), (K)))

/* Whether the byte offset I in the N bytes at S starts a character */
static bool_t utf8_is_boundary(const char *s, intmach_t n, intmach_t i) {
  intmach_t j = 0;
  c_rune_t r;
  while (j < i) j += rune_utf8_decode((const unsigned char *)s+j, n-j, &r);
  return j == i;
}

/* Read the escape sequence at S (the text after the backslash, e.g. the
   "n" in 0'\n, or "x41\" in 0'\x41\) as the reader does.  Returns the
   text after it, with the character code in *CODE; or NULL if it is not
   an escape sequence, or if the code is not a character. */
static const char *char_escape(const char *s, int *code) {
  int base, n, d;
  c_rune_t r = 0;
  switch (*s) {
  case 'a': *code = 7; return s+1;   /* alert */
  case 'b': *code = 8; return s+1;   /* backspace */
  case 't': *code = 9; return s+1;   /* horizontal tab */
  case 'n': *code = 10; return s+1;  /* newline */
  case 'v': *code = 11; return s+1;  /* vertical tab */
  case 'f': *code = 12; return s+1;  /* form feed */
  case 'r': *code = 13; return s+1;  /* carriage return */
  case 'e': *code = 27; return s+1;  /* escape (not in ISO) */
  case 's': *code = 32; return s+1;  /* space (not in ISO) */
  case 'd': *code = 127; return s+1; /* delete (not in ISO) */
  case '\\': case '\'': case '"': case '`':
    *code = *s; return s+1;
  case 'x': base = 16; n = 0; s++; break; /* \xH...\ */
  case 'u': base = 16; n = 4; s++; break; /* \uHHHH */
  case 'U': base = 16; n = 8; s++; break; /* \UHHHHHHHH */
  default: base = 8; n = 0; break;        /* \O...\ */
  }
  /* exactly N digits, or (N=0) at least one and a closing backslash */
  const char *digs = s;
  for (; n==0 || s-digs<n; s++) {
    if (*s>='0' && *s<='9') d = *s-'0';
    else if (*s>='a' && *s<='f') d = *s-'a'+10;
    else if (*s>='A' && *s<='F') d = *s-'A'+10;
    else break;
    if (d>=base) break;
    r = r*base+d;
    if (r>0x10FFFF) return NULL;
  }
  if (n==0) {
    if (s==digs || *s!='\\') return NULL;
    s++;
  } else if (s-digs<n) {
    return NULL;
  }
  if (r>=0xD800 && r<=0xDFFF) return NULL; /* (a surrogate) */
  *code = r;
  return s;
}

/* string_to_number() tries to convert the string pointed to by AtBuf in a
   number contained in the tagged word *strnum.  If this cannot be done
   (e.g., AtBuf does not correspond syntactically to a number), FALSE is
   returned.  Otherwise, TRUE is returned and the conversion is done */

CBOOL__PROTO(string_to_number,
             char *AtBuf,
             int base,
             bool_t allow_radix,
             tagged_t *strnum,
             int liveregs) {
  static const char char_digit[] = {
    -1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,
    -1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,
    -1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,
     0, 1, 2, 3, 4, 5, 6, 7, 8, 9,-1,-1,-1,-1,-1,-1, /* 0-9 */
    -1,10,11,12,13,14,15,16,17,18,19,20,21,22,23,24, /* A... */
    25,26,27,28,29,30,31,32,33,34,35,-1,-1,-1,-1,-1, /* ...Z */
    -1,10,11,12,13,14,15,16,17,18,19,20,21,22,23,24, /* a... */
    25,26,27,28,29,30,31,32,33,34,35,-1,-1,-1,-1,-1, /* ...z */
    -1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,
    -1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,
    -1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,
    -1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,
    -1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,
    -1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,
    -1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,
    -1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1,-1
  };

  bool_t sign = FALSE;
  char *s = AtBuf;
  char *numstart;
  int i, d;
  /* skip leading layout (ISO allows it before the number) */
  while (*s==' '||*s=='\t'||*s=='\n'||*s=='\r'||*s=='\f'||*s=='\v') s++;
  numstart = s;
  i = (unsigned char)*s++;
  if (i=='-') {
    sign = TRUE;
    i = (unsigned char)*s++;
  }
  if (i=='0') {
    /* special cases: nan and infinity (s points just after the '0') */
    if (strcmp(s, ".Nan")==0) {
      double num = sign ? -NAN : NAN;
      *strnum = BoxFloat(num);
      CBOOL__PROCEED;
    } else if (strcmp(s, ".Inf")==0) {
      double num = sign ? -INFINITY : INFINITY;
      *strnum = BoxFloat(num);
      CBOOL__PROCEED;
    }
    /* radix-prefixed integers (0x,0o,0b) and char code (0'c); only on
       the default-base path (number_codes/2 and the reader), so
       number_codes/3 with an explicit base is unaffected */
    if (allow_radix) {
      int c1 = (unsigned char)*s;
      if (c1=='x'||c1=='o'||c1=='b') {
        int pbase = (c1=='x') ? 16 : (c1=='o') ? 8 : 2;
        char *digs = s+1, *q = digs;
        while ((d = char_digit[(unsigned char)*q]) >= 0 && d < pbase) q++;
        if (q!=digs && *q=='\0') { /* at least one digit, no trailing junk */
          /* Parse the prefix-less digits. A negative base asks
             StringToInt to negate the result. */
          StringToInt(digs, sign ? -pbase : pbase, *strnum, liveregs);
          CBOOL__PROCEED;
        }
        CBOOL__FAIL;
      } else if (c1=='\'') { /* 0'c : code of a character or escape */
        int cc = (unsigned char)*(s+1);
        if (cc=='\\') { /* 0'\n, 0'\x41\ */
          int code;
          const char *e = char_escape(s+2, &code);
          if (e!=NULL && *e=='\0') {
            *strnum = MakeSmall(sign ? -code : code);
            CBOOL__PROCEED;
          }
          CBOOL__FAIL;
        }
        if (cc=='\'' && *(s+2)=='\'' && *(s+3)=='\0') { /* 0''' : a quote */
          *strnum = MakeSmall(sign ? -'\'' : '\'');
          CBOOL__PROCEED;
        }
        if (cc!=0) { /* (a character, in UTF-8) */
          c_rune_t r;
          int k = rune_utf8_decode((const unsigned char *)s+1, strlen(s+1), &r);
          if (*(s+1+k)=='\0') {
            *strnum = MakeSmall(sign ? -r : r);
            CBOOL__PROCEED;
          }
        }
        CBOOL__FAIL; /* malformed */
      }
    }
  }
  /* integers or float */
  d = char_digit[i];
  while (0 <= d && d < base) {
    i = (unsigned char)*s++;
    d = char_digit[i];
  }
  if ((s - numstart) - sign <= 1) {
    CBOOL__FAIL; /* No digit found! */
  }
  if (i=='\0') { /* ended in \0, integer (small or bignum) */
    StringToInt(numstart, base, *strnum, liveregs);
    CBOOL__PROCEED;
  } else if (i=='.') { /* maybe a float */ /* TODO: allow 1e0 syntax (see tokenize.pl too) */
    flt64_t num;
    if (str_to_flt64(numstart, base, &num)) {
      *strnum = BoxFloat(num);
      CBOOL__PROCEED;
    } else {
      CBOOL__FAIL;
    }
  }
  /* maybe a non-numeric atom */
  CBOOL__FAIL;
}

/* Precond: 2<=abs(base)<=36 for integers, base==10 for floats */
CVOID__PROTO(number_to_string, tagged_t term, int base) {
  if (TaggedIsSmall(term)) {
    intval_t l = GetSmall(term);
    char hibase = 'a'-10;
    bool_t sx = (l>=0);
    intmach_t digit;
    char *c0, *c, d;

    if (base<0) {
      hibase = 'A'-10;
      base = -base;
    }
    c = Atom_Buffer;
    if (!sx) {
      *c++ = '-';
      l = -l;
    }

    do {
      digit = l % base;
      l /= base;
      *c++ = (digit<10 ? '0'+digit : hibase+digit);
    } while (l>0);

    *c++ = 0;
    for (c0=Atom_Buffer+1-sx, c-=2; c0<c; c0++, c--) {
      d = *c0;
      *c0 = *c;
      *c = d;
    }
  } else if (IsFloat(term)) {
    flt64_t f;
    char *cbuf;

    /* TODO: use a specialized version (TaggedToFloat assuming float) */
    f = TaggedToFloat(term);

    /* assume (Atom_Buffer_Length >= 1024) */
    cbuf = Atom_Buffer;
    dtoa_ryu(f, cbuf); /* assume base==10 */
  } else { /* if (IsBignum(term)) */
    CVOID__CALL(bn_to_string,TaggedToBignum(term),base);
  }
}

/* Skip layout text: blanks and comments (a comment that is not closed
   takes the rest of S) */
static char *skip_layout(char *s) {
  for (;;) {
    if (*s==' '||*s=='\t'||*s=='\n'||*s=='\r'||*s=='\f'||*s=='\v') {
      s++;
    } else if (*s=='%') {
      while (*s!='\0' && *s!='\n') s++;
    } else if (*s=='/' && s[1]=='*') {
      char *e = strstr(s+2, "*/");
      if (e==NULL) return s+strlen(s);
      s = e+2;
    } else {
      return s;
    }
  }
}

/* The number in S as read/1 reads it, with layout text before it and
   after the minus sign ("- 1", "'-'1"), as a string for
   string_to_number (a suffix of S, which may be modified) */
static char *skip_number_layout(char *s) {
  char *n;
  s = skip_layout(s);
  if (*s=='-') {
    n = s+1;
    if (*n=='/') return s; /* (not a comment: a symbol atom -/...) */
  } else if (strncmp(s, "'-'", 3)==0) {
    n = s+3;
  } else {
    return s;
  }
  n = skip_layout(n)-1;
  *n = '-';
  return n;
}

/* Note: The ci parameter indicates where are the String argument.  If
   ci = 2, then there are 3 parameters, indicating that the second
   parameter could be the numeric base.
*/
/* name/2, atom_codes/2, number_codes/2,3, and atom_chars/2,
   number_chars/2 if CHARS (the lists hold one-character atoms) */
static CBOOL__PROTO(prolog_constant_codes,
                    bool_t atomp, bool_t numberp, int ci, bool_t chars) {
  /* Note: This ERR__FUNCTOR is not related to an exported predicate,
     since prolog_constant_codes is called from other places. I have
     some ideas of refining error reporting without hindering
     performance (please, ask me before changing this code). -- JFMC
   */
  ERR__FUNCTOR("atomic_basic:$constant_codes", 3);
  char *s;
  intmach_t i;
  int base, k;
  c_rune_t rune;
  tagged_t car, cdr;
  bool_t partial;
  tagged_t seen; /* a previous cell, to find a cyclic list */
  uintmach_t cells, next_seen;

  DEREF(X(0),X(0));
  DEREF(X(1),X(1));
  if (ci==2) {
    DEREF(X(2),X(2));
  }

  /* Construct a character string (UTF-8) from the input list.  A
     list with variables is written from the first argument
     (construct_list), after checking the elements that are bound. */
  partial = FALSE;
  cdr = X(ci);
  seen = atom_nil;
  cells = 0;
  next_seen = 1;
  s = Atom_Buffer;
  for (i=0; cdr!=atom_nil; i+=k) {
    if (IsVar(cdr)) goto construct_list;
    if (!TaggedIsLST(cdr)) {
      BUILTIN_ERROR(ERR_type_error(list),X(ci),ci+1);
    }
    if (cdr == seen) { /* (the error is copied: it cannot have the list) */
      BUILTIN_ERROR(ERR_representation_error(term),atom_nil,ci+1);
    }
    if (++cells == next_seen) { seen = cdr; next_seen *= 2; }
    ENSURE_ATOM_BUFFER(i+3, { s = Atom_Buffer+i; });
    DerefCar(car,cdr);
    if (IsVar(car)) {
      partial = TRUE;
      k = 0;
      DerefCdr(cdr,cdr);
      continue;
    }
    if (chars) {
      if (!atom_char_rune(car, &rune)) {
        BUILTIN_ERROR(ERR_type_error(character), car, ci+1);
      }
    } else {
      if (!TaggedIsSmall(car)) {
        if (IsInteger(car)) { /* bigint */
          BUILTIN_ERROR(ERR_representation_error(character_code), car, ci+1);
        }
        BUILTIN_ERROR(ERR_type_error(integer), car, ci+1);
      }
      rune = GetSmall(car);
      if (!isValidRune(rune)) {
        BUILTIN_ERROR(ERR_representation_error(character_code), car, ci+1);
      }
    }
    if (partial) {
      k = 0;
    } else {
      k = rune_utf8_encode(rune, (unsigned char *)s);
      s += k;
    }
    DerefCdr(cdr,cdr);
  }
  if (partial) goto construct_list;
  ENSURE_ATOM_BUFFER(i, { s = Atom_Buffer+i; });
  *s++ = '\0';

  /* Atom_Buffer contains now the string, and i its size */

  // TODO: add some limit? (JFMC)
  // #if !defined(USE_DYNAMIC_ATOM_SIZE)
  // if (i>=MAXATOM) {
  //   BUILTIN_ERROR(ERR_representation_error(max_atom_length), X(0), 1);
  // }
  // #endif

  if(!IsVar(X(0))){
    if (!numberp) {
      if(!TaggedIsATM(X(0))) {
        BUILTIN_ERROR(ERR_type_error(atom), X(0), 1);
      }
    } else if (!atomp) {
      if (!IsNumber(X(0))) {
        BUILTIN_ERROR(ERR_type_error(number), X(0), 1);
      }
    } else { // TODO:[oc-merge] reachable?
      if (!TermIsAtomic(X(0))) {
        BUILTIN_ERROR(ERR_type_error(atomic),X(0),1);
      }
    }
  }

  if (numberp && memchr(Atom_Buffer, 0, i) == NULL) {
    tagged_t result;
    if (ci==2) {
      if (TaggedIsSmall(X(1))) {
        base = GetSmall(X(1));
      } else if (IsInteger(X(1))) { /* bigint */
        base = 0; // forces radix error
      } else {
        BUILTIN_ERROR(ERR_type_error(integer),X(1),2);
      }
    } else { // if (ci==1)
      base = GetSmall(current_radix);
    }
    if ((base < 2)||(base > 36)) {
      //printf("--9--\n");
      BUILTIN_ERROR(ERR_domain_error(source_sink),X(1),2); // TODO:[JF] add new radix error
    }
    s = Atom_Buffer;
    if (!atomp && ci==1) s = skip_number_layout(s); /* (not in name/2) */
    if (CBOOL__SUCCEED(string_to_number, s, base, (ci==1), &result, ci+1)) {
      CBOOL__LASTUNIFY(result, X(0));
    }
    if (!atomp && ci==1) {
      /* number_codes/2: a malformed number is an ISO syntax_error.
         (name/2 has atomp=TRUE and falls through to an atom below;
         number_codes/3 has ci==2 and keeps the fail.) */
      BUILTIN_ERROR(ERR_syntax_error(illegal_number), X(ci), ci+1);
    }
  }
  if (numberp && !atomp && ci==1) { /* number_codes/2 with a NUL */
    BUILTIN_ERROR(ERR_syntax_error(illegal_number), X(ci), ci+1);
  }
  CBOOL__TEST(atomp);
  CBOOL__LASTUNIFY(GET_ATOM_L(Atom_Buffer, i), X(0));

 construct_list:
  if (IsVar(X(0))) {
    BUILTIN_ERROR(ERR_instantiation_error,X(0),2);
  }
  if (numberp && IsNumber(X(0))) {
    if (ci==2) {
      if (TaggedIsSmall(X(1))) {
        base = GetSmall(X(1));
      } else if (IsInteger(X(1))) { /* bigint */
        base = 0; // forces radix error
      } else {
        BUILTIN_ERROR(ERR_type_error(integer),X(1),2);
      }
    } else { // if (ci==1)
      base = GetSmall(current_radix);
    }
    if ((base < 2)||(base > 36)||
        (base != 10 && IsFloat(X(0)))) {
      BUILTIN_ERROR(ERR_domain_error(source_sink),X(1),2); // TODO:[JF] add new radix error
    }
    CVOID__CALL(number_to_string,X(0),base);
    s = Atom_Buffer;
    i = strlen(s);
  } else if (atomp && TaggedIsATM(X(0))) {
    s = GetString(X(0));
    i = GetAtomLen(X(0));
  } else {
    if (numberp) {
      if (atomp) {
        BUILTIN_ERROR(ERR_type_error(atomic),X(0),1);
      } else {
        BUILTIN_ERROR(ERR_type_error(number),X(0),1);
      }
    } else {
      BUILTIN_ERROR(ERR_type_error(atom),X(0),1);
    }
  }

  ENSURE_HEAP_LST(utf8_rune_count(s, i), ci+1);
  if (chars) {
    CBOOL__LASTUNIFY(CFUN__EVAL(utf8_to_char_list, s, i),X(ci));
  }
  CBOOL__LASTUNIFY(CFUN__EVAL(utf8_to_list, s, i),X(ci));
}

/* --------------------------------------------------------------------------- */
/* Byte views of atoms and strings (atom_bytes/2, string_bytes/2): the
   bytes are those of UTF-8, with the bytes that are not valid UTF-8
   kept as the runes RUNE_BYTE_ESCAPE+B (see rune.h) */

/* (the result of filling Atom_Buffer from a list) */
#define LIST_UNBOUND -1 /* an unbound tail or element */
#define LIST_NOT_LIST -2 /* not a list (*bad: the list) */
#define LIST_NOT_INTEGER -3 /* an element that is not an integer (*bad) */
#define LIST_BAD_ELEMENT -4 /* an integer out of range (*bad) */

/* The bytes of the list L into Atom_Buffer: their count, or one of
   LIST_* */
static CFUN__PROTO(byte_list_to_buffer, intmach_t, tagged_t l, tagged_t *bad) {
  tagged_t cdr, car;
  intmach_t i = 0;
  DEREF(cdr, l);
  while (cdr != atom_nil) {
    if (IsVar(cdr)) return LIST_UNBOUND;
    if (!TaggedIsLST(cdr)) { *bad = l; return LIST_NOT_LIST; }
    DerefCar(car, cdr);
    if (IsVar(car)) return LIST_UNBOUND;
    if (!IsInteger(car)) { *bad = car; return LIST_NOT_INTEGER; }
    if (!TaggedIsSmall(car) || GetSmall(car) < 0 || GetSmall(car) > 255) {
      *bad = car; return LIST_BAD_ELEMENT;
    }
    ENSURE_ATOM_BUFFER(i, {});
    Atom_Buffer[i++] = (char)GetSmall(car);
    DerefCdr(cdr, cdr);
  }
  return i;
}

/* The UTF-8 bytes of the list of runes L into Atom_Buffer: their
   count, or one of LIST_* */
static CFUN__PROTO(rune_list_to_buffer, intmach_t, tagged_t l, tagged_t *bad) {
  tagged_t cdr, car;
  intmach_t i = 0;
  unsigned char buf[4];
  int k;
  DEREF(cdr, l);
  while (cdr != atom_nil) {
    if (IsVar(cdr)) return LIST_UNBOUND;
    if (!TaggedIsLST(cdr)) { *bad = l; return LIST_NOT_LIST; }
    DerefCar(car, cdr);
    if (IsVar(car)) return LIST_UNBOUND;
    if (!IsInteger(car)) { *bad = car; return LIST_NOT_INTEGER; }
    if (!TaggedIsSmall(car) ||
        (k = rune_utf8_encode(GetSmall(car), buf)) == 0) {
      *bad = car; return LIST_BAD_ELEMENT;
    }
    ENSURE_ATOM_BUFFER(i+3, {});
    for (int j = 0; j < k; j++) Atom_Buffer[i++] = (char)buf[j];
    DerefCdr(cdr, cdr);
  }
  return i;
}

/* The list of the N bytes at S (heap ensured by the caller) */
static CFUN__PROTO(bytes_to_list, tagged_t, const char *s, intmach_t n) {
  tagged_t l = atom_nil;
  while (n > 0) {
    n--;
    MakeLST(l, MakeSmall((unsigned char)s[n]), l);
  }
  CFUN__PROCEED(l);
}

/* atom_bytes(Atom, Bytes) */
CBOOL__PROTO(prolog_atom_bytes) {
  ERR__FUNCTOR("atomic_basic:atom_bytes", 2);
  intmach_t n;
  tagged_t bad = 0;

  DEREF(X(0), X(0));
  if (TaggedIsATM(X(0))) {
    n = GetAtomLen(X(0));
    ENSURE_HEAP_LST(n, 2);
    CBOOL__LASTUNIFY(CFUN__EVAL(bytes_to_list, GetString(X(0)), n), X(1));
  }
  if (!IsVar(X(0))) {
    BUILTIN_ERROR(ERR_type_error(atom), X(0), 1);
  }
  n = CFUN__EVAL(byte_list_to_buffer, X(1), &bad);
  switch (n) {
  case LIST_UNBOUND: BUILTIN_ERROR(ERR_instantiation_error, X(1), 2);
  case LIST_NOT_LIST: BUILTIN_ERROR(ERR_type_error(list), bad, 2);
  case LIST_NOT_INTEGER: BUILTIN_ERROR(ERR_type_error(byte), bad, 2);
  case LIST_BAD_ELEMENT: BUILTIN_ERROR(ERR_type_error(byte), bad, 2);
  }
  CBOOL__LASTUNIFY(GET_ATOM_L(Atom_Buffer, n), X(0));
}

/* string_bytes(String, Bytes) */
CBOOL__PROTO(prolog_string_bytes) {
  ERR__FUNCTOR("io_basic:string_bytes", 2);
  intmach_t n;
  tagged_t bad = 0;

  DEREF(X(0), X(0));
  DEREF(X(1), X(1));
  n = CFUN__EVAL(rune_list_to_buffer, X(0), &bad);
  switch (n) {
  case LIST_UNBOUND: break; /* (decode Bytes) */
  case LIST_NOT_LIST: BUILTIN_ERROR(ERR_type_error(list), bad, 1);
  case LIST_NOT_INTEGER: BUILTIN_ERROR(ERR_type_error(integer), bad, 1);
  case LIST_BAD_ELEMENT:
    BUILTIN_ERROR(ERR_representation_error(character_code), bad, 1);
  default:
    ENSURE_HEAP_LST(n, 2);
    CBOOL__LASTUNIFY(CFUN__EVAL(bytes_to_list, Atom_Buffer, n), X(1));
  }
  n = CFUN__EVAL(byte_list_to_buffer, X(1), &bad);
  switch (n) {
  case LIST_UNBOUND: BUILTIN_ERROR(ERR_instantiation_error, X(1), 2);
  case LIST_NOT_LIST: BUILTIN_ERROR(ERR_type_error(list), bad, 2);
  case LIST_NOT_INTEGER: BUILTIN_ERROR(ERR_type_error(byte), bad, 2);
  case LIST_BAD_ELEMENT: BUILTIN_ERROR(ERR_type_error(byte), bad, 2);
  }
  ENSURE_HEAP_LST(utf8_rune_count(Atom_Buffer, n), 2);
  CBOOL__LASTUNIFY(CFUN__EVAL(utf8_to_list, Atom_Buffer, n), X(0));
}

CBOOL__PROTO(prolog_atom_length) {
  ERR__FUNCTOR("atomic_basic:atom_length", 2);

  DEREF(X(0),X(0));
  if (!TaggedIsATM(X(0))) {
    ERROR_IN_ARG(X(0),1,ERR_type_error(atom));
  }

  DEREF(X(1),X(1));
  if (IsInteger(X(1))) {
    bool_t neg = TaggedIsSmall(X(1)) ? (GetSmall(X(1)) < 0)
                                     : !bn_positive(TaggedToBignum(X(1)));
    if (neg) {
      BUILTIN_ERROR(ERR_domain_error(not_less_than_zero),X(1),2);
    }
  } else if (!IsVar(X(1))) {
    BUILTIN_ERROR(ERR_type_error(integer),X(1),2);
  }

  CBOOL__LASTUNIFY(MakeSmall(AtomRuneLen(X(0))),X(1));
}

/* sub_atom(Atom, Before, Lenght, Sub_atom) */
CBOOL__PROTO(prolog_sub_atom) {
  ERR__FUNCTOR("atomic_basic:sub_atom", 4);
  char *s;
  intmach_t l, b, atom_length, bo, eo;

  DEREF(X(0),X(0));
  if (!TaggedIsATM(X(0))) {
    ERROR_IN_ARG(X(0),1,ERR_type_error(atom));
  }
  DEREF(X(1),X(1));
  if (!IsInteger(X(1))) {
    ERROR_IN_ARG(X(1),2,ERR_type_error(integer));
  }
  DEREF(X(2),X(2));
  if (!IsInteger(X(2))) {
    ERROR_IN_ARG(X(2),3,ERR_type_error(integer));
  }

  s = GetString(X(0));
  l = AtomRuneLen(X(0));

  b = TaggedToIntmach(X(1));
  CBOOL__TEST(b >= 0 && b <= l);

  atom_length = TaggedToIntmach(X(2));
  CBOOL__TEST(atom_length >= 0 && atom_length+b <= l);

  /* (offsets in bytes) */
  bo = AtomRuneOffset(X(0), b);
  eo = AtomRuneOffset(X(0), b+atom_length);

  DEREF(X(3),X(3));
  if (TaggedIsATM(X(3))) { /* compare, do not create an atom */
    CBOOL__LASTTEST((intmach_t)GetAtomLen(X(3)) == eo-bo &&
                    memcmp(GetString(X(3)), s+bo, eo-bo) == 0);
  }
  CBOOL__LASTUNIFY(GET_ATOM_L(s+bo, eo-bo),X(3));
}

extern try_node_t *address_nd_atom_concat;
CBOOL__PROTO(nd_atom_concat);

CBOOL__PROTO(prolog_atom_concat) {
  ERR__FUNCTOR("atomic_basic:atom_concat", 3);
  int new_atom_length;
  char *s, *s1, *s2;

  DEREF(X(0),X(0));
  DEREF(X(1),X(1));
  DEREF(X(2),X(2));

  if (TaggedIsATM(X(0))) {
    s1 = GetString(X(0));

    if (TaggedIsATM(X(1))) {
      if (!TaggedIsATM(X(2)) && !IsVar(X(2))) {
        BUILTIN_ERROR(ERR_type_error(atom),X(2),3);
      }
      /* atom_concat(+, +, ?) */
      s2 = GetString(X(1));

      new_atom_length = GetAtomLen(X(0)) + GetAtomLen(X(1));

      // TODO: add some limit? (JFMC)
      // #if !defined(USE_DYNAMIC_ATOM_SIZE)
      // if (new_atom_length > MAXATOM) {
      //   BUILTIN_ERROR(ERR_representation_error(max_atom_length), X(2), 3);
      // }
      // #endif
      GET_ATOM_BUFFER(s, new_atom_length);

      /* Append the two names in atom_buffer */
      memcpy(s, s1, GetAtomLen(X(0)));
      memcpy(s + GetAtomLen(X(0)), s2, GetAtomLen(X(1)));
      CBOOL__LASTUNIFY(GET_ATOM_L(Atom_Buffer, new_atom_length),X(2));
    } else if (IsVar(X(1))) {
      if (!TaggedIsATM(X(2))) { ERROR_IN_ARG(X(2),3,ERR_type_error(atom)); }
      /* atom_concat(+, -, +) */
      s2 = GetString(X(2));

      /* X(0) a prefix of X(2) */
      CBOOL__TEST(GetAtomLen(X(0)) <= GetAtomLen(X(2)));
      CBOOL__TEST(memcmp(s1, s2, GetAtomLen(X(0))) == 0);
      /* (the rest starts a character of X(2)) */
      CBOOL__TEST(TaggedToAtom(X(2))->is_ascii ||
                  utf8_is_boundary(GetString(X(2)), GetAtomLen(X(2)),
                                   GetAtomLen(X(0))));

      CBOOL__LASTUNIFY(GET_ATOM_L(s2 + GetAtomLen(X(0)),
                                  GetAtomLen(X(2)) - GetAtomLen(X(0))),
                       X(1));
    } else {
      BUILTIN_ERROR(ERR_type_error(atom),X(1),2);
    }
  } else if (IsVar(X(0))) {
    if (!TaggedIsATM(X(2))) { ERROR_IN_ARG(X(2),3,ERR_type_error(atom)); }

    if (TaggedIsATM(X(1))) {
      /* atom_concat(-, +, +) */
      s1 = GetString(X(1));
      s2 = GetString(X(2));

      new_atom_length = GetAtomLen(X(2)) - GetAtomLen(X(1));
      CBOOL__TEST(new_atom_length >= 0);

      s = s2+new_atom_length;

      /* X(1) a suffix of X(2) */
      CBOOL__TEST(memcmp(s1, s, GetAtomLen(X(1))) == 0);
      /* (X(1) starts a character of X(2)) */
      CBOOL__TEST(TaggedToAtom(X(2))->is_ascii ||
                  utf8_is_boundary(s2, GetAtomLen(X(2)), new_atom_length));

      CBOOL__LASTUNIFY(GET_ATOM_L(s2, new_atom_length),X(0));
    } else if (IsVar(X(1))) {
      /* atom_concat(-, -, +) */
      X(3) = TaggedZero;
      CVOID__CALL(push_choicept,address_nd_atom_concat);
      CBOOL__LASTCALL(nd_atom_concat);
    } else {
      BUILTIN_ERROR(ERR_type_error(atom),X(1),2);
    }
  } else {
    BUILTIN_ERROR(ERR_type_error(atom),X(0),1);
  }
}

#if !defined(OPTIM_COMP)
/* '$module_split'(+MF, ?M, ?F): the atom MF is M:F, split at its first
   ':' (fail if it has none). */
CBOOL__PROTO(prolog_module_split) {
  ERR__FUNCTOR("internals:$module_split", 3);
  char *s, *p;
  intmach_t n, m;

  DEREF(X(0),X(0));
  if (!TaggedIsATM(X(0))) { ERROR_IN_ARG(X(0),1,ERR_type_error(atom)); }

  s = GetString(X(0));
  n = GetAtomLen(X(0));
  p = memchr(s, ':', n); /* (':' is not part of a longer UTF-8 character) */
  CBOOL__TEST(p != NULL);
  m = p - s;

  CBOOL__UnifyCons(GET_ATOM_L(s, m),X(1));
  CBOOL__UnifyCons(GET_ATOM_L(s + m + 1, n - m - 1),X(2));
  CBOOL__PROCEED;
}
#endif

/* Nondet support for atom_concat/3 (X(3): the byte offset of the
   split, at each character of X(2) and at its end) */
CBOOL__PROTO(nd_atom_concat) {
  intmach_t i = GetSmall(X(3));
  intmach_t n;
  int k;
  char *s2;
  c_rune_t r;

  s2 = GetString(X(2));
  n = GetAtomLen(X(2));
  k = (i < n) ? rune_utf8_decode((const unsigned char *)s2+i, n-i, &r) : 0;
#if defined(OPTIM_COMP)
  w->choice->x[3] = SmallAdd(w->choice->x[3], k);
#else
  w->choice->x[3] += MakeSmallDiff(k);
#endif

  if (i == n) {
    // pop choice point now (we may fail if X(0) and X(1) share)
    CVOID__CALL(pop_choicept);
  }

  CBOOL__UnifyCons(GET_ATOM_L(s2 + i, n - i),X(1));
  CBOOL__UnifyCons(GET_ATOM_L(s2, i),X(0));
  CBOOL__PROCEED;
}

