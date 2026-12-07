/*
 *  io_basic.c
 *
 *  Input/output predicates (see engine(io_basic)).
 *
 *  See Copyright Notice in ciaoengine.pl
 */

#include <ciao/eng.h>
#include <ciao/io_basic.h> /* CheckGetRune, rune.h */

#if !defined(OPTIM_COMP)
#include <ciao/eng_registry.h> /* GET_ATOM */
#include <ciao/eng_interrupt.h> /* int_address */
#include <ciao/atomic_basic.h> /* number_to_string, string_to_number */
#include <ciao/stream_basic.h> /* stream_to_ptr_check, stream aliases */
#include <ciao/eng_bignum.h> /* StringToInt */
#include <ciao/eng_gc.h> /* explicit_heap_overflow */
#include <ciao/basiccontrol.h> /* CBOOL__RETRY_AFTER */
#include <ciao/internals.h> /* insert_definition */
#endif

#include <errno.h>
#include <inttypes.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <unistd.h>
#if defined(_WIN32) || defined(_WIN64) /* MinGW */
#else
#include <sys/select.h> /* select() */ 
#endif

/* TODO: improve stream abstraction and separate generic code */

/* --------------------------------------------------------------------------- */

#define BYTE_EOF       (-1)
#define BYTE_PAST_EOF  (-2)
#define RUNE_PIPE_WAIT BYTE_PIPE_WAIT /* no data yet in a memory pipe */

static CFUN__PROTO(readrune, c_rune_t, stream_node_t *s, int op_type, definition_t *pred_address);
static CVOID__PROTO(writerune, c_rune_t r, stream_node_t *s);
static CVOID__PROTO(writerunen, c_rune_t r, int i, stream_node_t *s);
static CFUN__PROTO(readbyte, int, stream_node_t *s, int op_type, definition_t *pred_address);
static CVOID__PROTO(writebyte, int ch, stream_node_t *s);

#if defined(USE_MULTIBYTES)
c_rune_t getmb(FILE * f);
c_rune_t putmb(c_rune_t c, FILE * f);
int readmb(int fildes, c_rune_t * c);
int writemb(int fildes, c_rune_t c);

#define BIT1 7
#define BITX 6
#define BIT2 5
#define BIT3 4
#define BIT4 3

#define BYTE1 ((1 << BIT1) ^ 0xff)             // 0111 1111
#define BYTEX ((1 << BITX) ^ 0xff)             // 1011 1111
#define BYTE2 ((1 << BIT2) ^ 0xff)             // 1101 1111
#define BYTE3 ((1 << BIT3) ^ 0xff)             // 1110 1111
#define BYTE4 ((1 << BIT4) ^ 0xff)             // 1111 0111

#define TAG1  (((1 << (BIT1 + 1)) - 1) ^ 0xff) // 0000 0000
#define TAGX  (((1 << (BITX + 1)) - 1) ^ 0xff) // 1000 0000
#define TAG2  (((1 << (BIT2 + 1)) - 1) ^ 0xff) // 1100 0000
#define TAG3  (((1 << (BIT3 + 1)) - 1) ^ 0xff) // 1110 0000
#define TAG4  (((1 << (BIT4 + 1)) - 1) ^ 0xff) // 1111 0000

#define MASKX ((1 << BITX) - 1)                // 0011 1111

#define RUNE1 ((1 << (BIT1 + 0*BITX)) - 1)     // 0000 0000 0000 0000 0111 1111
#define RUNE2 ((1 << (BIT2 + 1*BITX)) - 1)     // 0000 0000 0000 0111 1111 1111
#define RUNE3 ((1 << (BIT3 + 2*BITX)) - 1)     // 0000 0000 1111 1111 1111 1111
#define RUNE4 ((1 << (BIT4 + 3*BITX)) - 1)     // 0001 1111 1111 1111 1111 1111 

#endif // USE_MULTIBYTES

#define CheckGetRune(X,C,ArgNo) ({                                      \
  Sw_NUM_Large_Other((X), {                                             \
    C = GetSmall((X));                                                  \
  }, { /* bigint */      \
    BUILTIN_ERROR(ERR_representation_error(character_code), (X), (ArgNo));  \
  }, {                                                              \
    ERROR_IN_ARG((X), (ArgNo), ERR_type_error(integer)); \
  });                                                                   \
  if (!isValidRune((C))) {                                              \
    BUILTIN_ERROR(ERR_representation_error(character_code), (X), (ArgNo));  \
  }                                                                     \
})

#define CheckGetByte(X,C,ArgNo) ({             \
  if (!TaggedIsSmall((X))) {                   \
    ERROR_IN_ARG((X), (ArgNo), ERR_type_error(byte)); \
  }                                            \
  C = GetSmall((X));                           \
  if ((C) < 0 || (C) > 255) {                  \
    ERROR_IN_ARG((X), (ArgNo), ERR_type_error(byte)); \
  } \
})

/* The argument that receives a code (get_code, peek_code), checked
   before reading: a variable, -1 or a character code */
#define CheckInCode(X,ArgNo) ({ \
  if (!IsVar((X))) { \
    Sw_NUM_Large_Other((X), { \
      c_rune_t c_ = GetSmall((X)); \
      if (c_ != -1 && !isValidRune(c_)) { \
        BUILTIN_ERROR(ERR_representation_error(in_character_code), (X), (ArgNo)); \
      } \
    }, { /* bigint */ \
      BUILTIN_ERROR(ERR_representation_error(in_character_code), (X), (ArgNo)); \
    }, { \
      BUILTIN_ERROR(ERR_type_error(integer), (X), (ArgNo)); \
    }); \
  } \
})

/* The argument that receives a byte (get_byte, peek_byte), checked
   before reading: a variable, -1 or a byte */
#define CheckInByte(X,ArgNo) ({ \
  if (!IsVar((X)) && \
      (!TaggedIsSmall((X)) || GetSmall((X)) < -1 || GetSmall((X)) > 255)) { \
    BUILTIN_ERROR(ERR_type_error(in_byte), (X), (ArgNo)); \
  } \
})

/* The order of the errors of the output predicates with a stream
   argument, as ISO lists them: an unbound stream, then an unbound
   argument, before the other checks of the stream; the type and
   representation of the argument after them */
#define CheckStreamNonvar(X) ({ \
  if (IsVar((X))) { \
    BUILTIN_ERROR(ERR_instantiation_error, (X), 1); \
  } \
})
#define CheckArgNonvar(X,ArgNo) ({ \
  if (IsVar((X))) { \
    BUILTIN_ERROR(ERR_instantiation_error, (X), (ArgNo)); \
  } \
})

/* UTF8 Support */
#if defined(USE_MULTIBYTES)

/* c_mbtorune(c_rune_t *pr, const char *s) converts a multibyte UTF8
 * character s into a rune, stores the result in the object pointer by
 * pr, and returns the number of bytes consumed. If the input is not a
 * in proper UTF format, s is set to C_RuneError and the function
 * return 1;
 */
int c_mbtorune(c_rune_t *pr, const char *s) {
  uint32_t s0, sx;
  c_rune_t c;
    
  s0 = (unsigned char) s[0];
  
  c = s0;
  
  if (s0 <= BYTE1) {    // 0 <= s[0] <= BYTE1, i.e. 1 byte sequence 
    *pr = c;
    return 1;
  }
  if (s0 <= BYTEX) {    // BYTE1 < s[0] <= BYTEX, i.e. improper first byte
    goto bad;
  }

  // At least 2 bytes sequence

  sx = ((unsigned char) s[1]);
  if (sx <= BYTE1 || BYTEX < sx) {  // !(BYTE1 < s[1] <= BYTEX), i.e. improper second byte
    goto bad;
  }
  c = (c << BITX) | (sx & MASKX);
  
  if (s0 <= BYTE2) {    // BYTEX < s[0] <= BYTE2, i.e. 2 bytes sequence 
    c = c & RUNE2;
    if (c <= RUNE1) {   // overlong sequence, i.e. c should be encoded using 1 byte
      goto bad;
    }
    *pr = c;
    return 2;
  }
  
  // At least 3 bytes sequence
  
  sx = ((unsigned char) s[2]);
  if (sx <= BYTE1 || BYTEX < sx) {  // !(BYTE1 < s[2] <= BYTEX), i.e. improper third byte
    goto bad;
  }
  c = (c << BITX) | (sx & MASKX);
    
  if (s0 <= BYTE3) {    // BYTE2 < s[0] <= BYTE3, i.e. 3 bytes sequence
    c = c & RUNE3;
    if (c <= RUNE2) {   // overlong sequence, c should be encoded using 2 bytes or less
      goto bad;
    }
    if (RUNE_SURROGATE_MIN <= c && c <= RUNE_SURROGATE_MAX) { // c is an invalid rune
      goto bad;
    }
    *pr = c;
    return 3;
  }
  
  // 4 bytes sequence

  sx = ((unsigned char) s[3]);
  if (sx <= BYTE1 || BYTEX < sx) {  // !(BYTE1 < s[3] <= BYTEX), i.e. improper fourth byte
    goto bad;
  }

  c = (c << BITX) | (sx & MASKX);

  if (s0 <= BYTE4) {    // BYTE3 < s[0] <= BYTE4, i.e. 4 bytes sequence
    c = c & RUNE4;
    if (c <= RUNE3) {   // overlong sequence, c should be encoded using 3 bytes or less
      goto bad;
    }
    if (RUNE_MAX < c) { // c is an invalide rune
      goto  bad;
    }
    *pr = c;
    return 4;
  }

  // BYTE4 < s[0], i.e. improper first byte
      
 bad:
  *pr = RUNE_ERROR;
  return 1;
}

/* c_runetomb(char * s, c_rune_t rune) converts a rune, r, into a UTF8
 * ultibyte character, stores the result in s. The object pointed by s
 * must be large enough to accommodate the multibyte character, which
 * may be up to C_MbLenMax bytes. If the rune is not a valid rune, the
 * rune RUNE_ERROR is write instead. the function returns the number
 * writen in s.
 */
int c_runetomb(char * s, c_rune_t rune) {
  uint32_t c = (uint32_t) rune;

  if (c <= RUNE1) { 
    // rune encodes to 1 byte
    *s =  TAG1 | c;
    return 1;
  }
  
  if (c <= RUNE2) {
    // rune encodes to 2 bytes
    *(s++) = TAG2 |  (c >> 1*BITX);
    *s     = TAGX | ((c >> 0*BITX) & MASKX);
    return 2;
  } 
  
  // Do this test here because RUNE_ERROR uses 3 bytes
  if (!isValidRune(c)) {
    c = (uint32_t) RUNE_ERROR;
  }
  
  if (c <= RUNE3) {
    // rune encodes to 3 bytes
    *(s++) = TAG3 |  (c >> 2*BITX);
    *(s++) = TAGX | ((c >> 1*BITX) & MASKX);
    *s     = TAGX | ((c >> 0*BITX) & MASKX);
    return 3;
  }
  
  // rune encodes to 4 bytes
  *(s++) = TAG4 |  (c >> 3*BITX);
  *(s++) = TAGX | ((c >> 2*BITX) & MASKX);
  *(s++) = TAGX | ((c >> 1*BITX) & MASKX);
  *s     = TAGX | ((c >> 0*BITX) & MASKX);
  return 4;
}

/*
 * c_mblen(const char *s) determines the length, in bytes, of a
 * multibyte character s, which may be up to C_MbLenMax.  The function
 * looks at the first byte of s only. If the first byte of s is not in
 * a proper UTF8 format, the function return -1.
 */
int c_mblen(const char *s) {
  uint32_t c = (unsigned char) s[0];

  if (c <= BYTE1) return 1;
  if (c <= BYTEX) return -1;
  if (c <= BYTE2) return 2;
  if (c <= BYTE3) return 3;
  if (c <= BYTE4) return 4;
  return -1;
}

/* c_mbstrlen(const char *s) computes the number of bytes used by a
 * multibyte character string s. The function returns the number of
 * bytes that precede the terminating NULL multibytes chararacter. If
 * the string is not in proper UTF8 format, the behaviour is
 * unspecified.
 */
int c_mbstrlen(const char * s) {
  int i = 0;

  while(*s) {
    s += c_mblen(s);
    i++;
  }

  return i;
}

c_rune_t getmb(FILE * f) {
  char buff[C_MB_LEN_MAX];
  c_rune_t c;
  int i, n;
  
  c = c_getc(f);
  if (c < 0) {   // IO error or EOF
    return RUNE_EOF;
  }

  buff[0] = c;
  n = c_mblen(buff);
  if (n < 0) {   // Improper first byte
    return RUNE_ERROR;
  }
  
  for (i = 1; i < n; i++) {
    c = c_getc(f);
    if (c <= BYTE1 || BYTEX < c) { // IO error or EOF or improper following byte
      return RUNE_ERROR;
    }
    buff[i] = (char) c;
  }

  c_mbtorune(&c, buff);
  return c;
}

c_rune_t putmb(c_rune_t c, FILE * f) {
  char buff[C_MB_LEN_MAX];
  int n;
  
  n = c_runetomb(buff, c);
  
  for (int i=0; i<n; i++) {
    if (putc(buff[i], f) < 0) {
      return RUNE_EOF;
    }
  }
  
  return c;
}

int readmb(int fildes, c_rune_t *c) {
  char buff[C_MB_LEN_MAX];
  int d, i, m, n;
  
  m = read(fildes, buff, 1);
  if (m <= 0) { // IO error or EOF
    return m;
  }

  n = c_mblen(buff);
  if (n < 0) {
    *c = RUNE_ERROR;
    return 1;
  }
  
  for (i = 1; i < n; i++) {
    m = read(fildes, buff+i, 1);
    d = (unsigned char) buff[i];
    if (m <= 0 || d <= BYTE1 || BYTEX < d) {
      // IO error or EOF or improper following byte
      *c = RUNE_ERROR;
      return i;
    }
  }
  
  c_mbtorune(c, (char*) buff);
  return i;  
}

int writemb(int fildes, c_rune_t c) {
  char buff[C_MB_LEN_MAX];
  int n;

  n = c_runetomb(buff, c);
  return write(fildes, buff, n);  
}

#endif // defined(USE_MULTIBYTES)

CBOOL__PROTO(code_class) {
  ERR__FUNCTOR("io_basic:code_class", 2);
  c_rune_t i;

  DEREF(X(0), X(0));
  CheckGetRune(X(0),i,1);
  // CBOOL__TEST(TaggedIsSmall(X(0)));
  // i = GetSmall(X(0));

  CBOOL__LASTUNIFY(X(1),MakeSmall(get_rune_class(i)));
}

static inline void inc_counts(int ch, stream_node_t * stream) {
  stream->rune_count++;
  if (ch == 0xd) {
    stream->last_nl_pos = stream->rune_count;
    stream->nl_count++;
  } else if (ch == 0xa) {
    stream->last_nl_pos = stream->rune_count;
    if (stream->previous_rune != 0xd) {
      stream->nl_count++;
    }
  }
  stream->previous_rune = ch;
}

static CVOID__PROTO(writerune, int ch, stream_node_t *s) {
  FILE *f = StreamFile(s);
  if (s->isatty) {
    s = root_stream_ptr;
    /* ignore errors on tty */
    putc(ch, f);
  } else {
    CVOID__CALL(s->ops->putbyte, s, ch);
  }
  inc_counts(ch,s);
}

/* Repeated writes (~Nc, tab/2) go through here, so take the kind test
   out of the loop and inline the file case, as readrune does. */
static CVOID__PROTO(writerunen, int ch, int i, stream_node_t *s) {
  if (!s->isatty && StreamIsFile(s)) {
    FILE *f = StreamFile(s);
    while (--i >= 0) {
      CVOID__CALL(file_putbyte_, f, ch);
      inc_counts(ch,s);
    }
  } else {
    while (--i >= 0) {
      CVOID__CALL(writerune, ch, s);
    }
  }
}

static CVOID__PROTO(writebyte, int ch, stream_node_t *s) {
  FILE *f = StreamFile(s);
  if (s->isatty) {
    s = root_stream_ptr;
    /* ignore errors on tty */
    putc(ch, f);
  } else {
    CVOID__CALL(s->ops->putbyte, s, ch);
  }
}

#define DELRET -5
#define PEEK   -4
#define GET    -3
#define GET1   -2
#define SKIPLN -1

static inline int read_exit_cond(int op_type, c_rune_t r) {
  return (op_type<GET1 ||
          r==RUNE_EOF ||
          (op_type==GET1 && get_rune_class(r)>0) ||
          (op_type==SKIPLN && (r==0xa || r==0xd)) ||
          op_type==r);
}

static inline int read_give_back_cond(int op_type, c_rune_t r) {
  return (op_type==PEEK ||
          (op_type==SKIPLN && r==RUNE_EOF) ||
          (op_type==DELRET && r!=0xa));
}

/* ------------------------------------------------------------------------- */
/* Reading from the terminal */

/* A byte from the terminal 's' (errors are ignored).  A memory pipe
   with no data (see tty_reset()) gives end of file here:
   tty_before_read() has already decided not to wait. */
static inline CFUN__PROTO(tty_getbyte, int, stream_node_t *s) {
  int i;
  if (StreamIsFile(s)) CFUN__PROCEED(c_getc(StreamFile(s)));
  i = CFUN__EVAL(s->ops->getbyte, s);
  CFUN__PROCEED(i == BYTE_PIPE_WAIT ? -1 : i);
}

/* Show the prompt if the terminal is at the beginning of a line */
static CVOID__PROTO(tty_prompt) {
  if (root_stream_ptr->rune_count==root_stream_ptr->last_nl_pos) {
    CVOID__CALL(print_string, stream_user_output, GetString(current_prompt));
    /* fflush(stdout); into print_string() MCL */
  }
}

/* Called before getting each byte from the terminal `s`: TRUE if the
   builtin must wait for input (the terminal is a memory pipe with no
   data, see tty_reset() and CheckWait()) */
static CFUN__PROTO(tty_before_read, bool_t, stream_node_t *s,
                   int op_type, definition_t *pred_address) {
  if (StreamIsPipe(s)) {
    /* The prompt is shown only when waiting: the builtin is called
       again after that, and must not show it again.  Without a
       builtin to call again, the read gets end of file. */
    if (s->pending_rune != RUNE_VOID || pipe_has_input(s) ||
        pred_address == NULL) return FALSE;
    if (op_type != DELRET) CVOID__CALL(tty_prompt); /* (see skip_line) */
    return TRUE;
  }
  CVOID__CALL(tty_prompt);
  return FALSE;
}

/* A read from a memory pipe S that has no data and a writer end open
   (R is RUNE_PIPE_WAIT, or BYTE_PIPE_WAIT): the builtin Def waits for
   the feeder of S (stream_basic:'$pipe_wait'/1, see set_pipe_feeder/2)
   and then is called again (CBOOL__RETRY_AFTER1, with S the argument
   of the wait).  Nothing is lost: at most runes that skipping
   builtins discard anyway, and readrune_mb() gives back the bytes of
   a rune not complete yet. */
#if !defined(OPTIM_COMP)
static bcp_t pipe_wait_code = NULL; /* stream_basic:'$pipe_wait'/1 */
#define CheckWait(R, Def, S) do { \
  if ((R) == RUNE_PIPE_WAIT) { \
    if (pipe_wait_code == NULL) \
      pipe_wait_code = lastcall_code(insert_definition(predicates_location, \
                                       GET_ATOM("stream_basic:$pipe_wait"), \
                                       1, TRUE)); \
    CBOOL__RETRY_AFTER1((Def), pipe_wait_code, \
                        CFUN__EVAL(ptr_to_stream_noalias, (S))); \
  } \
} while (0)
#else
/* In optim-comp the builtins that may wait are CINSNP (see CWAIT__PROTO):
   one returns the next instruction, so the wait is '$pipe_wait'/1
   entered with S, after a frame that calls Def again with
   X(0)..X(n-1) (SETUP_PENDING_CALL) */
static definition_t *pipe_wait_def = NULL; /* stream_basic:'$pipe_wait'/1 */
#define CheckWait(R, Def, S) do { \
  if ((R) == RUNE_PIPE_WAIT) { \
    if (pipe_wait_def == NULL) \
      pipe_wait_def = query_predicate("stream_basic:$pipe_wait", 1); \
    SETUP_PENDING_CALL((Def)); \
    X(0) = CFUN__EVAL(ptr_to_stream_noalias, (S)); \
    return DEF_INSNP(pipe_wait_def); \
  } \
} while (0)
#endif

/* Returns RUNE_PAST_EOF when attempting to read past end of file)

   op_type: DELRET, PEEK, GET, GET1, SKIPLN, or >= 0 for SKIP
 */
static CFUN__PROTO(readrune, c_rune_t, stream_node_t *s, int op_type, definition_t *pred_address) {
  FILE *f = StreamFile(s);
  c_rune_t r;

  if (s->isatty) {
    int_address = pred_address;
    while (TRUE) {
      if (CFUN__EVAL(tty_before_read, s, op_type, pred_address)) {
        int_address = NULL;
        return RUNE_PIPE_WAIT;
      }

      if (s->pending_rune == RUNE_VOID) { /* There is no char returned by peek */
        /* ignore errors in tty */
        r = CFUN__EVAL(tty_getbyte, s);
      } else {
        r = s->pending_rune;
        s->pending_rune = RUNE_VOID;
      }

      if (read_give_back_cond(op_type,r)) {
        s->pending_rune = r;
      } else {
        inc_counts(r,root_stream_ptr);
      }

      if (r==RUNE_EOF && StreamIsFile(s)) clearerr(f);

      if (read_exit_cond(op_type,r)) {
        int_address = NULL; 
        return r;
      }
    }
  } else {
    /* This loop can run for a whole line (SKIPLN) or token, so the
       file case is inlined rather than dispatched per byte. */
    bool_t isfile = StreamIsFile(s);

    if (s->pending_rune == RUNE_VOID &&
        (isfile ? feof(f) : s->ops->at_eof(s))) {
      return RUNE_PAST_EOF; /* attempt to read past end of stream */
    }
    
    while (TRUE) {
      if (s->pending_rune != RUNE_VOID) { /* There is a char returned by peek */
        r = s->pending_rune;
        s->pending_rune = RUNE_VOID;
      } else if (isfile) {
        r = CFUN__EVAL(file_getbyte_, f);
      } else {
        r = CFUN__EVAL(s->ops->getbyte, s);
        if (r == BYTE_PIPE_WAIT) return RUNE_PIPE_WAIT;
      }

      if (read_give_back_cond(op_type,r)) {
        s->pending_rune = r;
      } else {
        inc_counts(r,s);
      }

      if (read_exit_cond(op_type,r)) return r;
    }
  }
}

static CFUN__PROTO(readbyte, int, stream_node_t *s, int op_type,
                   definition_t *pred_address) {
  FILE *f = StreamFile(s);
  int i;

  if (s->isatty) {
    int_address = pred_address;
    if (CFUN__EVAL(tty_before_read, s, op_type, pred_address)) {
      int_address = NULL;
      return BYTE_PIPE_WAIT;
    }

    if (s->pending_rune == RUNE_VOID) { /* There is no char returned by peek */
      /* ignore errors in tty */
      i = CFUN__EVAL(tty_getbyte, s);
    } else {
      i = s->pending_rune;
      s->pending_rune = RUNE_VOID;
    }
      
    if (op_type == PEEK) { /* read_give_back_cond */
      s->pending_rune = i;
    }

    if (i==BYTE_EOF && StreamIsFile(s)) clearerr(f);
    
    int_address = NULL; 
    return i;
  } else {
    if (s->pending_rune == RUNE_VOID && s->ops->at_eof(s)) {
      return BYTE_PAST_EOF; /* attempt to read past end of stream */
    }
    if (s->pending_rune != RUNE_VOID) { /* There is a char returned by peek */
      i = s->pending_rune;
      s->pending_rune = RUNE_VOID;
    } else {
      i = CFUN__EVAL(s->ops->getbyte, s);
      if (i == BYTE_PIPE_WAIT) return i;
    }
    if (op_type == PEEK) { /* read_give_back_cond */
      s->pending_rune = i;
    }
    return i;
  }
}

/* ------------------------------------------------------------------------- */

void print_syserror(char *s) {
  /* StreamPrintf(stream_user_error, "%s: %s\n", s, sys_errlist[errno]); */
  /* StreamPrintf(stream_user_error, "ERROR: %s: %s\n", s, strerror(errno)); */
  fprintf(stderr, "ERROR: %s: %s\n", s, strerror(errno));
}

/* ------------------------------------------------------------------------- */

/* Character I/O on a binary stream, and byte I/O on a text stream
   whose type is enforced (type(text)), are permission errors (Dir:
   input or output); Culprit is the stream as given (the current one,
   as current_input/1 gives it, for the forms without a stream) */
#define CheckTextStream(S,Dir,Culprit,ArgNo) do { \
  if ((S)->type == STREAM_TYPE_BINARY) { \
    BUILTIN_ERROR(ERR_permission_error(Dir, binary_stream), (Culprit), (ArgNo)); \
  } \
} while (0)
#define CheckByteStream(S,Dir,Culprit,ArgNo) do { \
  if ((S)->type == STREAM_TYPE_TEXT) { \
    BUILTIN_ERROR(ERR_permission_error(Dir, text_stream), (Culprit), (ArgNo)); \
  } \
} while (0)
#define CURRENT_STREAM(S) CFUN__EVAL(ptr_to_stream_noalias, (S))

/* Reading past the end of the current input (the culprit is that
   stream, as current_input/1 gives it) */
#define PAST_EOF_ERROR_CURRENT_INPUT() \
  BUILTIN_ERROR(ERR_permission_error(input, past_end_of_stream), \
                CFUN__EVAL(ptr_to_stream_noalias, Input_Stream_Ptr), 0)

CWAIT__PROTO(get) {
  ERR__FUNCTOR("io_basic:get_code", 1);
  c_rune_t r;

  DEREF(X(0), X(0));
  CheckInCode(X(0), 1);
  CheckTextStream(Input_Stream_Ptr, input, CURRENT_STREAM(Input_Stream_Ptr), 0);
  r = CFUN__EVAL(readrune,Input_Stream_Ptr,GET,address_get);
  CheckWait(r, address_get, Input_Stream_Ptr);
  if (r == RUNE_PAST_EOF) {
    PAST_EOF_ERROR_CURRENT_INPUT();
  }

  CWAIT__LASTUNIFY(X(0),MakeSmall(r));
}

/*----------------------------------------------------------------*/

CWAIT__PROTO(get2) {
  ERR__FUNCTOR("io_basic:get_code", 2);
  c_rune_t r;
  int errcode;
  stream_node_t *s;

  s = stream_to_ptr_check(X(0), 'r', &errcode);
  if (!s) {
    BUILTIN_ERROR(errcode,X(0),1);
  }
  DEREF(X(1), X(1));
  CheckInCode(X(1), 2);

  CheckTextStream(s, input, X(0), 1);
  r = CFUN__EVAL(readrune,s,GET,address_get2);
  CheckWait(r, address_get2, s);
  if (r == RUNE_PAST_EOF) {
    BUILTIN_ERROR(ERR_permission_error(input, past_end_of_stream),X(0),1);
  }

  CWAIT__LASTUNIFY(X(1),MakeSmall(r));
}

/*----------------------------------------------------------------*/

CWAIT__PROTO(get1) {
  ERR__FUNCTOR("io_basic:get1_code", 1);
  c_rune_t r;
  
  CheckTextStream(Input_Stream_Ptr, input, CURRENT_STREAM(Input_Stream_Ptr), 0);
  r = CFUN__EVAL(readrune,Input_Stream_Ptr,GET1,address_get1); /* skip whitespace */
  CheckWait(r, address_get1, Input_Stream_Ptr);
  if (r == RUNE_PAST_EOF) {
    PAST_EOF_ERROR_CURRENT_INPUT();
  }

  CWAIT__LASTUNIFY(X(0),MakeSmall(r));
}

/*----------------------------------------------------------------*/

CWAIT__PROTO(get12) {
  ERR__FUNCTOR("io_basic:get1_code", 2);
  c_rune_t r;
  int errcode;
  stream_node_t *s;
  
  s = stream_to_ptr_check(X(0), 'r', &errcode);
  if (!s) {
    BUILTIN_ERROR(errcode,X(0),1);
  }

  CheckTextStream(s, input, X(0), 1);
  r = CFUN__EVAL(readrune,s,GET1,address_get12); /* skip whitespace */
  CheckWait(r, address_get12, s);
  if (r == RUNE_PAST_EOF) {
    BUILTIN_ERROR(ERR_permission_error(input, past_end_of_stream),X(0),1);
  }

  CWAIT__LASTUNIFY(X(1),MakeSmall(r));
}

/*----------------------------------------------------------------*/

CWAIT__PROTO(peek) {
  ERR__FUNCTOR("io_basic:peek_code", 1);
  c_rune_t r;

  DEREF(X(0), X(0));
  CheckInCode(X(0), 1);
  CheckTextStream(Input_Stream_Ptr, input, CURRENT_STREAM(Input_Stream_Ptr), 0);
  r = CFUN__EVAL(readrune,Input_Stream_Ptr,PEEK,address_peek);
  CheckWait(r, address_peek, Input_Stream_Ptr);
  if (r == RUNE_PAST_EOF) {
    PAST_EOF_ERROR_CURRENT_INPUT();
  }

  CWAIT__LASTUNIFY(X(0),MakeSmall(r));
}

/*----------------------------------------------------------------*/

CWAIT__PROTO(peek2) {
  ERR__FUNCTOR("io_basic:peek_code", 2);
  c_rune_t r;
  int errcode;
  stream_node_t *s;

  s = stream_to_ptr_check(X(0), 'r', &errcode);
  if (!s) {
    BUILTIN_ERROR(errcode,X(0),1);
  }
  DEREF(X(1), X(1));
  CheckInCode(X(1), 2);

  CheckTextStream(s, input, X(0), 1);
  r = CFUN__EVAL(readrune,s,PEEK,address_peek2);
  CheckWait(r, address_peek2, s);
  if (r == RUNE_PAST_EOF) {
    BUILTIN_ERROR(ERR_permission_error(input, past_end_of_stream),X(0),1);
  }

  CWAIT__LASTUNIFY(X(1),MakeSmall(r));
}

/* ------------------------------------------------------------------------- */

/* Read a UTF8 rune (return value) and assign a rune class to *typ */
static CFUN__PROTO(readrune_mb, c_rune_t,
                   stream_node_t *s, int op_type,
                   definition_t *pred_address, int *typ) {
  c_rune_t r;
  int typ_;
  /* the stream before the rune (to give back its bytes, see below);
     a terminal counts in root_stream_ptr */
  stream_node_t *cs = s->isatty ? root_stream_ptr : s;
  c_rune_t pending0, previous0;
  intmach_t rune_count0, last_nl_pos0, nl_count0;
  
 again:
  pending0 = s->pending_rune;
  previous0 = cs->previous_rune;
  rune_count0 = cs->rune_count;
  last_nl_pos0 = cs->last_nl_pos;
  nl_count0 = cs->nl_count;
  r = CFUN__EVAL(readrune,s,op_type,pred_address);
  if (r<0) { *typ = -1; return r; }
  if (r <= 0x7F) { /* 1 byte */
  } else if (r <= 0xBF) {
    r = RUNE_ERROR;
  } else { /* 2 or more bytes */
    unsigned char b[4];
    int len;
    /* get length and read pending bytes */
    if (r <= 0xDF) { len=2; }
    else if (r <= 0xEF) { len=3; }
    else if (r <= 0xF7) { len=4; }
    else { len=0; }
    b[0] = (unsigned char)r;
    s->in_rune = TRUE;
    for (int i=1; i<len; i++) {
      r = CFUN__EVAL(readrune,s,GET,pred_address);
      if (r == RUNE_PIPE_WAIT) {
        s->in_rune = FALSE;
        /* The rest of the rune is not in the pipe yet: give back the
           bytes taken from it (the lead byte, unless it was pending,
           and i-1 more), so that the builtin can be called again (see
           pipe_stream_ops) */
        StreamMempos(s) -= (pending0 == RUNE_VOID ? 1 : 0) + (i-1);
        s->pending_rune = pending0;
        cs->previous_rune = previous0;
        cs->rune_count = rune_count0;
        cs->last_nl_pos = last_nl_pos0;
        cs->nl_count = nl_count0;
        *typ = -1;
        return r;
      }
      if (r<0 || (r&0xC0)!=0x80) { len=0; break; } /* force error */
      b[i] = (unsigned char)r;
    }
    s->in_rune = FALSE;
    /* compose rune */
    switch(len) {
    case 2: /* 2 bytes */
      r = ((b[0]&0x1F)<<6)|(b[1]&0x3F);
      if (r < 0x80) r = RUNE_ERROR;
      break;
    case 3: /* 3 bytes */
      r = ((b[0]&0xF)<<12)|((b[1]&0x3F)<<6)|(b[2]&0x3F);
      if (r < 0x800) r = RUNE_ERROR;
      break;
    case 4: /* 4 bytes */
      r = ((b[0]&0x7)<<18)|((b[1]&0x3F)<<12)|((b[2]&0x3F)<<6)|(b[3]&0x3F);
      if (r < 0x10000) r = RUNE_ERROR;
      break;
    default:
      r = RUNE_ERROR; 
      break;
    }
  }
  typ_ = get_rune_class(r);
  if (op_type == GET1 && typ_ == RUNETY_LAYOUT) goto again;
  *typ = typ_;
  return r;
}

CWAIT__PROTO(getct) {
  ERR__FUNCTOR("io_basic:getct", 2);
  c_rune_t r;
  int typ;
  CheckTextStream(Input_Stream_Ptr, input, CURRENT_STREAM(Input_Stream_Ptr), 0);
  r = CFUN__EVAL(readrune_mb,Input_Stream_Ptr,GET,address_getct,&typ);
  CheckWait(r, address_getct, Input_Stream_Ptr);
  if (r == RUNE_PAST_EOF) {
    PAST_EOF_ERROR_CURRENT_INPUT();
  }
  CWAIT__UNIFY(X(0),MakeSmall(r));
  CWAIT__LASTUNIFY(X(1),MakeSmall(typ));
}

CWAIT__PROTO(getct1) {
  ERR__FUNCTOR("io_basic:getct1", 2);
  c_rune_t r;
  int typ;
  CheckTextStream(Input_Stream_Ptr, input, CURRENT_STREAM(Input_Stream_Ptr), 0);
  r = CFUN__EVAL(readrune_mb,Input_Stream_Ptr,GET1,address_getct1,&typ);
  CheckWait(r, address_getct1, Input_Stream_Ptr);
  if (r == RUNE_PAST_EOF) {
    PAST_EOF_ERROR_CURRENT_INPUT();
  }
  CWAIT__UNIFY(X(0),MakeSmall(r));
  CWAIT__LASTUNIFY(X(1),MakeSmall(typ));
}

/* ------------------------------------------------------------------------- */

CBOOL__PROTO(nl) {
  ERR__FUNCTOR("io_basic:nl", 0);
  CheckTextStream(Output_Stream_Ptr, output, CURRENT_STREAM(Output_Stream_Ptr), 0);
  CVOID__CALL(writerune, '\n',Output_Stream_Ptr);
  CBOOL__PROCEED;
}

/*----------------------------------------------------------------*/

CBOOL__PROTO(nl1) {
  ERR__FUNCTOR("io_basic:nl", 1);
  int errcode;
  stream_node_t *s;
  
  s = stream_to_ptr_check(X(0), 'w', &errcode);
  if (!s) {
    BUILTIN_ERROR(errcode,X(0),1);
  }

  CheckTextStream(s, output, X(0), 1);
  CVOID__CALL(writerune, '\n',s);
  CBOOL__PROCEED;
}

/*----------------------------------------------------------------*/

CBOOL__PROTO(put) {
  ERR__FUNCTOR("io_basic:put_code", 1);
  c_rune_t r;

  DEREF(X(0), X(0));
  CheckGetRune(X(0),r,1);
  CheckTextStream(Output_Stream_Ptr, output, CURRENT_STREAM(Output_Stream_Ptr), 0);
  CVOID__CALL(writerune, r, Output_Stream_Ptr);

  CBOOL__PROCEED;
}

/*----------------------------------------------------------------*/

CBOOL__PROTO(put2) {
  ERR__FUNCTOR("io_basic:put_code", 2);
  c_rune_t r;
  int errcode;
  stream_node_t *s;

  DEREF(X(0), X(0));
  CheckStreamNonvar(X(0));
  DEREF(X(1), X(1));
  CheckArgNonvar(X(1), 2);
  s = stream_to_ptr_check(X(0), 'w', &errcode);
  if (!s) {
    BUILTIN_ERROR(errcode,X(0),1);
  }
  CheckGetRune(X(1),r,2);

  CheckTextStream(s, output, X(0), 1);
  CVOID__CALL(writerune, r, s);

  CBOOL__PROCEED;
}

/* ------------------------------------------------------------------------- */
/* output stream always write or append */

CBOOL__PROTO(tab) {
  ERR__FUNCTOR("io_basic:tab", 1);
  DEREF(X(0),X(0));
  if (!IsInteger(X(0))) {
    ERROR_IN_ARG(X(0),1,ERR_type_error(integer));
  }

  CheckTextStream(Output_Stream_Ptr, output, CURRENT_STREAM(Output_Stream_Ptr), 0);
  CVOID__CALL(writerunen, ' ', TaggedToIntmach(X(0)), Output_Stream_Ptr);
  CBOOL__PROCEED;
}

/*----------------------------------------------------------------*/

CBOOL__PROTO(tab2) {
  ERR__FUNCTOR("io_basic:tab", 2);
  int errcode;
  stream_node_t *s;
  
  s = stream_to_ptr_check(X(0), 'w', &errcode);
  if (!s) {
    BUILTIN_ERROR(errcode,X(0),1);
  }

  DEREF(X(1),X(1));
  if (!IsInteger(X(1))) {
    ERROR_IN_ARG(X(1),2,ERR_type_error(integer));
  }

  CheckTextStream(s, output, X(0), 1);
  CVOID__CALL(writerunen, ' ', TaggedToIntmach(X(1)), s);
  CBOOL__PROCEED;
}

/*----------------------------------------------------------------*/

CWAIT__PROTO(skip) {
  ERR__FUNCTOR("io_basic:skip_code", 1);
  c_rune_t r, r1;

  DEREF(X(0),X(0));
  CheckGetRune(X(0),r,1);

  CheckTextStream(Input_Stream_Ptr, input, CURRENT_STREAM(Input_Stream_Ptr), 0);
  for (r1=r+1; r1!=r;) {
    r1 = CFUN__EVAL(readrune,Input_Stream_Ptr,r,address_skip);
    CheckWait(r1, address_skip, Input_Stream_Ptr);
    if (r1 == RUNE_PAST_EOF) {
      PAST_EOF_ERROR_CURRENT_INPUT();
    }
  }

  CWAIT__PROCEED;
}

/*----------------------------------------------------------------*/

CWAIT__PROTO(skip2) {
  ERR__FUNCTOR("io_basic:skip_code", 2);
  c_rune_t r, r1;
  int errcode;
  stream_node_t *s;
  
  s = stream_to_ptr_check(X(0), 'r', &errcode);
  if (!s) {
    BUILTIN_ERROR(errcode,X(0),1);
  }

  DEREF(X(1),X(1));
  CheckGetRune(X(1),r,2);

  CheckTextStream(s, input, X(0), 1);
  for (r1=r+1; r1!=r;) {
    r1 = CFUN__EVAL(readrune,s,r,address_skip2);
    CheckWait(r1, address_skip2, s);
    if (r1 == RUNE_PAST_EOF) {
      BUILTIN_ERROR(ERR_permission_error(input, past_end_of_stream),X(0),1);
    }
  }

  CWAIT__PROCEED;
}

/*----------------------------------------------------------------*/

CWAIT__PROTO(skip_line) {
  ERR__FUNCTOR("io_basic:skip_line", 0);
  int r;

  CheckTextStream(Input_Stream_Ptr, input, CURRENT_STREAM(Input_Stream_Ptr), 0);
  for (r=0; r!=0xa && r!=0xd && r>=0;) {
    r = CFUN__EVAL(readrune,Input_Stream_Ptr,SKIPLN,address_skip_line);
  }
  CheckWait(r, address_skip_line, Input_Stream_Ptr);

  if (r == 0xd) { /* Delete a possible 0xa (win end-of-line) */
    /* (not waiting if there is no input yet: calling skip_line again
       would skip one more line) */
    (void)CFUN__EVAL(readrune,Input_Stream_Ptr,DELRET,address_skip_line);
  }

  CWAIT__PROCEED;
}

/*----------------------------------------------------------------*/

CWAIT__PROTO(skip_line1) {
  ERR__FUNCTOR("io_basic:skip_line", 1);
  int errcode;
  c_rune_t r;
  stream_node_t *s;
  
  s = stream_to_ptr_check(X(0), 'r', &errcode);
  if (!s) {
    BUILTIN_ERROR(errcode,X(0),1);
  }

  CheckTextStream(s, input, X(0), 1);
  for (r=0; r!=0xa && r!=0xd && r>=0;) {
    r = CFUN__EVAL(readrune,s,SKIPLN,address_skip_line1);
  }
  CheckWait(r, address_skip_line1, s);

  if (r == 0xd) { /* Delete a possible 0xa (win end-of-line) */
    /* (not waiting if there is no input yet: calling skip_line again
       would skip one more line) */
    (void)CFUN__EVAL(readrune,s,DELRET,address_skip_line1);
  }

  CWAIT__PROCEED;
}

/* ------------------------------------------------------------------------- */

CWAIT__PROTO(get_byte1) {
  ERR__FUNCTOR("io_basic:get_byte", 1);
  int i;

  DEREF(X(0), X(0));
  CheckInByte(X(0), 1);
  CheckByteStream(Input_Stream_Ptr, input, CURRENT_STREAM(Input_Stream_Ptr), 0);
  i = CFUN__EVAL(readbyte,Input_Stream_Ptr,GET,address_get_byte1);
  CheckWait(i, address_get_byte1, Input_Stream_Ptr);
  if (i == BYTE_PAST_EOF) {
    PAST_EOF_ERROR_CURRENT_INPUT();
  }

  CWAIT__LASTUNIFY(X(0),MakeSmall(i));
}

/* ------------------------------------------------------------------------- */

CWAIT__PROTO(get_byte2) {
  ERR__FUNCTOR("io_basic:get_byte", 2);
  int i, errcode;
  stream_node_t *s;

  s = stream_to_ptr_check(X(0), 'r', &errcode);
  if (!s) {
    BUILTIN_ERROR(errcode,X(0),1);
  }
  DEREF(X(1), X(1));
  CheckInByte(X(1), 2);

  CheckByteStream(s, input, X(0), 1);
  i = CFUN__EVAL(readbyte,s,GET,address_get_byte2);
  CheckWait(i, address_get_byte2, s);
  if (i == BYTE_PAST_EOF) {
    BUILTIN_ERROR(ERR_permission_error(input, past_end_of_stream),X(0),1);
  }

  CWAIT__LASTUNIFY(X(1),MakeSmall(i));
}

/* ------------------------------------------------------------------------- */

CWAIT__PROTO(peek_byte1) {
  ERR__FUNCTOR("io_basic:peek_byte", 1);
  int i;

  DEREF(X(0), X(0));
  CheckInByte(X(0), 1);
  CheckByteStream(Input_Stream_Ptr, input, CURRENT_STREAM(Input_Stream_Ptr), 0);
  i = CFUN__EVAL(readbyte,Input_Stream_Ptr,PEEK,address_peek_byte1);
  CheckWait(i, address_peek_byte1, Input_Stream_Ptr);
  if (i == BYTE_PAST_EOF) {
    PAST_EOF_ERROR_CURRENT_INPUT();
  }

  CWAIT__LASTUNIFY(X(0),MakeSmall(i));
}

/* ------------------------------------------------------------------------- */

CWAIT__PROTO(peek_byte2) {
  ERR__FUNCTOR("io_basic:peek_byte", 2);
  int i, errcode;
  stream_node_t *s;

  s = stream_to_ptr_check(X(0), 'r', &errcode);
  if (!s) {
    BUILTIN_ERROR(errcode,X(0),1);
  }
  DEREF(X(1), X(1));
  CheckInByte(X(1), 2);

  CheckByteStream(s, input, X(0), 1);
  i = CFUN__EVAL(readbyte,s,PEEK,address_peek_byte2);
  CheckWait(i, address_peek_byte2, s);
  if (i == BYTE_PAST_EOF) {
    BUILTIN_ERROR(ERR_permission_error(input, past_end_of_stream),X(0),1);
  }

  CWAIT__LASTUNIFY(X(1),MakeSmall(i));
}


/* ------------------------------------------------------------------------- */

CBOOL__PROTO(put_byte1) {
  ERR__FUNCTOR("io_basic:put_byte", 1);
  int i;

  DEREF(X(0),X(0));
  CheckGetByte(X(0),i,1);;
  CheckByteStream(Output_Stream_Ptr, output, CURRENT_STREAM(Output_Stream_Ptr), 0);
  CVOID__CALL(writebyte,i,Output_Stream_Ptr);

  CBOOL__PROCEED;
}

/* ------------------------------------------------------------------------- */

CBOOL__PROTO(put_byte2) {
  ERR__FUNCTOR("io_basic:put_byte", 2);
  int i;
  int errcode;
  stream_node_t *s;

  DEREF(X(0), X(0));
  CheckStreamNonvar(X(0));
  DEREF(X(1),X(1));
  CheckArgNonvar(X(1), 2);
  s = stream_to_ptr_check(X(0), 'w', &errcode);
  if (!s) {
    BUILTIN_ERROR(errcode,X(0),1);
  }
  CheckGetByte(X(1),i,2);

  CheckByteStream(s, output, X(0), 1);
  CVOID__CALL(writerune, i, s);

  CBOOL__PROCEED;
}

/*----------------------------------------------------------------*/

/* Return RUNE_EOF if we are 'at'-end-of-stream, RUNE_PAST_EOF if we
   are 'past'-end-of-stream or 0 otherwise. If 'dopeek' then a byte
   will be peeked (if possible) to determine if the stream has data. */
static CFUN__PROTO(stream_end_of_stream, int, stream_node_t *s, bool_t dopeek) {
  int i;

  if (s->pending_rune == RUNE_VOID && s->ops->at_eof(s)) {
    return RUNE_PAST_EOF; /* attempt to read past end of stream */
  }
  if (s->pending_rune != RUNE_VOID) { /* There is a char returned by peek */
    return (s->pending_rune == RUNE_EOF ? RUNE_EOF : 0);
  }
  /* TODO: "pending_rune" should be a small byte buffer */
  if (dopeek) { /* peek a byte */
    if (s->isatty) { /* ignore errors in tty */ /* TODO: sure? */
      /* (do not wait: the end of file will be seen when reading) */
      if (StreamIsPipe(s) && !pipe_has_input(s)) return 0;
      i = CFUN__EVAL(tty_getbyte, s);
      if (i < 0 && StreamIsFile(s)) clearerr(StreamFile(s));
    } else {
      i = CFUN__EVAL(s->ops->getbyte, s);
      /* (no data yet: not at the end) */
      if (i == BYTE_PIPE_WAIT) return 0;
    }
    s->pending_rune = i; /* TODO: pending byte */
    if (i < 0) return RUNE_EOF;
  }
  return 0;
}

CBOOL__PROTO(at_end_of_stream0) {
  //ERR__FUNCTOR("io_basic:at_end_of_stream0", 0);
  return CFUN__EVAL(stream_end_of_stream, Input_Stream_Ptr, TRUE) < 0;
}

CBOOL__PROTO(at_end_of_stream1) {
  ERR__FUNCTOR("io_basic:at_end_of_stream1", 1);
  int errcode;
  stream_node_t *s;

  s = stream_to_ptr_check(X(0), 'r', &errcode);
  if (!s) {
    BUILTIN_ERROR(errcode,X(0),1);
  }

  return CFUN__EVAL(stream_end_of_stream, s, TRUE) < 0;
}

/* '$stream_eos'(Stream, E): the end_of_stream property of the stream
   (see stream_property/2 in engine(stream_basic)): 0 (not), 1 (at) or
   2 (past).  It does not peek, so it never waits nor reads: 'at' only
   once a read or a peek has seen the end. */
CBOOL__PROTO(prolog_stream_eos) {
  ERR__FUNCTOR("stream_basic:$stream_eos", 2);
  int errcode;
  stream_node_t *s;
  int r;

  s = stream_to_ptr_check(X(0), 'x', &errcode);
  if (!s) {
    BUILTIN_ERROR(errcode,X(0),1);
  }
  r = CFUN__EVAL(stream_end_of_stream, s, FALSE);
  CBOOL__LASTUNIFY(MakeSmall(r == RUNE_EOF ? 1 : r == RUNE_PAST_EOF ? 2 : 0), X(1));
}

/*----------------------------------------------------------------*/
/* NOTE: Moved from stream_basic.c (DCG) */
/*----------------------------------------------------------------*/

/* TODO: should fflush() be moved where it is needed? slow? (not done
   for buffered streams, see update_stream()) */

/* This is essentially an open-coded fputs().  
   fputs() starts paying off at string lengths above 50 or so.
 */
CVOID__PROTO(print_string, stream_node_t *stream, char *p) {
  FILE *fileptr = StreamFile(stream);
  c_rune_t r;

  if (stream->isatty) {
    for (r = *p++; r; r = *p++) {
      /* ignore errors on tty */
      putc(r,fileptr);
      inc_counts(r,root_stream_ptr);
    }
  } else {
    size_t size = 0;
    char *q = p;

    for (r = *q++; r; r = *q++) {
      inc_counts(r,stream);
      size++;
    }
    CVOID__CALL(stream->ops->putbytes, stream, p, size);
  }
  /* (a failed flush is a failed write; errors on a tty are ignored, as
     for its writes) */
  if (!stream->buffered && stream->ops->flush(stream) != 0 && !stream->isatty) {
    IO_ERROR("fflush() in print_string()");
  }
}

/* From HVA/SVA to NUM (for printing) */
CFUN__PROTO(var_address, tagged_t, tagged_t term) {
  intval_t n;
#if defined(OPTIM_COMP) /* TODO:[oc-merge] divide by sizeof(tagged_t)? */
  if (TaggedIsSVA(term)) {
    n = (TaggedToPointer(term) - Stack_Start) * sizeof(tagged_t) + HeapCharSize();
  } else {
    n = (TaggedToPointer(term) - Heap_Start) * sizeof(tagged_t);
  }
#else
  if (TaggedIsSVA(term)) {
    n = TaggedToPointer(Tagp(HVA,Heap_End+(TagpPtr(SVA,term)-Stack_Start)))-Heap_Start;
  } else {
    n = TaggedToPointer(term)-Heap_Start;
  }
#endif
  return IntmachToTagged(n);
}

CVOID__PROTO(print_variable, stream_node_t *stream, tagged_t term) {
  CVOID__CALL(number_to_string, CFUN__EVAL(var_address, term), 10);
  CVOID__CALL(print_string, stream, "_");
  CVOID__CALL(print_string, stream, Atom_Buffer);
}

CVOID__PROTO(print_number, stream_node_t *stream, tagged_t term) {
  CVOID__CALL(number_to_string, term, 10);
  CVOID__CALL(print_string, stream, Atom_Buffer);
}

#define FULL_ESCAPE_QUOTED_ATOMS 1

/* Max size of printed atom (+3 due to 0'', ..., 0'', 0'\0) */
#define PRINT_ATOM_BUFF_SIZE PRINT_RUNE_BUFF_SIZE*MAXATOM+3
/* Max size of a single printed rune */
#if defined(FULL_ESCAPE_QUOTED_ATOMS)
#define PRINT_RUNE_BUFF_SIZE 5 /* (e.g., 0'1  => 0'\\ 0'0 0'0 0'1 0'\\ */
#else
#define PRINT_RUNE_BUFF_SIZE 2 /* (e.g., 0'\n => 0'\\ 0'n */
#endif      

#define PRINT_CONTROL_RUNE(X) { *bp++ = '\\'; *bp++ = (X); }

CVOID__PROTO(print_atom, stream_node_t *stream, tagged_t term) {
  atom_t *atomptr = TaggedToAtom(term);

  if (!atomptr->has_special) {
    CVOID__CALL(print_string, stream, atomptr->name);
  } else {
    // TODO: do not use checkalloc_ARRAY, use the Atom_Buffer instead?! just check the amot length (JFMC)
    char *buf = checkalloc_ARRAY(char, PRINT_ATOM_BUFF_SIZE);
    unsigned char *ch = (unsigned char *)atomptr->name;
    char *bp = buf;
    c_rune_t r;
      
    *bp++ = '\'';
#if defined(FULL_ESCAPE_QUOTED_ATOMS)
    while ((r = *ch++)) {
      /* See tokenize.pl for table of symbolic control chars */
      if (r <= 0x7F && get_rune_class(r) == 0) { /* TODO: only for ASCII, is it OK? */
        switch (r) {
        case 7: PRINT_CONTROL_RUNE('a'); break;
        case 8: PRINT_CONTROL_RUNE('b'); break;
        case 9: PRINT_CONTROL_RUNE('t'); break;
        case 10: PRINT_CONTROL_RUNE('n'); break;
        case 11: PRINT_CONTROL_RUNE('v'); break;
        case 12: PRINT_CONTROL_RUNE('f'); break;
        case 13: PRINT_CONTROL_RUNE('r'); break;
          /* case 27: PRINT_CONTROL_RUNE('e'); break; */
        case 32: *bp++ = ' '; break;
          /* case 127: PRINT_CONTROL_RUNE('d'); break; */
        default:
          *bp++ = '\\';
          *bp++ = '0' + ((r >> 6) & 7);
          *bp++ = '0' + ((r >> 3) & 7);
          *bp++ = '0' + (r & 7);
          *bp++ = '\\';
        }
      } else {
        if (r=='\'' || r=='\\') { *bp++ = r; }
        *bp++ = r;
      }
    }
#else
    if (atomptr->has_squote) {
      while ((r = *ch++)) {
        if (r=='\'' || r=='\\') { *bp++ = r; }
        *bp++ = r;
      }
    } else {
      while ((r = *ch++)) {
        if (r=='\\') { *bp++ = r; }
        *bp++ = r;
      }
    }
#endif
    *bp++ = '\'';
    *bp++ = 0;
    CVOID__CALL(print_string, stream, buf);
    // TODO: do not use checkalloc_ARRAY, use the Atom_Buffer instead?! just check the atom length (JFMC)
    checkdealloc_ARRAY(char, PRINT_ATOM_BUFF_SIZE, buf);
  }
}

/* --------------------------------------------------------------------------- */

CVOID__PROTO(display_term, tagged_t term, stream_node_t *stream, bool_t quoted) {
  tagged_t aux;
  int arity,i;

  SwOnAnyTagB(term, t_head_functor, { /* HVA */
    goto variable;
  }, { /* SVA */
    goto variable;
  }, { /* CVA */
  variable:
    CVOID__CALL(print_variable,stream,term);
  }, { /* NUM */
  number:
    CVOID__CALL(print_number,stream,term);
  }, { /* ATM */
    if (quoted) {
      CVOID__CALL(print_atom,stream,term);
    } else {
      CVOID__CALL(print_string,stream,TaggedToAtom(term)->name);
    }
  }, { /* LST */
    CVOID__CALL(writerune,'[',stream);
    DerefCar(aux,term);
    CVOID__CALL(display_term,aux, stream, quoted);
    DerefCdr(term,term);
    while(TaggedIsLST(term)) {
      CVOID__CALL(writerune,',',stream);
      DerefCar(aux,term);
      CVOID__CALL(display_term,aux, stream, quoted);
      DerefCdr(term,term);
    }
    if (term!=atom_nil) {
      CVOID__CALL(writerune,'|',stream);
      CVOID__CALL(display_term,term, stream, quoted);
    }
    CVOID__CALL(writerune,']',stream);
  }, { /* STR(blob) */
    /* todo[ts]: change if more blob types are added */
    goto number;
  }, { /* STR(struct) */
    CVOID__CALL(display_term, t_head_functor, stream, quoted);
    CVOID__CALL(writerune,'(',stream);
    arity = Arity(t_head_functor);
    for (i=1; i<=arity; i++) {
      if (i>1) CVOID__CALL(writerune,',',stream);
      DerefArg(aux,term,i);
      CVOID__CALL(display_term,aux, stream, quoted);
    }
    CVOID__CALL(writerune,')',stream);
  });
}

CBOOL__PROTO(prolog_display) {
  ERR__FUNCTOR("io_basic:display", 1);
  CheckTextStream(Output_Stream_Ptr, output, CURRENT_STREAM(Output_Stream_Ptr), 0);
  DerefDisplayTerm(X(0),Output_Stream_Ptr,FALSE);
  CBOOL__PROCEED;
}

CBOOL__PROTO(prolog_display2) {
  ERR__FUNCTOR("io_basic:display", 2);
  int errcode;
  stream_node_t *stream;
  
  stream = stream_to_ptr_check(X(0), 'w', &errcode);
  if (stream==NULL) {
    BUILTIN_ERROR(errcode,X(0),1);
  }

  CheckTextStream(stream, output, X(0), 1);
  DerefDisplayTerm(X(1),stream,FALSE);
  CBOOL__PROCEED;
}

CBOOL__PROTO(prolog_displayq) {
  ERR__FUNCTOR("io_basic:displayq", 1);
  CheckTextStream(Output_Stream_Ptr, output, CURRENT_STREAM(Output_Stream_Ptr), 0);
  DerefDisplayTerm(X(0),Output_Stream_Ptr,TRUE);
  CBOOL__PROCEED;
}

CBOOL__PROTO(prolog_displayq2) {
  ERR__FUNCTOR("io_basic:displayq", 2);
  int errcode;
  stream_node_t *stream;
  
  stream = stream_to_ptr_check(X(0), 'w', &errcode);
  if (stream==NULL) {
    BUILTIN_ERROR(errcode,X(0),1);
  }

  CheckTextStream(stream, output, X(0), 1);
  DerefDisplayTerm(X(1),stream,TRUE);
  CBOOL__PROCEED;
}

/* ------------------------------------------------------------------------- */
/* fastrw */

/* TODO: this code needs serious changes (JF)          */
/*  - see arithmetic.c for code that keep roots for GC */
/*  - do not limit number of variables */
/*  - recode to do better tail recursion */
/*  - single calls to readbyte() can be very slow (specially for sockets) */

#define FASTRW_VERSION  'C'
#define FASTRW_MAX_VARS 1024

#define SPACE_FACTOR 64  /* kludge to ensure more heap space before reading */
#if defined(OPTIM_COMP)
#define kCells 1024
#endif

/* The byte source of fast_read/1.  A file stream is read with its lock
   held for the whole term (one flockfile() instead of the two locked
   stdio calls per byte of readbyte(), feof() and getc()); other streams
   go through readbyte().  No exception is raised while the lock is
   held: the reader returns a status, raised by prolog_fast_read_in_c()
   after unlocking. */

#if defined(__APPLE__) || defined(__GLIBC__)
#define FASTRW_UNLOCKED 1 /* (feof_unlocked() and ferror_unlocked()) */
#elif defined(_WIN32) || defined(_WIN64)
#warning "TODO(MinGW): use getc_unlocked() on ucrt64 in fast_read() (see FASTRW_UNLOCKED)"
#endif

typedef struct {
  stream_node_t *s;
  FILE *f; /* the locked file, or NULL (read through readbyte()) */
} fr_src_t;

#define FR_FAIL     0
#define FR_OK       1
#define FR_PAST_EOF 2
#define FR_IOERR    3

#define FR_IOERR_BYTE (-3) /* (a read error, from fr_getbyte()) */

/* Like readbyte(GET) on a file stream: BYTE_PAST_EOF when already at
   the end of the file */
static inline CFUN__PROTO(fr_getbyte, int, fr_src_t *src) {
#if defined(FASTRW_UNLOCKED)
  if (src->f != NULL) {
    stream_node_t *s = src->s;
    int i;
    if (s->pending_rune != RUNE_VOID) {
      i = s->pending_rune;
      s->pending_rune = RUNE_VOID;
      CFUN__PROCEED(i);
    }
    if (feof_unlocked(src->f)) CFUN__PROCEED(BYTE_PAST_EOF);
    i = getc_unlocked(src->f);
    if (i < 0) CFUN__PROCEED(ferror_unlocked(src->f) ? FR_IOERR_BYTE : BYTE_EOF);
    CFUN__PROCEED(i);
  }
#endif
  CFUN__LASTCALL(readbyte, src->s, GET, NULL);
}

#define FR_READ(VAR) ({ \
  VAR = CFUN__EVAL(fr_getbyte, src); \
  if (VAR == BYTE_PAST_EOF) CFUN__PROCEED(FR_PAST_EOF); \
  if (VAR == FR_IOERR_BYTE) CFUN__PROCEED(FR_IOERR); \
})

#define FR_CALL(OUT) ({ \
  int st_ = CFUN__EVAL(fast_read_aux, src, (OUT), vars, lastvar); \
  if (st_ != FR_OK) CFUN__PROCEED(st_); \
})

static CFUN__PROTO(fast_read_aux, int, fr_src_t *src, tagged_t *out,
                   tagged_t *vars, int *lastvar);

/* OPA */
CBOOL__PROTO(prolog_fast_read_in_c) {
  ERR__FUNCTOR("fastrw:fast_read", 1);
  int i,st,lastvar = 0;
  tagged_t term, vars[FASTRW_MAX_VARS];
  fr_src_t src;

  /* MCL, JC: Changed getc() to readbyte() because of wrong assumptions when
     using sockets (i.e., streamfile = NULL.  */

  TEST_HEAP_OVERFLOW(G->heap_top, SPACE_FACTOR*kCells*sizeof(tagged_t)+CONTPAD, 1);

  src.s = Input_Stream_Ptr;
  src.f = NULL;
#if defined(FASTRW_UNLOCKED)
  if (StreamIsFile(src.s) && !src.s->isatty) {
    src.f = StreamFile(src.s);
    flockfile(src.f);
  }
#endif
  i = CFUN__EVAL(fr_getbyte, &src);
  if (i == FASTRW_VERSION) {
    st = CFUN__EVAL(fast_read_aux, &src, &term, vars, &lastvar);
  } else if (i == BYTE_PAST_EOF) {
    st = FR_PAST_EOF;
  } else if (i == FR_IOERR_BYTE) {
    st = FR_IOERR;
  } else {
    st = FR_FAIL;
  }
#if defined(FASTRW_UNLOCKED)
  if (src.f != NULL) funlockfile(src.f);
#endif

  switch (st) {
  case FR_OK:
    CBOOL__LASTUNIFY(X(0),term);
  case FR_PAST_EOF:
    PAST_EOF_ERROR_CURRENT_INPUT();
  case FR_IOERR:
    IO_ERROR("getc() in fast_read()");
  default:
    CBOOL__FAIL;
  }
}

#define CHECK_HEAP_SPACE                                        \
  if (HeapCharDifference(G->heap_top,Heap_End) < CONTPAD) { \
    fprintf(stderr, "Out of heap space in fast_read()\n");      \
  }

static CFUN__PROTO(fast_read_aux, int, fr_src_t *src, tagged_t *out,
                   tagged_t *vars, int *lastvar) {
  int i,k,j;
  unsigned char *s = (unsigned char *) Atom_Buffer;
  int base;
  
  FR_READ(k);

  switch(k) {
  case ']':
    *out = atom_nil;
    CFUN__PROCEED(FR_OK);
  case '[':
    {
      tagged_t *h = G->heap_top;
      G->heap_top += 2;
      FR_CALL(h);
      FR_CALL(h+1);
      *out = Tagp(LST,h);
    }
    CHECK_HEAP_SPACE;
    CFUN__PROCEED(FR_OK);
  case '_':
  case 'I':
  case 'F':
  case 'A':
  case '"':
  case 'S':
    j = 1;
    for (i=0; j; i++) {
      ENSURE_ATOM_BUFFER(i, { s = (unsigned char *)Atom_Buffer+i; });
      FR_READ(j);
      *s++ = j;
    }
    switch (k) {
    case '_':
      {
        tagged_t *h = G->heap_top;
        if ((i = atoi(Atom_Buffer)) == *lastvar)
          *h = vars[(*lastvar)++] = Tagp(HVA,G->heap_top++);
        *out = vars[i];
      }
      CHECK_HEAP_SPACE;
      CFUN__PROCEED(FR_OK);
    case 'I':
      base = GetSmall(current_radix);
      StringToInt(Atom_Buffer, base, *out, 1);
      CHECK_HEAP_SPACE;
      CFUN__PROCEED(FR_OK);
    case 'F':
      CVOID__CALL(string_to_number, Atom_Buffer, 10, TRUE, out, 2);
      CHECK_HEAP_SPACE;
      CFUN__PROCEED(FR_OK);
    case 'A':
      *out = GET_ATOM(Atom_Buffer);
      CFUN__PROCEED(FR_OK);
    case '"':
      {
        tagged_t *h = G->heap_top;
        i--;
        /* ENSURE_HEAP_LST(i, 1); */
        while (i--) {
          MakeLST(*out,MakeSmall(((unsigned char *)Atom_Buffer)[i]),*out);
        }
        FR_CALL(h+1);
      }
      CHECK_HEAP_SPACE;
      CFUN__PROCEED(FR_OK);
    case 'S':
      FR_READ(i);
      {
        tagged_t *h = G->heap_top;
        /* TEST_HEAP_OVERFLOW(h, (i+1)*sizeof(tagged_t)+CONTPAD, 1); */
        *h = SetArity(GET_ATOM(Atom_Buffer),i);
        *out = Tagp(STR,h++);
        G->heap_top += i+1;
        while(i--) {
          FR_CALL(h++);
        }
      }
      CHECK_HEAP_SPACE;
      CFUN__PROCEED(FR_OK);
    }
  default:
    CFUN__PROCEED(FR_FAIL);
  }
}

/* Where fast_write/1 sends its bytes: a stream, or (if hash is not
   NULL) the 64-bit FNV-1a hash of the bytes, see '$fast_write_hash'/2 */
typedef struct fw_sink {
  stream_node_t *stream;
  uint64_t *hash;
} fw_sink_t;

static inline CVOID__PROTO(fw_byte, fw_sink_t *o, int c) {
  if (o->hash != NULL) {
    *o->hash ^= (unsigned char)c;
    *o->hash *= UINT64_C(0x100000001b3); /* FNV prime */
  } else {
    CVOID__CALL(writebyte, c, o->stream);
  }
}

static inline CVOID__PROTO(fast_write_string, fw_sink_t *o, const char * s) {
  for (;*s; s++) {
    CVOID__CALL(fw_byte, o, *s);
  }
}

static CVOID__PROTO(fast_write_number,
                    fw_sink_t *o,
                    tagged_t term) {
  CVOID__CALL(number_to_string,term, 10);
  CVOID__CALL(fast_write_string, o, Atom_Buffer);
}

static CVOID__PROTO(prolog_fast_write_in_c_aux,
                    fw_sink_t *o,
                    tagged_t in,
                    tagged_t *vars, 
                    int *lastvar);

/* OPA */
CBOOL__PROTO(prolog_fast_write_in_c) {
  tagged_t vars[FASTRW_MAX_VARS];
  int lastvar = 0;
  fw_sink_t o = { Output_Stream_Ptr, NULL };

  DEREF(X(0),X(0));
  CVOID__CALL(fw_byte, &o, FASTRW_VERSION);
  CVOID__CALL(prolog_fast_write_in_c_aux,&o,X(0),vars,&lastvar);
  CBOOL__PROCEED;
}

/* internals:'$fast_write_hash'(Term, Hash): Hash is the 64-bit FNV-1a
   hash of the bytes that fast_write/1 writes for Term, an atom of 16
   hex digits (to tell when an interface changed, see c_itf) */
CBOOL__PROTO(prolog_fast_write_hash) {
  tagged_t vars[FASTRW_MAX_VARS];
  int lastvar = 0;
  uint64_t h = UINT64_C(0xcbf29ce484222325); /* FNV-1a offset basis */
  fw_sink_t o = { NULL, &h };

  DEREF(X(0),X(0));
  CVOID__CALL(fw_byte, &o, FASTRW_VERSION);
  CVOID__CALL(prolog_fast_write_in_c_aux,&o,X(0),vars,&lastvar);
  char hex[17];
  snprintf(hex, sizeof(hex), "%016" PRIx64, h);
  CBOOL__LASTUNIFY(GET_ATOM(hex), X(1));
}

static CVOID__PROTO(prolog_fast_write_in_c_aux,
                    fw_sink_t *o,
                    tagged_t in,
                    tagged_t *vars,
                    int *lastvar) {
  int i, j;
  intmach_t b;
  tagged_t term;

  switch (TagOf(in)) {
  case LST:
    DerefCar(term,in);
    DerefCdr(in,in);
    if (TaggedIsSmall(term) && (b = GetSmall(term)))
      if ((b > 0) && (b < 256)) {
        for (CVOID__CALL(fw_byte,o,'"');(b > 0) && (b < 256);) {
          CVOID__CALL(fw_byte,o,b);
          if (TagOf(in) == LST) {
            DerefCar(term,in);
            DerefCdr(in,in);
            if (!TaggedIsSmall(term)) {
              break;
            } else {
              b = GetSmall(term);
            }
          } else {
            CVOID__CALL(fw_byte,o,0);
            CVOID__CALL(prolog_fast_write_in_c_aux,o,in,vars,lastvar);
            return;
          }       
        }
        CVOID__CALL(fw_byte,o,0);
      }
    CVOID__CALL(fw_byte,o,'[');
    CVOID__CALL(prolog_fast_write_in_c_aux,o,term,vars,lastvar);
    CVOID__CALL(prolog_fast_write_in_c_aux,o,in,vars,lastvar);
    return;
#if !defined(OPTIM_COMP)
  case UBV:
#endif
  case SVA:
  case HVA:
  case CVA:
    CVOID__CALL(fw_byte,o,'_');
    DEREF(in,in);
    for (i = 0;i < *lastvar; i++) {
      if (vars[i] == in) break;
    }
    if (i == *lastvar) {
      vars[(*lastvar)++] = in;
    }
    sprintf((char *) Atom_Buffer,"%i",i);
    CVOID__CALL(fast_write_string,o,Atom_Buffer);
    CVOID__CALL(fw_byte,o,0);
    return;
  case STR:
    if (!STRIsLarge(in)) {
      CVOID__CALL(fw_byte,o,'S');
      CVOID__CALL(fast_write_string,o,TaggedToAtom(TaggedToHeadfunctor(in))->name);
      CVOID__CALL(fw_byte,o,0);
      CVOID__CALL(fw_byte,o,j = Arity(TaggedToHeadfunctor(in)));
      for (i = 1; i <= j; CVOID__CALL(prolog_fast_write_in_c_aux,o,term,vars,lastvar)) {
        DerefArg(term,in,i++);
      }
      return;
    }
  case NUM:
    if (IsFloat(in)) {
      CVOID__CALL(fw_byte,o,'F');
    } else {
      CVOID__CALL(fw_byte,o,'I');
    }
    CVOID__CALL(fast_write_number,o,in);
    CVOID__CALL(fw_byte,o,0);
    return;
  case ATM:
    if (in != atom_nil) {
      CVOID__CALL(fw_byte,o,'A');
      CVOID__CALL(fast_write_string,o,TaggedToAtom(in)->name);
      CVOID__CALL(fw_byte,o,0);
    } else {
      CVOID__CALL(fw_byte,o,']');
    }
    return;
  }
}

/* ------------------------------------------------------------------------- */

// TODO:[oc-merge] merge both versions
#if defined(OPTIM_COMP)
CBOOL__PROTO(raw_copy_stdout) {
  ERR__FUNCTOR("io_basic:$raw_copy_stdout", 1);
  int i;
  stream_node_t *s;
  
  s = stream_to_ptr_check(X(0), 'r', &i);
  if (!s) {
    BUILTIN_ERROR(i,X(0),1);
  }

  if ((i = CFUN__EVAL(s->ops->getbyte, s)) < -1) {
    BUILTIN_ERROR(ERR_permission_error(input, past_end_of_stream),X(0),1);
  }
  
  while (i != EOF) {
    CVOID__CALL(writebyte, i, Output_Stream_Ptr);
    if ((i = CFUN__EVAL(s->ops->getbyte, s)) < -1) {
      BUILTIN_ERROR(ERR_permission_error(input, past_end_of_stream),X(0),1);
    }
  }
  CBOOL__PROCEED;
}
#else
#define COPYBUFSIZE 4096

/* Copy a stream to Output_Stream_Ptr (low level access to FILE)  */
CBOOL__PROTO(raw_copy_stdout) {
  ERR__FUNCTOR("io_basic:$raw_copy_stdout", 1);
  char buffer[COPYBUFSIZE];
  int i;
  stream_node_t *s;
  
  s = stream_to_ptr_check(X(0), 'r', &i);
  if (!s) {
    BUILTIN_ERROR(i,X(0),1);
  }
  if (!StreamIsFile(s) || !StreamIsFile(Output_Stream_Ptr)) {
    IO_ERROR("only file streams are supported in '$raw_copy_stdout'/1");
  }

  FILE *f = StreamFile(s);
  FILE *out_f = StreamFile(Output_Stream_Ptr);

  for(;;) {
    int r = fread(buffer, 1, COPYBUFSIZE, f);
    if (r < 1) {
      if (ferror(f) != 0 && feof(f) == 0) {
        IO_ERROR("fread() in '$raw_copy_stdout'/1");
      }
      break;
    }
    if (fwrite(buffer, r, 1, out_f) != 1) {
      FILE_WRITE_ERROR(out_f, "fwrite() in '$raw_copy_stdout'/1");
    }
  }
  CBOOL__PROCEED;
}
#endif

/* --------------------------------------------------------------------------- */

// TODO:[oc-merge] merge stream_wait.pl into io_basic.pl

// NOTE: be careful! data may be lost if we do buffered reads before
CBOOL__PROTO(prolog_set_unbuf) {
  ERR__FUNCTOR("io_basic:$set_unbuf", 1);
  int errcode;
  stream_node_t *s = stream_to_ptr_check(X(0), 'r', &errcode);
  if (!s) {
    BUILTIN_ERROR(errcode,X(0),1);
  }
  /* Only file streams have stdio buffering to turn off. */
  if (StreamIsFile(s)) setbuf(StreamFile(s), NULL);
  CBOOL__PROCEED;
}

CBOOL__PROTO(prolog_input_wait) {
  ERR__FUNCTOR("io_basic:$input_wait", 3);
#if defined(_WIN32) || defined(_WIN64) /* MinGW */
#warning "TODO(MinGW): we need select() in io_basic:$input_wait"
  CBOOL__PROCEED; 
#else
  int errcode;
  stream_node_t *s = stream_to_ptr_check(X(0), 'r', &errcode);
  if (!s) {
    BUILTIN_ERROR(errcode,X(0),1);
  }

  /* A memory stream always has its data to hand. */
  if (StreamIsMem(s)) CBOOL__PROCEED;
  /* A memory pipe has it, or is at its end, or nothing else can write
     while this waits */
  if (StreamIsPipe(s)) {
    CBOOL__LASTTEST(s->pending_rune != RUNE_VOID || pipe_has_input(s));
  }
  /* A socket has no FILE *; its descriptor is in label. */
  int fd = StreamIsSocket(s) ? TaggedToIntmach(s->label)
                             : fileno(StreamFile(s));

  if (s->pending_rune != RUNE_VOID) { /* RUNE_EOF or valid rune */
    CBOOL__PROCEED;
  }

  fd_set set;
  struct timeval timeout;
  int rv;
        
  DEREF(X(1), X(1));
  timeout.tv_sec  = TaggedToIntmach(X(1));
  DEREF(X(2), X(2));
  timeout.tv_usec = TaggedToIntmach(X(2));
    
  FD_ZERO(&set); 
  FD_SET(fd, &set); 
    
  rv = select(fd + 1, &set, NULL, NULL, &timeout);
    
  if (rv < 0) {
    BUILTIN_ERROR(ERR_system_error, TaggedZero, 0);
  }

  CBOOL__LASTTEST(rv != 0);
#endif
}

/* --------------------------------------------------------------------------- */

// TODO:[oc-merge] backport
#if defined(OPTIM_COMP)
#define DISPLAY_STRING__BUFFER_SIZE 1024
#define DISPLAY_STRING__FLUSH { \
  CVOID__CALL(out->ops->putbytes, out, (char *)buffer, (size_t)buffer_n); \
  buffer_n = 0; \
}
#define DISPLAY_STRING__PUT(I) { \
  buffer[buffer_n++] = (I); \
  if (buffer_n >= DISPLAY_STRING__BUFFER_SIZE) DISPLAY_STRING__FLUSH; \
}
/* Fast string write */
CBOOL__PROTO(prolog_display_string) {
  tagged_t term;
  tagged_t t0;
  stream_node_t *out;
  intmach_t i;
  intmach_t buffer_n;
  unsigned char buffer[DISPLAY_STRING__BUFFER_SIZE];

  out = Output_Stream_Ptr;
  
  buffer_n = 0;

  DEREF(term, X(0));
  while(TaggedIsLST(term)) {
    DerefCar(t0, term);
    DerefCdr(term, term);
    if (!TaggedIsSmall(t0)) goto error;
    i = GetSmall(t0);
    if (i < 0 || i > 255) goto error;
    DISPLAY_STRING__PUT(i);
  }
  if (term != atom_nil) goto error;
  DISPLAY_STRING__FLUSH;
  CBOOL__PROCEED;
 error:
  DISPLAY_STRING__FLUSH;
  CBOOL__FAIL;
}
#endif

/* --------------------------------------------------------------------------- */
/* Support for the format/2, format/3 predicates. */

/*
 * prolog_format_print_float(formatChar,arg,precision):
 *   formatChar;        Selects type of format.
 *   arg;               Value to be printed.
 *   precision;         Precision of printed item.
 *
 * Description: Print a FLOAT value on file file according to the format
 * specified by formatChar and the precision specified by precision.
 * Precision is number of digits after decimal point for some formats and
 * total number of digits for some FORMATS.
 */

#define MAX_OUTPUT_DIGITS 1023
#define BUFF_SIZE         2048

/* See format.pl documentation, using the underlying C printf
   implementation is the expected behavior */
CBOOL__PROTO(prolog_format_print_float) {
  int precision;
  char fmtstr[16];
  char b[BUFF_SIZE];
  char format_ch;
  flt64_t f;

  DEREF(X(0),X(0));
  format_ch = TaggedToIntmach(X(0));
  DEREF(X(1),X(1));
  DEREF(X(2),X(2));
  precision = TaggedToIntmach(X(2));
  
  f = TaggedToFloat(X(1));

  /* Limit precision */
  if (precision > 1023) {
    precision = 1023;
  } else if (precision<0) {
    precision = 6; /* default printf precision */
  }

  /* Assume format_ch in {'e','E','f','g','G'} */
  snprintf(fmtstr, 16, "%%.%d%c", precision, format_ch);
  snprintf(b, BUFF_SIZE, fmtstr, f);
  CVOID__CALL(print_string, Output_Stream_Ptr, b);

  CBOOL__PROCEED;
}

/*
 * prolog_format_print_integer(formatChar,arg,precision):
 *   formatChar: Selects type of format.
 *   arg:        Value to be printed.
 *   precision:  Precision or radix of printed item.
 *
 * Description: Print an INTEGER value on file file according to the format
 * specified by formatChar and the precision specified by precision.
 * Precision is number of digits after decimal point for some formats and
 * radix for some formats.
 */

CFUN__PROTO(fu1_integer, tagged_t, tagged_t X0);

extern liveinfo_t prolog_format_print_integer__liveinfo;

CBOOL__PROTO(prolog_format_print_integer) {
  char formatChar;
  int precision;
  int base;
  
  DEREF(X(0),X(0));
  formatChar = GetSmall(X(0));
  DEREF(X(1),X(1));
  DEREF(X(2),X(2));
  precision = TaggedToIntmach(X(2));

  if (formatChar=='r')
    base = ((precision<2 || precision>36) ? 8 : precision);
  else if (formatChar=='R')
    base = ((precision<2 || precision>36) ? -8 : -precision);
  else
    base = 10;

  if (IsFloat(X(1))) { /* TODO: fail? format.pl ensures that this never happens */
    w->liveinfo = prolog_format_print_integer__liveinfo;
    X(1) = CFUN__EVAL(fu1_integer, X(1));
  }
  CVOID__CALL(number_to_string, X(1), base);
  
  if ((formatChar=='d' || formatChar=='D') && precision > 0)
    {
      int usilen = strlen(Atom_Buffer) - (Atom_Buffer[0]=='-');
      int n = precision-usilen+1;
      
      if (n>0)
        {
          int i;
          int dig1 = (Atom_Buffer[0] == '-');
          int slen = strlen(Atom_Buffer);
          
#if defined(OPTIM_COMP)
          while (slen+n+1 > Atom_Buffer_Length) {
            Atom_Buffer = CHECKREALLOC0_ARRAY(char, Atom_Buffer, Atom_Buffer_Length, 2 * Atom_Buffer_Length);
            Atom_Buffer_Length <<= 1;
          }
#else
          while (slen+n+1 > (i=Atom_Buffer_Length)) {
            Atom_Buffer_Length <<= 1;
            Atom_Buffer = checkrealloc_ARRAY(char,
                                             i,
                                             Atom_Buffer_Length,
                                             Atom_Buffer);
          }
          UpdateHeapMargins();
#endif
          
          for (i=slen; i>=dig1; i--)
            Atom_Buffer[i+n] = Atom_Buffer[i];
          for (i=dig1+n-1; i>=dig1; i--)
            Atom_Buffer[i] = '0';
        }

      {
        int i;
        int slen = strlen(Atom_Buffer);
        int ppos = slen-precision;
        
#if defined(OPTIM_COMP)
        if (slen+2 > Atom_Buffer_Length) {
          Atom_Buffer = CHECKREALLOC0_ARRAY(char, Atom_Buffer, Atom_Buffer_Length, 2 * Atom_Buffer_Length);
          Atom_Buffer_Length <<= 1;
        }
#else
        if (slen+2 > (i=Atom_Buffer_Length)) {
          Atom_Buffer_Length <<= 1;
          Atom_Buffer = checkrealloc_ARRAY(char,
                                           i,
                                           Atom_Buffer_Length,
                                           Atom_Buffer);
          UpdateHeapMargins();
        }
#endif
        
        for (i=slen; i>=ppos; i--)
          Atom_Buffer[i+1] = Atom_Buffer[i];
        Atom_Buffer[ppos] = '.';
      }
    }
  if (formatChar=='D')
    {
      int i, count;
      int slen = strlen(Atom_Buffer);
      int dig1 = (Atom_Buffer[0]=='-');
      int ppos = slen;
      
      for (i=dig1, count=0; i<ppos; i++)
        {
          if (Atom_Buffer[i]=='.') ppos=i;
          else count++;
        }
      count = (count-1)/3;
      
      if (count>0)
        {
#if defined(OPTIM_COMP)
          if (slen+count+1 > Atom_Buffer_Length) {
            Atom_Buffer = CHECKREALLOC0_ARRAY(char, Atom_Buffer, Atom_Buffer_Length, 2 * Atom_Buffer_Length);
            Atom_Buffer_Length <<= 1;
          }
#else
          if (slen+count+1 > (i=Atom_Buffer_Length)) {
            Atom_Buffer_Length <<= 1;
            Atom_Buffer = checkrealloc_ARRAY(char,
                                             i,
                                             Atom_Buffer_Length,
                                             Atom_Buffer);
            UpdateHeapMargins();
          }
#endif
          
          for (i=slen; i>=ppos; i--) {
            Atom_Buffer[i+count] = Atom_Buffer[i];
          }
          for (i=ppos-1; count>0; count--) {
            Atom_Buffer[i+count] = Atom_Buffer[i]; i--;
            Atom_Buffer[i+count] = Atom_Buffer[i]; i--;
            Atom_Buffer[i+count] = Atom_Buffer[i]; i--;
            Atom_Buffer[i+count] = ',';
          }
        }
    }
  
  CVOID__CALL(print_string, Output_Stream_Ptr, Atom_Buffer);
  CBOOL__PROCEED;
}
