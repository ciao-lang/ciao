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

/* The argument that receives a character (get_char, peek_char),
   checked before reading: a variable, end_of_file or a character */
#define CheckInChar(X,ArgNo) ({ \
  c_rune_t r_; \
  if (!IsVar((X)) && !atom_char_rune((X), &r_) && (X) != GET_ATOM("end_of_file")) { \
    BUILTIN_ERROR(ERR_type_error(in_character), (X), (ArgNo)); \
  } \
})

/* C is the rune of the character X (a one-character atom) */
#define CheckGetChar(X,C,ArgNo) ({ \
  if (!atom_char_rune((X), &(C))) { \
    ERROR_IN_ARG((X), (ArgNo), ERR_type_error(character)); \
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

/* '$rune_punct'(Code, Kind, Partner): for a character beyond ASCII
   of class 5, Kind is 0 for a symbol that is an atom by itself, 1 for
   an opening bracket (Partner is its closing one), 2 for a closing
   bracket (Partner is its opening one), 3 for a bracket with no
   pair, 4 for an opening quote (Partner is its closing one), and 5
   for a closing quote (Partner is its opening one) (PIP 0112, 4.2,
   4.3) */
CBOOL__PROTO(rune_punct) {
  ERR__FUNCTOR("io_basic:$rune_punct", 3);
  c_rune_t c;
  int kind, partner;

  DEREF(X(0), X(0));
  CheckGetRune(X(0),c,1);
  if (c <= 0x7F) CBOOL__FAIL;
  switch (rune_table_class(c)) {
  case RUNETY_SOLO:
    if ((partner = rune_close_quote(c)) >= 0) kind = 4;
    else if ((partner = rune_open_quote(c)) >= 0) kind = 5;
    else { kind = 0; partner = c; }
    break;
  case RUNETY_OPEN:
    partner = rune_close_bracket(c); kind = partner < 0 ? 3 : 1; break;
  case RUNETY_CLOSE:
    partner = rune_open_bracket(c); kind = partner < 0 ? 3 : 2; break;
  default: CBOOL__FAIL;
  }
  CBOOL__UNIFY(X(1), MakeSmall(kind));
  CBOOL__LASTUNIFY(X(2), MakeSmall(partner < 0 ? c : partner));
}

/* The types of code_type/2 that are atoms (PIP 0112) */
static const char *const rune_type_names[] = {
  "prolog_layout", "prolog_end_of_line", "end_of_line", "pattern_syntax",
  "prolog_var_start", "prolog_atom_start", "prolog_identifier_continue",
  "prolog_symbol", NULL
};

/* C is of the type rune_type_names[K] */
static bool_t rune_has_type(c_rune_t c, int k) {
  int cl = get_rune_class(c);
  switch (k) {
  case 0: return cl == RUNETY_LAYOUT;
  case 1: return rune_is_line_end(c);
  case 2: return c >= 0xa && c <= 0xd;
  case 3: return rune_is_pattern_syntax(c);
  case 4: return cl == RUNETY_UPPERCASE;
  case 5: return cl == RUNETY_LOWERCASE;
  case 6: return cl == RUNETY_LOWERCASE || cl == RUNETY_UPPERCASE ||
            cl == RUNETY_DIGIT || cl == RUNETY_IDCONT;
  default: return cl == RUNETY_SYMBOL;
  }
}

/* The closing partner of C as an opening bracket (QUOTE false) or
   quote (QUOTE true), or -1 */
static int rune_close_partner(c_rune_t c, bool_t quote) {
  if (quote) {
    return (c == '\'' || c == '"' || c == '`') ? c : rune_close_quote(c);
  }
  switch (c) {
  case '(': return ')';
  case '[': return ']';
  case '{': return '}';
  default: return c > 0x7F ? rune_close_bracket(c) : -1;
  }
}

/* The opening partner of C as a closing bracket or quote, or -1 */
static int rune_open_partner(c_rune_t c, bool_t quote) {
  if (quote) {
    return (c == '\'' || c == '"' || c == '`') ? c : rune_open_quote(c);
  }
  switch (c) {
  case ')': return '(';
  case ']': return '[';
  case '}': return '{';
  default: return c > 0x7F ? rune_open_bracket(c) : -1;
  }
}

/* C is the rune of X: a code, or a one-character atom if CHARS */
#define CheckGetTypeRune(X,C,ArgNo) ({                                  \
  if (!chars) {                                                         \
    CheckGetRune((X),(C),(ArgNo));                                      \
  } else {                                                              \
    CheckGetChar((X),(C),(ArgNo));                                      \
  }                                                                     \
})

/* The term for the rune C: a code, or a one-character atom if CHARS */
#define TypeRuneTerm(C) (chars ? rune_char_atom((C)) : MakeSmall((C)))

/* code_type/2 (or char_type/2 if CHARS) */
static CBOOL__PROTO(rune_type, bool_t chars) {
  char *const err__name = chars ? "io_basic:char_type" : "io_basic:code_type";
  const int err__arity = 2;
  tagged_t t, p;
  const char *name;
  c_rune_t c;
  bool_t quote;
  int partner;

  DEREF(t, X(1));
  if (IsVar(t)) BUILTIN_ERROR(ERR_instantiation_error, t, 2);
  DEREF(X(0), X(0));
  if (TaggedIsATM(t)) {
    name = GetString(t);
    for (int k = 0; rune_type_names[k] != NULL; k++) {
      if (strcmp(name, rune_type_names[k]) == 0) {
        CheckGetTypeRune(X(0),c,1);
        CBOOL__LASTTEST(rune_has_type(c, k));
      }
    }
    BUILTIN_ERROR(ERR_domain_error(char_type), t, 2);
  }
  /* paren(Close) or quote(Close) */
  if (!TaggedIsSTR(t) || FunctorIsBlob(TaggedToHeadfunctor(t)) ||
      Arity(TaggedToHeadfunctor(t)) != 1) {
    BUILTIN_ERROR(ERR_domain_error(char_type), t, 2);
  }
  name = GetString(FUNCTOR_NAME(TaggedToHeadfunctor(t)));
  if (strcmp(name, "paren") == 0) {
    quote = FALSE;
  } else if (strcmp(name, "quote") == 0) {
    quote = TRUE;
  } else {
    BUILTIN_ERROR(ERR_domain_error(char_type), t, 2);
  }
  DEREF(p, *TaggedToArg(t, 1));
  if (IsVar(X(0))) { /* the opening partner of a closing one */
    if (IsVar(p)) BUILTIN_ERROR(ERR_instantiation_error, X(0), 1);
    CheckGetTypeRune(p,c,2);
    partner = rune_open_partner(c, quote);
    CBOOL__TEST(partner >= 0);
    CBOOL__LASTUNIFY(X(0), TypeRuneTerm(partner));
  }
  CheckGetTypeRune(X(0),c,1);
  partner = rune_close_partner(c, quote);
  CBOOL__TEST(partner >= 0);
  CBOOL__LASTUNIFY(p, TypeRuneTerm(partner));
}

/* code_type(Code, Type): Code is of the type Type (PIP 0112) */
CBOOL__PROTO(code_type) {
  CBOOL__LASTCALL(rune_type, FALSE);
}

/* char_type(Char, Type): Char is of the type Type (PIP 0112) */
CBOOL__PROTO(char_type) {
  CBOOL__LASTCALL(rune_type, TRUE);
}

/* '$mark_rune'(Code): Code continues a name but never starts a token
   (a combining mark, ZWNJ, ZWJ), which code_class/2 reports as 6 */
CBOOL__PROTO(mark_rune) {
  ERR__FUNCTOR("io_basic:$mark_rune", 1);
  c_rune_t i;

  DEREF(X(0), X(0));
  CheckGetRune(X(0),i,1);
  CBOOL__LASTTEST(i > 0x7F && rune_table_class(i) == RUNETY_MARK);
}

CBOOL__PROTO(code_class) {
  ERR__FUNCTOR("io_basic:code_class", 2);
  c_rune_t i;

  DEREF(X(0), X(0));
  CheckGetRune(X(0),i,1);
  // CBOOL__TEST(TaggedIsSmall(X(0)));
  // i = GetSmall(X(0));

  CBOOL__LASTUNIFY(X(1),MakeSmall(get_rune_class(i)));
}

/* Count the character CH of a text stream.  A line ends at each of the
   seven line terminators of PIP 0112 (4.4.1): LF, VT, FF, CR, NEL,
   LS and PS (CR LF ends one line) */
static inline void inc_counts(int ch, stream_node_t * stream) {
  stream->rune_count++;
  if ((unsigned)(ch - 0xa) <= 0xd - 0xa) { /* LF, VT, FF, CR (as rune_is_line_end()) */
    stream->last_nl_pos = stream->rune_count;
    if (ch != 0xa || stream->previous_rune != 0xd) {
      stream->nl_count++;
    }
  } else if (ch >= 0x85 && (ch == 0x85 || ch == 0x2028 || ch == 0x2029)) {
    stream->last_nl_pos = stream->rune_count;
    stream->nl_count++;
  }
  stream->previous_rune = ch;
}

static CVOID__PROTO(writebyte, int ch, stream_node_t *s) {
  FILE *f = StreamFile(s);
  if (s->isatty) {
    /* ignore errors on tty */
    putc(ch, f);
  } else {
    CVOID__CALL(s->ops->putbyte, s, ch);
  }
}

/* Write the character R (isValidRune()) in UTF-8 and count it (a
   terminal counts in root_stream_ptr) */
static CVOID__PROTO(writerune, c_rune_t r, stream_node_t *s) {
  if (r < 0x80) {
    CVOID__CALL(writebyte, r, s);
  } else {
    unsigned char buf[4];
    int n = rune_utf8_encode(r, buf);
    for (int k = 0; k < n; k++) CVOID__CALL(writebyte, buf[k], s);
  }
  inc_counts(r, s->isatty ? root_stream_ptr : s);
}

/* Repeated writes (~Nc, tab/2) go through here, so take the kind test
   out of the loop and inline the file case. */
static CVOID__PROTO(writerunen, c_rune_t r, int i, stream_node_t *s) {
  if (!s->isatty && StreamIsFile(s)) {
    FILE *f = StreamFile(s);
    unsigned char buf[4];
    int n = rune_utf8_encode(r, buf);
    while (--i >= 0) {
      for (int k = 0; k < n; k++) CVOID__CALL(file_putbyte_, f, buf[k]);
      inc_counts(r,s);
    }
  } else {
    while (--i >= 0) {
      CVOID__CALL(writerune, r, s);
    }
  }
}

#define SKIPCB -7 /* skip a block comment: to '*' or a bidi override */
#define SKIPCL -6 /* skip a line comment: to its end or a bidi override */
#define DELRET -5
#define PEEK   -4
#define GET    -3
#define GET1   -2
#define SKIPLN -1

static inline int read_exit_cond(int op_type, c_rune_t r) {
  return ((op_type>=DELRET && op_type<GET1) ||
          r==RUNE_EOF ||
          (op_type==GET1 && get_rune_class(r)>0) ||
          (op_type==SKIPLN && (r==0xa || r==0xd)) ||
          (op_type==SKIPCL && (rune_is_line_end(r) || rune_is_bidi_override(r))) ||
          (op_type==SKIPCB && (r=='*' || rune_is_bidi_override(r))) ||
          op_type==r);
}

static inline int read_give_back_cond(int op_type, c_rune_t r) {
  return (op_type==PEEK ||
          ((op_type==SKIPLN || op_type==SKIPCL || op_type==SKIPCB) && r==RUNE_EOF) ||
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
    if (StreamHasPending(s) || pipe_has_input(s) ||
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
   builtins discard anyway, and the bytes of a rune not complete yet
   are given back (see stream_getrune()). */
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

/* The next byte of S, those given back first: 0..255, -1 at the end
   of the stream, or BYTE_PIPE_WAIT (see tty_getbyte() for a terminal) */
static inline CFUN__PROTO(stream_getbyte, int, stream_node_t *s) {
  if (StreamHasPending(s)) CFUN__PROCEED(StreamPopPending(s));
  if (s->isatty) CFUN__LASTCALL(tty_getbyte, s);
  if (StreamIsFile(s)) CFUN__LASTCALL(file_getbyte_, StreamFile(s));
  CFUN__LASTCALL(s->ops->getbyte, s);
}

/* The next character of S, decoded from UTF-8 (see rune_utf8_decode():
   a byte that is not valid UTF-8 is RUNE_BYTE_ESCAPE plus the byte),
   -1 at the end of the stream, or RUNE_PIPE_WAIT with nothing taken.
   The bytes read after the character are given back. */
static CFUN__PROTO(stream_getrune, c_rune_t, stream_node_t *s) {
  unsigned char buf[4];
  int b, n, len, k;
  c_rune_t r;

  b = CFUN__EVAL(stream_getbyte, s);
  if (b < 0x80) CFUN__PROCEED(b); /* (ASCII, -1, or RUNE_PIPE_WAIT) */
  buf[0] = b;
  len = rune_utf8_len(b);
  for (n = 1; n < len; n++) {
    b = CFUN__EVAL(stream_getbyte, s);
    if (b == BYTE_PIPE_WAIT) {
      StreamPushBackBytes(s, buf, 0, n);
      CFUN__PROCEED(RUNE_PIPE_WAIT);
    }
    if (b < 0 || (b & 0xC0) != 0x80) { /* not a continuation byte */
      StreamPushBack(s, b);
      break;
    }
    buf[n] = b;
  }
  k = rune_utf8_decode(buf, n, &r);
  StreamPushBackBytes(s, buf, k, n);
  CFUN__PROCEED(r);
}

/* Give back the character R (or -1, the end of the stream) read by
   stream_getrune() */
#define StreamPushBackRune(S, R) do { \
  if ((R) < 0) { \
    StreamPushBack((S), -1); \
  } else { \
    unsigned char rb_[4]; \
    StreamPushBackBytes((S), rb_, 0, rune_utf8_encode((R), rb_)); \
  } \
} while (0)

/* Reading S again after a read saw its end (nothing pending): FALSE
   if that is reading past the end (eof_action error); with eof_code,
   TRUE (the end again); with reset, TRUE after clearing the end, so
   that the read is tried again (ISO 7.10.2.9) */
static inline bool_t read_after_eof(stream_node_t *s) {
  if (s->eof_action == EOF_ACTION_ERROR) return FALSE;
  if (s->eof_action == EOF_ACTION_RESET) s->ops->clear_err(s);
  return TRUE;
}

/* Read characters from S as op_type says, counting those taken (a
   terminal counts in root_stream_ptr); returns the last one read,
   RUNE_PAST_EOF when attempting to read past the end of the stream,
   or RUNE_PIPE_WAIT.

   op_type: DELRET, PEEK, GET, GET1, SKIPLN, or >= 0 for SKIP
 */
static CFUN__PROTO(readrune, c_rune_t, stream_node_t *s, int op_type, definition_t *pred_address) {
  stream_node_t *cs = s->isatty ? root_stream_ptr : s;
  c_rune_t r;

  if (s->isatty) {
    int_address = pred_address;
  } else if (!StreamHasPending(s) && s->ops->at_eof(s)) {
    if (!read_after_eof(s)) return RUNE_PAST_EOF; /* attempt to read past end of stream */
    if (s->eof_action == EOF_ACTION_EOF_CODE) return RUNE_EOF;
  }
  while (TRUE) {
    if (s->isatty && CFUN__EVAL(tty_before_read, s, op_type, pred_address)) {
      r = RUNE_PIPE_WAIT;
      break;
    }
    r = CFUN__EVAL(stream_getrune, s);
    if (r == RUNE_PIPE_WAIT) break;
    if (read_give_back_cond(op_type,r)) {
      StreamPushBackRune(s, r);
    } else {
      inc_counts(r,cs);
    }
    if (r==RUNE_EOF && s->isatty && StreamIsFile(s)) clearerr(StreamFile(s));
    if (read_exit_cond(op_type,r)) break;
  }
  if (s->isatty) int_address = NULL;
  return r;
}

/* Read a byte from S (op_type: GET or PEEK); returns it, BYTE_EOF,
   BYTE_PAST_EOF when attempting to read past the end of the stream,
   or BYTE_PIPE_WAIT */
static CFUN__PROTO(readbyte, int, stream_node_t *s, int op_type,
                   definition_t *pred_address) {
  int i;

  if (s->isatty) {
    int_address = pred_address;
    if (CFUN__EVAL(tty_before_read, s, op_type, pred_address)) {
      int_address = NULL;
      return BYTE_PIPE_WAIT;
    }
  } else if (!StreamHasPending(s) && s->ops->at_eof(s)) {
    if (!read_after_eof(s)) return BYTE_PAST_EOF; /* attempt to read past end of stream */
    if (s->eof_action == EOF_ACTION_EOF_CODE) return BYTE_EOF;
  }
  i = CFUN__EVAL(stream_getbyte, s);
  if (i == BYTE_PIPE_WAIT) return i;
  if (op_type == PEEK) StreamPushBack(s, i);
  if (s->isatty) {
    if (i==BYTE_EOF && StreamIsFile(s)) clearerr(StreamFile(s));
    int_address = NULL;
  }
  return i;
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

/* The character R read (-1 at the end of the stream) as a code, or as
   a one-character atom (end_of_file at the end) if CHARS */
#define InCharTerm(R, Chars) \
  (!(Chars) ? MakeSmall((R)) : (R) < 0 ? GET_ATOM("end_of_file") : rune_char_atom((R)))

/* get_code/1 and peek_code/1 (OP_TYPE GET or PEEK), or get_char/1 and
   peek_char/1 if CHARS; DEF is the predicate (retried after a wait) */
static C_AINLINE CWAIT__PROTO(get_current, int op_type, definition_t *def,
                           bool_t chars, char *err__name) {
  const int err__arity = 1;
  c_rune_t r;

  DEREF(X(0), X(0));
  if (chars) {
    CheckInChar(X(0), 1);
  } else {
    CheckInCode(X(0), 1);
  }
  CheckTextStream(Input_Stream_Ptr, input, CURRENT_STREAM(Input_Stream_Ptr), 0);
  r = CFUN__EVAL(readrune,Input_Stream_Ptr,op_type,def);
  CheckWait(r, def, Input_Stream_Ptr);
  if (r == RUNE_PAST_EOF) {
    PAST_EOF_ERROR_CURRENT_INPUT();
  }

  CWAIT__LASTUNIFY(X(0),InCharTerm(r, chars));
}

/* get_code/2 and peek_code/2, or get_char/2 and peek_char/2 if CHARS
   (as get_current) */
static C_AINLINE CWAIT__PROTO(get_stream, int op_type, definition_t *def,
                           bool_t chars, char *err__name) {
  const int err__arity = 2;
  c_rune_t r;
  int errcode;
  stream_node_t *s;

  s = stream_to_ptr_check(X(0), 'r', &errcode);
  if (!s) {
    BUILTIN_ERROR(errcode,X(0),1);
  }
  DEREF(X(1), X(1));
  if (chars) {
    CheckInChar(X(1), 2);
  } else {
    CheckInCode(X(1), 2);
  }

  CheckTextStream(s, input, X(0), 1);
  r = CFUN__EVAL(readrune,s,op_type,def);
  CheckWait(r, def, s);
  if (r == RUNE_PAST_EOF) {
    BUILTIN_ERROR(ERR_permission_error(input, past_end_of_stream),X(0),1);
  }

  CWAIT__LASTUNIFY(X(1),InCharTerm(r, chars));
}

CWAIT__PROTO(get) {
  CWAIT__LASTCALL(get_current, GET, address_get, FALSE, "io_basic:get_code");
}

CWAIT__PROTO(get2) {
  CWAIT__LASTCALL(get_stream, GET, address_get2, FALSE, "io_basic:get_code");
}

CWAIT__PROTO(get_char1) {
  CWAIT__LASTCALL(get_current, GET, address_get_char1, TRUE, "io_basic:get_char");
}

CWAIT__PROTO(get_char2) {
  CWAIT__LASTCALL(get_stream, GET, address_get_char2, TRUE, "io_basic:get_char");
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
  CWAIT__LASTCALL(get_current, PEEK, address_peek, FALSE, "io_basic:peek_code");
}

CWAIT__PROTO(peek2) {
  CWAIT__LASTCALL(get_stream, PEEK, address_peek2, FALSE, "io_basic:peek_code");
}

CWAIT__PROTO(peek_char1) {
  CWAIT__LASTCALL(get_current, PEEK, address_peek_char1, TRUE, "io_basic:peek_char");
}

CWAIT__PROTO(peek_char2) {
  CWAIT__LASTCALL(get_stream, PEEK, address_peek_char2, TRUE, "io_basic:peek_char");
}

/* ------------------------------------------------------------------------- */

/* Read a character as readrune() does, and assign its class to *typ
   (-1 if there is none) */
static CFUN__PROTO(readrune_typ, c_rune_t,
                   stream_node_t *s, int op_type,
                   definition_t *pred_address, int *typ) {
  c_rune_t r = CFUN__EVAL(readrune,s,op_type,pred_address);
  *typ = r < 0 ? -1 : get_rune_class(r); /* (also RUNE_PIPE_WAIT) */
  return r;
}

CWAIT__PROTO(getct) {
  ERR__FUNCTOR("io_basic:getct", 2);
  c_rune_t r;
  int typ;
  CheckTextStream(Input_Stream_Ptr, input, CURRENT_STREAM(Input_Stream_Ptr), 0);
  r = CFUN__EVAL(readrune_typ,Input_Stream_Ptr,GET,address_getct,&typ);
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
  r = CFUN__EVAL(readrune_typ,Input_Stream_Ptr,GET1,address_getct1,&typ);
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

/*----------------------------------------------------------------*/

CBOOL__PROTO(put_char1) {
  ERR__FUNCTOR("io_basic:put_char", 1);
  c_rune_t r;

  DEREF(X(0), X(0));
  CheckGetChar(X(0),r,1);
  CheckTextStream(Output_Stream_Ptr, output, CURRENT_STREAM(Output_Stream_Ptr), 0);
  CVOID__CALL(writerune, r, Output_Stream_Ptr);

  CBOOL__PROCEED;
}

/*----------------------------------------------------------------*/

CBOOL__PROTO(put_char2) {
  ERR__FUNCTOR("io_basic:put_char", 2);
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
  CheckGetChar(X(1),r,2);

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
    /* (eof_code or reset: the end again, never past it) */
    if (r1 == RUNE_EOF && Input_Stream_Ptr->eof_action != EOF_ACTION_ERROR) break;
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
    /* (eof_code or reset: the end again, never past it) */
    if (r1 == RUNE_EOF && s->eof_action != EOF_ACTION_ERROR) break;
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

/* '$skip_comment'(Kind, Stop): skip the rest of a line comment (Kind
   0) to its end (any line terminator), or of a block comment (Kind 1) to its next '*', and
   stop earlier at a bidi override; Stop is the rune that stopped it
   (consumed), or -1 at the end of the stream */
CWAIT__PROTO(skip_comment) {
  ERR__FUNCTOR("io_basic:$skip_comment", 2);
  c_rune_t r;
  int op;

  DEREF(X(0),X(0));
  op = (X(0) == MakeSmall(0)) ? SKIPCL : SKIPCB;
  CheckTextStream(Input_Stream_Ptr, input, CURRENT_STREAM(Input_Stream_Ptr), 0);
  r = CFUN__EVAL(readrune,Input_Stream_Ptr,op,address_skip_comment);
  CheckWait(r, address_skip_comment, Input_Stream_Ptr);
  if (r < 0) {
    r = -1; /* (also RUNE_PAST_EOF) */
  } else if (r == 0xd && op == SKIPCL) {
    /* Delete a possible 0xa, as skip_line */
    (void)CFUN__EVAL(readrune,Input_Stream_Ptr,DELRET,address_skip_comment);
  }
  CWAIT__LASTUNIFY(X(1),MakeSmall(r));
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
  CVOID__CALL(writebyte, i, s);

  CBOOL__PROCEED;
}

/*----------------------------------------------------------------*/

/* Return RUNE_EOF if we are 'at'-end-of-stream, RUNE_PAST_EOF if we
   are 'past'-end-of-stream or 0 otherwise. If 'dopeek' then a byte
   will be peeked (if possible) to determine if the stream has data. */
static CFUN__PROTO(stream_end_of_stream, int, stream_node_t *s, bool_t dopeek) {
  int i;

  if (!StreamHasPending(s) && s->ops->at_eof(s)) {
    return RUNE_PAST_EOF; /* attempt to read past end of stream */
  }
  if (StreamHasPending(s)) { /* bytes given back, or the end */
    return (s->pending_len == 0 ? RUNE_EOF : 0);
  }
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
    StreamPushBack(s, i);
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

/* The C string P */
CVOID__PROTO(print_string, stream_node_t *stream, char *p) {
  CVOID__CALL(print_bytes, stream, p, strlen(p));
}

/* The SIZE bytes at P (which may include NUL, as an atom's name).
   This is essentially an open-coded fputs().
   fputs() starts paying off at string lengths above 50 or so.
 */
CVOID__PROTO(print_bytes, stream_node_t *stream, char *p, size_t size) {
  stream_node_t *cs = stream->isatty ? root_stream_ptr : stream;
  c_rune_t r;

  if (stream->isatty) {
    /* ignore errors on tty */
    fwrite(p, 1, size, StreamFile(stream));
  } else {
    CVOID__CALL(stream->ops->putbytes, stream, p, size);
  }
  /* count the characters (the string is UTF-8) */
  for (size_t i = 0; i < size; ) {
    i += rune_utf8_decode((const unsigned char *)p + i, size - i, &r);
    inc_counts(r,cs);
  }
  /* (a failed flush is a failed write; errors on a tty are ignored, as
     for its writes) */
  if (!stream->buffered && stream->ops->flush(stream) != 0 && !stream->isatty) {
    IO_ERROR("fflush() in print_bytes()");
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
    CVOID__CALL(print_bytes, stream, atomptr->name, atomptr->atom_len);
  } else {
    // TODO: do not use checkalloc_ARRAY, use the Atom_Buffer instead?! just check the amot length (JFMC)
    char *buf = checkalloc_ARRAY(char, PRINT_ATOM_BUFF_SIZE);
    unsigned char *ch = (unsigned char *)atomptr->name;
    unsigned char *end = ch + atomptr->atom_len;
    char *bp = buf;
    c_rune_t r;
      
    *bp++ = '\'';
#if defined(FULL_ESCAPE_QUOTED_ATOMS)
    while (ch < end) {
      r = *ch++;
      /* See tokenize.pl for table of symbolic control chars */
      /* (ASCII layout and control characters) */
      if (r <= 0x7F && (get_rune_class(r) == RUNETY_LAYOUT || get_rune_class(r) == RUNETY_INVALID)) {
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
      } else if (r == 0xE2 && end - ch >= 2 &&
                 ((ch[0] == 0x80 && ch[1] >= 0xAA && ch[1] <= 0xAE) ||
                  (ch[0] == 0x81 && ch[1] >= 0xA6 && ch[1] <= 0xA9))) {
        /* A bidi override (U+202A..202E, U+2066..2069): as an escape,
           since the reader rejects it written as is */
        static const char hex[] = "0123456789ABCDEF";
        c_rune_t b = ((r & 0x0F) << 12) | ((ch[0] & 0x3F) << 6) | (ch[1] & 0x3F);
        ch += 2;
        *bp++ = '\\'; *bp++ = 'x';
        *bp++ = hex[(b >> 12) & 15]; *bp++ = hex[(b >> 8) & 15];
        *bp++ = hex[(b >> 4) & 15]; *bp++ = hex[b & 15];
        *bp++ = '\\';
      } else {
        if (r=='\'' || r=='\\') { *bp++ = r; }
        *bp++ = r;
      }
    }
#else
    if (atomptr->has_squote) {
      while (ch < end) {
        r = *ch++;
        if (r=='\'' || r=='\\') { *bp++ = r; }
        *bp++ = r;
      }
    } else {
      while (ch < end) {
        r = *ch++;
        if (r=='\\') { *bp++ = r; }
        *bp++ = r;
      }
    }
#endif
    *bp++ = '\'';
    CVOID__CALL(print_bytes, stream, buf, bp - buf);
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
      CVOID__CALL(print_bytes, stream, TaggedToAtom(term)->name,
                  TaggedToAtom(term)->atom_len);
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

/* The format of fast_write/1, version 'D': the version byte, a header
   of three integers (B, the atoms of the table that come from earlier
   terms of a session, 0 as there are no sessions yet; V, the number of
   variables; H, an upper bound of the heap cells of the term), then
   the term:

     'A' n bytes        a new atom, the next number of the table
     'a' k              the atom number k of the table
     ']'                []
     'S' a name args    a structure of arity a (name: 'A' or 'a')
     '[' head tail      a list cell
     '"' n bytes tail   list elements, the UTF-8 of their codes (see
                        FW_IN_STRING)
     'i' v              a small integer
     'I' n text         a big integer (decimal)
     'F' n text         a float (decimal)
     '_' k              the variable number k (as they first appear)

   Every integer of the format is a variable-length signed integer: a
   first byte with the sign, a continuation bit and 6 bits, then a
   continuation bit and 7 bits per byte, low bits first (as in the ql
   files of the bytecode).  The reader reserves H cells at once and
   fails if the term needs more.

   Version 'C' is still read: NUL-terminated names and numbers, a
   string record a byte per code 1..255, the arity a byte, no header
   (at most FASTRW_MAX_VARS variables). */
#define FASTRW_VERSION  'D'
#define FASTRW_VERSION_C 'C'
#define FASTRW_MAX_VARS 1024 /* (version 'C') */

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
    if (StreamHasPending(s)) CFUN__PROCEED(StreamPopPending(s));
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
static CFUN__PROTO(fast_read_d, int, fr_src_t *src, tagged_t *out);

/* OPA */
CBOOL__PROTO(prolog_fast_read_in_c) {
  ERR__FUNCTOR("fastrw:fast_read", 1);
  int i,st,lastvar = 0;
  tagged_t term, vars[FASTRW_MAX_VARS];
  fr_src_t src;

  /* MCL, JC: Changed getc() to readbyte() because of wrong assumptions when
     using sockets (i.e., streamfile = NULL.  */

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
    st = CFUN__EVAL(fast_read_d, &src, &term);
  } else if (i == FASTRW_VERSION_C) {
    TEST_HEAP_OVERFLOW(G->heap_top, SPACE_FACTOR*kCells*sizeof(tagged_t)+CONTPAD, 1);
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

/* The reader of version 'D' (see FASTRW_VERSION).  The names, string
   records and numbers are read into buf, never into Atom_Buffer: its
   growth moves the heap margins (UpdateHeapMargins()), and then a
   number could make the heap grow (and the GC run) while the term is
   being built.  The term is built in the H cells reserved before it
   (fails past limit), so that the GC never runs during it. */

typedef struct {
  fr_src_t *src;
  tagged_t *limit; /* the end of the cells reserved for the term */
  tagged_t *vars; /* the variables (numbered as they first appear) */
  intmach_t nvars, lastvar;
  tagged_t *atoms; /* the atom table */
  intmach_t natoms, atoms_size;
  char *buf; /* the last bytes read, with a NUL after them */
  intmach_t buf_size;
} fr_d_t;

/* The cells that the number text of N bytes may take (a blob, with
   room to spare: 9 digits are less than 30 bits); also counted by
   the writer, from the same text */
#define FR_TEXT_CELLS(N) (4 + (N)/9)
/* The cells of a small integer that is not small in the reader (a
   bignum of one word) */
#define FR_INT_CELLS 4
/* (a small integer in every reader: those of 32-bit builds have 26
   bits; the writer counts FR_INT_CELLS for any other) */
#define FR_SMALL_EVERYWHERE(I) ((I) >= -((intmach_t)1 << 25) && (I) < ((intmach_t)1 << 25))

/* (fails if the term needs more than the cells reserved for it) */
#define FR_ALLOC(D, N) ({ \
  if ((N) < 0 || (N) > (D)->limit - G->heap_top) CFUN__PROCEED(FR_FAIL); \
})

#define FR_D_CALL(EXPR) ({ \
  int st_ = (EXPR); \
  if (st_ != FR_OK) CFUN__PROCEED(st_); \
})

/* An integer of the format (see FASTRW_VERSION) */
static CFUN__PROTO(fr_int, int, fr_d_t *d, intmach_t *out) {
  fr_src_t *src = d->src;
  int j, k;
  uintmach_t u, s;
  FR_READ(j);
  s = j & 0x80;
  u = j & 0x3f;
  if (j & 0x40) {
    k = 6;
    FR_READ(j);
    while (j & 0x80) {
      if (k >= 8*(int)sizeof(uintmach_t)) CFUN__PROCEED(FR_FAIL);
      u |= (uintmach_t)(j & 0x7f) << k;
      k += 7;
      FR_READ(j);
    }
    if (k >= 8*(int)sizeof(uintmach_t)) CFUN__PROCEED(FR_FAIL);
    u |= (uintmach_t)j << k;
  }
  *out = s ? -(intmach_t)u : (intmach_t)u;
  CFUN__PROCEED(FR_OK);
}

/* The next N bytes, in d->buf */
static CFUN__PROTO(fr_bytes, int, fr_d_t *d, intmach_t n) {
  fr_src_t *src = d->src;
  intmach_t i;
  int j;
  if (n < 0 || n > (intmach_t)1 << 30) CFUN__PROCEED(FR_FAIL);
  if (n + 1 > d->buf_size) {
    intmach_t size = d->buf_size;
    while (n + 1 > size) size *= 2;
    d->buf = checkrealloc_ARRAY(char, d->buf_size, size, d->buf);
    d->buf_size = size;
  }
  for (i = 0; i < n; i++) {
    FR_READ(j);
    d->buf[i] = j;
  }
  d->buf[n] = 0;
  CFUN__PROCEED(FR_OK);
}

/* The atom that starts with Tag ('A' or 'a') */
static CFUN__PROTO(fr_atom, int, fr_d_t *d, int tag, tagged_t *out) {
  intmach_t n;
  FR_D_CALL(CFUN__EVAL(fr_int, d, &n));
  if (tag == 'a') {
    if (n < 0 || n >= d->natoms) CFUN__PROCEED(FR_FAIL);
    *out = d->atoms[n];
    CFUN__PROCEED(FR_OK);
  }
  FR_D_CALL(CFUN__EVAL(fr_bytes, d, n));
  if (d->natoms == d->atoms_size) {
    intmach_t size = 2*d->atoms_size;
    d->atoms = checkrealloc_ARRAY(tagged_t, d->atoms_size, size, d->atoms);
    d->atoms_size = size;
  }
  *out = d->atoms[d->natoms++] = GET_ATOM_L(d->buf, n);
  CFUN__PROCEED(FR_OK);
}

/* The term at *out (loops on the tail of lists and the last argument
   of structures) */
static CFUN__PROTO(fr_term, int, fr_d_t *d, tagged_t *out) {
  fr_src_t *src = d->src;
  int k;
  intmach_t n, i;
  tagged_t *h;
  for (;;) {
    FR_READ(k);
    switch (k) {
    case ']':
      *out = atom_nil;
      CFUN__PROCEED(FR_OK);
    case 'A':
    case 'a':
      CFUN__LASTCALL(fr_atom, d, k, out);
    case '[':
      FR_ALLOC(d, 2);
      h = G->heap_top;
      G->heap_top += 2;
      *out = Tagp(LST,h);
      FR_D_CALL(CFUN__EVAL(fr_term, d, h));
      out = h+1;
      continue;
    case '"':
      FR_D_CALL(CFUN__EVAL(fr_int, d, &n));
      FR_D_CALL(CFUN__EVAL(fr_bytes, d, n));
      if (n == 0) continue;
      FR_ALLOC(d, 2*utf8_rune_count(d->buf, n));
      *out = CFUN__EVAL(utf8_to_list, d->buf, n);
      out = G->heap_top - 1; /* (the cdr of the last cell) */
      continue;
    case 'S':
      FR_D_CALL(CFUN__EVAL(fr_int, d, &n));
      if (n < 1 || n >= MAXARITY1) CFUN__PROCEED(FR_FAIL);
      FR_READ(k);
      if (k != 'A' && k != 'a') CFUN__PROCEED(FR_FAIL);
      {
        tagged_t name;
        FR_D_CALL(CFUN__EVAL(fr_atom, d, k, &name));
        FR_ALLOC(d, 1+n);
        h = G->heap_top;
        G->heap_top += 1+n;
        *h = SetArity(name, n);
        *out = Tagp(STR,h);
      }
      for (i = 1; i < n; i++) {
        FR_D_CALL(CFUN__EVAL(fr_term, d, h+i));
      }
      out = h+n;
      continue;
    case 'i':
      FR_D_CALL(CFUN__EVAL(fr_int, d, &n));
      if (!FR_SMALL_EVERYWHERE(n)) FR_ALLOC(d, FR_INT_CELLS);
      *out = IntmachToTagged(n);
      CFUN__PROCEED(FR_OK);
    case 'I':
    case 'F':
      FR_D_CALL(CFUN__EVAL(fr_int, d, &n));
      FR_D_CALL(CFUN__EVAL(fr_bytes, d, n));
      FR_ALLOC(d, FR_TEXT_CELLS(n));
      if (!CBOOL__SUCCEED(string_to_number, d->buf, 10, TRUE, out, 1)) CFUN__PROCEED(FR_FAIL);
      CFUN__PROCEED(FR_OK);
    case '_':
      FR_D_CALL(CFUN__EVAL(fr_int, d, &n));
      if (n >= 0 && n < d->lastvar) {
        *out = d->vars[n];
      } else if (n == d->lastvar && n < d->nvars) {
        FR_ALLOC(d, 1);
        h = G->heap_top++;
        *out = d->vars[d->lastvar++] = *h = Tagp(HVA,h);
      } else {
        CFUN__PROCEED(FR_FAIL);
      }
      CFUN__PROCEED(FR_OK);
    default:
      CFUN__PROCEED(FR_FAIL);
    }
  }
}

/* A term of version 'D', after its version byte */
static CFUN__PROTO(fast_read_d, int, fr_src_t *src, tagged_t *out) {
  fr_d_t d;
  intmach_t b, v, h;
  int st;
  d.src = src;
  d.vars = NULL; d.nvars = 0; d.lastvar = 0;
  d.natoms = 0;
  d.atoms_size = 64; /* (never 0: checkrealloc() needs a block) */
  d.atoms = checkalloc_ARRAY(tagged_t, d.atoms_size);
  d.buf_size = 256;
  d.buf = checkalloc_ARRAY(char, d.buf_size);
  if ((st = CFUN__EVAL(fr_int, &d, &b)) != FR_OK ||
      (st = CFUN__EVAL(fr_int, &d, &v)) != FR_OK ||
      (st = CFUN__EVAL(fr_int, &d, &h)) != FR_OK) goto end;
  /* (h bounded so that the heap request below, doubled by
     TEST_HEAP_OVERFLOW, fits in an intmach_t on 32-bit too) */
  if (b != 0 || v < 0 || h < v || (int64_t)h > ((int64_t)1 << 40) ||
      h > (INTMACH_MAX/2 - (intmach_t)(CONTPAD)) / (intmach_t)sizeof(tagged_t)) { /* (no sessions yet) */
    st = FR_FAIL;
    goto end;
  }
  TEST_HEAP_OVERFLOW(G->heap_top, h*sizeof(tagged_t)+CONTPAD, 1);
  d.limit = G->heap_top + h;
  d.nvars = v;
  if (v > 0) d.vars = checkalloc_ARRAY(tagged_t, v);
  st = CFUN__EVAL(fr_term, &d, out);
 end:
  checkdealloc_ARRAY(char, d.buf_size, d.buf);
  if (d.vars != NULL) checkdealloc_ARRAY(tagged_t, d.nvars, d.vars);
  checkdealloc_ARRAY(tagged_t, d.atoms_size, d.atoms);
  CFUN__PROCEED(st);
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

static inline CVOID__PROTO(fw_bytes, fw_sink_t *o, const char *s, intmach_t n) {
  for (intmach_t i = 0; i < n; i++) {
    CVOID__CALL(fw_byte, o, s[i]);
  }
}

/* An integer of the format (see FASTRW_VERSION) */
static CVOID__PROTO(fw_int, fw_sink_t *o, intmach_t i) {
  uintmach_t u;
  int s;
  if (i < 0) { u = -(uintmach_t)i; s = 0x80; } else { u = i; s = 0; }
  if (u < 0x40) {
    CVOID__CALL(fw_byte, o, s | u);
    return;
  }
  CVOID__CALL(fw_byte, o, s | 0x40 | (u & 0x3f));
  u >>= 6;
  while (u >= 0x80) {
    CVOID__CALL(fw_byte, o, 0x80 | (u & 0x7f));
    u >>= 7;
  }
  CVOID__CALL(fw_byte, o, u);
}

/* A table from tagged words (atoms, variables) to their numbers, by
   open addressing (0 is no key) */
typedef struct {
  tagged_t *keys;
  intmach_t *vals;
  intmach_t size; /* (a power of 2) */
  intmach_t count;
} fw_table_t;

static void fw_table_init(fw_table_t *t) {
  t->size = 64;
  t->count = 0;
  t->keys = checkalloc_ARRAY(tagged_t, t->size);
  t->vals = checkalloc_ARRAY(intmach_t, t->size);
  memset(t->keys, 0, t->size * sizeof(tagged_t));
}

static void fw_table_free(fw_table_t *t) {
  checkdealloc_ARRAY(tagged_t, t->size, t->keys);
  checkdealloc_ARRAY(intmach_t, t->size, t->vals);
}

static inline intmach_t fw_table_slot(fw_table_t *t, tagged_t k) {
  intmach_t i = (intmach_t)(((uint64_t)k * UINT64_C(0x9E3779B97F4A7C15)) >> 32) & (t->size - 1);
  while (t->keys[i] != 0 && t->keys[i] != k) i = (i + 1) & (t->size - 1);
  return i;
}

/* The number of K, or -1 */
static intmach_t fw_table_get(fw_table_t *t, tagged_t k) {
  intmach_t i = fw_table_slot(t, k);
  return (t->keys[i] == 0 ? -1 : t->vals[i]);
}

/* K gets the next number (pre: K is not in the table) */
static intmach_t fw_table_add(fw_table_t *t, tagged_t k) {
  if (2*(t->count + 1) > t->size) {
    fw_table_t t1;
    t1.size = 2*t->size;
    t1.count = t->count;
    t1.keys = checkalloc_ARRAY(tagged_t, t1.size);
    t1.vals = checkalloc_ARRAY(intmach_t, t1.size);
    memset(t1.keys, 0, t1.size * sizeof(tagged_t));
    for (intmach_t j = 0; j < t->size; j++) {
      if (t->keys[j] != 0) {
        intmach_t i = fw_table_slot(&t1, t->keys[j]);
        t1.keys[i] = t->keys[j];
        t1.vals[i] = t->vals[j];
      }
    }
    fw_table_free(t);
    *t = t1;
  }
  intmach_t i = fw_table_slot(t, k);
  t->keys[i] = k;
  return t->vals[i] = t->count++;
}

/* The code B goes in a string record: a run of list elements, written
   as the UTF-8 of their codes.  A surrogate does not: an escaped byte
   (RUNE_BYTE_ESCAPE+B, written as the byte B) would form a character
   with its neighbours when read */
#define FW_IN_STRING(B) ((B) >= 0 && (B) <= 0x10FFFF && !((B) >= 0xD800 && (B) <= 0xDFFF))
#define FW_IS_STRING_CODE(T) (TaggedIsSmall((T)) && FW_IN_STRING(GetSmall((T))))

typedef struct {
  fw_sink_t *o;
  fw_table_t atoms;
  fw_table_t vars;
  intmach_t cells; /* the heap cells of the term, for the reader */
} fw_d_t;

/* (the text of a number that is not small, in Atom_Buffer, and its
   length) */
static CFUN__PROTO(fw_number_text, intmach_t, tagged_t t) {
  CVOID__CALL(number_to_string, t, 10);
  CFUN__PROCEED(strlen(Atom_Buffer));
}

/* Count the cells of the term and number its variables (in the order
   in which fw_term/2 writes them) */
static CVOID__PROTO(fw_count, fw_d_t *d, tagged_t in) {
  tagged_t t;
  intmach_t i, a;
  for (;;) {
    switch (TagOf(in)) {
    case LST:
      d->cells += 2;
      DerefCar(t,in);
      CVOID__CALL(fw_count, d, t);
      DerefCdr(in,in);
      continue;
#if !defined(OPTIM_COMP)
    case UBV:
#endif
    case SVA:
    case HVA:
    case CVA:
      if (fw_table_get(&d->vars, in) < 0) {
        fw_table_add(&d->vars, in);
        d->cells += 1;
      }
      return;
    case STR:
      if (!STRIsLarge(in)) {
        a = Arity(TaggedToHeadfunctor(in));
        d->cells += 1 + a;
        for (i = 1; i < a; i++) {
          DerefArg(t,in,i);
          CVOID__CALL(fw_count, d, t);
        }
        DerefArg(in,in,a);
        continue;
      }
      d->cells += FR_TEXT_CELLS(CFUN__EVAL(fw_number_text, in));
      return;
    case NUM:
      if (!FR_SMALL_EVERYWHERE(GetSmall(in))) d->cells += FR_INT_CELLS;
      return;
    default: /* ATM */
      return;
    }
  }
}

static CVOID__PROTO(fw_atom, fw_d_t *d, tagged_t atom) {
  intmach_t k = fw_table_get(&d->atoms, atom);
  if (k >= 0) {
    CVOID__CALL(fw_byte, d->o, 'a');
    CVOID__CALL(fw_int, d->o, k);
  } else {
    fw_table_add(&d->atoms, atom);
    CVOID__CALL(fw_byte, d->o, 'A');
    CVOID__CALL(fw_int, d->o, GetAtomLen(atom));
    CVOID__CALL(fw_bytes, d->o, GetString(atom), GetAtomLen(atom));
  }
}

/* Write the term (loops on the tail of lists and the last argument of
   structures) */
static CVOID__PROTO(fw_term, fw_d_t *d, tagged_t in) {
  fw_sink_t *o = d->o;
  tagged_t t, l;
  intmach_t i, a, n;
  unsigned char buf[4];
  for (;;) {
    switch (TagOf(in)) {
    case LST:
      DerefCar(t,in);
      if (FW_IS_STRING_CODE(t)) { /* a string record */
        n = 0;
        for (l = in; TagOf(l) == LST; ) {
          DerefCar(t,l);
          if (!FW_IS_STRING_CODE(t)) break;
          n += rune_utf8_encode((c_rune_t)GetSmall(t), buf);
          DerefCdr(l,l);
        }
        CVOID__CALL(fw_byte, o, '"');
        CVOID__CALL(fw_int, o, n);
        while (in != l) {
          DerefCar(t,in);
          CVOID__CALL(fw_bytes, o, (char *)buf, rune_utf8_encode((c_rune_t)GetSmall(t), buf));
          DerefCdr(in,in);
        }
        continue;
      }
      CVOID__CALL(fw_byte, o, '[');
      CVOID__CALL(fw_term, d, t);
      DerefCdr(in,in);
      continue;
#if !defined(OPTIM_COMP)
    case UBV:
#endif
    case SVA:
    case HVA:
    case CVA:
      CVOID__CALL(fw_byte, o, '_');
      CVOID__CALL(fw_int, o, fw_table_get(&d->vars, in));
      return;
    case STR:
      if (!STRIsLarge(in)) {
        a = Arity(TaggedToHeadfunctor(in));
        CVOID__CALL(fw_byte, o, 'S');
        CVOID__CALL(fw_int, o, a);
        CVOID__CALL(fw_atom, d, FUNCTOR_NAME(TaggedToHeadfunctor(in)));
        for (i = 1; i < a; i++) {
          DerefArg(t,in,i);
          CVOID__CALL(fw_term, d, t);
        }
        DerefArg(in,in,a);
        continue;
      }
      n = CFUN__EVAL(fw_number_text, in);
      CVOID__CALL(fw_byte, o, IsFloat(in) ? 'F' : 'I');
      CVOID__CALL(fw_int, o, n);
      CVOID__CALL(fw_bytes, o, Atom_Buffer, n);
      return;
    case NUM:
      CVOID__CALL(fw_byte, o, 'i');
      CVOID__CALL(fw_int, o, GetSmall(in));
      return;
    default: /* ATM */
      if (in == atom_nil) {
        CVOID__CALL(fw_byte, o, ']');
      } else {
        CVOID__CALL(fw_atom, d, in);
      }
      return;
    }
  }
}

/* Write the term T in version 'D' (with no session: B is 0) */
static CVOID__PROTO(fast_write_d, fw_sink_t *o, tagged_t t) {
  fw_d_t d;
  d.o = o;
  d.cells = 0;
  fw_table_init(&d.atoms);
  fw_table_init(&d.vars);
  CVOID__CALL(fw_count, &d, t);
  CVOID__CALL(fw_byte, o, FASTRW_VERSION);
  CVOID__CALL(fw_int, o, 0);
  CVOID__CALL(fw_int, o, d.vars.count);
  CVOID__CALL(fw_int, o, d.cells);
  CVOID__CALL(fw_term, &d, t);
  fw_table_free(&d.atoms);
  fw_table_free(&d.vars);
}

/* OPA */
CBOOL__PROTO(prolog_fast_write_in_c) {
  fw_sink_t o = { Output_Stream_Ptr, NULL };
  DEREF(X(0),X(0));
  CVOID__CALL(fast_write_d, &o, X(0));
  CBOOL__PROCEED;
}

/* internals:'$fast_write_hash'(Term, Hash): Hash is the 64-bit FNV-1a
   hash of the bytes that fast_write/1 writes for Term, an atom of 16
   hex digits (to tell when an interface changed, see c_itf) */
CBOOL__PROTO(prolog_fast_write_hash) {
  uint64_t h = UINT64_C(0xcbf29ce484222325); /* FNV-1a offset basis */
  fw_sink_t o = { NULL, &h };
  DEREF(X(0),X(0));
  CVOID__CALL(fast_write_d, &o, X(0));
  char hex[17];
  snprintf(hex, sizeof(hex), "%016" PRIx64, h);
  CBOOL__LASTUNIFY(GET_ATOM(hex), X(1));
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
    CBOOL__LASTTEST(StreamHasPending(s) || pipe_has_input(s));
  }
  /* A socket has no FILE *; its descriptor is in label. */
  int fd = StreamIsSocket(s) ? TaggedToIntmach(s->label)
                             : fileno(StreamFile(s));

  if (StreamHasPending(s)) { /* bytes given back, or the end */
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
#define DISPLAY_STRING__PUT(R) { \
  buffer_n += rune_utf8_encode((R), buffer + buffer_n); \
  if (buffer_n > DISPLAY_STRING__BUFFER_SIZE - 4) DISPLAY_STRING__FLUSH; \
}
/* Fast string write (in UTF-8; fails on a code that is not a
   character) */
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
    if (!isValidRune(i)) goto error;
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

#define BUFF_SIZE         2048

/* See format.pl documentation, using the underlying C printf
   implementation is the expected behavior.  The text is written in a
   buffer of BUFF_SIZE, or of its length if longer (e.g., many digits
   after the point). */
CBOOL__PROTO(prolog_format_print_float) {
  int precision;
  char fmtstr[16];
  char b[BUFF_SIZE];
  char format_ch;
  flt64_t f;
  int len;

  DEREF(X(0),X(0));
  format_ch = TaggedToIntmach(X(0));
  DEREF(X(1),X(1));
  DEREF(X(2),X(2));
  precision = TaggedToIntmach(X(2));

  f = TaggedToFloat(X(1));

  if (precision<0) {
    precision = 6; /* default printf precision */
  }

  /* Assume format_ch in {'e','E','f','g','G'} */
  snprintf(fmtstr, 16, "%%.%d%c", precision, format_ch);
  len = snprintf(b, BUFF_SIZE, fmtstr, f);
  if (len < BUFF_SIZE) {
    CVOID__CALL(print_string, Output_Stream_Ptr, b);
  } else {
    char *p = checkalloc_ARRAY(char, len+1);
    snprintf(p, len+1, fmtstr, f);
    CVOID__CALL(print_string, Output_Stream_Ptr, p);
    checkdealloc_ARRAY(char, len+1, p);
  }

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
