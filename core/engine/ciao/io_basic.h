/*
 *  io_basic.h
 *
 *  Input/output predicates (see engine(io_basic)).
 *
 *  See Copyright Notice in ciaoengine.pl
 */

#ifndef _CIAO_IO_BASIC_H
#define _CIAO_IO_BASIC_H

#include <ciao/rune.h>

#include <errno.h>
#include <signal.h>
#include <stdio.h>

/* --------------------------------------------------------------------------- */

/* Deref (Term) and display */
#define DerefDisplayTerm(Term,Stream,Quoted) ({ \
  tagged_t t_ = (Term); \
  DEREF(t_, t_); \
  CVOID__CALL(display_term, t_, (Stream), (Quoted)); \
})
/* Note: term is expected to be dereferenced */
CVOID__PROTO(display_term, tagged_t term, stream_node_t *stream, bool_t quoted);

/* --------------------------------------------------------------------------- */

#define StreamPrintf(S, FMT, ...) ({ \
  char m_buf[2048]; \
  snprintf(m_buf, sizeof(m_buf), FMT, ## __VA_ARGS__); \
  CVOID__CALL(print_string, S, m_buf); \
})

CVOID__PROTO(print_string, stream_node_t *stream, char *p);
CVOID__PROTO(print_bytes, stream_node_t *stream, char *p, size_t size);

/* --------------------------------------------------------------------------- */

#define RUNE_EOF -1
#define RUNE_PAST_EOF -2
#define RUNE_VOID -100


/* --------------------------------------------------------------------------- */

/* A code that is a character: one that has an encoding (see
   rune_utf8_encode()) */
static inline bool_t isValidRune(c_rune_t r) {
  return r >= 0 && r <= 0x10FFFF &&
    (r < 0xD800 || r > 0xDFFF || rune_is_byte_escape(r));
}

/* Own version of getc() that normalizes EOF (<0) to -1 */
#if (EOF == -1)
static inline int c_getc(FILE *f) {
  return getc(f);
}
#else
static inline int c_getc(FILE *f) {
  int i = getc(f);
  return (i < 0 ? -1 : i);
}
#endif

/* TODO: throw better exception */
#define IO_ERROR(Message) ({ \
  perror((Message)); \
  UNLOCATED_EXCEPTION(ERR_resource_error(r_undefined)); \
})

/* A write (or flush) on the file F failed.  If F is the standard
   output or error (fd 1 or 2) and nothing reads it any more (EPIPE:
   SIGPIPE is ignored, see eng_interrupt.c), end the process as the
   default action of SIGPIPE does (exit status 128+13 in a shell), with
   no report (there is no one to report to): `prog | head` ends as for
   other commands.  On other files (e.g., pipes to processes) EPIPE
   stays an error.  (fileno() at error time: right even if the program
   moved fd 1 or 2) */
static inline void file_check_broken_std(FILE *f) {
#if !(defined(_WIN32) || defined(_WIN64)) /* (no SIGPIPE) */
  if (errno == EPIPE) {
    int fd = fileno(f);
    if (fd == 1 || fd == 2) {
      signal(SIGPIPE, SIG_DFL);
      raise(SIGPIPE);
    }
  }
#endif
}

/* A write on the file stream F failed (every write on a file stream
   reports its failure here) */
#define FILE_WRITE_ERROR(F, Message) ({ \
  file_check_broken_std((F)); \
  IO_ERROR(Message); \
})

/* Byte operations on a file stream.  The per-byte loops in io_basic.c
   call these directly, saving an indirect call per byte, and the
   file_stream_ops entries are wrappers around them, so both paths run
   the same code. */

static inline CFUN__PROTO(file_getbyte_, int, FILE *f) {
  int i = c_getc(f);
  if (i < 0 && ferror(f)) {
    IO_ERROR("getc() in file_getbyte()");
  }
  CFUN__PROCEED(i);
}

static inline CVOID__PROTO(file_putbyte_, FILE *f, int ch) {
  if (putc(ch, f) < 0) {
    FILE_WRITE_ERROR(f, "putc() in file_putbyte()");
  }
}

/* The builtins that may go on in Prolog before they end: the reads
   that may wait for the feeder of a memory pipe (see CheckWait() in
   io_basic.c), and the flush and the close of the writer end of one
   that has a drainer (see PipeDrain() in stream_basic.c).  CBOOL
   predicates in the engine, CINSNP in optim-comp. */
#if defined(OPTIM_COMP)
#define CWAIT__PROTO(Name, ...) CINSNP__PROTO(Name, ## __VA_ARGS__)
#define CWAIT__LASTCALL(Name, ...) CINSNP__LASTCALL(Name, ## __VA_ARGS__)
#define CWAIT__PROCEED CINSNP__PROCEED
#define CWAIT__FAIL CINSNP__FAIL
#define CWAIT__UNIFY(X, Y) do { \
  if (!CBOOL__SUCCEED(cunify, (X), (Y))) CINSNP__FAIL; \
} while (0)
#define CWAIT__LASTUNIFY(X, Y) do { \
  CWAIT__UNIFY((X), (Y)); \
  CINSNP__PROCEED; \
} while (0)
#else
#define CWAIT__PROTO(Name, ...) CBOOL__PROTO(Name, ## __VA_ARGS__)
#define CWAIT__LASTCALL(Name, ...) CBOOL__LASTCALL(Name, ## __VA_ARGS__)
#define CWAIT__PROCEED CBOOL__PROCEED
#define CWAIT__FAIL CBOOL__FAIL
#define CWAIT__UNIFY(X, Y) CBOOL__UNIFY((X), (Y))
#define CWAIT__LASTUNIFY(X, Y) CBOOL__LASTUNIFY((X), (Y))
#endif

void print_syserror(char *s); /* TODO: move somewhere else? */ 

#endif /* _CIAO_IO_BASIC_H */
