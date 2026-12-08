/*
 *  stream_basic.h
 *
 *  Stream handling primitives (see engine(stream_basic)).
 *
 *  See Copyright Notice in ciaoengine.pl
 */

#ifndef _CIAO_STREAM_BASIC_H
#define _CIAO_STREAM_BASIC_H

#include <stdio.h>

extern bool_t interactive_flag_bool;

#if defined(OPTIM_COMP)
#define TaggedToStream(X) TermToPointer(stream_node_t, X)
#endif

/* Streams pointing to "user" -- should be shared */
extern stream_node_t *stream_user_input; /* Shared */
extern stream_node_t *stream_user_output; /* Shared */
extern stream_node_t *stream_user_error; /* Shared */

/* root of the stream pointers -- shared */
extern LOCK stream_list_l;
extern stream_node_t *root_stream_ptr; /* Shared & locked */

/* (initialization) */
void init_streams(void);

/* eof_action/1 of a stream (its eof_action field) */
/* The type of a stream: text that also allows byte I/O (the default:
   no type option), text, or binary (type(text) and type(binary): ISO,
   the other kind of I/O is an error) */
#define STREAM_TYPE_TEXT_BYTES 0
#define STREAM_TYPE_TEXT 1
#define STREAM_TYPE_BINARY 2

#define EOF_ACTION_ERROR 0
#define EOF_ACTION_EOF_CODE 1
#define EOF_ACTION_RESET 2

/* The stream with alias 'atom' (an alias(A) option of open/4), or NULL */
stream_node_t *alias_to_stream(tagged_t atom);

/* ------------------------------------------------------------------------- */
/* Stream kinds.

   A stream_node_t is one of three kinds -- a stdio file, a socket, or
   an in-memory byte buffer -- and every operation that differs between
   them dispatches through this table.

   The table works at the byte level, exactly where files sit, so the
   rune/line/column bookkeeping in io_basic.c stays shared and
   multibyte composition (readrune_mb) keeps working over any kind of
   stream.  The operations that can raise an exception take the worker
   and are declared with the calling-protocol macros. */

struct stream_ops_ {
  /* Read one byte: 0..255, -1 at end of stream, or BYTE_PIPE_WAIT if
     a memory pipe has no data yet. */
  CFUN__PROTO((*getbyte), int, stream_node_t *s);
  /* Write one byte. */
  CVOID__PROTO((*putbyte), stream_node_t *s, int ch);
  /* Write n bytes. */
  CVOID__PROTO((*putbytes), stream_node_t *s, const char *p, size_t n);
  /* TRUE when a previous read has already hit end of stream. */
  bool_t (*at_eof)(stream_node_t *s);
  void (*clear_err)(stream_node_t *s);
  /* 0 on success, as fflush(). */
  int (*flush)(stream_node_t *s);
  void (*close)(stream_node_t *s);
  /* Current byte offset, or -1 when the kind cannot report one. */
  long (*tell)(stream_node_t *s);
  /* NULL when the kind is not repositionable. */
  int (*seek)(stream_node_t *s, long off, int whence);
};

extern const stream_ops_t file_stream_ops;
extern const stream_ops_t socket_stream_ops;
extern const stream_ops_t mem_stream_ops;
extern const stream_ops_t pipe_stream_ops;

#define StreamIsFile(S)   ((S)->ops == &file_stream_ops)
#define StreamIsSocket(S) ((S)->ops == &socket_stream_ops)
#define StreamIsMem(S)    ((S)->ops == &mem_stream_ops)
#define StreamIsPipe(S)   ((S)->ops == &pipe_stream_ops)

/* A read from a memory pipe with no data and a writer end open */
#define BYTE_PIPE_WAIT (-4)

/* A read from the memory pipe 's' does not wait: it has data, a
   one-shot end of file, or no writer end open */
static inline bool_t pipe_has_input(stream_node_t *s) {
  membuf_t *b = StreamMembuf(s);
  return StreamMempos(s) < b->len || b->eof_mark || b->writers == 0;
}

/* ------------------------------------------------------------------------- */
/* Bytes given back to a stream (pending in stream_node_t): a stack of
   up to 4 bytes, the next one in the low byte, then the end of the
   stream if it was peeked.  A peek gives back what it read, and so
   does a read of a character that took bytes after it (the end of an
   invalid sequence, see rune_utf8_decode()) or that waits for the rest
   of it (a memory pipe).  Bytes are given back in the reverse order
   of reading; the end of the stream only when there are none. */

#define StreamHasPending(S) ((S)->pending_len > 0 || (S)->pending_eof)

/* Give back B (a byte, or -1 for the end of the stream) */
#define StreamPushBack(S, B) do { \
  int b_ = (B); \
  if (b_ < 0) { \
    (S)->pending_eof = TRUE; \
  } else { \
    if ((S)->pending_len == 4) SERIOUS_FAULT("stream pushback overflow"); \
    (S)->pending = ((S)->pending << 8) | (uintmach_t)b_; \
    (S)->pending_len++; \
  } \
} while (0)

/* Give back BUF[I..N-1] (bytes read in that order) */
#define StreamPushBackBytes(S, BUF, I, N) do { \
  for (int k_ = (N) - 1; k_ >= (I); k_--) StreamPushBack((S), (BUF)[k_]); \
} while (0)

/* Take the next byte given back (StreamHasPending(S) must hold): a
   byte, or -1 for the end of the stream */
#define StreamPopPending(S) ({ \
  int b_; \
  if ((S)->pending_len > 0) { \
    b_ = (int)((S)->pending & 0xFF); \
    (S)->pending >>= 8; \
    (S)->pending_len--; \
  } else { \
    (S)->pending_eof = FALSE; \
    b_ = -1; \
  } \
  b_; \
})

#define StreamClearPending(S) do { \
  (S)->pending = 0; (S)->pending_len = 0; (S)->pending_eof = FALSE; \
} while (0)

/* ------------------------------------------------------------------------- */
/* Memory buffers (see membuf_t in eng.h) */

membuf_t *membuf_new(void);
membuf_t *membuf_use(membuf_t *b); /* take a reference */
void membuf_release(membuf_t *b); /* drop a reference; frees at zero */
bool_t membuf_append(membuf_t *b, const char *p, size_t n);

/* ------------------------------------------------------------------------- */
/* operations on streams */

stream_node_t *new_stream(tagged_t name, char *mode, FILE *file);
/* Set the fields common to every stream kind (for the constructors of
   other kinds, e.g., sockets) */
void init_stream_common(stream_node_t *s, tagged_t streamname,
                        char streammode, const stream_ops_t *ops);
/* A stream over 'b' in mode 'r' or 'w'; takes its own reference. */
stream_node_t *new_membuf_stream(membuf_t *b, char mode);
/* The reader ('r') or a writer ('w') end of the memory pipe over 'b'
   (see pipe_stream_ops); takes its own reference. */
stream_node_t *new_pipe_stream(membuf_t *b, char mode);
/* Read the terminal from a memory pipe (see stream_basic.c) */
void tty_reset(void);

#if !defined(OPTIM_COMP)
/* Copy the list of bytes 'l' into the answer of the goal 'ctx' (FALSE
   if it is not one) */
bool_t eng_answer_set(goal_descriptor_t *ctx, tagged_t l);
#endif
stream_node_t *stream_to_ptr(tagged_t t, int mode);
stream_node_t *stream_to_ptr_check(tagged_t t, int mode, int *errcode);

stream_node_t *insert_new_stream(stream_node_t *new_stream);
void update_stream(stream_node_t *s, FILE *file);

CFUN__PROTO(ptr_to_stream_noalias, tagged_t, stream_node_t *n);
CFUN__PROTO(ptr_to_stream, tagged_t, stream_node_t *n);

#endif /* _CIAO_STREAM_BASIC_H */
