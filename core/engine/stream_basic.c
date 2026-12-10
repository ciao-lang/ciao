/*
 *  stream_basic.c
 *
 *  Stream handling primitives (see engine(stream_basic))
 *
 *  Copyright (C) 1996-2002 UPM-CLIP
 *  Copyright (C) 2002-2024 The Ciao Development Team
 */

/* TODO: distinguish stream interface from stream implementations (file, sockets, etc.) */

#if defined(_WIN32) || defined(_WIN64)
#include <winsock2.h>
#endif

#include <ciao/eng.h>
#include <ciao/eng_gc.h> /* ENSURE_HEAP_LST */
#include <ciao/io_basic.h>
#include <ciao/stream_basic.h>

#include <stdio.h>
#include <limits.h>
#include <string.h> /* memcpy */
#include <unistd.h>
#include <fcntl.h>
#include <sys/types.h>
#include <sys/stat.h>

#include <sys/param.h>
#include <errno.h>

#define ENG_NOFILES 20 /* TODO: make it larger? */

#if !defined(OPTIM_COMP)
#include <ciao/eng_registry.h> /* GET_ATOM */
#include <ciao/basiccontrol.h> /* CBOOL__EXECUTE, CBOOL__RETRY_AFTER */
#include <ciao/internals.h> /* insert_definition */
#include <ciao/eng_interrupt.h> /* control_c_normal */
#endif

/* ------------------------------------------------------------------------- */
/* The root stream pointer (all streams are liked) */

stream_node_t *root_stream_ptr; /* Shared and _locked_ */

/* The creation of new streams should be atomic. */
LOCK stream_list_l;

/* ------------------------------------------------------------------------- */
/* The table of stream aliases */

#if defined(OPTIM_COMP)
stream_node_t *stream_user_input; /* Shared */
stream_node_t *stream_user_output; /* Shared */
stream_node_t *stream_user_error; /* Shared */
#else
stream_node_t *stream_user_input  = NULL; /* Shared */
stream_node_t *stream_user_output = NULL; /* Shared */
stream_node_t *stream_user_error  = NULL; /* Shared */
#endif

/* --------------------------------------------------------------------------- */

#if !defined(OPTIM_COMP)
tagged_t atom_user_input; /* "user_input" */ 
tagged_t atom_user_output; /* "user_output" */
tagged_t atom_user_error; /* "user_error" */
#endif

/* The aliases given with alias(A) in open/4: A names at most one
   stream, a stream may have several (newest first) */

typedef struct stream_alias_ stream_alias_t;
struct stream_alias_ {
  tagged_t atom;
  stream_node_t *stream;
  stream_alias_t *next;
};

static stream_alias_t *stream_aliases = NULL; /* Shared and _locked_ (stream_list_l) */

/* The standard stream named 'atom' (user_input, user_output or
   user_error), or NULL */
static stream_node_t *std_alias_to_stream(tagged_t atom) {
  if (atom == atom_user_input) return stream_user_input;
  if (atom == atom_user_output) return stream_user_output;
  if (atom == atom_user_error) return stream_user_error;
  return NULL;
}

/* (with stream_list_l held) */
static stream_node_t *lookup_alias(tagged_t atom) {
  stream_alias_t *a;
  for (a = stream_aliases; a != NULL; a = a->next) {
    if (a->atom == atom) return a->stream;
  }
  return NULL;
}

stream_node_t *alias_to_stream(tagged_t atom) {
  stream_node_t *n = std_alias_to_stream(atom);
  if (n == NULL) {
    Wait_Acquire_lock(stream_list_l);
    n = lookup_alias(atom);
    Release_lock(stream_list_l);
  }
  return n;
}

static inline bool_t is_std_stream(stream_node_t *n) {
  return (n == stream_user_input ||
          n == stream_user_output ||
          n == stream_user_error);
}

/* (with stream_list_l held) */
static void remove_stream_aliases(stream_node_t *stream) {
  stream_alias_t **p = &stream_aliases;
  while (*p != NULL) {
    stream_alias_t *a = *p;
    if (a->stream == stream) {
      *p = a->next;
      checkdealloc_TYPE(stream_alias_t, a);
    } else {
      p = &a->next;
    }
  }
}

/* --------------------------------------------------------------------------- */
/* Initialize the streams library (only once) */

void init_streams(void) {
#if defined(USE_THREADS)
  Init_lock(stream_list_l);
#endif

  root_stream_ptr = checkalloc_TYPE(stream_node_t);
  root_stream_ptr->label=ERRORTAG;
  root_stream_ptr->streamname=ERRORTAG;
  /* The root is only a list sentinel and a counter sink for ttys; it
     is never read from or written to, but keep its fields defined. */
  root_stream_ptr->ops=NULL;
  memset(&root_stream_ptr->u, 0, sizeof(root_stream_ptr->u));
  root_stream_ptr->forward=root_stream_ptr;
  root_stream_ptr->backward=root_stream_ptr;
  root_stream_ptr->last_nl_pos = 0;               /* used for tty streams */
  root_stream_ptr->nl_count = 0;
  root_stream_ptr->rune_count = 0;

  stream_user_input = new_stream(ERRORTAG, "r", stdin);
  stream_user_output = new_stream(ERRORTAG, "a", stdout);
  stream_user_error = new_stream(ERRORTAG, "a", stderr);
  stream_user_input->eof_action = EOF_ACTION_RESET;
  stream_user_output->eof_action = EOF_ACTION_RESET;
  stream_user_error->eof_action = EOF_ACTION_RESET;
  /* The standard streams are text streams, as ISO says (byte
     input/output on them is enabled with set_stream(S, bytes(true))).
     Other streams made in C (pipes, sockets, memory buffers, '$open')
     also allow bytes. */
  stream_user_input->type = STREAM_TYPE_TEXT;
  stream_user_output->type = STREAM_TYPE_TEXT;
  stream_user_error->type = STREAM_TYPE_TEXT;

#if !defined(OPTIM_COMP)
  /* initialize the table of streams aliases */
  atom_user_input=GET_ATOM("user_input");
  atom_user_output=GET_ATOM("user_output");
  atom_user_error=GET_ATOM("user_error");
#endif
}

/* ------------------------------------------------------------------------- */
/* Memory buffers */

#define MEMBUF_INIT_CAP 256

membuf_t *membuf_new(void) {
  membuf_t *b = checkalloc_TYPE(membuf_t);
  b->data = NULL;
  b->len = 0;
  b->cap = 0;
  b->refs = 1;
  b->writers = 0;
  b->eof_mark = 0;
  b->feeder = (tagged_t)0;
  b->writer = NULL;
  b->drainer = (tagged_t)0;
  b->closing = FALSE;
  return b;
}

membuf_t *membuf_use(membuf_t *b) {
  b->refs++;
  return b;
}

void membuf_release(membuf_t *b) {
  if (b == NULL) return;
  b->refs--;
  if (b->refs > 0) return;
  if (b->data != NULL) checkdealloc_ARRAY(char, b->cap, b->data);
  checkdealloc_TYPE(membuf_t, b);
}

/* Make room for n more bytes past b->len. */
static bool_t membuf_reserve(membuf_t *b, size_t n) {
  size_t cap;
  if (n > ((size_t)-1) - b->len) return FALSE; /* would overflow */
  if (b->len + n <= b->cap) return TRUE;
  cap = (b->cap == 0) ? MEMBUF_INIT_CAP : b->cap;
  while (cap < b->len + n) {
    if (cap > (((size_t)-1) / 2)) return FALSE; /* would overflow */
    cap *= 2;
  }
  if (b->data == NULL) {
    b->data = checkalloc_ARRAY(char, cap);
  } else {
    b->data = checkrealloc_ARRAY(char, b->cap, cap, b->data);
  }
  b->cap = cap;
  return TRUE;
}

bool_t membuf_append(membuf_t *b, const char *p, size_t n) {
  if (n == 0) return TRUE;
  if (!membuf_reserve(b, n)) return FALSE;
  memcpy(b->data + b->len, p, n);
  b->len += n;
  return TRUE;
}

/* ------------------------------------------------------------------------- */
/* Stream kind: stdio files */

static CFUN__PROTO(file_getbyte, int, stream_node_t *s) {
  CFUN__LASTCALL(file_getbyte_, StreamFile(s));
}

static CVOID__PROTO(file_putbyte, stream_node_t *s, int ch) {
  CVOID__CALL(file_putbyte_, StreamFile(s), ch);
}

static CVOID__PROTO(file_putbytes, stream_node_t *s, const char *p, size_t n) {
  if (n > 0 && fwrite(p, n, 1, StreamFile(s)) != 1) {
    FILE_WRITE_ERROR(StreamFile(s), "fwrite() in file_putbytes()");
  }
}

static bool_t file_at_eof(stream_node_t *s) {
  return feof(StreamFile(s));
}

static void file_clear_err(stream_node_t *s) {
  clearerr(StreamFile(s));
}

/* (callers report other errors; see file_check_broken_std()) */
static int file_flush(stream_node_t *s) {
  int r = fflush(StreamFile(s));
  if (r != 0) file_check_broken_std(StreamFile(s));
  return r;
}

static void file_close(stream_node_t *s) {
  fclose(StreamFile(s)); /* releases file locks automatically */
  StreamFile(s) = NULL;
}

static long file_tell(stream_node_t *s) {
  return ftell(StreamFile(s));
}

static int file_seek(stream_node_t *s, long off, int whence) {
  return fseek(StreamFile(s), off, whence);
}

const stream_ops_t file_stream_ops = {
  file_getbyte, file_putbyte, file_putbytes,
  file_at_eof, file_clear_err, file_flush, file_close,
  file_tell, file_seek
};

/* ------------------------------------------------------------------------- */
/* Stream kind: sockets */

#if defined(_WIN32) || defined(_WIN64)
/* Winsock handles are independent of the CRT's file descriptors. */
#define socket_read(s, p, n) recv((SOCKET)GetSmall((s)->label), (p), (n), 0)
#define socket_write(s, p, n) send((SOCKET)GetSmall((s)->label), (p), (n), 0)
#define socket_close_handle(s) closesocket((SOCKET)GetSmall((s)->label))
#else
#define socket_read(s, p, n) read(GetSmall((s)->label), (p), (n))
#define socket_write(s, p, n) write(GetSmall((s)->label), (p), (n))
#define socket_close_handle(s) close(GetSmall((s)->label))
#endif

static CFUN__PROTO(socket_getbyte, int, stream_node_t *s) {
  char ch;
  switch (socket_read(s, &ch, 1)) {
  case 0:
    /* Sticky, like feof() on a file stream: the next read past this
       point is the one that reports past-end-of-stream. */
    s->eof_seen = TRUE;
    CFUN__PROCEED(-1);
  case 1: CFUN__PROCEED((unsigned char)ch);
  default: IO_ERROR("socket_getbyte()");
  }
  CFUN__PROCEED(-1); /* not reached */
}

static CVOID__PROTO(socket_putbyte, stream_node_t *s, int ch) {
  char p = (char)ch;
  if (socket_write(s, &p, 1) != 1) {
    IO_ERROR("socket_putbyte()");
  }
}

static CVOID__PROTO(socket_putbytes, stream_node_t *s,
                    const char *p, size_t n) {
  while (n > 0) {
    /* The Winsock length argument is an int and a send may be partial. */
    int chunk = n > INT_MAX ? INT_MAX : (int)n;
    ssize_t written = socket_write(s, p, chunk);
    if (written <= 0) {
      IO_ERROR("socket_putbytes()");
    }
    p += written;
    n -= written;
  }
}

/* Sockets have no feof(); socket_getbyte() sets eof_seen. */
static bool_t socket_at_eof(stream_node_t *s) {
  return s->eof_seen;
}

static void socket_clear_err(stream_node_t *s) {
  s->eof_seen = FALSE;
}

static int socket_flush(stream_node_t *s) {
  return 0; /* writes go straight to the descriptor */
}

static void socket_close(stream_node_t *s) {
  socket_close_handle(s); /* needs a lock here */
}

static long socket_tell(stream_node_t *s) {
  return -1;
}

const stream_ops_t socket_stream_ops = {
  socket_getbyte, socket_putbyte, socket_putbytes,
  socket_at_eof, socket_clear_err, socket_flush, socket_close,
  socket_tell, NULL /* not repositionable */
};

/* ------------------------------------------------------------------------- */
/* Stream kind: in-memory byte buffers

   Reads take bytes from the buffer at the cursor (StreamMempos);
   writes append to the buffer and leave the cursor at its end.
   Working at the byte level keeps this identical to a file as far as
   every layer above is concerned. */

static CFUN__PROTO(mem_getbyte, int, stream_node_t *s) {
  membuf_t *b = StreamMembuf(s);
  if (StreamMempos(s) >= b->len) {
    s->eof_seen = TRUE;
    CFUN__PROCEED(-1); /* EOF */
  }
  CFUN__PROCEED((int)(unsigned char)b->data[StreamMempos(s)++]);
}

static CVOID__PROTO(mem_putbyte, stream_node_t *s, int ch) {
  char c = (char)ch;
  if (!membuf_append(StreamMembuf(s), &c, 1)) {
    IO_ERROR("out of memory in mem_putbyte()");
  }
  StreamMempos(s) = StreamMembuf(s)->len;
}

static CVOID__PROTO(mem_putbytes, stream_node_t *s, const char *p, size_t n) {
  if (!membuf_append(StreamMembuf(s), p, n)) {
    IO_ERROR("out of memory in mem_putbytes()");
  }
  StreamMempos(s) = StreamMembuf(s)->len;
}

/* Like feof(): true only once a read has already hit the end, so that
   the first read at the end still yields EOF rather than PAST_EOF. */
static bool_t mem_at_eof(stream_node_t *s) {
  return s->eof_seen;
}

static void mem_clear_err(stream_node_t *s) {
  s->eof_seen = FALSE;
}

static int mem_flush(stream_node_t *s) {
  return 0; /* writes go straight into the buffer */
}

static void mem_close(stream_node_t *s) {
  membuf_release(StreamMembuf(s));
  StreamMembuf(s) = NULL;
}

static long mem_tell(stream_node_t *s) {
  return (long)StreamMempos(s);
}

static int mem_seek(stream_node_t *s, long off, int whence) {
  long base;
  switch (whence) {
  case SEEK_SET: base = 0; break;
  case SEEK_CUR: base = (long)StreamMempos(s); break;
  case SEEK_END: base = (long)StreamMembuf(s)->len; break;
  default: return -1;
  }
  if (base + off < 0 || (size_t)(base + off) > StreamMembuf(s)->len) return -1;
  StreamMempos(s) = (size_t)(base + off);
  s->eof_seen = FALSE;
  return 0;
}

const stream_ops_t mem_stream_ops = {
  mem_getbyte, mem_putbyte, mem_putbytes,
  mem_at_eof, mem_clear_err, mem_flush, mem_close,
  mem_tell, mem_seek
};

/* ------------------------------------------------------------------------- */
/* Stream kind: memory pipes

   A memory buffer with one reader end and writer ends, counted in its
   'writers'.  Bytes are read once, in order: at the end of the data a
   read gives BYTE_PIPE_WAIT while a writer end is open, and end of
   stream once all are closed.  A writer can also mark a one-shot end
   of file ('eof_mark', as ^D on a terminal): the next read at the end
   of the data gets end of file, and later ones wait again.  A pipe is
   not repositionable.

   The bytes already read are dropped when they are more than half of
   the buffer, by moving the rest to its start: fewer bytes are moved
   than were read since the last move (amortized O(1) per byte read),
   and the buffer holds at most about twice what is unread.  (A read
   that waits in the middle of a character gives its bytes back to the
   stream, see StreamPushBack(), not to the buffer.) */

static CFUN__PROTO(pipe_getbyte, int, stream_node_t *s) {
  membuf_t *b = StreamMembuf(s);
  size_t pos = StreamMempos(s);
  if (pos >= b->len) {
    if (b->eof_mark) {
      b->eof_mark = 0;
      CFUN__PROCEED(-1); /* EOF (not sticky) */
    }
    if (b->writers > 0) CFUN__PROCEED(BYTE_PIPE_WAIT);
    s->eof_seen = TRUE;
    CFUN__PROCEED(-1); /* EOF */
  }
  if (pos > b->len - pos) {
    memmove(b->data, b->data + pos, b->len - pos);
    b->len -= pos;
    pos = 0;
  }
  StreamMempos(s) = pos + 1;
  CFUN__PROCEED((int)(unsigned char)b->data[pos]);
}

static void pipe_close(stream_node_t *s) {
  if (s->streammode == 'w') {
    StreamMembuf(s)->writers--;
    if (StreamMembuf(s)->writer == s) StreamMembuf(s)->writer = NULL;
  }
  mem_close(s);
}

static long pipe_tell(stream_node_t *s) {
  return -1;
}

const stream_ops_t pipe_stream_ops = {
  pipe_getbyte, mem_putbyte, mem_putbytes,
  mem_at_eof, mem_clear_err, mem_flush, pipe_close,
  pipe_tell, NULL /* not repositionable */
};

/* The terminal of an engine whose host feeds its input (WebAssembly:
   it cannot block until the user types, the browser delivers input
   from its event loop, which does not run until the engine returns).
   user_input becomes the reader end of a memory pipe, whose feeder
   (set by a module of the engine's own, see set_pipe_feeder/2 and
   internals:init_eng_modules/0) gets the input from the host;
   the engine keeps a writer end, so that a read that finds no data
   waits for it (see tty_before_read() and CheckWait() in
   io_basic.c). */

/* Read the terminal from a memory pipe, discarding any previous input
   (the host calls it before a query that may read the terminal) */
/* (make user_input, in place, the reader end of a memory pipe, if it
   is not one: its aliases and the current input keep naming it) */
static void tty_as_pipe(void) {
  stream_node_t *s = stream_user_input;
  membuf_t *b;
  if (StreamIsPipe(s)) return;
  b = membuf_new();
  s->ops = &pipe_stream_ops;
  StreamMembuf(s) = b;
  StreamMempos(s) = 0;
  /* (a writer end never closed, see pipe_writer/2) */
  new_pipe_stream(b, 'w');
}

void tty_reset(void) {
  stream_node_t *s = stream_user_input;
  membuf_t *b;
  tty_as_pipe();
  b = StreamMembuf(s);
  b->len = 0;
  b->eof_mark = 0;
  StreamMempos(s) = 0;
  StreamClearPending(s);
  s->eof_seen = FALSE;
}

/* (the memory pipe whose reader end is X(0), or NULL after raising an
   error) */
#define PIPE_READER_CHECK(S, Mode) do { \
  int errcode_; \
  (S) = stream_to_ptr_check(X(0), (Mode), &errcode_); \
  if (!(S)) { \
    BUILTIN_ERROR(errcode_, X(0), 1); \
  } \
} while (0)

/* '$pipe_feeder_set'(+In, +Name): the feeder of the memory pipe whose
   reader end is In, Name a predicate of arity 2 (a module-qualified
   atom) */
CBOOL__PROTO(prolog_pipe_feeder_set) {
  ERR__FUNCTOR("stream_basic:set_pipe_feeder", 2);
  stream_node_t *s;
  PIPE_READER_CHECK(s, 'r');
  if (!StreamIsPipe(s)) {
    BUILTIN_ERROR(ERR_domain_error(stream), X(0), 1);
  }
  DEREF(X(1), X(1));
  if (!TaggedIsATM(X(1))) {
    BUILTIN_ERROR(ERR_type_error(atom), X(1), 2);
  }
  StreamMembuf(s)->feeder = X(1);
  CBOOL__PROCEED;
}

/* '$pipe_drainer_set'(+Out, +Name): the drainer of the memory pipe
   whose writer end is Out, Name a predicate of arity 2 (a
   module-qualified atom) */
CBOOL__PROTO(prolog_pipe_drainer_set) {
  ERR__FUNCTOR("stream_basic:set_pipe_drainer", 2);
  int errcode;
  stream_node_t *s = stream_to_ptr_check(X(0), 'w', &errcode);
  if (s == NULL) {
    BUILTIN_ERROR(errcode, X(0), 1);
  }
  if (!StreamIsPipe(s)) {
    BUILTIN_ERROR(ERR_domain_error(stream), X(0), 1);
  }
  DEREF(X(1), X(1));
  if (!TaggedIsATM(X(1))) {
    BUILTIN_ERROR(ERR_type_error(atom), X(1), 2);
  }
  StreamMembuf(s)->drainer = X(1);
  CBOOL__PROCEED;
}

/* '$pipe_drainer'(+Out, -Name): the drainer of Out (see
   '$pipe_drainer_set'/2), if Out is the writer end of a memory pipe that
   has one (fails otherwise) */
CBOOL__PROTO(prolog_pipe_drainer) {
  ERR__FUNCTOR("stream_basic:$pipe_drainer", 2);
  int errcode;
  stream_node_t *s = stream_to_ptr_check(X(0), 'w', &errcode);
  if (s == NULL || !StreamIsPipe(s) || StreamMembuf(s)->drainer == (tagged_t)0) CBOOL__FAIL;
  CBOOL__LASTUNIFY(StreamMembuf(s)->drainer, X(1));
}

/* The writer end s of a memory pipe has a drainer (see set_pipe_drainer/2) */
#define PipeDrained(s) \
  (StreamIsPipe(s) && (s)->streammode != 'r' && StreamMembuf(s)->drainer != (tagged_t)0)

/* The flush or close of Out, the writer end of a memory pipe that has
   a drainer, ends with the last call stream_basic:'$pipe_drain'(Out,
   Closed) (in a CWAIT__PROTO builtin) */
#if !defined(OPTIM_COMP)
static bcp_t pipe_drain_code = NULL;
#define PipeDrain(Out, Closed) do { \
  if (pipe_drain_code == NULL) \
    pipe_drain_code = lastcall_code(insert_definition(predicates_location, \
                                    GET_ATOM("stream_basic:$pipe_drain"), 2, TRUE)); \
  X(0) = (Out); \
  X(1) = (Closed); \
  CBOOL__EXECUTE(pipe_drain_code); \
} while (0)
#else
static definition_t *pipe_drain_def = NULL;
#define PipeDrain(Out, Closed) do { \
  if (pipe_drain_def == NULL) \
    pipe_drain_def = query_predicate("stream_basic:$pipe_drain", 2); \
  X(0) = (Out); \
  X(1) = (Closed); \
  return DEF_INSNP(pipe_drain_def); \
} while (0)
#endif

/* stream_basic:close/1, called again after the drainer (see
   prolog_close()), with X(0) as its argument */
#if !defined(OPTIM_COMP)
static definition_t *close_def = NULL;
#define CloseAfterDrain() do { \
  if (close_def == NULL) \
    close_def = insert_definition(predicates_location, \
                                  GET_ATOM("stream_basic:close"), 1, TRUE); \
  CVOID__CALL(retry_frame, close_def); \
} while (0)
#else
static definition_t *close_def = NULL;
#define CloseAfterDrain() do { \
  if (close_def == NULL) \
    close_def = query_predicate("stream_basic:close", 1); \
  SETUP_PENDING_CALL(close_def); \
} while (0)
#endif

/* '$pipe_feeder'(+In, -Name): the feeder of In (see
   '$pipe_feeder_set'/2), if In is the reader end of a memory pipe that
   has one (fails otherwise) */
CBOOL__PROTO(prolog_pipe_feeder) {
  ERR__FUNCTOR("stream_basic:$pipe_feeder", 2);
  stream_node_t *s;
  PIPE_READER_CHECK(s, 'r');
  if (!StreamIsPipe(s) || StreamMembuf(s)->feeder == (tagged_t)0) CBOOL__FAIL;
  CBOOL__LASTUNIFY(StreamMembuf(s)->feeder, X(1));
}

/* '$pipe_writer'(+In, -Out): the first writer end of the memory pipe
   whose reader end is In, if one is open (fails otherwise) */
CBOOL__PROTO(prolog_pipe_writer) {
  ERR__FUNCTOR("stream_basic:$pipe_writer", 2);
  stream_node_t *s;
  PIPE_READER_CHECK(s, 'r');
  if (!StreamIsPipe(s) || StreamMembuf(s)->writer == NULL) CBOOL__FAIL;
  CBOOL__LASTUNIFY(CFUN__EVAL(ptr_to_stream, StreamMembuf(s)->writer), X(1));
}

/* '$pipe_eof_mark'(+W): a one-shot end of file in the memory pipe of
   the writer end W (as ^D on a terminal, see pipe_stream_ops) */
CBOOL__PROTO(prolog_pipe_eof_mark) {
  ERR__FUNCTOR("internals:$pipe_eof_mark", 1);
  int errcode;
  stream_node_t *s = stream_to_ptr_check(X(0), 'w', &errcode);
  if (!s) {
    BUILTIN_ERROR(errcode, X(0), 1);
  }
  if (!StreamIsPipe(s)) {
    BUILTIN_ERROR(ERR_permission_error(output, stream), X(0), 1);
  }
  StreamMembuf(s)->eof_mark = 1;
  CBOOL__PROCEED;
}

/* --------------------------------------------------------------------------- */

/* Protect the creation of streams: several threads might want to create
   streams at once. */

stream_node_t *insert_new_stream(stream_node_t *new_stream) {
  Wait_Acquire_lock(stream_list_l);
  new_stream->forward = root_stream_ptr;
  new_stream->backward = root_stream_ptr->backward;
  root_stream_ptr->backward->forward = new_stream;
  root_stream_ptr->backward = new_stream;
  Release_lock(stream_list_l);
  return new_stream;
}

/* Fields common to every stream kind. */
void init_stream_common(stream_node_t *s,
                               tagged_t streamname,
                               char streammode,
                               const stream_ops_t *ops) {
  s->streamname = streamname;
  s->streammode = streammode;
  s->ops = ops;
  StreamClearPending(s);
  s->previous_rune = RUNE_VOID;
  s->eof_seen = FALSE;
  s->buffered = FALSE;
  s->type = STREAM_TYPE_TEXT_BYTES;
  s->eof_action = EOF_ACTION_ERROR;
  s->reposition = FALSE;
  /* The payload members overlap; the kind's constructor fills in the
     one it uses. */
  memset(&s->u, 0, sizeof(s->u));
}

stream_node_t *new_stream(tagged_t streamname,
                          char *streammode,
                          FILE *streamfile) {
  stream_node_t *s;

  s = checkalloc_TYPE(stream_node_t);
  init_stream_common(s, streamname, streammode[0], &file_stream_ops);
  update_stream(s,streamfile);

  return insert_new_stream(s);
}

/* A stream over the memory buffer 'b', in mode 'r' or 'w'.  The stream
   takes its own reference to 'b', released on close.

   The stream is created with ERRORTAG as its name, which is the
   engine's marker for a stream that current_stream/3 skips and that
   atom GC does not scan. */
static stream_node_t *new_membuf_stream_(membuf_t *b, char mode,
                                         const stream_ops_t *ops) {
  stream_node_t *s;

  s = checkalloc_TYPE(stream_node_t);
  init_stream_common(s, ERRORTAG, mode, ops);
  /* label is also the descriptor of a file or socket stream (see
     stream_code/2); a memory stream has none */
  s->label = MakeSmall(-1);
  s->isatty = FALSE;
  StreamMembuf(s) = membuf_use(b);
  /* A 'w' stream appends past whatever the buffer already holds. */
  StreamMempos(s) = (mode == 'r') ? 0 : b->len;
  s->last_nl_pos = 0;
  s->nl_count = 0;
  s->rune_count = 0;

  return insert_new_stream(s);
}

stream_node_t *new_membuf_stream(membuf_t *b, char mode) {
  return new_membuf_stream_(b, mode, &mem_stream_ops);
}

stream_node_t *new_pipe_stream(membuf_t *b, char mode) {
  stream_node_t *s;
  if (mode == 'w') b->writers++;
  s = new_membuf_stream_(b, mode, &pipe_stream_ops);
  if (mode == 'w' && b->writer == NULL) b->writer = s;
  return s;
}

/* fileno() is -1 for a FILE * with no descriptor, which is not a tty
   (and would otherwise pass the fd < 3 test). */
static int file_is_tty(FILE *file) {
  int fd = fileno(file);
  if (fd < 0) return FALSE;
  return (isatty(fd) || (interactive_flag_bool && fd < 3));
}

/* Output to a regular file is left in the stdio buffer until
   flush_output/1, close/1 or exit; the standard streams (fd < 3) are
   still flushed after each string (see print_string()) when
   redirected to a file, since other processes may be reading them. */
static int file_is_buffered(FILE *file) {
  struct stat st;
  int fd = fileno(file);
  return (fd >= 3 && fstat(fd, &st) == 0 && S_ISREG(st.st_mode));
}

void update_stream(stream_node_t *s, FILE *file) {
  s->label = MakeSmall(fileno(file));
  StreamFile(s) = file;
  s->buffered = file_is_buffered(file);
  if ((s->isatty = file_is_tty(file)))
    s = root_stream_ptr;
  s->last_nl_pos = 0;
  s->nl_count = 0;
  s->rune_count = 0; /* less than perfect */
}

/* ------------------------------------------------------------------------- */
/* Functions to check types */
/* (useful to find when exceptions should be raised) */

/* ISO Prolog does not allow stream aliases to be used instead of
   stream terms in many cases.  We are relaxing this here. */

CBOOL__PROTO(is_var_or_alias_or_stream, tagged_t cell) {
#if defined(OPTIM_COMP)
  CBOOL__LASTTEST(
                  IsVar(cell) || 
                  (TaggedIsATM(cell) && alias_to_stream(cell) != NULL) ||
                  (TaggedIsSTR(cell) &&
                   TaggedToHeadfunctor(cell) == functor_Dstream));
#else
  if (IsVar(cell)) {
    /* a variable */
    return TRUE;
  } else if (TaggedIsATM(cell)) {
    /* a stream alias */
    return alias_to_stream(cell) != NULL;
  } else {
    /* a Dstream functor */
    return (TaggedIsSTR(cell) && TaggedToHeadfunctor(cell) == functor_Dstream);
  }
#endif
}

/* ------------------------------------------------------------------------- */
/* '$stream'(<address>,<id>) <-- (stream_node_t *) */

CFUN__PROTO(ptr_to_stream_noalias, tagged_t, stream_node_t *n) {
  // printf("(int)n is %ud\n", (int)n);
  // printf("n->label is %ud\n", n->label);
  tagged_t *pt1 = G->heap_top;
  HeapPush(pt1,functor_Dstream);
  HeapPush(pt1,PointerToTerm(n));
  HeapPush(pt1,n->label);
  G->heap_top = pt1;
  CFUN__PROCEED(Tagp(STR,HeapCharOffset(pt1,-3*sizeof(tagged_t))));
}

/* ------------------------------------------------------------------------- */
/* '$stream'(<address>,<id>) <-- (stream_node_t *) */
/* or */
/* <stream_alias> <-- (stream_node_t *) */
CFUN__PROTO(ptr_to_stream, tagged_t, stream_node_t *n) {
  if (n==stream_user_input) {
    CFUN__PROCEED(atom_user_input);
  } else if (n==stream_user_output) {
    CFUN__PROCEED(atom_user_output);
  } else if (n==stream_user_error) {
    CFUN__PROCEED(atom_user_error);
  } else {
    CFUN__LASTCALL(ptr_to_stream_noalias, n);
  }
}

/* ------------------------------------------------------------------------- */
/* '$stream'(<address>,<id>) --> (stream_node_t *)
                          --> NULL, if invalid
   'r' - read mode,  streammode=[rs]
   'w' - write mode, streammode=[was]
   'x' - any mode,   streammode=[rwas]
   'y' - any mode but no standard streams  */
stream_node_t *stream_to_ptr(tagged_t t, int mode) {
  DerefSw_HVAorCVAorSVA_Other(t, {
    return NULL;
  }, {
    stream_node_t *n = NULL;

    /* TODO: optimize */
    if (TaggedIsATM(t)) {
      if (t==atom_user)
        n = (mode=='r' ? stream_user_input : stream_user_output);
      else
        n = alias_to_stream(t);
      if (mode=='y' && is_std_stream(n))
        n = NULL;
    } else if (TaggedIsSTR(t) && (TaggedToHeadfunctor(t) == functor_Dstream)) {
      tagged_t x1;
      tagged_t x2;
      DerefArg(x1,t,1);
      DerefArg(x2,t,2);
      if (!TaggedIsSmall(x1)) {
        n = NULL;
      } else if (!TaggedIsSmall(x2)) {
        n = NULL;
      } else {
        n = TaggedToStream(x1);
        if (n->label != x2) {
          n = NULL;
        }
      }
    }

    if (((mode=='r') && (n!=NULL) && (n->streammode=='w'||n->streammode=='a')) ||
        ((mode=='w') && (n!=NULL) && (n->streammode=='r')))
      return NULL;
    else
      return n;
  });
}

/* ------------------------------------------------------------------------- */
/* Similar to stream_to_ptr(), but giving an error code */

stream_node_t *stream_to_ptr_check(tagged_t t,
                                   int mode, /* not 'y' */
                                   int *errcode) {
  DerefSw_HVAorCVAorSVA_Other(t,{
    *errcode = ERR_instantiation_error;
    return NULL;
  }, {
    stream_node_t *n = NULL;
    if (TaggedIsATM(t)) {
      if (t==atom_user) {
        n = (mode=='r' ? stream_user_input : stream_user_output);
      } else if ((n = alias_to_stream(t)) == NULL) {
        /* an atom may be an alias: a stream does not exist */
        *errcode = ERR_existence_error(stream);
        return NULL;
      }
    } else if (TaggedIsSTR(t) && (TaggedToHeadfunctor(t) == functor_Dstream)) {
      tagged_t x1;
      tagged_t x2;
      DerefArg(x1,t,1);
      DerefArg(x2,t,2);
      if (!TaggedIsSmall(x1)) goto existence_error;
      if (!TaggedIsSmall(x2)) goto existence_error;
      n = TaggedToStream(x1);
      if (n->label != x2) goto existence_error;
      goto dstream_ok;
    existence_error:
      *errcode = ERR_existence_error(stream);
      return NULL;
    dstream_ok:
      {}
    } else {
      *errcode = ERR_domain_error(stream_or_alias);
      return NULL;
    }

    if (mode=='r') {
      if (n->streammode=='w'||n->streammode=='a') {
        *errcode = ERR_permission_error(input, stream);
        return NULL;
      }
    } else if (mode=='w') {
      if (n->streammode=='r') {
        *errcode = ERR_permission_error(output, stream);
        return NULL;
      }
    }
    return n;
  });
}

/* ------------------------------------------------------------------------- */
/* BUILTIN C PREDICATES */

/* ------------------------------------------------------------------------- */

#if defined(OPTIM_COMP)
CBOOL__PROTO(nd_current_stream);

try_node_t *address_nd_current_stream;

CVOID__PROTO(init_inout) {
  address_nd_current_stream = CFUN__EVAL(def_retry_cbool,nd_current_stream,4);
}
#endif

/* ------------------------------------------------------------------------- */
/* USAGE: open(+,+,-) only */

CBOOL__PROTO(prolog_open) {
  ERR__FUNCTOR("stream_basic:$open", 3);
  struct stat statbuf;
  FILE *fileptr;
  char *modecodif;
  char modespec[3];
  enum {
    STRANGE_SOURCE_SINK,
    INEXISTENT_SOURCE_SINK,
    CANNOT_OPEN,
    SYS_ERROR,
    FINISHED_RESOURCES
  } what_happened;

  DEREF(X(0),X(0));
  DEREF(X(1),X(1));
  modecodif = GetString(X(1));

#if defined(_WIN32) || defined(_WIN64)
#warning "TODO(MinGW): assume binary streams"
  /* TODO(MinGW): Otherwise we may have big problems with magic \r\n <-> \n translations. */
#endif
  modespec[0] = modecodif[0];
  modespec[1] = 'b';
  modespec[2] = 0;

  if (TaggedIsATM(X(0)) && AtomHasNul(X(0))) {
    what_happened = STRANGE_SOURCE_SINK;
    goto bombit;
  }
  fileptr = (TaggedIsATM(X(0)) ? fopen(GetString(X(0)), modespec) :
             TaggedIsSmall(X(0)) ? fdopen(GetSmall(X(0)), modespec) :
             NULL);

  if (fileptr==NULL) {
    what_happened = SYS_ERROR;                            /* Just in case */
    if (errno==ENOENT || errno==ENOTDIR || errno==ENXIO ||errno==EBADF) {
      what_happened = INEXISTENT_SOURCE_SINK;
    } else if (errno==EEXIST || errno==EISDIR ||
               errno==EBADF || errno==EROFS) {
      what_happened = CANNOT_OPEN;
    } else if (errno==ENOMEM || errno==EMFILE || errno==ENFILE) {
      what_happened = FINISHED_RESOURCES;
    }
    goto bombit;
  } else {
    if (fstat(fileno(fileptr), &statbuf) || 
        (statbuf.st_mode & S_IFMT) == S_IFDIR) {
      fclose(fileptr);
      what_happened = CANNOT_OPEN;
      goto bombit;
    }
  }

#if !defined(_WIN32) && !defined(_WIN64)
  /* TODO(MinGW): file locks not available in MinGW */
  {
    char locking = modecodif[1];

    if (locking == 'l' || locking == 'b') /* file locking */ {
      struct flock sflo;
      int cmd = (locking == 'l' ? F_SETLK : F_SETLKW);

      sflo.l_whence = 0; sflo.l_start = 0; sflo.l_len = 0;
      sflo.l_type = 
        (modecodif[2] == 'r' || 
         (modecodif[2] =='\0' && modecodif[0] == 'r') ? F_RDLCK
         : F_WRLCK);
      if (fcntl(fileno(fileptr), cmd, &sflo) < 0) {
        fclose(fileptr);
        CBOOL__FAIL;
      }
    }
  }
#endif

  CBOOL__LASTUNIFY(CFUN__EVAL(ptr_to_stream,new_stream(X(0),modespec,fileptr)),X(2));

 bombit:
  CBOOL__TEST(current_ferror_flag == atom_on);
  switch (what_happened) {
  case STRANGE_SOURCE_SINK:
    BUILTIN_ERROR(ERR_domain_error(source_sink), X(0), 1); break;
  case INEXISTENT_SOURCE_SINK:
    BUILTIN_ERROR(ERR_existence_error(source_sink), X(0), 1); break;
  case CANNOT_OPEN:
    BUILTIN_ERROR(ERR_permission_error(open, source_sink),X(0),1); break;
  case FINISHED_RESOURCES:
    BUILTIN_ERROR(ERR_resource_error(r_undefined),X(0),1); break;
  case SYS_ERROR:
  default:
    BUILTIN_ERROR(ERR_system_error,X(0),1); break;
  }
}

/* ------------------------------------------------------------------------- */
/* Memory streams (see engine(stream_basic)) */

/* open_buf_read(+Bytes, -Stream): an input stream over the bytes in
   the list Bytes (each 0..255).

   The list is copied into a fresh buffer, so later changes to it -- or
   to the term it came from -- cannot be observed through the stream. */
CBOOL__PROTO(prolog_open_buf_read) {
  ERR__FUNCTOR("stream_basic:open_buf_read", 2);
  tagged_t cdr;
  tagged_t car;
  membuf_t *b;
  stream_node_t *n;
  char c;

  b = membuf_new();
  DEREF(cdr, X(0));
  while (cdr != atom_nil) {
    if (!TaggedIsLST(cdr)) {
      membuf_release(b);
      if (IsVar(cdr)) BUILTIN_ERROR(ERR_instantiation_error, X(0), 1);
      BUILTIN_ERROR(ERR_type_error(list), X(0), 1);
    }
    DerefCar(car, cdr);
    DerefCdr(cdr, cdr);
    if (!TaggedIsSmall(car)) {
      membuf_release(b);
      if (IsVar(car)) BUILTIN_ERROR(ERR_instantiation_error, X(0), 1);
      BUILTIN_ERROR(ERR_type_error(integer), X(0), 1);
    }
    if (GetSmall(car) < 0 || GetSmall(car) > 255) {
      membuf_release(b);
      BUILTIN_ERROR(ERR_type_error(byte), X(0), 1);
    }
    c = (char)GetSmall(car);
    if (!membuf_append(b, &c, 1)) {
      membuf_release(b);
      BUILTIN_ERROR(ERR_resource_error(r_undefined), X(0), 1);
    }
  }

  n = new_membuf_stream(b, 'r'); /* takes its own reference */
  membuf_release(b);
  CBOOL__LASTUNIFY(CFUN__EVAL(ptr_to_stream, n), X(1));
}

/* open_buf_write(-Stream): a fresh output stream over an empty
   in-memory buffer.  Read what was written with buf_stream_contents/2
   before closing it: close/1 releases the buffer. */
CBOOL__PROTO(prolog_open_buf_write) {
  membuf_t *b = membuf_new();
  stream_node_t *n = new_membuf_stream(b, 'w'); /* takes its own reference */
  membuf_release(b);
  CBOOL__LASTUNIFY(CFUN__EVAL(ptr_to_stream, n), X(0));
}

/* open_buf_pipe(-In, -Out): the reader and a writer end of a fresh
   memory pipe (see pipe_stream_ops) */
CBOOL__PROTO(prolog_open_buf_pipe) {
  membuf_t *b = membuf_new();
  stream_node_t *in = new_pipe_stream(b, 'r'); /* each takes a reference */
  stream_node_t *out = new_pipe_stream(b, 'w');
  membuf_release(b);
  CBOOL__UNIFY(CFUN__EVAL(ptr_to_stream, in), X(0));
  CBOOL__LASTUNIFY(CFUN__EVAL(ptr_to_stream, out), X(1));
}

/* ------------------------------------------------------------------------- */
/* Answers of a goal to its controller (see eng_query_begin() in
   ciao_prolog.c) */

#if !defined(OPTIM_COMP)
bool_t eng_answer_set(goal_descriptor_t *ctx, tagged_t l) {
  tagged_t car;
  char c;
  membuf_t *b;
  if (ctx->answer == NULL) ctx->answer = membuf_new();
  b = ctx->answer;
  b->len = 0;
  DEREF(l, l);
  while (TaggedIsLST(l)) {
    DerefCar(car, l);
    DerefCdr(l, l);
    if (!TaggedIsSmall(car) || GetSmall(car) < 0 || GetSmall(car) > 255) return FALSE;
    c = (char)GetSmall(car);
    if (!membuf_append(b, &c, 1)) return FALSE;
  }
  return l == atom_nil;
}

/* '$eng_answer'(+Bytes): the answer of the current goal */
CBOOL__PROTO(prolog_eng_answer) {
  ERR__FUNCTOR("internals:$eng_answer", 1);
  if (!eng_answer_set(w->misc->goal_desc_ptr, X(0))) {
    BUILTIN_ERROR(ERR_type_error(list), X(0), 1);
  }
  CBOOL__PROCEED;
}
#endif

/* buf_stream_contents(+Stream, -Bytes): the bytes currently held by
   a memory stream, as a list.  The stream stays usable. */
CBOOL__PROTO(prolog_buf_stream_contents) {
  ERR__FUNCTOR("stream_basic:buf_stream_contents", 2);
  int errcode;
  stream_node_t *s;
  membuf_t *b;
  tagged_t cdr;
  intmach_t i;

  s = stream_to_ptr_check(X(0), 'x', &errcode);
  if (!s) {
    BUILTIN_ERROR(errcode, X(0), 1);
  }
  if (!StreamIsMem(s)) {
    BUILTIN_ERROR(ERR_permission_error(access, stream), X(0), 1);
  }

  b = StreamMembuf(s);
  i = (intmach_t)b->len;
  ENSURE_HEAP_LST(i, 2);
  cdr = atom_nil;
  while (i > 0) {
    i--;
    MakeLST(cdr, MakeSmall((unsigned char)b->data[i]), cdr);
  }
  CBOOL__LASTUNIFY(cdr, X(1));
}

/* ------------------------------------------------------------------------- */

/* as Quintus closing a stream object referring to user_input,user_output */
/*   or user_error will succeed but cause no changes */

CWAIT__PROTO(prolog_close) {
  ERR__FUNCTOR("stream_basic:close", 1);
  int errcode;
  stream_node_t *stream;

  stream = stream_to_ptr_check(X(0), 'x', &errcode);
  if (stream==NULL) {
    BUILTIN_ERROR(errcode,X(0),1);
  }

  /* When closing a redirected input/output stream, reset it to
     the default value */
  if (stream==Input_Stream_Ptr) {
    Input_Stream_Ptr = stream_user_input;
  } else if (stream==Output_Stream_Ptr) {
    Output_Stream_Ptr = stream_user_output;
  } else if (stream==Error_Stream_Ptr) {
    Error_Stream_Ptr = stream_user_error;
  }

  /* Do nothing it the stream is one of the default ones */
  if (stream==stream_user_input) CWAIT__PROCEED;
  if (stream==stream_user_output) CWAIT__PROCEED;
  if (stream==stream_user_error) CWAIT__PROCEED;

  /* The writer end of a pipe with a drainer: the drainer first, with
     Closed = true, and then this close again, which closes it */
  if (PipeDrained(stream)) {
    membuf_t *b = StreamMembuf(stream);
    if (!b->closing) {
      tagged_t t = X(0);
      b->closing = TRUE;
      CloseAfterDrain();
      PipeDrain(t, atom_true);
    }
    b->closing = FALSE;
  }

  /* Really close the stream */
  stream->ops->close(stream);

  /* We are twiggling with a shared structure: lock the access to it */
  Wait_Acquire_lock(stream_list_l);

  stream->label = ERRORTAG;
  stream->backward->forward = stream->forward;
  stream->forward->backward = stream->backward;
  remove_stream_aliases(stream);

  /* now ensure that no choicepoints point at the stream */
  {
    choice_t *b;
    tagged_t t1, t2;

    t1 = PointerToTerm(stream);
    t2 = PointerToTerm(stream->forward);

    for (b = w->choice;
         ChoiceYounger(b,Choice_Start);
         b = ChoiceCont(b)) {
      if (b->next_alt == address_nd_current_stream && b->x[3] == t1)
        b->x[3] = t2;
    }
  }

  checkdealloc_TYPE(stream_node_t, stream);
  Release_lock(stream_list_l);

  CWAIT__PROCEED;
}

/* ------------------------------------------------------------------------- */

#if defined(_WIN32) || defined(_WIN64) /* MinGW */
int pipe(int filedes[2]);
#endif

CBOOL__PROTO(prolog_pipe) {
  ERR__FUNCTOR("stream_basic:pipe", 2);
  FILE *in;
  FILE *out;
  int fd[2];

  if (pipe(fd)) goto bombit;
  if (!(in  = fdopen(fd[0], "r"))) goto bombit;
  if (!(out = fdopen(fd[1], "w"))) goto bombit;

  CBOOL__UNIFY(CFUN__EVAL(ptr_to_stream, new_stream((tagged_t)0, "r", in)), X(0));
  CBOOL__LASTUNIFY(CFUN__EVAL(ptr_to_stream, new_stream((tagged_t)0, "w", out)), X(1));

 bombit:
  BUILTIN_ERROR(ERR_resource_error(r_undefined),X(0),1) ;
}

/* ------------------------------------------------------------------------- */

/* current_input/1 and current_output/1 unify their argument with the
   current stream as a stream term, also for the standard streams, as
   ISO says.  An alias is accepted without an error (it does not unify
   with the term). */

CBOOL__PROTO(prolog_current_input) {
  ERR__FUNCTOR("stream_basic:current_input", 1);
  DEREF(X(0), X(0));

  if (CFUN__EVAL(is_var_or_alias_or_stream, X(0))) {
    CBOOL__LASTUNIFY(CFUN__EVAL(ptr_to_stream_noalias,Input_Stream_Ptr), X(0));
  } else {
    BUILTIN_ERROR(ERR_domain_error(stream), X(0), 1);
  }
}

CBOOL__PROTO(prolog_set_input) {
  ERR__FUNCTOR("stream_basic:set_input", 1);
  int errcode;
  stream_node_t *stream;

  DEREF(X(0),X(0));
  stream = stream_to_ptr_check(X(0), 'r', &errcode);
  if (stream==NULL) {
    BUILTIN_ERROR(errcode,X(0),1);
  }

  Input_Stream_Ptr = stream;
  CBOOL__PROCEED;
}

/* ------------------------------------------------------------------------- */

CBOOL__PROTO(prolog_current_output) {
  ERR__FUNCTOR("stream_basic:current_output", 1);
  DEREF(X(0), X(0));

  if (CFUN__EVAL(is_var_or_alias_or_stream, X(0))) {
    CBOOL__LASTUNIFY(CFUN__EVAL(ptr_to_stream_noalias,Output_Stream_Ptr), X(0));
  } else {
    BUILTIN_ERROR(ERR_domain_error(stream), X(0), 1);
  }
}

CBOOL__PROTO(prolog_set_output) {
  ERR__FUNCTOR("stream_basic:set_output", 1);
  int errcode;
  stream_node_t *stream;

  DEREF(X(0),X(0));
  stream = stream_to_ptr_check(X(0), 'w', &errcode);
  if (stream==NULL) {
    DEBUG__TRACE(TRUE, "stream to pointer returned null, errcode is %ld\n", (long)errcode);
    BUILTIN_ERROR(errcode, X(0), 1);
  }
  Output_Stream_Ptr = stream;
  CBOOL__PROCEED;
}

/* ------------------------------------------------------------------------- */
/* Replacing the stream aliases pointer */

/* replace_stream(StreamAlias, NewStream) */

CBOOL__PROTO(prolog_replace_stream) {
  ERR__FUNCTOR("io_alias_redirection:replace_stream", 2);
  tagged_t which_stream;
  tagged_t which_atom;
  stream_node_t *node;
  int errcode;

  DEREF(which_atom, X(0));
  DEREF(which_stream, X(1));

  if ((which_atom == atom_user_error) ||
      (which_atom == atom_user_output)) {
    node = stream_to_ptr_check(which_stream, 'w', &errcode);    
  } else if (which_atom == atom_user_input) {
    node = stream_to_ptr_check(which_stream, 'r', &errcode);    
  } else {
    /* Not exactly: should be "alias"*/
    BUILTIN_ERROR(ERR_domain_error(stream_or_alias),X(0),1);
  }
  
  if (node == NULL) BUILTIN_ERROR(errcode,X(0),1);

  if (which_atom == atom_user_input) {
    stream_user_input = node;
  } else if (which_atom == atom_user_output) {
    stream_user_output = node;
  } else if (which_atom == atom_user_error) {
    stream_user_error = node;
  }

  CBOOL__PROCEED;
}

/* get_stream(StreamAlias, CurrentStream) */

CBOOL__PROTO(prolog_get_stream) {
  ERR__FUNCTOR("io_alias_redirection:get_stream", 2);
  tagged_t which_atom;
  stream_node_t *node;

  DEREF(which_atom, X(0));
  if (which_atom == atom_user_input) {
    node = stream_user_input;
  } else if (which_atom == atom_user_output) {
    node = stream_user_output;
  } else if (which_atom == atom_user_error) {
    node = stream_user_error;
  } else {
    BUILTIN_ERROR(ERR_domain_error(stream_or_alias),X(0),1);
  }
   
  CBOOL__LASTUNIFY(X(1), CFUN__EVAL(ptr_to_stream_noalias, node));
}

/* ------------------------------------------------------------------------- */

CBOOL__PROTO(prolog_current_error) {
  CBOOL__LASTUNIFY(CFUN__EVAL(ptr_to_stream,stream_user_error),X(0));
}

/* ------------------------------------------------------------------------- */

/* prolog_stream_code(?Stream,?Stream_code)
 * stream Stream        A prolog Stream
 * integer Stream_code  A unique number associated with Stream
 *
 * Description: Stream can be used by prolog predicates to perform IO
 * Stream_code can be used by C functions to somehow perform IO.
 * There is a problem due to the ambiguity of 'user':
 *      stream_code(user,X)
 * will return the stream code associated with user_output.
 */

CBOOL__PROTO(prolog_stream_code) {
  ERR__FUNCTOR("stream_basic:stream_code", 2);
  int errcode;
  stream_node_t *s;

  DEREF(X(1), X(1));
  if (IsVar(X(1))) {
    s = stream_to_ptr_check(X(0), 'x', &errcode);
    if (!s) BUILTIN_ERROR(errcode,X(0),1);

    if (StreamIsFile(s)) {
      CBOOL__UnifyCons(MakeSmall(fileno(StreamFile(s))),X(1));
    } else { /* the fd of a socket (DCG, MCL), -1 for a memory stream */
      CBOOL__UnifyCons(s->label,X(1));
    }
    CBOOL__PROCEED;
  } else if (X(1) >= TaggedZero && X(1) < MakeSmall(ENG_NOFILES)) {
    for (s = root_stream_ptr->backward;
         s != root_stream_ptr && s->label != X(1);
         s = s->backward)
      ;
    if (s != root_stream_ptr && s->label == X(1)) {
      CBOOL__LASTUNIFY(CFUN__EVAL(ptr_to_stream_noalias,s),X(0));
    } else {
      CBOOL__FAIL;
    }
  } else if (IsInteger(X(1))) {
    CBOOL__FAIL;
  } else {
    BUILTIN_ERROR(ERR_type_error(integer),X(1),2);
  }
}

CBOOL__PROTO(character_count) {
  ERR__FUNCTOR("stream_basic:character_count", 2);
  int errcode;
  stream_node_t *stream;

  stream = stream_to_ptr_check(X(0), 'x', &errcode);
  if (!stream) {
    BUILTIN_ERROR(errcode,X(0),1);
  }

  if (stream->isatty)
    stream = root_stream_ptr;
  CBOOL__LASTUNIFY(IntmachToTagged(stream->rune_count),X(1));
}

CBOOL__PROTO(line_position) {
  ERR__FUNCTOR("stream_basic:line_position", 2);
  int errcode;
  stream_node_t *stream;

  stream = stream_to_ptr_check(X(0), 'x', &errcode);
  if (!stream) {
    BUILTIN_ERROR(errcode,X(0),1);
  }

  if (stream->isatty)
    stream = root_stream_ptr;
  CBOOL__LASTUNIFY(IntmachToTagged(stream->rune_count-stream->last_nl_pos),X(1));
}

CBOOL__PROTO(line_count) {
  ERR__FUNCTOR("stream_basic:line_count", 2);
  int errcode;
  stream_node_t *stream;

  stream = stream_to_ptr_check(X(0), 'x', &errcode);
  if (!stream) {
    BUILTIN_ERROR(errcode,X(0),1);
  }

  if (stream->isatty)
    stream = root_stream_ptr;
  CBOOL__LASTUNIFY(IntmachToTagged(stream->nl_count),X(1));
}

/*----------------------------------------------------------------*/
/* Stream repositioning (set_stream_position/2 support) */

/* stream_byte_position(Stream, ByteNo): the current byte offset of the
   stream (ftell); 0 if the stream is not seekable. */
CBOOL__PROTO(stream_byte_position) {
  ERR__FUNCTOR("stream_basic:stream_byte_position", 2);
  int errcode;
  stream_node_t *stream;
  long byteno;

  stream = stream_to_ptr_check(X(0), 'x', &errcode);
  if (!stream) {
    BUILTIN_ERROR(errcode,X(0),1);
  }
  byteno = stream->ops->tell(stream);
  if (byteno < 0) byteno = 0;
  CBOOL__LASTUNIFY(IntmachToTagged((intmach_t)byteno),X(1));
}

/* stream_set_position(Stream, CharNo, LineNo, LinePos, ByteNo): seek the
   stream to the byte offset ByteNo and restore its character/line
   counters. Fails if the underlying file cannot be repositioned. */
CBOOL__PROTO(stream_set_position) {
  ERR__FUNCTOR("stream_basic:stream_set_position", 5);
  int errcode;
  stream_node_t *stream;
  intmach_t charno, lineno, linepos, byteno;

  stream = stream_to_ptr_check(X(0), 'x', &errcode);
  if (!stream) {
    BUILTIN_ERROR(errcode,X(0),1);
  }
  DEREF(X(1),X(1)); charno = TaggedToIntmach(X(1));
  DEREF(X(2),X(2)); lineno = TaggedToIntmach(X(2));
  DEREF(X(3),X(3)); linepos = TaggedToIntmach(X(3));
  DEREF(X(4),X(4)); byteno = TaggedToIntmach(X(4));
  if (stream->ops->seek == NULL ||
      stream->ops->seek(stream, (long)byteno, SEEK_SET) != 0) {
    CBOOL__FAIL;
  }
  stream->rune_count = charno;
  stream->nl_count = lineno;
  stream->last_nl_pos = charno - linepos;
  StreamClearPending(stream);
  CBOOL__PROCEED;
}

/* stream_is_repositionable(Stream): succeeds iff the stream can be
   repositioned, i.e. it is not a terminal and its file can be seeked. */
CBOOL__PROTO(stream_is_repositionable) {
  ERR__FUNCTOR("stream_basic:stream_is_repositionable", 1);
  int errcode;
  stream_node_t *stream;

  stream = stream_to_ptr_check(X(0), 'x', &errcode);
  if (!stream) {
    BUILTIN_ERROR(errcode,X(0),1);
  }
  if (stream->isatty || stream->ops->seek == NULL) {
    CBOOL__FAIL;
  }
  if (stream->ops->seek(stream, 0L, SEEK_CUR) != 0) {
    CBOOL__FAIL;
  }
  CBOOL__PROCEED;
}

/*----------------------------------------------------------------*/
/* Stream properties and aliases (see open/4 and stream_property/2
   in engine(stream_basic)), as small integers: type STREAM_TYPE_*,
   eof_action EOF_ACTION_*, reposition 0/1 */

/* '$stream_props'(Stream, Type, EofAction, Reposition) */
CBOOL__PROTO(prolog_stream_props) {
  ERR__FUNCTOR("stream_basic:$stream_props", 4);
  int errcode;
  stream_node_t *stream;

  stream = stream_to_ptr_check(X(0), 'x', &errcode);
  if (!stream) {
    BUILTIN_ERROR(errcode,X(0),1);
  }
  CBOOL__UnifyCons(MakeSmall(stream->type),X(1));
  CBOOL__UnifyCons(MakeSmall(stream->eof_action),X(2));
  CBOOL__LASTUNIFY(MakeSmall(stream->reposition),X(3));
}

/* '$stream_set_props'(Stream, Type, EofAction, Reposition) */
CBOOL__PROTO(prolog_stream_set_props) {
  ERR__FUNCTOR("stream_basic:$stream_set_props", 4);
  int errcode;
  stream_node_t *stream;

  stream = stream_to_ptr_check(X(0), 'x', &errcode);
  if (!stream) {
    BUILTIN_ERROR(errcode,X(0),1);
  }
  DEREF(X(1),X(1));
  DEREF(X(2),X(2));
  DEREF(X(3),X(3));
  stream->type = GetSmall(X(1));
  stream->eof_action = GetSmall(X(2));
  stream->reposition = (GetSmall(X(3)) != 0);
  CBOOL__PROCEED;
}

/* '$stream_add_alias'(Stream, Alias): fails if Alias names a stream
   already (user, user_input, user_output and user_error always do) */
CBOOL__PROTO(prolog_stream_add_alias) {
  ERR__FUNCTOR("stream_basic:$stream_add_alias", 2);
  int errcode;
  stream_node_t *stream;
  stream_alias_t *a;
  tagged_t atom;

  stream = stream_to_ptr_check(X(0), 'x', &errcode);
  if (!stream) {
    BUILTIN_ERROR(errcode,X(0),1);
  }
  DEREF(atom,X(1));
  CBOOL__TEST(TaggedIsATM(atom) && atom != atom_user &&
              std_alias_to_stream(atom) == NULL);
  Wait_Acquire_lock(stream_list_l);
  if (lookup_alias(atom) != NULL) {
    Release_lock(stream_list_l);
    CBOOL__FAIL;
  }
  a = checkalloc_TYPE(stream_alias_t);
  a->atom = atom;
  a->stream = stream;
  a->next = stream_aliases;
  stream_aliases = a;
  Release_lock(stream_list_l);
  CBOOL__PROCEED;
}

/* '$stream_std_alias'(Stream, Alias): Stream (a stream term or an
   alias) is the standard stream Alias (user_input, user_output or
   user_error); with Stream unbound, its stream term */
CBOOL__PROTO(prolog_stream_std_alias) {
  ERR__FUNCTOR("stream_basic:$stream_std_alias", 2);
  int errcode;
  stream_node_t *stream;

  DEREF(X(0),X(0));
  if (IsVar(X(0))) {
    DEREF(X(1),X(1));
    stream = TaggedIsATM(X(1)) ? std_alias_to_stream(X(1)) : NULL;
    CBOOL__TEST(stream != NULL);
    CBOOL__LASTUNIFY(CFUN__EVAL(ptr_to_stream_noalias,stream),X(0));
  }
  stream = stream_to_ptr_check(X(0), 'x', &errcode);
  if (!stream) {
    BUILTIN_ERROR(errcode,X(0),1);
  }
  if (stream == stream_user_input) {
    CBOOL__LASTUNIFY(atom_user_input,X(1));
  } else if (stream == stream_user_output) {
    CBOOL__LASTUNIFY(atom_user_output,X(1));
  } else if (stream == stream_user_error) {
    CBOOL__LASTUNIFY(atom_user_error,X(1));
  }
  CBOOL__FAIL;
}

/* '$stream_next_alias'(Stream, Prev, Next): Next is the alias of
   Stream after its alias Prev ([] for the first); fails if none */
CBOOL__PROTO(prolog_stream_next_alias) {
  ERR__FUNCTOR("stream_basic:$stream_next_alias", 3);
  int errcode;
  stream_node_t *stream;
  stream_alias_t *a;
  tagged_t prev;
  tagged_t next = ERRORTAG;
  bool_t found = FALSE;

  stream = stream_to_ptr_check(X(0), 'x', &errcode);
  if (!stream) {
    BUILTIN_ERROR(errcode,X(0),1);
  }
  DEREF(prev,X(1));
  if (prev == atom_nil) found = TRUE;
  Wait_Acquire_lock(stream_list_l);
  for (a = stream_aliases; a != NULL; a = a->next) {
    if (a->stream != stream) continue;
    if (found) {
      next = a->atom;
      break;
    }
    if (a->atom == prev) found = TRUE;
  }
  Release_lock(stream_list_l);
  CBOOL__TEST(next != ERRORTAG);
  CBOOL__LASTUNIFY(next,X(2));
}

/*----------------------------------------------------------------*/

CWAIT__PROTO(flush_output) {
  stream_node_t *s = Output_Stream_Ptr;
  if (s->ops->flush(s) != 0 && !s->isatty) {
    IO_ERROR("fflush() in flush_output/0");
  }
  if (PipeDrained(s)) { /* (its drainer, with Closed = false) */
    PipeDrain(CFUN__EVAL(ptr_to_stream, s), atom_false);
  }
  CWAIT__PROCEED;
}

/*----------------------------------------------------------------*/

CWAIT__PROTO(flush_output1) {
  ERR__FUNCTOR("stream_basic:flush_output", 1);
  int errcode;
  stream_node_t *s;
  
  s = stream_to_ptr_check(X(0), 'w', &errcode);
  if (!s) {
    BUILTIN_ERROR(errcode,X(0),1);
  }

  if (s->ops->flush(s) != 0 && !s->isatty) {
    IO_ERROR("fflush() in flush_output/1");
  }
  if (PipeDrained(s)) { /* (its drainer, with Closed = false) */
    PipeDrain(X(0), atom_false);
  }
  CWAIT__PROCEED;
}

/*----------------------------------------------------------------*/

CBOOL__PROTO(prolog_clearerr) {
  ERR__FUNCTOR("stream_basic:clearerr", 1);
  int errcode;
  stream_node_t *s;
  
  s = stream_to_ptr_check(X(0), 'r', &errcode);
  if (!s) {
    BUILTIN_ERROR(errcode,X(0),1);
  }
  
  s->ops->clear_err(s);

  CBOOL__PROCEED;
}

/* ------------------------------------------------------------------
   THE BUILTIN C-PREDICATE       CURRENT_STREAM/3
   -----------------------------------------------------------------------*/

/* The engine's own streams (user_input, user_output, user_error and,
   with USE_TRACE_OUTPUT, the trace stream), which current_stream/3
   does not report */
static bool_t is_system_stream(stream_node_t *s) {
  return s == stream_user_input || s == stream_user_output ||
         s == stream_user_error
#if defined(USE_TRACE_OUTPUT)
         || s == stream_trace
#endif
    ;
}

static CBOOL__PROTO(current_stream_data, stream_node_t *streamptr) {
  CBOOL__TEST(!is_system_stream(streamptr));
  if (streamptr->streamname != ERRORTAG) {
    CBOOL__UnifyCons(streamptr->streamname,X(0));
  } else if (StreamIsFile(streamptr)) {
    /* no name (a pipe): its file descriptor (called once: the macro
       uses its argument several times) */
    intmach_t fd = fileno(StreamFile(streamptr));
    CBOOL__UNIFY(IntmachToTagged(fd),X(0));
  } else {
    /* no name and no descriptor (a memory stream) */
    CBOOL__UnifyCons(atom_nil,X(0));
  }
  switch (streamptr->streammode)
    {
    case 'a':
      CBOOL__UnifyCons(atom_append,X(1));
      break;
    case 'r':
      CBOOL__UnifyCons(atom_read,X(1));
      break;
    case 'w':
      CBOOL__UnifyCons(atom_write,X(1));
      break;
    case 's':
      CBOOL__UnifyCons(atom_socket,X(1));
      break;
    }
  CBOOL__PROCEED;
}

CBOOL__PROTO(current_stream) {
  stream_node_t *streamptr;

  DEREF(X(2),X(2));
  if (!IsVar(X(2)) && (streamptr=stream_to_ptr(X(2),'y'))) {
    CBOOL__LASTCALL(current_stream_data,streamptr);
  }

  streamptr = root_stream_ptr->forward;
  /* skip over system streams */
  while (streamptr!=root_stream_ptr &&
         is_system_stream(streamptr)) {
    streamptr = streamptr->forward;
  }
  CBOOL__TEST(streamptr!=root_stream_ptr);

  if (streamptr->forward!=root_stream_ptr) {
    X(3) = PointerToTerm(streamptr->forward);
    CVOID__CALL(push_choicept,address_nd_current_stream);
  }

  CBOOL__UNIFY(CFUN__EVAL(ptr_to_stream,streamptr),X(2));
  CBOOL__LASTCALL(current_stream_data,streamptr);
}

CBOOL__PROTO(nd_current_stream) {
  stream_node_t *streamptr = TaggedToStream(X(3));

  if (streamptr==root_stream_ptr) {
    /* zero alts due to close */
    CVOID__CALL(pop_choicept);
    CBOOL__FAIL;
  }

  if (streamptr->forward==root_stream_ptr) {
    /* last alt */
    CVOID__CALL(pop_choicept);
  } else {
    w->choice->x[3]=PointerToTerm(streamptr->forward);
  }
  CBOOL__UNIFY(CFUN__EVAL(ptr_to_stream,streamptr),X(2));
  CBOOL__LASTCALL(current_stream_data,streamptr);
}

/* ------------------------------------------------------------------------- */

/* Force interactive mode (used by toplevel -i option) */
CBOOL__PROTO(prolog_force_interactive) {
  interactive_flag_bool = TRUE;
  /* Update streams so that isatty is enabled */
  if (StreamIsFile(stream_user_input)) { /* (not if a pipe, see tty_reset()) */
    update_stream(stream_user_input,StreamFile(stream_user_input));
  }
  update_stream(stream_user_output,StreamFile(stream_user_output));
  update_stream(stream_user_error,StreamFile(stream_user_error));
  /* This will (re)install SIGINT handler (since it is ignored for non interactive) */
  CVOID__CALL(control_c_normal);
  CBOOL__PROCEED;
}
