/*
 *  eng_start.c
 *
 *  Engine initialization and boot
 *
 *  See Copyright Notice in ciaoengine.pl
 */

#include <ciao/eng.h>
#if !defined(OPTIM_COMP)
#include <ciao/basiccontrol.h>
#include <ciao/internals.h>
#include <ciao/eng_registry.h>
#include <ciao/eng_start.h>
#include <ciao/qread.h>
#include <ciao/eng_profile.h>
#include <ciao/timing.h>
#endif
#include <ciao/os_defs.h>

#if defined(_WIN32) || defined(_WIN64) /* MinGW */
//#include <winsock2.h>
#include <windows.h>
#endif
#if defined(Win32) && !(defined(_WIN32) || defined(_WIN64)) /* MSYS2/Cygwin */
#include <sys/cygwin.h>
#endif

#include <time.h> /* tzset() */
#include <string.h>
#include <stdlib.h>
#include <sys/stat.h>
#include <limits.h>

#if defined(__APPLE__) /* for get_execpath() */
#include <mach-o/dyld.h>
#endif

/* --------------------------------------------------------------------------- */
/* Check size and encoding of some C types */

#include <assert.h>

union dbl {
  flt64_t as_flt;
  uint32_t as_int[sizeof(flt64_t)/sizeof(uint32_t)];
};
static union dbl fzero = { .as_flt = 0.0 };

void checkctypes(void) {
  /* tagged_t must be large enough to encode pointers */
  assert(sizeof(tagged_t) == sizeof(tagged_t *));
  /* checks for 64-bit floats */
  assert((sizeof(flt64_t) == 8));
  assert((fzero.as_int[0]==0 && fzero.as_int[1]==0));
}

/* --------------------------------------------------------------------------- */

#define USAGE_STRING "Usage: %s [prolog_args] -C [-i] [-q] [-v] -b bootfile\n"

char **prolog_argv;                                             /* Shared */
int prolog_argc;                                                /* Shared */

/* see prolog_current_executable() */
char source_path[MAXPATHLEN] = "";                             /* Shared */

bool_t interactive_flag_bool = FALSE; /* Shared --- not really relevant? */

char *ciaoroot_directory = NULL;
char *c_headers_directory = NULL;
char *c_headers_path = NULL;

/* The bytecode of a linked image (in a section of it, see
   eng_set_boot_bytecode()), else NULL */
static const unsigned char *boot_bytecode = NULL;
static size_t boot_bytecode_len = 0;

/* The directory of the engine, shared by its configurations
   (<builddir>/eng/<eng>, from the path of its executable, symbolic links
   resolved), where its bytecode archives are (see include_archive()),
   else NULL */
static char *exec_engine_dir = NULL;
bool_t quiet_flag_bool;

bool_t expand_file_name(const char *name, bool_t abs, char *target);

/* t is version(N) (that of the bytecode of a .po): exit if this engine
   cannot run it (see BYTECODE_VERSION_MIN) */
static bool_t check_bytecode_version(tagged_t t) {
  static tagged_t functor_version = 0;
  tagged_t n;
  if (functor_version == 0) functor_version = deffunctor((char *)"version", 1);
  DEREF(t, t);
  if (!TaggedIsSTR(t) || TaggedToHeadfunctor(t) != functor_version) {
    return FALSE;
  }
  DerefArg(n, t, 1);
  if (!TaggedIsSmall(n) ||
      GetSmall(n) < BYTECODE_VERSION_MIN || GetSmall(n) > BYTECODE_VERSION_MAX) {
    fprintf(stderr, "{ERROR: %s: bytecode version ", source_path);
    if (TaggedIsSmall(n)) fprintf(stderr, "%ld", (long)GetSmall(n));
    else fprintf(stderr, "unknown");
    fprintf(stderr, ", this engine runs %d..%d}\n",
            BYTECODE_VERSION_MIN, BYTECODE_VERSION_MAX);
    engine_exit(EXIT_UNASSEMBLED);
  }
  return TRUE;
}

static CBOOL__PROTO(include_archive, tagged_t t);
static CBOOL__PROTO(archive_header, tagged_t t);
static CBOOL__PROTO(po_module, tagged_t t, FILE *qfile);

/* The terms of the current read session, from qfile, after its first
   version: a version starts the next .po; internals:'$include_archive'/3
   loads an archive (see include_archive()), an archive header in the
   session (an embedded archive) records its modules, and
   internals:'$po_module'/3 comes before an embedded .po (see
   po_module()); any other is a goal, run */
static CVOID__PROTO(load_ql_terms, FILE *qfile) {
  int more_ql = TRUE;
  while (more_ql) {
    while ((more_ql = qread1(w,qfile,&X(0))) &&
           (check_bytecode_version(X(0)) ||
            CBOOL__SUCCEED(include_archive, X(0)) ||
            CBOOL__SUCCEED(archive_header, X(0)) ||
            CBOOL__SUCCEED(po_module, X(0), qfile) ||
            run_determ_c(w,X(0)))) {
      w->heap_top = NodeGlobalTop(w->choice);
    }
  }
}

/* The modules of the archives loaded so far (see include_archive() and
   archive_header()) are in the module table with their interface hash
   (module_t itf_hash): a module of an archive is never loaded again
   (see po_module()).  An entry of an archive is m(Bundle, Rel, Module,
   ItfHash), all atoms. */

/* (the module and its interface hash of the entry m, else FALSE; also
   its bundle and path, for messages) */
static bool_t get_mod_entry(tagged_t m, tagged_t *bundle, tagged_t *rel,
                            tagged_t *mod, tagged_t *hash) {
  static tagged_t functor_m = 0;
  if (functor_m == 0) functor_m = deffunctor((char *)"m", 4);
  DEREF(m, m);
  if (!TaggedIsSTR(m) || TaggedToHeadfunctor(m) != functor_m) return FALSE;
  DerefArg(*bundle, m, 1);
  DerefArg(*rel, m, 2);
  DerefArg(*mod, m, 3);
  DerefArg(*hash, m, 4);
  return TaggedIsATM(*bundle) && TaggedIsATM(*rel) &&
         TaggedIsATM(*mod) && TaggedIsATM(*hash);
}

/* (the interface hash of module mod if an archive loaded it, else 0) */
static tagged_t archive_mod_hash(tagged_t mod) {
  module_t *m = insert_module(modules_location, mod, FALSE);
  return m == NULL ? (tagged_t)0 : m->itf_hash;
}

/* (record the entries of the list l, else FALSE) */
static bool_t add_archive_mods(tagged_t l) {
  tagged_t bundle, rel, mod, hash;
  DEREF(l, l);
  while (TaggedIsLST(l)) {
    tagged_t m;
    DerefCar(m, l);
    if (!get_mod_entry(m, &bundle, &rel, &mod, &hash)) return FALSE;
    insert_module(modules_location, mod, TRUE)->itf_hash = hash;
    DerefCdr(l, l);
  }
  return l == atom_nil;
}

/* An archive header, '$archive'(Hash, Mods, OwnMods) (see exemaker.pl),
   in the read session itself: the archive of the engine embedded in a
   standalone executable or a library image, loaded as part of it;
   records its modules (see po_module()).  Fails if t is not one. */
static CBOOL__PROTO(archive_header, tagged_t t) {
  static tagged_t functor_archive = 0;
  tagged_t mods, own;
  if (functor_archive == 0) functor_archive = deffunctor((char *)"$archive", 3);
  DEREF(t, t);
  if (!TaggedIsSTR(t) || TaggedToHeadfunctor(t) != functor_archive) {
    CBOOL__FAIL;
  }
  DerefArg(mods, t, 2);
  DerefArg(own, t, 3);
  if (!add_archive_mods(mods) || !add_archive_mods(own)) {
    fprintf(stderr, "{ERROR: %s: not a bytecode archive}\n", source_path);
    engine_exit(EXIT_UNASSEMBLED);
  }
  CBOOL__PROCEED;
}

/* internals:'$po_module'(Module, ItfHash, Bundle, Rel), written by the
   link before each embedded .po of a module of a bundle (see
   exemaker.pl): if an archive loaded that module, the .po is skipped
   (up to the version that starts the next one) when it has the same
   interface, else exit (a second copy never replaces a module
   silently); else the .po is loaded.  Fails if t is not such a
   term. */
static CBOOL__PROTO(po_module, tagged_t t, FILE *qfile) {
  static tagged_t functor_po_module = 0;
  tagged_t mod, hash, bundle, rel, h;
  if (functor_po_module == 0) {
    functor_po_module = deffunctor((char *)"internals:$po_module", 4);
  }
  DEREF(t, t);
  if (!TaggedIsSTR(t) || TaggedToHeadfunctor(t) != functor_po_module) {
    CBOOL__FAIL;
  }
  DerefArg(mod, t, 1);
  DerefArg(hash, t, 2);
  DerefArg(bundle, t, 3);
  DerefArg(rel, t, 4);
  if (!TaggedIsATM(mod) || !TaggedIsATM(hash) ||
      !TaggedIsATM(bundle) || !TaggedIsATM(rel)) {
    fprintf(stderr, "{ERROR: %s: bad module mark}\n", source_path);
    engine_exit(EXIT_UNASSEMBLED);
  }
  h = archive_mod_hash(mod);
  if (h == (tagged_t)0) CBOOL__PROCEED; /* (loaded as usual) */
  if (h != hash) {
    fprintf(stderr, "{ERROR: %s: %s/%s is in the boot archive with interface %s, the executable has %s: relink it}\n",
            source_path, GetString(bundle), GetString(rel),
            GetString(h), GetString(hash));
    engine_exit(EXIT_UNASSEMBLED);
  }
  /* (skip that .po: its version, then up to the next version) */
  w->heap_top = NodeGlobalTop(w->choice);
  if (!qread1(w,qfile,&X(0)) || !check_bytecode_version(X(0))) {
    fprintf(stderr, "{ERROR: %s: no bytecode version after a module mark}\n", source_path);
    engine_exit(EXIT_UNASSEMBLED);
  }
  for (;;) {
    w->heap_top = NodeGlobalTop(w->choice);
    if (!qread1(w,qfile,&X(0))) break; /* (the end of the session) */
    if (check_bytecode_version(X(0))) break; /* (the next .po) */
  }
  CBOOL__PROCEED;
}

/* Load the bytecode of a read session: from qfile, at most file_len
   bytes (-1: up to its end), or the mem_len bytes at mem if it is not
   NULL (see qread_set_source()); it is .po files one after the other,
   each starting with its version, checked here */
CVOID__PROTO(load_ql_files, FILE *qfile, intmach_t file_len,
             const unsigned char *mem, size_t mem_len)
{
  int more_ql;

  push_qlinfo(NULL);
  qread_set_source(file_len, mem, mem_len);

  more_ql = qread1(w,qfile,&X(0));
  if (more_ql && !check_bytecode_version(X(0))) {
    fprintf(stderr, "{ERROR: %s: no bytecode version}\n", source_path);
    engine_exit(EXIT_UNASSEMBLED);
  }
  w->heap_top = NodeGlobalTop(w->choice);           /* Reset heap pointer */
  
  if (more_ql) CVOID__CALL(load_ql_terms, qfile);
  
  pop_qlinfo(NULL);
}

/* A bytecode archive: a file in the directory of the engine (see
   exec_engine_dir) with the .po of some modules, after a version and
   '$archive'(Hash, Modules, OwnModules) (see exemaker.pl), Hash that
   of the boot modules.  An executable that does not contain those modules
   starts with internals:'$include_archive'(Name, Hash, OwnUsed), handled
   here (in the middle of its read session, not as a goal: that would run
   in the heap of the goal that loads it): load the archive Name, which
   must have that Hash and, with the same interfaces, the other modules
   in OwnUsed (m(Bundle, Rel, Module, ItfHash), those the executable
   was linked against), else exit (see EXIT_UNASSEMBLED).  Fails if t
   is not such a term. */
static CBOOL__PROTO(include_archive, tagged_t t) {
  static tagged_t functor_include = 0;
  static tagged_t functor_include2 = 0;
  static tagged_t functor_archive = 0;
  tagged_t name, hash, h, own_used, l;
  char outer_path[MAXPATHLEN];
  char path[MAXPATHLEN];
  FILE *qfile;
  tagged_t *used = NULL; /* (bundle, rel, module, hash) each */
  size_t used_len = 0;
  if (functor_include == 0) {
    functor_include = deffunctor((char *)"internals:$include_archive", 3);
    functor_include2 = deffunctor((char *)"internals:$include_archive", 2);
    functor_archive = deffunctor((char *)"$archive", 3);
  }
  DEREF(t, t);
  if (TaggedIsSTR(t) && TaggedToHeadfunctor(t) == functor_include2) {
    fprintf(stderr, "{ERROR: %s: linked against an older boot archive: relink it}\n", source_path);
    engine_exit(EXIT_UNASSEMBLED);
  }
  if (!TaggedIsSTR(t) || TaggedToHeadfunctor(t) != functor_include) {
    CBOOL__FAIL;
  }
  DerefArg(name, t, 1);
  DerefArg(hash, t, 2);
  DerefArg(own_used, t, 3);
  if (!TaggedIsATM(name) || !TaggedIsATM(hash)) {
    fprintf(stderr, "{ERROR: %s: bad archive reference}\n", source_path);
    engine_exit(EXIT_UNASSEMBLED);
  }
  /* (OwnUsed is copied: reading the archive reuses the heap) */
  l = own_used;
  DEREF(l, l);
  while (TaggedIsLST(l)) {
    tagged_t m;
    tagged_t *u = realloc(used, 4 * (used_len+1) * sizeof(tagged_t));
    if (u == NULL) {
      fprintf(stderr, "{ERROR: %s: no memory}\n", source_path);
      engine_exit(EXIT_UNASSEMBLED);
    }
    used = u;
    u += 4 * used_len;
    DerefCar(m, l);
    if (!get_mod_entry(m, &u[0], &u[1], &u[2], &u[3])) {
      fprintf(stderr, "{ERROR: %s: bad archive reference}\n", source_path);
      engine_exit(EXIT_UNASSEMBLED);
    }
    used_len++;
    DerefCdr(l, l);
  }
  if (exec_engine_dir == NULL ||
      snprintf(path, MAXPATHLEN, "%s/%s", exec_engine_dir, GetString(name)) >= MAXPATHLEN) {
    fprintf(stderr, "{ERROR: %s: archive %s: the engine is not in <builddir>/eng/<eng>/objs/<cfg>/}\n",
            source_path, GetString(name));
    engine_exit(EXIT_UNASSEMBLED);
  }
  qfile = fopen(path, "rb");
  if (qfile == NULL) {
    fprintf(stderr, "{ERROR: %s: archive %s not found}\n", source_path, path);
    engine_exit(EXIT_UNASSEMBLED);
  }
  strcpy(outer_path, source_path);
  strcpy(source_path, path);

  push_qlinfo(NULL);
  if (!qread1(w,qfile,&X(0)) || !check_bytecode_version(X(0))) {
    fprintf(stderr, "{ERROR: %s: no bytecode version}\n", source_path);
    engine_exit(EXIT_UNASSEMBLED);
  }
  w->heap_top = NodeGlobalTop(w->choice);
  if (!qread1(w,qfile,&X(0))) goto bad_header;
  t = X(0);
  DEREF(t, t);
  if (!TaggedIsSTR(t) || TaggedToHeadfunctor(t) != functor_archive) goto bad_header;
  DerefArg(h, t, 1);
  if (h != hash) {
    fprintf(stderr, "{ERROR: %s: archive %s is %s, linked against %s: relink it}\n",
            outer_path, path, TaggedIsATM(h) ? GetString(h) : "?", GetString(hash));
    engine_exit(EXIT_UNASSEMBLED);
  }
  if (!CBOOL__SUCCEED(archive_header, t)) goto bad_header;
  for (size_t i = 0; i < used_len; i++) {
    tagged_t *u = &used[4*i];
    tagged_t a = archive_mod_hash(u[2]);
    if (a != u[3]) {
      fprintf(stderr, "{ERROR: %s: archive %s %s %s/%s with interface %s: relink it}\n",
              outer_path, path, a == (tagged_t)0 ? "has no" : "does not have",
              GetString(u[0]), GetString(u[1]), GetString(u[3]));
      engine_exit(EXIT_UNASSEMBLED);
    }
  }
  free(used);
  w->heap_top = NodeGlobalTop(w->choice);
  CVOID__CALL(load_ql_terms, qfile);
  pop_qlinfo(NULL);
  fclose(qfile);

  strcpy(source_path, outer_path);
  CBOOL__PROCEED;
 bad_header:
  fprintf(stderr, "{ERROR: %s: not a bytecode archive}\n", source_path);
  engine_exit(EXIT_UNASSEMBLED);
  CBOOL__FAIL;
}

/* The trailer of a standalone executable (ciaoc -S): its bytecode is
   appended after the engine, followed by these EXEC_TRAILER_LEN bytes:
   EXEC_TRAILER_MAGIC and the offset of the bytecode (decimal, padded
   with zeros), then a newline (see exemaker.pl) */
#define EXEC_TRAILER_MAGIC "CIAO-BYTECODE-AT:"
#define EXEC_TRAILER_LEN 40

/* Open the executable file and find its bytecode (by its trailer):
   *stream at its start, *len its length; else a usage message (an
   engine with no bytecode) */
static void open_exec_bytecode(const char *file, FILE **stream, intmach_t *len) {
  char trailer[EXEC_TRAILER_LEN+1];
  size_t magic_len = strlen(EXEC_TRAILER_MAGIC);
  struct stat data;
  long offset;
#if defined(_WIN32) || defined(_WIN64)
  /* X_OK is not valid in some Windows/MinGW versions */
  if (access(file, F_OK) != 0) { *stream = NULL; return; }
#else
  if (access(file, X_OK) != 0) { *stream = NULL; return; }
#endif
  if (stat(file,&data) != 0 || data.st_size < EXEC_TRAILER_LEN) goto usage;
  *stream = fopen(file,"rb");
  if (*stream == NULL) {
    fprintf(stderr,"%s: unable to open for read\n", file);
    engine_exit(1);
  }
  if (fseek(*stream, data.st_size - EXEC_TRAILER_LEN, SEEK_SET) != 0 ||
      fread(trailer, 1, EXEC_TRAILER_LEN, *stream) != EXEC_TRAILER_LEN ||
      strncmp(trailer, EXEC_TRAILER_MAGIC, magic_len) != 0) {
    fclose(*stream);
    goto usage;
  }
  trailer[EXEC_TRAILER_LEN] = '\0';
  offset = atol(trailer + magic_len);
  if (offset <= 0 || offset > data.st_size - EXEC_TRAILER_LEN) {
    fclose(*stream);
    goto usage;
  }
  *len = (intmach_t)(data.st_size - EXEC_TRAILER_LEN - offset);
  fseek(*stream, offset, SEEK_SET);
  return;
 usage:
  fprintf(stderr, USAGE_STRING, file);
  engine_exit(1);
}

/* The directory of the engine (exec_engine_dir), for a host where the
   engine has no executable of its own (e.g., WebAssembly: the host
   knows where it put the engine's files) */
void eng_set_engine_dir(const char *dir) {
  if (exec_engine_dir != NULL) free(exec_engine_dir);
  exec_engine_dir = strdup(dir);
}

/* The directory of the engine (exec_engine_dir), NULL if it is not known
   (an executable not under <builddir>/eng/<eng>/objs/<cfg>/) */
const char *eng_engine_dir(void) {
  return exec_engine_dir;
}

/* (a linked image) its bytecode, in a section of it, booted from memory
   (instead of a file) */
void eng_set_boot_bytecode(const unsigned char *bc, size_t len) {
  boot_bytecode = bc;
  boot_bytecode_len = len;
}

extern char *ciao_suffix;

CBOOL__PROTO(load_boot, const char *boot_path, const char *exec_path) {
  FILE *qfile = NULL;
  intmach_t file_len = -1;

  if (boot_bytecode != NULL) {
    /* A linked image: its own bytecode, from memory */
    if (exec_path != NULL) expand_file_name(exec_path,TRUE,source_path);
    CVOID__CALL(load_ql_files, NULL, -1, boot_bytecode, boot_bytecode_len);
    CBOOL__PROCEED;
  } else if (boot_path == NULL) {
    /* No source path -- the bytecode appended to the executable itself
       (found by its trailer) */
    open_exec_bytecode(exec_path, &qfile, &file_len);
    if (qfile == NULL) { 
      fprintf(stderr,"%s: file not found\n", exec_path);
      CBOOL__FAIL;
    }
    expand_file_name(exec_path,TRUE,source_path);
  } else {
    expand_file_name(boot_path,TRUE,source_path);
#if defined(Win32)
    int i = strlen(source_path)-4;
    if (i > 0 && strcmp(source_path+i,".bat") == 0){
      int j;
      for (j = 1; ciao_suffix[j] && (i+j < MAXPATHLEN); j++) {
        source_path[i+j] = ciao_suffix[j];
      }
    } else if (i > 0 && strcmp(source_path+i, ciao_suffix) != 0) {
      strcat(source_path, ciao_suffix);
    }

    if (access(source_path,R_OK)) {
      source_path[strlen(source_path)-4] = '\0'; /* Take out ciao_suffix (.cpx) */
    }
#endif
    qfile = fopen(source_path,"rb");
    if (qfile == NULL) {
      fprintf(stderr, "%s: boot file not found\n", source_path);
      CBOOL__FAIL;
    }
  }

  /* We have a bootfile we can read from */
  CVOID__CALL(load_ql_files, qfile, file_len, NULL, 0);
  fclose(qfile);

  CBOOL__PROCEED;
}

/* ------------------------------------------------------------------------- */
/* winsock2 initialization (only for MinGW) */
/* NOTE: This is required not only for sockets but also for gethostname() */

#if defined(_WIN32) || defined(_WIN64)
#warning "TODO(MinGW): move socket code back to the engine?"
void init_winsock2(void) {
  /* Initialize winsock2 */
  WSADATA wsaData;
  int iResult = WSAStartup(MAKEWORD(2,2), &wsaData);
  if (iResult != NO_ERROR) {
    fprintf(stderr, "Error at WSAStartup()\n");
    engine_exit(1);
  }
}
#endif

/* ------------------------------------------------------------------------- */

extern char cwd[];

void ciao_initcode(void); /* initialize foreign interface definitions */

#if defined(Win32)
static void guess_win32_env(const char *boot_path,
                            const char *emulator);
#endif

/* Process engine options after "-C" argument */
/* TODO: locate -C backwards */
void engine_set_opts(const char **optv, int optc, const char **boot_path) {
  int i;
  quiet_flag_bool = FALSE;
  for (i = 0; i < optc; i++) {
    if (strcmp(optv[i],"-b") == 0) { /* TODO: optim_comp does not use -b */
      *boot_path = optv[++i];
    } else if (strcmp(optv[i],"-i") == 0) {
      interactive_flag_bool = TRUE;
    } else if (strcmp(optv[i],"-q") == 0) { /* To make quiet */
      quiet_flag_bool = TRUE;
    } else if (strcmp(optv[i],"-v") == 0) { /* To make verbose */
      quiet_flag_bool = FALSE;
#if defined(ABSMACH_OPT__profilecc) || defined(ABSMACH_OPT__profile_calls)
    } else if (profile__get_opt(optv[i])) { /* Profile option */
#endif
#if defined(DEBUG_TRACE)
    } else if (debug_trace__get_opt(optv[i])) { /* Debug trace option */
#endif
    } else if (strcmp(optv[i], "-C") != 0) { /* Ignore other "-C" */
      fprintf(stderr,"Warning: %s ignored\n",optv[i]);
    }
  }
}

void set_ciaoroot_directory(const char *boot_path, const char *exec_path);

void compute_cwd(void);
char *c_find_exec(const char *cmd);

void init_profile(void);
CVOID__PROTO(finish_profile);

void engine_init(const char *boot_path, const char *exec_path) {
  checkctypes();

#if defined(_WIN32) || defined(_WIN64)
  /* Initializations for MinGW */
  init_winsock2();
#endif  

  init_alloc();

  tzset();                                       /* Initialize time zone information */
  init_locks();                                  /* global, first of all! */

  init_timing();

#if defined(DEBUG_TRACE)
  RESET_COUNTER;
#endif

  compute_cwd();

  set_ciaoroot_directory(boot_path, exec_path);
  
  /* Global initializations */
  /*init_wrb_state_list();*/
  init_goal_desc_list();
  init_once();
  init_profile();
  /*init_worker_entry_table();*/
  init_some_bytecode();
  current_quiet_flag = quiet_flag_bool ? atom_on : atom_off;
  /*mem_prog_count = 0;*/

  ciao_initcode(); /* initialize foreign interface definitions */
  glb_init_each_time();
}

static bool_t get_execpath_(char *buffer, size_t size) {
#if defined(__linux__)/*||defined(__EMSCRIPTEN__)*/
  ssize_t len;
  len = readlink("/proc/self/exe", buffer, size - 1);
  if (len == -1) return FALSE;
  buffer[len] = '\0'; /* (readlink does not add it) */
  return TRUE;
#elif defined(__APPLE__)
  uint32_t len = size;
  return (_NSGetExecutablePath(buffer, &len) != -1);
#elif defined(_WIN32) || defined(_WIN64) /* MinGW */
  return (GetModuleFileName(NULL, buffer, size) != 0);
#else
  return FALSE;
  /* TODO: Missing support for other OS:
      - Solaris: getexecname()
      - FreeBSD: sysctl CTL_KERN KERN_PROC KERN_PROC_PATHNAME -1
      - BSD with procfs: readlink /proc/curproc/file
  */
#endif
}

/* Get executable path (when argv[0] is not reliable) */
char *get_execpath(void) {
  char buffer[MAXPATHLEN];
  size_t size = MAXPATHLEN;
  if (!get_execpath_(buffer, size)) return NULL;
  return strdup(buffer);
}

goal_descriptor_t *default_goal_desc;

int engine_start(int argc, char **argv) {
  int i;
  const char *boot_path = NULL;
  
  /* Split program options and engine options from engine arguments */
  int optc = 0;
  const char **optv = NULL;
  prolog_argc = argc;
  prolog_argv = argv;
  /* TODO: rewrite, user programs cannot use -C (JF) */
  for (i=1; i < argc; i++) { /* Detect the first "-C" */
    if (strcmp(argv[i], "-C") == 0) {
      /* set the number of program arguments */
      prolog_argc = i;
      /* skip "-C" */
      i++;
      /* engine options */
      optc = argc - i;
      optv = (const char **)&argv[i];
      break;
    }
  }

  /* Set the options */
  engine_set_opts(optv, optc, &boot_path);

  /* Locate full path of the engine executable */
  const char *exec_path = c_find_exec(argv[0]);
  if (exec_path == NULL) {
    exec_path = get_execpath(); /* Try the other method */
  }
  if (exec_path == NULL) {
    fprintf(stderr, "panic: could not find current executable path\n");
    return 1;
  }
  // fprintf(stderr, "[full emulator path: %s (argv[0]=%s)]\n", exec_path, argv[0]);
  /* TODO: test for standalone executables (-S)
       $ ciaoc -S hw
       $ ./hw
       $ ( P=`pwd`; cd /tmp; "$P"/hw )
       $ ( P=`pwd`; cd ..; "`basename "$P"`"/hw )
       $ ( export PATH=`pwd`:$PATH; cd ..; hw )
   */

  /* Initialize the engine */
  engine_init(boot_path, exec_path);

  /* Make the first wam.  We need it to load the ql's. Main thread
     is always goal # 0 */
  /* TODO: merge with OPTIM_COMP and avoid duplicated code with ciao_prolog.c */
  default_goal_desc = init_first_gd_entry();

  /* Load boot */
  WITH_WORKER(default_goal_desc->worker_registers, {
    if (CBOOL__SUCCEED(load_boot, boot_path, exec_path)) {
      intmach_t i;
      /* wam->next_insn set to boot code in local_init_each_time */
      /*w->choice->heap_top = w->heap_top;*/     /* Isn't this unnecessary? */
      /*  Fills in worker_entry */
      i = CFUN__EVAL(call_firstgoal, GET_ATOM("internals:boot"), default_goal_desc);
      return i;
    } else {
      return 1;
    }
  });
  return 0;
}

// #define USE_WINDOWS_REGISTRY 1

bool_t using_windows(void); /* system.c */

/* The Ciao root and the C headers directory of this engine, from the
   location of its executable when it follows the layout
   <root>/<builddir>/eng/<eng>/objs/<arch>/<exec> (that of the build
   and installation directories), so that a root works wherever it is
   moved.  NULL otherwise (e.g., an executable that contains the
   engine). */
static char *exec_ciaoroot = NULL;
static char *exec_c_headers_dir = NULL;

/* Copy of the first n characters of p followed by suffix */
static char *prefix_dup(const char *p, size_t n, const char *suffix) {
  size_t m = strlen(suffix);
  char *d = checkalloc_ARRAY(char, n + m + 1);
  memcpy(d, p, n);
  memcpy(d + n, suffix, m + 1);
  return d;
}

/* Absolute path of p, with / as separator (allocated with malloc), or
   NULL; on Windows, with the drive in lowercase, as expand_file_name()
   writes file names (so that the root is a prefix of them) */
static char *abs_exec_path(const char *p) {
#if defined(_WIN32) || defined(_WIN64) /* MinGW */
  char *r = _fullpath(NULL, p, 0);
  if (r != NULL) {
    char *c;
    for (c = r; *c != '\0'; c++) if (*c == '\\') *c = '/';
    if (r[0] >= 'A' && r[0] <= 'Z' && r[1] == ':') r[0] = r[0] - 'A' + 'a';
  }
  return r;
#else
  return realpath(p, NULL);
#endif
}

static void dirs_from_exec(const char *exec_path) {
  char *p = get_execpath();
  if (p == NULL && exec_path == NULL) return;
  char *r = abs_exec_path(p != NULL ? p : exec_path);
  free(p);
  if (r == NULL) return;
  /* s[i]: the (i+1)-th slash from the end; the components after them
     are exec, arch, "objs", eng, "eng", builddir */
  char *s[6];
  char *q = r + strlen(r);
  int i;
  for (i = 0; i < 6; i++) {
    while (q > r && *--q != '/') {}
    if (*q != '/' || q == r) break;
    s[i] = q;
  }
  if (i == 6 &&
      s[1]-s[2] == 5 && strncmp(s[2], "/objs", 5) == 0 &&
      s[3]-s[4] == 4 && strncmp(s[4], "/eng", 4) == 0) {
    exec_engine_dir = prefix_dup(r, s[2]-r, "");
    /* (a Ciao root has a core/ directory) */
    char *core = prefix_dup(r, s[5]-r, "/core");
    struct stat st;
    if (stat(core, &st) == 0 && S_ISDIR(st.st_mode)) {
      exec_ciaoroot = prefix_dup(r, s[5]-r, "");
      exec_c_headers_dir = prefix_dup(r, s[2]-r, "/include");
    }
    checkdealloc_ARRAY(char, strlen(core)+1, core);
  }
  free(r);
}

/* The separator of path lists (as extract_paths/2 splits them): ';' on
   Windows, where paths start with a drive (d:/...) */
#if defined(_WIN32) || defined(_WIN64)
#define PATH_LIST_SEP ';'
#else
#define PATH_LIST_SEP ':'
#endif

/* Search path for the C headers (directories separated by
   PATH_LIST_SEP): hdir, then each directory of srcs (eng_src_include,
   relative to root unless absolute, separated by ':'), whose headers
   are in <dir>/ciao/ */
static char *headers_path(const char *hdir, const char *srcs, const char *root) {
  size_t nhdir = strlen(hdir), nroot = strlen(root);
  size_t n = nhdir + 1;
  const char *p, *e;
  for (p = srcs; *p != '\0'; p = (*e == ':' ? e+1 : e)) {
    e = strchr(p, ':');
    if (e == NULL) e = p + strlen(p);
    n += 1 + (e-p) + (*p != '/' ? nroot+1 : 0);
  }
  char *d = checkalloc_ARRAY(char, n);
  char *q = d;
  memcpy(q, hdir, nhdir); q += nhdir;
  for (p = srcs; *p != '\0'; p = (*e == ':' ? e+1 : e)) {
    e = strchr(p, ':');
    if (e == NULL) e = p + strlen(p);
    if (e == p) continue;
    *q++ = PATH_LIST_SEP;
    if (*p != '/') { memcpy(q, root, nroot); q += nroot; *q++ = '/'; }
    memcpy(q, p, e-p); q += e-p;
  }
  *q = '\0';
  return d;
}

/* Find out CIAOROOT directory */
void set_ciaoroot_directory(const char *boot_path, const char *exec_path) {
  dirs_from_exec(exec_path);
  /* Use CIAOROOT variable from the environment */
  ciaoroot_directory = getenv("CIAOROOT");
  if (ciaoroot_directory != NULL) {
#if defined(_WIN32) || defined(_WIN64)
#warning "TODO(MinGW): check that normalize path of ciaoroot_directory is ok"
    const char *aux = ciaoroot_directory;
    ciaoroot_directory = checkalloc_ARRAY(char, MAXPATHLEN);
    expand_file_name(aux,TRUE,ciaoroot_directory);
#endif
  } else if (ciaoroot_directory == NULL) {
#if defined(Win32) && defined(USE_WINDOWS_REGISTRY)
    if (using_windows()) { /* running in a Windows non-cygwin shell */
      /* Obtain ciaoroot_directory from the Windows registry */
      /* (for Windows executables) and
         set a couple more of variables */
      
      /* These are for the Windows registry */
      HKEY SOFTWAREKey, CiaoPrologKey;
      DWORD buffer_size = MAXPATHLEN;
      char aux[MAXPATHLEN];

      ciaoroot_directory = checkalloc_ARRAY(char, MAXPATHLEN);
     
      if (( RegOpenKeyEx(HKEY_LOCAL_MACHINE, TEXT("SOFTWARE"), 0, KEY_READ,
                         &SOFTWAREKey) == ERROR_SUCCESS ) &&
          ( RegOpenKeyEx(SOFTWAREKey, TEXT("Ciao Prolog"), 0, KEY_READ,
                         &CiaoPrologKey) == ERROR_SUCCESS ) &&
          ( RegQueryValueEx(CiaoPrologKey, TEXT("ciaoroot"), NULL, NULL,
                            (LPBYTE)aux, &buffer_size) == ERROR_SUCCESS )) {
#if defined(_WIN32) || defined(_WIN64)
#warning "TODO(MinGW): check that normalize path of ciaoroot_directory is ok"
        expand_file_name(aux,TRUE,ciaoroot_directory);
        // strncpy(ciaoroot_directory, aux, MAXPATHLEN);
#else
        cygwin_conv_to_full_posix_path(aux, ciaoroot_directory);
#endif
        RegCloseKey(SOFTWAREKey);
        RegCloseKey(CiaoPrologKey);
      } else if (boot_path != NULL) { // else open the emulator itself
        fprintf(stderr,
                "%s\n%s\n",
                "Registry key not found. Please remember to install Ciao Prolog",
                "or to set the CIAOROOT environment variable!");
        engine_exit(1);
      }

      /* TODO: Guess only in this case? (CIAOROOT not defined) */
      guess_win32_env(boot_path, exec_path);
    } else {
#endif
      /* The root of this engine, or else unknown ("": no library
         directories nor bundles of a root; programs that need them
         outside the tree set CIAOROOT) */
      ciaoroot_directory = (exec_ciaoroot != NULL ? exec_ciaoroot : "");
#if defined(Win32) && defined(USE_WINDOWS_REGISTRY)
    }
#endif
  }
  
  /* If there is a CIAOHDIR variable, we always use its value */
  c_headers_directory = getenv("CIAOHDIR");
  if (c_headers_directory != NULL) {
#if defined(_WIN32) || defined(_WIN64)
#warning "TODO(MinGW): check that normalize path of c_headers_directory is ok"
    const char *aux = c_headers_directory;
    c_headers_directory = checkalloc_ARRAY(char, MAXPATHLEN);
    expand_file_name(aux,TRUE,c_headers_directory);
#endif
  } else { /* c_headers_directory == NULL */
    /* Those of this engine, or else unknown ("") */
    c_headers_directory = (exec_c_headers_dir != NULL ? exec_c_headers_dir : "");
  }

  c_headers_path = headers_path(c_headers_directory, eng_src_include, ciaoroot_directory);
}

char *c_paths_insert_new(const char *envpath, const char *path);

#if defined(Win32)

#if defined(_WIN32) || defined(_WIN64) /* MinGW */
int setenv(const char *name, const char *value, int overwrite);
#endif

/* Guess values for PATH and SHELL environment variables on Win32
   (based on ciaoroot_directory and exec_path)

   We assume that ciaoengine.exe (if there is any), cygwin.dll, and
   sh.exe are in the same directory. The PATH should include the bin/
   directory under the Windows distribution. If not assigned by the
   user, we assign the SHELL variable to the sh.exe binary in that
   directoy.
 */
static void guess_win32_env(const char *boot_path,
                            const char *exec_path) {
  static const char *shexe = "/sh.exe";
  char path[MAXPATHLEN];

  /* Try guessing value for binary path */
  char *binpath = NULL;
  if (boot_path != NULL ||
      exec_path == NULL /* TODO: for ciao_prolog.c; try something better */
      ) {
    extern char *eng_os;
    extern char *eng_architecture;
    static const char *rel_builddir = "build";

    /* Construct the <builddir>/eng/<eng_name>/objs/<eng_cfg> directory */

    /* We need the library directory here.  It either points to an
       installation directory, and it is stored in the Windows registry, or
       exists because we got it from an environment variable, or we
       reverted to the "current directory", for "packed"
       distributions.  The last one not yet implemented. */

    /* Guess the directory where the engine lives */
    /* TODO: Use getplatformdeb */
    strcpy(path, ciaoroot_directory);
    strcat(path, rel_builddir);
    strcat(path, "/eng/"); 
    strcat(path, "ciaoengine");
    strcat(path, "/objs/"); 
    strcat(path, eng_os);
    strcat(path, eng_architecture);
    if (access(path, F_OK)) { 
      /* Does not exist --- look in the libdir itself */
      strcpy(path, ciaoroot_directory);
    }
    binpath = path;    
  } else if (exec_path != NULL) { /* open the emulator itself */
    // SHELL and PATH are relative to the emulator directory
    char *aux;
    expand_file_name(exec_path,TRUE,path); /* changes \ to / */
    aux = (char*)strrchr(path,'/');
    if (aux != NULL) {
      *aux = '\0';
      if (strchr(path,'/') != NULL) { /* TODO: allow? */
        binpath = path;
      }
    }
  }

  /* Found a candidate for binpath */
  if (binpath != NULL) {
    /* Add to PATH */
    char *envpath = getenv("PATH");
    if (envpath == NULL) envpath = "";
    char *new_envpath = c_paths_insert_new(envpath, binpath);
    if (new_envpath != NULL) { /* replace */
      setenv("PATH", new_envpath, 1);
      free(new_envpath);
    }
    
    if (!getenv("SHELL")) { /* Guess SHELL value */
      char *shell = (char*)malloc((strlen(path) + strlen(shexe) + 1) * sizeof(char));
      strcpy(shell, path);
      strcat(shell, shexe);
      setenv("SHELL", shell, 1);
      free(shell);
    }
  }
}
#endif

CVOID__PROTO(engine_finish) {
  CVOID__CALL(finish_profile);
  fflush(NULL);
}

void engine_exit(int result) {
  if (default_goal_desc != NULL) {
    WITH_WORKER(default_goal_desc->worker_registers, {
      CVOID__CALL(engine_finish);
    });
  }
  exit(result);
}
