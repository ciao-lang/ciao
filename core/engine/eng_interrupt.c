/*
 *  eng_interrupt.c
 *
 *  Interrupt handlers.
 *
 *  Copyright (C) 1996-2002 UPM-CLIP
 *  Copyright (C) 2020 Ciao Development Team
 */

#include <ciao/eng.h>

#include <sys/types.h>

/* Set to 1 to dump a native C backtrace on fatal signals (SIGSEGV/...). Debugging aid for
   engine crashes; when enabled it is still runtime-gated by the DBG_BT environment variable.
   Off by default (needs <execinfo.h>, POSIX). */
#define USE_SEGV_BACKTRACE 0
#if USE_SEGV_BACKTRACE
#include <stdlib.h>
#include <execinfo.h>
#include <unistd.h>
#endif

#include <ciao/os_signal.h>
#include <ciao/eng_interrupt.h>
#include <ciao/internals.h>
#include <ciao/eng_start.h>

static void abortmsg(int rc);

/* I/O predicate at ^C, else NULL */
/* Probably Shared, since only one worker should receive a ^C */
definition_t *int_address = NULL;

/* Interrupt an specific worker */
CVOID__PROTO(interrupt_worker, int signal_number) {
  SetCIntEvent();
#if defined(__linux__)||defined(__EMSCRIPTEN__)
/* From the manpage: Unlike on BSD systems, signals under Linux are reset to
  their default behavior when raised.  Therefore we have to SIGNAL()
  interrupt_h here again.  Be careful of restating which signals should
  interrupt_h respond to. */
#endif 
  if (int_address) SIGLONGJMP(abort_env, -1); 
}

static void interrupt_h(int signal_number) {
  /* exit if wam is not initialized */
  if (!in_abort_context) engine_exit(-1);

#if defined(OPTIM_COMP) && defined(USE_PROLOG_DEBUGGER)
  debug_status = 0;
#endif
  WITH_WORKER(get_my_worker(), {
    CVOID__CALL(interrupt_worker, signal_number);
  });
}

CVOID__PROTO(control_c_normal) {
#if !defined(OPTIM_COMP)
  // TODO:[oc-merge] needed?
  UnsetCIntEvent();
#endif
  if (Input_Stream_Ptr->isatty) {
    SIGNAL(SIGINT,interrupt_h);
  }
}

/* Non-control-C exception handling. --GB & MC */

/* set system exception signal handling */
void enable_conditions(void) {
  SIGNAL(SIGFPE,  abortmsg);
  SIGNAL(SIGSEGV, abortmsg);
  SIGNAL(SIGILL,  abortmsg);
#if defined(_WIN32) || defined(_WIN64)
  /* No SIGSYS and SYGBUS in MinGW */
#elif defined(__linux__)||defined(__EMSCRIPTEN__)
  /* Signal handlers in LINUX must reinstall the handler for the signal */
  SIGNAL(SIGBUS,  abortmsg);
  /* No SIGSYS ("bad systema call") signal in Linux */
#else
  SIGNAL(SIGBUS,  abortmsg);
  SIGNAL(SIGSYS, abortmsg);
#endif
#if defined(_WIN32) || defined(_WIN64)
  /* No SIGPIPE MinGW */
#else
  SIGNAL(SIGPIPE, SIG_IGN); /* handle EPIPE error codes ourselves (write()) */
#endif
}

static void abortmsg(int rc) {
  char message[1024];
  char *msg;
  switch(rc) {
  case SIGINT:
    msg = "interrupted";
    break;
  case SIGFPE:
    msg = "floating point exception";
    break;
  case SIGSEGV:
#if USE_SEGV_BACKTRACE
    if (getenv("DBG_BT")) {
      void *bt[64]; int n = backtrace(bt, 64);
      fprintf(stderr, "\n[DBG_BT] SIGSEGV C backtrace (%d frames):\n", n);
      backtrace_symbols_fd(bt, n, STDERR_FILENO);
      fflush(stderr);
    }
#endif
    msg = "segmentation violation";
    break;
  case SIGILL:
    msg = "illegal instruction";
    break;
#if defined(_WIN32) || defined(_WIN64)
#else
  case SIGBUS:
    msg = "bus error";
    break;
#if defined(__linux__)||defined(__EMSCRIPTEN__)
#else
  case SIGSYS:
    msg = "bad system call arg";
    break;
#endif
#endif
  default:
    snprintf(message, sizeof(message), "miscellaneous error condition: received signal number %d\n", rc);
    msg = message;
    break;
  }
  if (!in_abort_context) {
    /* No execution to abort (e.g., in the C host of a library image,
       outside ciao_boot_lib()): report it and take the default action
       of the signal (as with no handler), once this handler returns */
    fprintf(stderr, "{ERROR: %s}\n", msg);
    SIGNAL(rc, SIG_DFL);
    raise(rc);
    return;
  }
  PANIC_FAULT(msg);
}
