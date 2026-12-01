/* (C code for rundaemon.pl) */

#include <sys/stat.h>
#include <stdlib.h>
#include <string.h>
#include <stdio.h>
#include <fcntl.h>
#include <signal.h>
#include <unistd.h>

#if defined(_WIN32) || defined(_WIN64)
#include <windows.h>
#endif

#include <ciao/eng.h>
#include <ciao/os_defs.h>

#if defined(_WIN32) || defined(_WIN64)
/* Native process creation (Windows) */

extern char *win32_quote_args(const char **argv);

static bool_t process_creation_time(HANDLE process, unsigned long long *creation) {
  FILETIME created, exited, kernel, user;
  if (!GetProcessTimes(process, &created, &exited, &kernel, &user)) return FALSE;
  *creation = ((unsigned long long)created.dwHighDateTime << 32) | created.dwLowDateTime;
  return TRUE;
}

/* Require the PID and creation time to match so a stale file cannot
   identify a later process that happens to have the same PID. */
static HANDLE open_daemon(const WCHAR *lock_path, DWORD access, DWORD *pid) {
  DWORD share = FILE_SHARE_READ | FILE_SHARE_WRITE | FILE_SHARE_DELETE;
  HANDLE writable = CreateFileW(lock_path, GENERIC_WRITE, share, NULL,
      OPEN_EXISTING, FILE_ATTRIBUTE_NORMAL, NULL);
  if (writable != INVALID_HANDLE_VALUE) {
    CloseHandle(writable);
    return NULL; /* A live daemon denies other writers. */
  }
  if (GetLastError() != ERROR_SHARING_VIOLATION) return NULL;

  HANDLE lock = CreateFileW(lock_path, GENERIC_READ,
      share, NULL,
      OPEN_EXISTING, FILE_ATTRIBUTE_NORMAL, NULL);
  if (lock == INVALID_HANDLE_VALUE) return NULL;

  char record[96];
  DWORD count;
  BOOL read_ok = ReadFile(lock, record, sizeof(record) - 1, &count, NULL);
  CloseHandle(lock);
  if (!read_ok) return NULL;
  record[count] = '\0';

  unsigned long long expected;
  if (sscanf(record, "%lu%llu", pid, &expected) != 2 || *pid == 0) return NULL;

  HANDLE process = OpenProcess(access | PROCESS_QUERY_LIMITED_INFORMATION | SYNCHRONIZE, FALSE, *pid);
  if (process != NULL) {
    unsigned long long actual;
    if (!process_creation_time(process, &actual) || actual != expected ||
        WaitForSingleObject(process, 0) != WAIT_TIMEOUT) {
      CloseHandle(process);
      process = NULL;
    }
  }
  return process;
}

bool_t win32_start_daemon(const char *lockfile, const char **argv) {
  WCHAR lock_path[MAXPATHLEN], application[MAXPATHLEN], directory[MAXPATHLEN];
  if (!MultiByteToWideChar(CP_UTF8, MB_ERR_INVALID_CHARS, lockfile, -1, lock_path, MAXPATHLEN) ||
      !MultiByteToWideChar(CP_UTF8, MB_ERR_INVALID_CHARS, argv[0], -1, application, MAXPATHLEN))
    return FALSE;

  SECURITY_ATTRIBUTES inherit = { sizeof(inherit), NULL, TRUE };
  /* Only create our own lock file. Windows removes it when its last
     handle closes. */
  HANDLE lock = CreateFileW(lock_path, GENERIC_WRITE | DELETE,
      FILE_SHARE_READ | FILE_SHARE_DELETE, NULL, CREATE_NEW,
      FILE_ATTRIBUTE_NORMAL | FILE_FLAG_DELETE_ON_CLOSE, NULL);
  if (lock == INVALID_HANDLE_VALUE) {
    DWORD error = GetLastError(), pid;
    HANDLE existing = open_daemon(lock_path, 0, &pid);
    if (existing != NULL) {
      CloseHandle(existing);
      return TRUE;
    }
    fprintf(stderr, "rundaemon: cannot create lock file '%s' (Windows error %lu)\n", lockfile, error);
    return FALSE;
  }

  HANDLE null_stream = CreateFileW(L"NUL", GENERIC_READ | GENERIC_WRITE,
      FILE_SHARE_READ | FILE_SHARE_WRITE, &inherit, OPEN_EXISTING, FILE_ATTRIBUTE_NORMAL, NULL);
  STARTUPINFOEXW startup = { 0 };
  PROCESS_INFORMATION process = { 0 };
  SIZE_T attribute_size = 0;
  LPPROC_THREAD_ATTRIBUTE_LIST attributes = NULL;
  WCHAR *command_line = NULL;
  bool_t attributes_ready = FALSE;
  bool_t success = FALSE;
  if (null_stream == INVALID_HANDLE_VALUE) goto done;

  InitializeProcThreadAttributeList(NULL, 1, 0, &attribute_size);
  attributes = malloc(attribute_size);
  if (attributes == NULL || !InitializeProcThreadAttributeList(attributes, 1, 0, &attribute_size))
    goto done;
  attributes_ready = TRUE;

  /* Only inherit the handle backing the three standard streams. */
  if (!UpdateProcThreadAttribute(attributes, 0, PROC_THREAD_ATTRIBUTE_HANDLE_LIST,
                                 &null_stream, sizeof(null_stream), NULL, NULL))
    goto done;
  startup.StartupInfo.cb = sizeof(startup);
  startup.StartupInfo.dwFlags = STARTF_USESTDHANDLES;
  startup.StartupInfo.hStdInput = null_stream;
  startup.StartupInfo.hStdOutput = null_stream;
  startup.StartupInfo.hStdError = null_stream;
  startup.lpAttributeList = attributes;

  DWORD directory_size = GetTempPathW(MAXPATHLEN, directory);
  if (directory_size == 0 || directory_size >= MAXPATHLEN) goto done;
  char *quoted = win32_quote_args(argv);
  int chars = MultiByteToWideChar(CP_UTF8, MB_ERR_INVALID_CHARS, quoted, -1, NULL, 0);
  if (chars > 0) command_line = malloc((size_t)chars * sizeof(WCHAR));
  BOOL converted = command_line != NULL &&
      MultiByteToWideChar(CP_UTF8, MB_ERR_INVALID_CHARS, quoted, -1, command_line, chars);
  free(quoted);
  if (!converted) goto done;

  /* Publish the process identity before its entry point can run. */
  if (!CreateProcessW(application, command_line, NULL, NULL, TRUE,
      DETACHED_PROCESS | CREATE_NEW_PROCESS_GROUP | CREATE_SUSPENDED | EXTENDED_STARTUPINFO_PRESENT,
      NULL, directory, &startup.StartupInfo, &process)) goto done;

  /* Keep the lock in the target, but do not pass it on to grandchildren. */
  HANDLE child_lock;
  if (!DuplicateHandle(GetCurrentProcess(), lock, process.hProcess, &child_lock,
                       0, FALSE, DUPLICATE_SAME_ACCESS)) goto done;

  unsigned long long creation;
  if (!process_creation_time(process.hProcess, &creation)) goto done;
  char record[96];
  int size = snprintf(record, sizeof(record), "%lu\n%llu\n", process.dwProcessId, creation);
  DWORD written;
  if (!WriteFile(lock, record, size, &written, NULL) || written != (DWORD)size ||
      !FlushFileBuffers(lock)) goto done;
  if (ResumeThread(process.hThread) == (DWORD)-1) goto done;
  success = TRUE;

done:
  if (!success) {
    fprintf(stderr, "rundaemon: cannot start '%s' (Windows error %lu)\n", argv[0], GetLastError());
    if (process.hProcess != NULL) TerminateProcess(process.hProcess, 1);
  }
  if (process.hThread != NULL) CloseHandle(process.hThread);
  if (process.hProcess != NULL) CloseHandle(process.hProcess);
  if (attributes_ready) DeleteProcThreadAttributeList(attributes);
  free(attributes);
  free(command_line);
  if (null_stream != INVALID_HANDLE_VALUE) CloseHandle(null_stream);
  CloseHandle(lock);
  return success;
}
#else
#if defined(__ANDROID__)
#define getdtablesize() sysconf(_SC_OPEN_MAX)
#endif

#define DAEMON_RUNNING_DIR "/tmp"

char *lock_file; /* path for lock file */

/* Save process PID in a lock file */
/* (use locks instead of O_EXCL, to avoid stale lock files) */
int write_lock_pid(void) {
  char str[256];
  int f;
  f = open(lock_file, O_RDWR|O_CREAT, 0640);
  if (f<0) exit(1);
  if (lockf(f,F_TLOCK,0)<0) return 0;

  sprintf(str, "%d\n", getpid());
  if (write(f, str, strlen(str)) < 0) { /* (ignored: the lock is taken) */ }
  return 1;
}

/* Forks the process and turn into a daemon */
void daemonize(void) {
  int i;
  int f;
  pid_t pid;

  /* already a daemon */
  if (getppid() == 1) return;

  pid = fork();
  if (pid < 0) { /* error */
    exit(1);
  }
  if (pid > 0) { /* parent, exit */
    exit(0);
  }

  /* (we are the child) */

  /* New SID for the child */
  setsid(); 

  /* Close all open file descriptors */
  for (i = getdtablesize(); i>=0; i--) {
    close(i);
  }

  /* Redirect 0,1,2 fd to /dev/null */
  f = open("/dev/null",O_RDWR); /* 0 */
  if (dup(f) < 0) { /* (ignored) */ } /* 1 */
  if (dup(f) < 0) { /* (ignored) */ } /* 2 */

  /* Change file permissions and running directory */
  umask(027);
  if (chdir(DAEMON_RUNNING_DIR) < 0) { /* (ignored: stays where it is) */ }

  /* Try write the lock */
  if (!write_lock_pid()) {
    exit(0); /* exit, assume that lock was taken */
  }

  /* Ignore signals: child, tty */
  signal(SIGCHLD, SIG_IGN);
  signal(SIGTSTP, SIG_IGN);
  signal(SIGTTOU, SIG_IGN);
  signal(SIGTTIN, SIG_IGN);
}
#endif

/* Partially copied from internals:$exec/9 -- merge */
CBOOL__PROTO(run_daemon)
{
  ERR__FUNCTOR("rundaemon:run_daemon", 3);
  tagged_t head, list;
  char *lock_file0;
  char *command;
  int args_n;
  char **args;

  /* Lockfile */
  DEREF(X(0), X(0));
  if (!TaggedIsATM(X(0))) {
    BUILTIN_ERROR(ERR_type_error(atom), X(0), 1);
  }
  lock_file0 = GetString(X(0));

  /* Get command */
  DEREF(X(1), X(1));
  if (!TaggedIsATM(X(1))) {
    BUILTIN_ERROR(ERR_type_error(atom), X(1), 2);
  }
  command = GetString(X(1));

  /* Compute number of arguments and check types */
  args_n = 0;
  DEREF(list, X(2));
  while(!IsVar(list) && TaggedIsLST(list)) {
    args_n++;
    DEREF(head, *TaggedToCar(list));
    if (!TaggedIsATM(head)) { /* We only allow atoms */
      BUILTIN_ERROR(ERR_type_error(atom), head, 3);
    }
    list = *TaggedToCdr(list);
    DEREF(list, list);
  }
  /* Make sure we had a real list */
  if (!(!IsVar(list) && TaggedIsATM(list) && (list == atom_nil))) {
    BUILTIN_ERROR(ERR_type_error(list), X(2), 3);
  }

  /* Allocate and fill array of command+arguments */
  args_n += 2; /* extra space for command and NULL */
  args = checkalloc_ARRAY(char *, args_n);

  int args_i = 0;
  args[args_i++] = command;

  DEREF(list, X(2));
  while(!IsVar(list) && TaggedIsLST(list)) {
    DEREF(head, *TaggedToCar(list));
    // printf("[%d]=%s\n", args_i, GetString(head));
    args[args_i++] = GetString(head);
    list = *TaggedToCdr(list);
    DEREF(list, list);
  }
  args[args_i] = NULL;

  /* Create lock file and detach the target process. */
#if defined(_WIN32) || defined(_WIN64)
  bool_t started = win32_start_daemon(lock_file0, (const char **)args);
  checkdealloc_ARRAY(char *, args_n, args);
  return started;
#else
  lock_file = strdup(lock_file0);
  daemonize();
  execv(args[0], args);
  /* not reachable */
  /* free(lock_file); */
  return FALSE;
#endif
}

/* The daemon of a lock file (Windows; no daemon otherwise) */

CBOOL__PROTO(windows_daemon_pid) {
#if defined(_WIN32) || defined(_WIN64)
  DEREF(X(0), X(0));
  WCHAR path[MAXPATHLEN];
  if (!TaggedIsATM(X(0)) ||
      !MultiByteToWideChar(CP_UTF8, MB_ERR_INVALID_CHARS, GetString(X(0)), -1, path, MAXPATHLEN))
    return FALSE;
  DWORD pid;
  HANDLE process = open_daemon(path, 0, &pid);
  if (process == NULL) return FALSE;
  CloseHandle(process);
  CBOOL__LASTUNIFY(IntvalToTagged(pid), X(1));
#else
  return FALSE;
#endif
}

CBOOL__PROTO(windows_stop_daemon) {
#if defined(_WIN32) || defined(_WIN64)
  DEREF(X(0), X(0));
  DEREF(X(1), X(1));
  WCHAR path[MAXPATHLEN];
  if (!TaggedIsATM(X(0)) || !TaggedIsSmall(X(1)) ||
      !MultiByteToWideChar(CP_UTF8, MB_ERR_INVALID_CHARS, GetString(X(0)), -1, path, MAXPATHLEN))
    return FALSE;
  DWORD pid;
  HANDLE process = open_daemon(path, PROCESS_TERMINATE, &pid);
  if (process == NULL) return FALSE;
  BOOL stopped = TerminateProcess(process, (UINT)GetSmall(X(1))) &&
      WaitForSingleObject(process, 10000) == WAIT_OBJECT_0;
  CloseHandle(process);
  return stopped;
#else
  return FALSE;
#endif
}
