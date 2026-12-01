:- module(_, [main/1], [assertions, foreign_interface]).

:- doc(title, "Run-daemon").
:- doc(author, "Jose F. Morales").

:- doc(module, "This is an auxiliary command used to start
   any other executable as a daemon process.

   Usage:
   @begin{itemize}
   @item Start the daemon:
@begin{verbatim}
rundaemon LOCKFILE EXECPATH <Args>
@end{verbatim}
   @item Stop the daemon on POSIX:
@begin{verbatim}
kill `cat LOCKFILE`
@end{verbatim}
   @end{itemize}
   On native Windows the lock file records the process identity and
   remains open for the lifetime of the target process. Use
   @tt{rundaemon --pid LOCKFILE} to read the live PID and
   @tt{rundaemon --stop LOCKFILE STATUS} to stop that process.
   ").

:- doc(bug, "Use @lib{process} instead, see support for @tt{setuid}
   flag. What is really missing there is a lock file").

:- use_foreign_source(.(rundaemon)).

:- trust pred run_daemon(in(LockFile), in(ExecPath), in(Args))
       :: atm * atm * list(atm) + foreign_low(run_daemon).

:- trust pred windows_daemon_pid(+atm, -int) + foreign_low(windows_daemon_pid).
:- trust pred windows_stop_daemon(+atm, +int) + foreign_low(windows_stop_daemon).

:- use_module(library(system), [using_windows/0]).
:- use_module(engine(io_basic), [display/1]).
:- use_module(ciaobld(cpx_process), [cpx_process_command/4]).

main(['--pid', LockFile]) :- using_windows, !,
    windows_daemon_pid(LockFile, Pid),
    % Machine-readable output for the parent process.
    display(Pid).
main(['--stop', LockFile, StatusAtom]) :- using_windows, !,
    atom_codes(StatusAtom, Codes),
    number_codes(Status, Codes),
    windows_stop_daemon(LockFile, Status).
main([LockFile, ExecPath|Args]) :-
    ( using_windows, atom_concat(_, '.cpx', ExecPath) ->
        cpx_process_command(ExecPath, Args, Program, ProgramArgs)
    ; Program = ExecPath, ProgramArgs = Args
    ),
    run_daemon(LockFile, Program, ProgramArgs).
