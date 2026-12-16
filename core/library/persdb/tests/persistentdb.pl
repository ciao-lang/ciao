:- module(persistentdb, [main/0], [assertions, unittestdecls, fsyntax, datafacts]).

:- use_module(engine(io_basic), [nl/0]).
:- use_module(library(format)).
:- use_module(library(system)).
:- use_module(library(terms)).

:- use_module(ciaobld(ciaoc_aux), [invoke_ciaoc/1]).
:- use_module(engine(stream_basic)).
:- use_module(library(process)).
:- use_module(library(pathnames), [path_concat/3]).
:- use_module(library(system_extra), [mktempdir_in_tmp/2, rmtempdir/1]).

:- data where_command/2 .
% The programs are compiled and run in a fresh temporary directory, so
% that their persistent data ('./pers_queue') is neither written in the
% working directory of the tests nor kept from an earlier run
:- data run_dir/1.

command_name(queue).
command_name(example_dynamic).
command_name(example_static).

initialize :-
    ( absolute_file_name(library(persdb), PersDB,
          [file_type(source), access(read)]),
      atom_concat(Dir, 'persdb.pl', PersDB),
      command_name(Command),
      atom_concat([Dir, 'tests/', Command], WCommand),
      assertz_fact(where_command(Command,WCommand)),
      fail
    ; true
    ).

:- test main.

main :- 
    initialize,
    mktempdir_in_tmp('persdb_tests_XXXXXX', Tmp),
    retractall_fact(run_dir(_)),
    assertz_fact(run_dir(Tmp)),
    format("Compiling queue~n", []),
    compile_command(queue, Queue),
    format("Starting queue process~n", []),
    process_call(Queue, [], [cwd(Tmp), stdin(stream(Stdin)), background(QueueP)]),
    format(Stdin, "in(~a).~n", [a]),
    format(Stdin, "in(~a).~n", [b]),
    format(Stdin, "halt.~n", []),
    flush_output(Stdin),
    close(Stdin),
    process_join(QueueP),
    nl,
    format("Waiting for next persdb test~n~n", []),
    pause(1),
    ex_s_main,      
    nl,
    format("Waiting for next persdb test~n~n", []),
    pause(1),
    ex_d_main,
    rmtempdir(Tmp),
    format("Not doing more persdb/queue tests! Please write some more!~n",[]).

% Compile Command into the run directory, as Exec
compile_command(Command, Exec) :-
    where_command(Command, Src),
    run_dir(Tmp),
    path_concat(Tmp, Command, Exec),
    % TODO: '-x' is needed because the test program lives in lib/ or library/!
    %   (this seems a bug)
    invoke_ciaoc(['-x', '-o', Exec, Src]).

ex_s_main :-
    format("Compiling an static example of persdb~n", []),
    compile_command(example_static, Static),
    format("Starting static example process~n", []),
    sub_main(Static, 5), nl.

ex_d_main :-
    format("Compiling a dynamic example of persdb~n", []),
    compile_command(example_dynamic, Dynamic),
    format("Starting dynamic example process~n", []),
    sub_main(Dynamic, 5), nl.


sub_main(Command, N) :-
    N > 0, !,
    run_dir(Tmp),
    process_call(Command, [], [cwd(Tmp), stdin(stream(Stdin)), background(P)]),
    pause(1),
    number_codes(N,CN), atom_codes(AN,CN),
    format(Stdin, "~a.~n", [AN]),
    flush_output(Stdin),
    close(Stdin),
    process_join(P),
    N1 is N - 1,
    sub_main(Command, N1).
sub_main(_,_).





 %%         format("Restarting queue process~n", []),
 %%         exec(Queue, Stdin1, Stdout1),
 %%         format(Stdin1, "out.~n",[]),
 %%         get_line(Stdout1, OutAt1),
%%        format(Stdin1, "halt.~n", []).
%%        format("read first: ~s~n", [OutAt1]).
 %%         format(Stdin1, "out.~n",[]),
 %%         read(Stdout1, OutAt2),
 %%         format(Stdin1, "halt.~n",[]),
 %%         (
 %%             [OutAt1, OutAt2] = [At1, At2] ->
 %%              format("Ok with persistent predicates~n", [])
 %%         ;
 %%             format("Problems with persistent predicates: wrote ~w, read ~w~n",
 %%             [[At1, At2], [OutAt1, OutAt2]])
 %%         ).
