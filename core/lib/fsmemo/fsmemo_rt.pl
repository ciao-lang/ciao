:- module(fsmemo_rt, [], [assertions, dcg, regtypes, fsyntax, hiord, datafacts]).

:- doc(title, "Runtime for fsmemo").
:- doc(author, "Jose F. Morales").

:- use_module(library(port_reify), [once_port_reify/2, port_call/1]).
:- use_module(library(system),
    [file_exists/1, file_property/2, copy_file/3, delete_file/1, touch/1]).
:- use_module(library(system), [modif_time/2, modif_time0/2]).
:- use_module(library(stream_utils), [file_to_bytes/2]).

:- include(library(fsmemo/fsmemo_defs)).

% ---------------------------------------------------------------------------

:- doc(section, "Task status").

% task_status(Key, Status), where Status is one of:
%
%   processing  the task is being evaluated (used to detect cycles)
%   changed     the task was run and its target does not have the same
%               contents that it had before
%   unchanged   the target is up to date and its contents are the ones
%               that the tasks depending on it have already seen (either
%               because nothing had to be done, or because running the
%               task produced the very same contents)
%
% Note that a task can be run and still be 'unchanged'. This is what
% keeps a change in one file from invalidating every other file that
% depends on globally resolved data (e.g., in a manual, editing the
% text of one module does not alter the references of any other, so
% only that module has to be translated again).

:- data task_status/2.

set_status(Key, Status) :-
    retractall_fact(task_status(Key, _)),
    assertz_fact(task_status(Key, Status)).

clean_status :-
    retractall_fact(task_status(_, _)).

% ---------------------------------------------------------------------------

:- doc(section, "Running tasks").

:- export(fsmemo_call/1).
:- pred fsmemo_call(Tasks) # "Runs the tasks preserving the dependency
   order and reusing already computed results. A task is run when the
   contents produced by some of the tasks it depends on changed, or
   when its target is older than what it depends on.".

fsmemo_call(Tasks) :-
    clean_status,
    once_port_reify(eval_tasks(Tasks, _), Port),
    clean_status,
    port_call(Port).

% eval_tasks(+Tasks, -Changed)
% Changed is 'changed' if the target of any of the tasks changed
eval_tasks(Tasks, Changed) :- eval_tasks_(Tasks, unchanged, Changed).

eval_tasks_([], Changed, Changed).
eval_tasks_([Task|Tasks], Changed0, Changed) :-
    eval_task(Task, Changed1),
    join_changed(Changed0, Changed1, Changed2),
    eval_tasks_(Tasks, Changed2, Changed).

join_changed(changed, _, changed) :- !.
join_changed(_, changed, changed) :- !.
join_changed(_, _, unchanged).

% eval_task(+Task, -Changed)
eval_task(true, Changed) :- !, % (no target, nothing to do)
    Changed = unchanged.
eval_task(Task, Changed) :-
    get_task_key(Task, Key),
    ( task_status(Key, Status) ->
        ( Status = processing ->
            throw(error(cycle(Task), fsmemo_call/1))
        ; Changed = Status % already evaluated
        )
    ; Task = 'SOURCE'(_) ->
        % Sources are not computed; whether a target that uses them is
        % outdated is decided by the modification times
        ( key_to_file(Key, File), file_exists(File) ->
            set_status(Key, unchanged),
            Changed = unchanged
        ; throw(error(missing_source(Key), fsmemo_call/1))
        )
    ; set_status(Key, processing),
      'fsmemo.deps'(Task, Deps),
      eval_tasks(Deps, DepChanged),
      ( DepChanged = unchanged,
        newer_data(Deps, Key) ->
          Changed = unchanged % no need to recompute
      ; run_and_check(Task, Key, Changed)
      ),
      set_status(Key, Changed)
    ).

% Run the task and find out whether its target really changed. When it
% did not, the previous file is put back, so that its modification time
% goes on telling when the contents last changed (and not merely when
% the task was last run). This is what keeps the tasks that depend on
% it from being recomputed for nothing. Note that the time at which
% the task itself last ran is not lost, it is just kept elsewhere,
% which is what touch_run_stamp/1 below is for (see
% run_stamp_filename/2).
run_and_check(Task, Key, Changed) :-
    key_to_file(Key, File),
    ( comparable_target(File) ->
        prev_filename(File, Prev),
        copy_file(File, Prev, [overwrite, timestamp]),
        once_port_reify(run_task(Task), Port),
        ( Port = success, same_file_contents(Prev, File) ->
            copy_file(Prev, File, [overwrite, timestamp]),
            touch_run_stamp(File),
            Changed = unchanged
        ; del_run_stamp(File),
          Changed = changed
        ),
        del_file_nofail(Prev),
        port_call(Port)
    ; run_task(Task),
      del_run_stamp(File),
      Changed = changed
    ).

run_task(Task) :-
    ( Task = true -> true
    ; 'fsmemo.run'(Task) -> true
    ; throw(error(failed(Task), fsmemo_call/1))
    ).

% ---------------------------------------------------------------------------

:- doc(section, "Detecting that a target did not really change").

% Targets bigger than this are not compared, and thus assumed to have
% changed. This keeps big results (e.g., a PDF) from being loaded in
% memory; they are final results and nothing depends on them, so
% treating them as changed costs nothing (and never misses a change).
max_compared_size(1048576). % 1MB

% The target exists and is small enough to be compared
comparable_target(File) :-
    file_exists(File),
    file_size(File, Size),
    max_compared_size(Max),
    Size =< Max.

% Where the previous contents of a target are kept while its task runs
prev_filename(File, Prev) :- atom_concat(File, '.fsmemo-prev', Prev).

% When a task runs and produces the same contents that its target
% already had, the target keeps its old modification time (see
% run_and_check/3), which then no longer corresponds to when the task
% last ran.  Those are two different things, i.e., "have the contents
% changed?", asked by whatever depends on this target, and "is this
% task up to date?", asked of the target itself. The issue here is
% that one modification time cannot answer both, since the first needs
% the time to be left as is, and the second needs it moved forward. If
% only the target is used, a source edit that does not change the
% output makes the task run again on *every* later build, since the
% source stays newer than a target whose time never advances.
%
% To solve this, the time of the last run is kept apart, in an empty
% file beside the target, and only for the targets that need it. Note
% that a task whose output did change has a fresh target, which
% already covers both cases and thus does not need the auxiliary file.
%
% Keeping the stamp beside the target has one drawback, for a target
% that is not final and yet lives in a directory that is published. In
% lpdoc that is the case of the .htmlmeta file, which other manuals
% read to resolve cross references: a built ciao.html/ then contains
% an empty ciao.htmlmeta.fsmemo-run as well. Cleaning removes it,
% since it eraes the whole output directory, but installing would
% carry it along. Letting the caller say where stamps are to be kept
% (for lpdoc, the cache directory) would avoid this, at the cost of
% changing the fsmemo interface.
run_stamp_filename(File, Stamp) :- atom_concat(File, '.fsmemo-run', Stamp).

touch_run_stamp(File) :-
    run_stamp_filename(File, Stamp),
    touch(Stamp).

del_run_stamp(File) :-
    run_stamp_filename(File, Stamp),
    del_file_nofail(Stamp).

same_file_contents(F1, F2) :-
    file_exists(F1), file_exists(F2),
    file_size(F1, S), file_size(F2, S), % (cheap check first)
    file_to_bytes(F1, B1),
    file_to_bytes(F2, B2),
    B1 == B2.

file_size(File, Size) :- file_property(File, size(Size)).

del_file_nofail(File) :-
    ( file_exists(File) -> delete_file(File) ; true ).

% ---------------------------------------------------------------------------

:- doc(section, "Keys and modification times").

get_task_keys([], []).
get_task_keys([Task|Xs], [Key|Ys]) :-
    get_task_key(Task, Key),
    get_task_keys(Xs, Ys).

get_task_key(Task, Key) :-
    Task = 'SOURCE'(AbsFile),
    !, % (special entry)
    Key = AbsFile.
get_task_key(Task, Key) :-
    'fsmemo.key'(Task, Key).

newer_data(Deps, Key) :-
    key_to_file(Key, File),
    file_exists(File),
    modif_time0(File, TargetTime),
    % The later of "when the contents changed" and "when the task ran";
    % modif_time0/2 gives 0 for the stamp when there is none, which is
    % the usual case (see run_stamp_filename/2).
    run_stamp_filename(File, Stamp),
    modif_time0(Stamp, StampTime),
    Time is max(TargetTime, StampTime),
    newer_data_(Deps, Time).

newer_data_([], _) :- !.
newer_data_([Dep|Deps], Time) :-
    newer_data__(Dep, Time),
    newer_data_(Deps, Time).

% The target is newer than everything it depends on.
%
% Modification times have a resolution of one second at best (two on
% some file systems), so 'newer' is checked differently depending on
% what the dependency is:
%
%  - For a source, strictly: an edit landing in the same second in
%    which the target was written cannot be told apart from one made
%    just before, so the file has to be read again. This is cheap,
%    because a source that did not really change produces the same
%    target, and then nothing that depends on it is recomputed.
%
%  - For the target of another task, not strictly: within a single run
%    targets are written right after the ones they depend on, very
%    often in the same second, and requiring them to be strictly newer
%    would recompute everything on every run. It is not needed either:
%    whether such a dependency really changed is already known exactly
%    (see run_and_check/3), and is checked before this.
%
% (This is deliberately not library(compiler/up_to_date), which is
% shared with other tools.)
newer_data__(Dep, Time) :-
    ( Dep = 'SOURCE'(File) ->
        modif_time(File, DepTime),
        DepTime < Time
    ; get_task_key(Dep, DepKey),
      key_to_file(DepKey, DepFile),
      modif_time0(DepFile, DepTime),
      DepTime =< Time
    ).

key_to_file(X,X). % we assume that Keys are absolute file names
