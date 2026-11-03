:- module(bundle_update, [], [assertions, fsyntax, hiord, datafacts]).

:- doc(title, "Update of fetched bundles").

:- doc(module, "Updates the bundles fetched with @tt{ciao get} in the
   top workspace (see @lib{bundle_fetch}) to their target commits, for
   @tt{ciao update}: the commit in the lock file of Ciao
   (@tt{ciao.lock}, e.g., in a snapshot or a release), or else the
   latest commit of master, from the repository each one was fetched
   from.

   The Ciao system must be a git clone; on a branch, it must not be
   behind its upstream.  Updates of Ciao itself (which may change the
   build system), and switching it to another branch, snapshot or
   release, are done with @tt{ciao-boot.sh update}, which then runs
   @tt{ciao update}.
   Nothing is changed when some bundle cannot be updated (local changes
   or local commits in a git checkout, an origin that cannot be
   fetched).

   The bundles to configure, build and install again are those that
   changed (all fetched bundles when Ciao itself changed since the last
   update), every bundle of the top workspace that depends on them
   (through required dependencies and present optional ones), and
   their groups (see @lib{bundle_group}), in dependency order.").

:- use_module(library(lists), [member/2, append/3]).
:- use_module(library(aggregates), [findall/3]).
:- use_module(library(pathnames), [path_concat/3, path_split/3]).
:- use_module(library(terms), [atom_concat/2]).
:- use_module(library(process), [process_call/3]).
:- use_module(library(system), [file_exists/1, directory_files/2,
    mktemp_in_tmp/2]).
:- use_module(library(system_extra), [mkpath/1]).
:- use_module(library(source_tree), [remove_dir/1]).
:- use_module(library(stream_utils), [file_to_string/2, string_to_file/2]).
:- use_module(engine(internals), [top_ciao_path/1, ciao_root/1,
    '$bundle_id'/1, '$bundle_srcdir'/2]).
:- use_module(library(vcs/vcs_git), [git_repo_at_dir/1]).
:- use_module(ciaobld(messages_aux), [normal_message/2]).
:- use_module(ciaobld(bundle_scan), [scan_bundles_at_path/1]).
:- use_module(ciaobld(manifest_compiler),
    [ensure_load_manifest_shallow/1]).
:- use_module(ciaobld(bundlehooks/bundleobj_rt), [obj_invoke/3]).
:- use_module(ciaobld(bundle_group), [bundle_group/2]).
:- use_module(ciaobld(bundle_fetch),
    [fetch_src/3, archive_commit/2, git_head/2,
     read_fetch_record/2, write_fetch_record/2,
     bundle_ref/2, origin_with_ref/3]).

% ---------------------------------------------------------------------------

:- export(bundle_update/1).
% Update the fetched bundles; Rebuild: the bundles to configure, build
% and install again, in dependency order
bundle_update(Rebuild) :-
    ciao_root(Root),
    check_root(Root),
    top_ciao_path(Ws),
    Fetched = ~fetched_bundles(Ws),
    Plans = ~findall(B-Plan, (member(B, Fetched), plan(Ws, B, Plan))),
    check_plans(Plans),
    Changed = ~findall(B, (member(B-Plan, Plans), apply_plan(Ws, B, Plan))),
    ( root_changed(Root, Ws) -> Changed2 = Fetched ; Changed2 = Changed ),
    ( Changed2 = [] ->
        Rebuild = []
    ; scan_bundles_at_path(Ws),
      Rebuild = ~rebuild_order(~affected(Ws, Changed2))
    ).

:- export(bundle_update_done/0).
% Record the commit of Ciao itself for the next update (if it is a git
% clone; also after ciao get)
bundle_update_done :-
    ciao_root(Root),
    ( git_repo_at_dir(Root) -> record_root_commit ; true ).

record_root_commit :-
    ciao_root(Root),
    top_ciao_path(Ws),
    git_head(Root, Commit),
    F = ~root_state_file(Ws),
    path_split(F, D, _),
    mkpath(D),
    string_to_file(~atom_codes(Commit), F).

% ---------------------------------------------------------------------------
% Ciao itself

check_root(Root) :-
    ( git_repo_at_dir(Root) -> true
    ; throw(error_msg("updating needs a git clone of Ciao (~w is not one)", [Root]))
    ),
    ( git_ok(Root, ['symbolic-ref', '-q', 'HEAD']) -> check_root_branch(Root)
    ; true % (detached, e.g., at a snapshot: it follows nothing)
    ).

check_root_branch(Root) :-
    ( git_ok(Root, ['fetch', '-q']) -> true
    ; throw(error_msg("cannot fetch the updates of Ciao (git fetch in ~w)", [Root]))
    ),
    ( git_line(Root, ['rev-list', '--count', 'HEAD..@{u}'], N) -> true
    ; throw(error_msg("the git clone of Ciao at ~w has no upstream branch", [Root]))
    ),
    ( N = '0' -> true
    ; throw(error_msg("Ciao itself has updates: run ~w/ciao-boot.sh update", [Root]))
    ).

% Ciao itself changed since the last update (or no update was recorded)
root_changed(Root, Ws) :-
    git_head(Root, Commit),
    F = ~root_state_file(Ws),
    \+ ( file_exists(F),
         file_to_string(F, Cs),
         atom_codes(Commit, Cs) ).

root_state_file(Ws) := ~path_concat(Ws, 'build/data/update_root_commit').

% ---------------------------------------------------------------------------
% Plans: none, git(Commit), archive(File, Commit), or refuse(Reason)

fetched_bundles(Ws) := ~findall(B, fetched_bundle(Ws, B)).

% (no ~ in the findall/3 goal above: it would be evaluated before it)
fetched_bundle(Ws, B) :-
    directory_files(Ws, Fs),
    member(B, Fs),
    path_concat(Ws, B, Dir),
    path_concat(Dir, 'FETCHED_BUNDLE', F),
    file_exists(F).

plan(Ws, B, Plan) :-
    Dir = ~path_concat(Ws, B),
    read_fetch_record(Dir, fetch_record(Origin, Rec)),
    bundle_ref(B, Ref), % (the target: the lock file's commit, or master)
    ( git_repo_at_dir(Dir) -> plan_git(Dir, Origin, Ref, Rec, Plan)
    ; plan_archive(B, Origin, Ref, Rec, Plan)
    ).

plan_git(Dir, Origin, Ref, Rec, Plan) :-
    git_head(Dir, Head),
    ( \+ git_line(Dir, ['status', '--porcelain', '--untracked-files=no'], '') ->
        Plan = refuse('it has local changes')
    ; Rec \== unknown, Head \== Rec ->
        Plan = refuse('it has local commits')
    ; Origin = git_clone(URL, _) ->
        ( Ref = Head ->
            Plan = none
        ; git_ok(Dir, ['fetch', '-q', '--depth', '1', URL, Ref]),
          git_line(Dir, ['rev-parse', 'FETCH_HEAD'], New) ->
            ( New = Head -> Plan = none ; Plan = git(New) )
        ; Plan = refuse(~atom_concat(['cannot fetch ', Ref, ' from ', URL]))
        )
    ; Plan = refuse('its origin is not recorded')
    ).

plan_archive(B, Origin, Ref, Rec, Plan) :-
    ( Origin = unknown ->
        Plan = refuse(~atom_concat(['it was fetched by an older version (use ciao rm ', B, ' and ciao get ', B, ')']))
    ; Origin = git_clone(_, _) ->
        Plan = refuse('it is not a git checkout')
    ; Ref = Rec ->
        Plan = none
    ; mktemp_in_tmp('ciao-fetch-XXXXXX', File),
      fetch_src(~origin_with_ref(Origin, Ref), B, File) ->
        archive_commit(File, New),
        ( New \== unknown, New = Rec -> Plan = none
        ; Plan = archive(File, New)
        )
    ; Plan = refuse('its origin cannot be fetched')
    ).

check_plans(Plans) :-
    Refused = ~findall(B-R, member(B-refuse(R), Plans)),
    ( Refused = [] -> true
    ; throw(error_msg("nothing was updated:~w", [~refused_text(Refused)]))
    ).

refused_text([]) := ''.
refused_text([B-R|BRs]) := ~atom_concat(['\n  cannot update ', B, ': ', R, ~refused_text(BRs)]).

% (succeeds if B changed)
apply_plan(_Ws, _B, none) :- !, fail.
apply_plan(Ws, B, git(New)) :- !,
    Dir = ~path_concat(Ws, B),
    normal_message("updating ~w to commit ~w", [B, New]),
    ( git_ok(Dir, ['reset', '-q', '--keep', New]) -> true
    ; throw(error_msg("updating ~w failed (git reset --keep ~w)", [B, New]))
    ),
    read_fetch_record(Dir, fetch_record(Origin, _)),
    write_fetch_record(Dir, fetch_record(Origin, New)).
apply_plan(Ws, B, archive(File, New)) :-
    Dir = ~path_concat(Ws, B),
    normal_message("updating ~w (commit ~w)", [B, New]),
    read_fetch_record(Dir, fetch_record(Origin, _)),
    remove_dir(Dir),
    mkpath(Dir),
    ( process_call(path(tar), ['-x', '--strip-components', '1', '-C', Dir, '-f', File],
                   [status(0)]) -> true
    ; throw(error_msg("updating ~w failed (extracting the archive)", [B]))
    ),
    write_fetch_record(Dir, fetch_record(Origin, New)).

% ---------------------------------------------------------------------------
% Bundles to build again

% Changed, the bundles of the top workspace that depend on them
% (transitively), and their groups
affected(Ws, Changed) := Affected :-
    Candidates = ~findall(B, ws_bundle(Ws, B)),
    ( member(B, Candidates), ensure_load_manifest_shallow(B), fail ; true ),
    Affected0 = ~dependents_closure(Changed, Candidates),
    Affected = ~groups_closure(Affected0).

ws_bundle(Ws, B) :-
    '$bundle_id'(B),
    '$bundle_srcdir'(B, Dir),
    atom_concat(Ws, '/', Pfx),
    atom_concat(Pfx, _, Dir).

dependents_closure(Set, Candidates) := Closure :-
    ( member(D, Candidates), \+ member(D, Set),
      member(C, Set), depends_on(D, C) ->
        Closure = ~dependents_closure([D|Set], Candidates)
    ; Closure = Set
    ).

% D depends on C (a required dependency, or a present optional one)
depends_on(D, C) :-
    obj_invoke(D, bundledef_desc, dep(C, Props)),
    ( member(optional, Props) -> '$bundle_id'(C) ; true ),
    !.

groups_closure(Set) := Closure :-
    ( member(B, Set), member(M, ~bundle_group(B)), \+ member(M, Set) ->
        Closure = ~groups_closure([M|Set])
    ; Closure = Set
    ).

% Dependency order: each bundle after the ones it depends on in Set
% (in a cycle, e.g., a host and its fragments, any order: the builder
% builds a group with its host first)
rebuild_order(Set) := ~order(Set, []).

order([], Acc) := ~reverse_(Acc, []).
order(Set, Acc) := ~order(Rest, [B|Acc]) :-
    ( member(B, Set), \+ (member(C, Set), C \== B, depends_on(B, C)) -> true
    ; Set = [B|_]
    ),
    Rest = ~delete_(Set, B).

reverse_([], Ys) := Ys.
reverse_([X|Xs], Ys) := ~reverse_(Xs, [X|Ys]).

delete_([], _) := [].
delete_([X|Xs], Y) := ( X == Y ? Xs | [X| ~delete_(Xs, Y)] ).

% ---------------------------------------------------------------------------
% git

git_ok(Dir, Args) :-
    process_call(path(git), ['-C', Dir|Args], [stdout(null), stderr(null), status(0)]).

% (the first line of the output, '' if none)
git_line(Dir, Args, Line) :-
    process_call(path(git), ['-C', Dir|Args], [stdout(string(Cs)), stderr(null), status(0)]),
    ( append(L, "\n"||_, Cs) -> true ; L = Cs ),
    atom_codes(Line, L).
