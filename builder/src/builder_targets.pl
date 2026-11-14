:- module(_, [], [fsyntax, hiord, assertions, regtypes, isomodes, datafacts]).

:- doc(title, "Targets for builder").
:- doc(author, "Jose F. Morales").

:- doc(module, "This module defines predicates to map between input
   targets (which can be paths to bundles, bundle names, or paths to
   workspaces) and resolved target names (absolute paths to workspace
   or symbolic bundle names)").

:- use_module(library(hiordlib), [maplist/2, maplist/3]).

% ---------------------------------------------------------------------------
:- doc(section, "_Target names for the builder").

:- regtype target/1 # "A target for the builder".
target(X) :- bundle(X). % e.g., core
target(X) :- bundle_item(X). % e.g., core.engine
target(X) :- workspace(X). % e.g., CIAOROOT or any path in CIAOPATH

:- regtype bundle/1 # "A bundle name".
bundle(X) :- atm(X).

:- regtype bundle_item/1 # "An item of a bundle (e.g., core.engine)".
bundle_item(X) :- atm(X).

:- regtype workspace/1 # "A workspace (absolute path)".
workspace(X) :- atm(X).

% ---------------------------------------------------------------------------
:- doc(section, "Updating and resolving targets").

:- use_module(ciaobld(bundle_scan),
    [scan_bundles_at_path/2, scan_bundle_closure/2]).
:- use_module(library(bundle/bundle_flags), [restore_missing_bundle_flags/0]).
:- use_module(engine(internals), ['$bundle_srcdir'/2]).
:- use_module(ciaobld(builder_aux),
    [lookup_workspace/3,
     dir_to_bundle/2,
     known_bundle/1]).
:- use_module(ciaobld(manifest_compiler),
    [lookup_bundle_root/2,
     split_target/3]).
:- use_module(ciaobld(bundle_fetch),
    [resolve_bundle_alias/2]).

:- data target_workspace/1. % (rescan the whole workspace)
:- data target_bundle/2. % (rescan the closure of the bundle)

% TODO: rescursive all_workspaces does not rescan all workspaces, fix

:- export(rescan_targets/2).
:- pred rescan_targets(+Mode, +Targets) :: atm * list(atm)
   # "(Re)scan bundles at the workspaces where targets are located.
     With @var{Mode} @tt{closure}, a bundle target (or the directory
     of a registered bundle) rescans only that bundle and the bundles
     it depends on in its workspace (see
     @pred{bundle_scan:scan_bundle_closure/2}); other targets rescan
     their workspace.  With @var{Mode} @tt{force}, every bundlereg of
     the workspace is written again; with @tt{check} (and for
     workspaces in @tt{closure}) only those not up to date.".

rescan_targets(Mode, Targets) :-
    retractall_fact(target_workspace(_)),
    retractall_fact(target_bundle(_, _)),
    maplist(collect_workspace(Mode), Targets),
    ( Mode = force -> WsMode = force ; WsMode = check ),
    ( target_workspace(Path),
        scan_bundles_at_path(Path, WsMode),
        fail
    ; true
    ),
    ( target_bundle(Bundle, Path),
        \+ target_workspace(Path), % (already rescanned)
        scan_bundle_closure(Bundle, Path),
        fail
    ; true
    ),
    retractall_fact(target_workspace(_)),
    retractall_fact(target_bundle(_, _)),
    restore_missing_bundle_flags.

collect_workspace(Mode, Target) :-
    ( Mode = closure, target_registered_bundle(Target, Bundle),
      '$bundle_srcdir'(Bundle, Dir),
      lookup_workspace(Dir, Path, _) ->
        ( target_bundle(Bundle, Path) -> true
        ; assertz_fact(target_bundle(Bundle, Path))
        )
    ; target_to_workspace(Target, Path) ->
        ( target_workspace(Path) -> true
        ; assertz_fact(target_workspace(Path))
        )
    ; true
    ).

% Target is the registered bundle Bundle, by name (or an item of it) or
% by its directory (as resolve_target/3)
target_registered_bundle(Target, Bundle) :-
    ( is_dir(Target) ->
        lookup_bundle_root(Target, BundleDir),
        dir_to_bundle(BundleDir, Bundle)
    ; split_target(Target, Bundle, _Item),
      known_bundle(Bundle)
    ).

% (Fail if target does not correspond to a directory known workspace
% or a directory under a known bundle)
target_to_workspace(Target, Path) :-
    ( is_dir(Target) ->
        Path0 = Target
    ; split_target(Target, Bundle, _Item),
      known_bundle(Bundle),
      '$bundle_srcdir'(Bundle, Path0)
    ),
    lookup_workspace(Path0, Path, _).

:- export(resolve_targets/3).
:- pred resolve_targets(+Targets0, OnUnknown, -Targets) :: list(atm) * term * list(target)
   # "Resolve targets (which may be paths). This assumes that
     @pred{rescan_targets/2} has been called".

resolve_targets(Targets0, OnUnknown, Targets) :-
    maplist(resolve_target(OnUnknown), Targets0, Targets).

:- pred resolve_target(+OnUnknown, +Target0, -Target) :: term * atm *target.
resolve_target(OnUnknown, Target0, Target) :-
    ( is_dir(Target0),
      lookup_bundle_root(Target0, BundleDir),
      dir_to_bundle(BundleDir, Bundle) ->
        Target = Bundle
    ; is_dir(Target0),
      lookup_workspace(Target0, Target1, _) -> % Target1 is absolute file name at this point
        Target = Target1 % (absolute paths are workspace targets)
    ; resolve_bundle_alias(Target0, Bundle) ->
        Target = Bundle
    ; split_target(Target0, Bundle, _Item),
      known_bundle(Bundle) ->
        Target = Target0 % TODO: missing check that _Item is a valid item
    ; ( OnUnknown = error ->
          throw(unknown_target(Target0))
      ; % OnUnknown = silent
        Target = Target0
      )
    ).

% ---------------------------------------------------------------------------

:- use_module(library(system), [file_properties/6]).
:- use_module(engine(runtime_control), [prolog_flag/3, set_prolog_flag/2]).

% TODO: duplicated
% TODO: better solution (e.g., catch exceptions)
is_dir(Path) :-
    prolog_flag(fileerrors, OldFE, off),
    file_properties(Path, directory, [], [], [], []),
    set_prolog_flag(fileerrors, OldFE).
