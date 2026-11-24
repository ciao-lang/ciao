:- module(_, [], [fsyntax, hiord, assertions, regtypes, isomodes, datafacts, ciaobld(bundledef_calls)]).

:- doc(title, "Builder commands").
:- doc(author, "Jose F. Morales").

:- doc(module, "This module contains a high-level interface to the
   builder (@pred{builder_run/2}) and other predicates to interact to
   the build process from @tt{.hooks.pl} files (@pred{builder_cmd/2},
   etc.).").

% ===========================================================================
:- doc(section, "High-level builder interface").
% TODO: move to separate module?

% :- use_module(ciaobld(builder_cmds),
%   [builder_cleanup/0,
%    builder_cmd_nobndl/1,
%    builder_cmd_on_set/2,
%    set_default_recursive/1]).
:- use_module(engine(io_basic)).
:- use_module(ciaobld(builder_targets)).
:- use_module(ciaobld(bundle_fetch), [bundle_fetch_cleanup/0]).
:- use_module(ciaobld(builder_flags),
    [set_builder_flag/2, cleanup_builder_flags/0]).

:- export(builder_run/2).
builder_run(Cmd, Opts) :-
    cleanup, % TODO: repeat just in case...
    set_opts(Opts),
    run_cmd(Cmd),
    cleanup.

cleanup :-
    builder_cleanup,
    bundle_fetch_cleanup, % (may be modified by resolve_targets/3)
    cleanup_builder_flags.

set_opts([]).
set_opts([Opt|Opts]) :- set_opt(Opt), set_opts(Opts).

% TODO: ad-hoc, it does not take command into account
set_opt(opt(interactive)) :- !,
    set_builder_flag(interactive_config, true).
set_opt(opt(fresh)) :- !,
    set_builder_flag(configure_fresh, true).
set_opt(opt(unset, Flag)) :- !,
    ( get_builder_flag(configure_unset, Flags) -> true ; Flags = [] ),
    set_builder_flag(configure_unset, [Flag|Flags]).
set_opt(opt(disable, Bundle)) :- !,
    ( get_builder_flag(configure_disable, Bs) -> true ; Bs = [] ),
    set_builder_flag(configure_disable, ~append(Bs, [Bundle])).
set_opt(opt(enable, Bundle)) :- !,
    ( get_builder_flag(configure_enable, Bs) -> true ; Bs = [] ),
    set_builder_flag(configure_enable, ~append(Bs, [Bundle])).
set_opt(opt(docs)) :- !,
    set_opt(opt(grade, docs)).
set_opt(opt(bin)) :- !,
    set_opt(opt(grade, bin)).
set_opt(opt(grade, Value)) :- !,
    enable_grade(Value).
%set_opt(opt(norec)) :- !,
%   set_builder_flag(recursive, false).
set_opt(opt(no_lock)) :- !,
    set_builder_flag(no_lock, true).
set_opt(opt(register)) :- !,
    set_builder_flag(register, yes).
set_opt(opt(no_register)) :- !,
    set_builder_flag(register, no).
set_opt(opt(no_activate)) :- !,
    set_builder_flag(activate, no).
set_opt(opt(src)) :- !,
    set_builder_flag(info_src, true).
set_opt(opt(r)) :- !,
    set_builder_flag(recursive, same_workspace).
set_opt(opt(x)) :- !,
    set_builder_flag(recursive, all_workspaces).
set_opt(opt(Name, Value)) :- !,
    set_builder_flag(Name, Value).
set_opt(Opt) :-
    throw(unknown_opt(Opt)).

run_cmd(cmd_on_set(Cmd, Targets0)) :-
    default_targets(Cmd, Targets0, Targets),
    ( 'cmd.allow_unknown_targets'(Cmd) -> OnUnknown = silent
    ; OnUnknown = error
    ),
    ( 'cmd.needs_rescan'(Cmd) ->
        ( 'cmd.rescan_closure'(Cmd) -> Mode = closure
        ; 'cmd.rescan_force'(Cmd) -> Mode = force
        ; Mode = check
        ),
        rescan_targets(Mode, Targets)
    ; true
    ),
    reload_bundleregs_off, % (after a rescan, which reloads; see known_bundle/1)
    restore_missing_bundle_flags, % (of the disabled bundles)
    maybe_enable_default_grades,
    resolve_targets(Targets, OnUnknown, Targets2),
    set_default_recursive(Targets2),
    builder_cmd_on_set(Cmd, Targets2).
run_cmd(cmd(Cmd)) :-
    builder_cmd_nobndl(Cmd).

default_targets(Cmd, Targets0, Targets) :-
    ( Targets0 = [] ->
        ( 'cmd.allow_unknown_targets'(Cmd) -> throw(error_msg("No targets specified.", []))
        ; Targets = [.] % Default
        )
    ; Targets = Targets0
    ).

% ===========================================================================

:- include(ciaobld(cmd_hooks)).

% ===========================================================================
:- doc(section, "Builder commands without bundle targets").

:- export(builder_cmd_nobndl/1).
:- discontiguous(builder_cmd_nobndl/1).

% ---------------------------------------------------------------------------
% List bundles

:- use_module(library(format), [format/2]).
:- use_module(library(sort), [sort/2]).
:- use_module(engine(internals),
    ['$bundle_id'/1, '$bundle_id_off'/1, reload_bundleregs_off/0]).
:- use_module(library(bundle/bundle_flags), [restore_missing_bundle_flags/0]).
:- use_module(ciaobld(builder_aux), [known_bundle/1]).

builder_cmd_nobndl(list) :- !,
    reload_bundleregs_off,
    list_bundles.

:- use_module(ciaobld(bundle_update), [bundle_update/1, bundle_update_done/0]).

% Update the bundles fetched with get (see bundle_update.pl), and
% configure, build and install the affected ones
builder_cmd_nobndl(update) :- !,
    bundle_update(Rebuild),
    ( Rebuild = [] ->
        normal_message("fetched bundles are up to date", [])
    ; maybe_enable_default_grades,
      bundleset_configure(set(Rebuild), []),
      builder_cmd_on_set(build, Rebuild),
      builder_cmd_on_set(install, Rebuild)
    ),
    bundle_update_done.

:- export(list_bundles/0).
:- pred list_bundles # "List all registered bundles (marked if
   disabled)".
list_bundles :-
    ( % (failure-driven loop)
      member(Bundle, ~sort(~findall(X, known_bundle(X)))),
        ( '$bundle_id_off'(Bundle) -> format("~w (disabled)\n", [Bundle])
        ; format("~w\n", [Bundle])
        ),
        fail
    ; true
    ).

% ---------------------------------------------------------------------------
% Clean of a directory tree, recursively

:- use_module(ciaobld(ciaoc_aux), [clean_tree/1]).

builder_cmd_nobndl(clean_tree(Dir)) :- !,
    clean_tree(Dir).

% Clean the compiled files of a module (as this process locates them;
% e.g., run by the bootstrap builder for the outputs of the bootstrap
% compiler)
:- use_module(ciaobld(ciaoc_aux), [clean_mod_files/1]).

builder_cmd_nobndl(clean_mod(Base)) :- !,
    clean_mod_files(Base).

% ===========================================================================
:- doc(section, "Execute a builder command (with targets)").

:- use_module(library(aggregates), [findall/3]).
:- use_module(library(lists), [member/2, reverse/2, delete/3, append/3]).

:- use_module(ciaobld(messages_aux), [cmd_message/3, dmc_message/3]).
:- use_module(ciaobld(install_aux), [inst_prefix/1,
    activation_prefix/0, activate_inst/0, deactivate_inst/0,
    inst_is_active/0, inst_has_cmds/0]).
:- use_module(library(objtraits/objtraits_rt),
    [obj_invoke/3, obj_defines/3, obj_implements/2]).
:- use_module(ciaobld(manifest_compiler), [
    ensure_load_manifest/1,
    target_is_bundle/1, % (no item)
    split_target/3
]).

% Status of each (Cmd,Target):
%  - (fail): unknown
%  - working: started, not completed
%  - done: done
:- data builder_cmd_status/3.

set_cmd_status(Cmd, Target, Status) :-
    retractall_fact(builder_cmd_status(Cmd, Target, _)),
    assertz_fact(builder_cmd_status(Cmd, Target, Status)).

get_cmd_status(Cmd, Target, Status) :-
    builder_cmd_status(Cmd, Target, Status0), !,
    Status = Status0.

:- export(builder_cleanup/0).
:- pred builder_cleanup # "Cleanup the builder state".

builder_cleanup :-
    grade_cleanup,
    retractall_fact(builder_cmd_status(_, _, _)).

:- export(builder_cmd_on_set/2).
% TODO: Execute in parallel?
builder_cmd_on_set(Cmd, Targets) :-
    ( % (failure-driven loop)
      member(Target, Targets),
        ( builder_cmd(Cmd, Target) -> true
        ; throw(error(failed(Cmd,Target), builder_cmd/2))
        ),
        fail
    ; true
    ).

% (for special grade commands, e.g., bin+build -> build_bin)
builder_cmd_for_grade(Cmd, Grade, Target) :-
    ( 'grade.cmd'(Grade, Cmd, Cmd2) -> true
    ; Cmd2 = Cmd
    ),
    builder_cmd(Cmd2, Target).

builder_cmd_for_grades(Cmd, Grades, Target) :-
    ( % (failure-driven loop)
      member(Grade, Grades),
        builder_cmd_for_grade(Cmd, Grade, Target),
        fail
    ; true
    ).

:- export(builder_cmd/2).
:- pred builder_cmd(Cmd, Target) # "Perform command @var{Cmd} on
   target @var{Target}".

builder_cmd(Cmd, Target) :-
    get_cmd_status(Cmd, Target, Status),
    !,
    ( Status = working ->
        % TODO: report loop? (no error for maybe_update_ciaobase and maybe_update_lpdoc)
        true
    ; Status = done ->
        true
    ; throw(unknown_cmd_status(Status))
    ).
builder_cmd(Cmd, Target) :-
    set_cmd_status(Cmd, Target, working),
    builder_cmd_(Cmd, Target),
    set_cmd_status(Cmd, Target, done).

builder_cmd_(Cmd, _Target) :-
    cmd_grade(Cmd, Grade),
    \+ enabled_grade(Grade),
    !,
    % Skip this command (grade is not enabled)
    true.
builder_cmd_(Cmd, Target) :-
    \+ 'cmd.runs_when_off'(Cmd),
    \+ target_is_workspace(Target),
    split_target(Target, Bundle, _Item),
    \+ bundle_enabled(Bundle),
    !,
    % Skip this command (the bundle is disabled)
    ( 'cmd.notes_when_off'(Cmd) ->
        cmd_message(Target, "skipped: disabled", [])
    ; true
    ).
builder_cmd_(Cmd, _Target) :-
    'cmd.needs_inst_prefix'(Cmd), \+ inst_prefix(_), !,
    % Skip this command (needs an installation prefix)
    true.
builder_cmd_(Cmd, Target) :-
    % Prepare special targets for grades (e.g., ciaoc, lpdoc)
    ( 'cmd.needs_grade_ready'(Cmd) ->
        cmd_grade(Cmd, Grade),
        ensure_grade_ready(Grade, Target)
    ; true
    ),
    % Check that config exists if needed (does a plain configuration)
    ( target_is_workspace(Target) -> true % (not for workspaces)
    ; 'cmd.needs_config'(Cmd) ->
        ensure_configured(Cmd, Target)
    ; true
    ),
    % Ensure that metasrc is loaded if needed
    ( target_is_workspace(Target) -> true % (not for workspaces)
    ; 'cmd.do.decl'(Cmd), 'cmd.no_manifest_load'(Cmd) -> % do not need metasrc to execute
        true
    ; ensure_load_manifest(Target) % TODO: increment reference counting?
    ),
    % An optional item that is off (only reached when named: the
    % traversals leave it out)
    ( \+ 'cmd.runs_when_off'(Cmd),
      split_target(Target, Bundle, Item), \+ Item = '',
      \+ item_on(Target) ->
        throw(error_msg("~w is off (the flag ~w:~w is not yes)", [Target, Bundle, Item]))
    ; true
    ),
    % Command on dependant targets (forward, e.g., install)
    ( 'cmd.recursive'(Cmd, forward) -> builder_cmd_on_set(Cmd, ~forward_deps(Cmd, Target)) ; true ),
    % The host of a fragment first, or the group of a host prepared
    % (see bundle_group.pl)
    group_before(Cmd, Target),
    % Pre-processing before command
    ( 'cmd.do_before.decl'(Cmd) -> 'cmd.do_before'(Cmd, Target) ; true ),
    % Action for this command
    cmd_action(Cmd, Target, Do, Pending),
    % Execute command (and show begin and end comments if needed)
    ( target_is_workspace(Target) -> Comment = [] % (not for workspaces)
    ; cmd_comment(Cmd, Do, Pending, Comment)
    ),
    ( Comment = [Before|_] -> cmd_message(Target, Before, []) ; true ),
    ( cmd_do(Do) -> true
    ; throw(error(failed(Cmd,Target), builder_cmd/2))
    ),
    builder_cmd_on_set(Cmd, ~items_to_targets(Pending)), % NOTE: must be called before do_after!
    % The fragments of a host after it (see bundle_group.pl)
    group_after(Cmd, Target),
    ( Comment = [_, After] -> dmc_message(Target, After, []) ; true ),
    % Post-processing after command
    ( 'cmd.do_after.decl'(Cmd) -> 'cmd.do_after'(Cmd, Target) ; true ),
    % Backward commands on dependencies
    ( 'cmd.recursive'(Cmd, backward) -> builder_cmd_on_set(Cmd, ~reverse(~target_deps(Cmd, Target))) ; true ),
    % Reversing the 'initial' setup if needed
    ( Cmd = clean, root_target(Target) -> % TODO: do reference counting, treat as 'initial' dependency
        clean_root_target(Target)
    ; true
    ).

% ---------------------------------------------------------------------------
% Disabled bundles (see bundle_switch.pl): listed, configured (also to
% enable them), their sources fetched or removed, and what an earlier
% build left removed; every other command skips them

'cmd.runs_when_off'(info).
'cmd.runs_when_off'(foreign_info(_)).
'cmd.runs_when_off'(configure(_)).
'cmd.runs_when_off'(configclean).
'cmd.runs_when_off'(config_list_flags).
'cmd.runs_when_off'(config_get_flag(_)).
'cmd.runs_when_off'(config_describe_flag(_)).
'cmd.runs_when_off'(config_force_flag(_)).
'cmd.runs_when_off'(config_show_input).
'cmd.runs_when_off'(rescan_bundles).
'cmd.runs_when_off'(fetch).
'cmd.runs_when_off'(get(_)).
'cmd.runs_when_off'(rm).
'cmd.runs_when_off'(clean).
'cmd.runs_when_off'(clean_bin).
'cmd.runs_when_off'(clean_docs).
'cmd.runs_when_off'(distclean).
'cmd.runs_when_off'(uninstall).
'cmd.runs_when_off'(uninstall_bin).
'cmd.runs_when_off'(uninstall_docs).
'cmd.runs_when_off'(unregister).

% (a skip of these is reported)
'cmd.notes_when_off'(build).
'cmd.notes_when_off'(install).
'cmd.notes_when_off'(build_bin).
'cmd.notes_when_off'(build_docs).
'cmd.notes_when_off'(install_bin).
'cmd.notes_when_off'(install_docs).

% ---------------------------------------------------------------------------
% Groups of a host and its fragments, built together (only for the
% binaries of whole bundles)

:- use_module(ciaobld(bundle_group),
    [bundle_group/2, bundle_host/2, declared_host/2, active_fragments/2,
     active_optional_dep/2, bundle_enabled/1]).

group_before(build_bin, Target) :-
    split_target(Target, Bundle, ''),
    \+ target_is_workspace(Target),
    declared_host(Bundle, Host0),
    !,
    ( bundle_host(Bundle, Host) ->
        builder_cmd(build_bin, Host)
    ; \+ '$bundle_id'(Host0) ->
        throw(error_msg("bundle `~w' needs its host `~w', which is not available", [Bundle, Host0]))
    ; true % (not a fragment: an extension loaded by its host)
    ).
group_before(build_bin, Target) :-
    group_members(Target, Members),
    !,
    % (a fragment may generate files that the host includes)
    builder_cmd_on_set(prepare_build_bin, Members).
group_before(_, _).

group_after(build_bin, Target) :-
    group_members(Target, [_|Fragments]),
    !,
    builder_cmd_on_set(build_bin, Fragments).
group_after(_, _).

% Members: Target (a host) and its active fragments, if it has some
group_members(Target, [Bundle|Fragments]) :-
    split_target(Target, Bundle, ''),
    \+ target_is_workspace(Target),
    Fragments = ~active_fragments(Bundle),
    \+ Fragments = [].

% The dependencies of Target for the forward recursion of Cmd: for
% build_bin of a host, those of every member of its group outside the
% group (the fragments are built after the host)
forward_deps(build_bin, Target) := Deps :-
    group_members(Target, Members),
    !,
    Deps = ~findall(D, ( member(M, Members),
                         target_dep(build_bin, M, D),
                         \+ member(D, Members) )).
forward_deps(Cmd, Target) := ~target_deps(Cmd, Target).

% Obtain action Do for the command and pending nested Pending when needed
cmd_action(Cmd, Target, Do, Pending) :-
    ( 'cmd.do.decl'(Cmd) -> % defined here
        Do = do(Cmd, Target),
        Pending = []
    ; target_is_workspace(Target) -> % a workspace
        Do = nothing, % (all work is done through dependant targets)
        Pending = []
    ; cmd_trait(Cmd, Trait), obj_defines(Target, Trait, Cmd) -> % declared in a hook
        Do = hook(Target, Trait, Cmd),
        Pending = []
    ; % use grade defaults
      cmd_grade(Cmd, Grade),
      grade_defs(Grade, Target, Defs),
      ( 'cmd.recursive'(Cmd, backward) -> % TODO: Use another prop?
          Defs2 = ~reverse(Defs)
      ; Defs2 = Defs
      ),
      % TODO: use another prop for recursion in nested?
      split_target(Target, Bundle, _Item),
      ( 'cmd.recursive'(Cmd, forward) ->
          Pending = ~get_nested_items(Cmd, Target)
      ; 'cmd.recursive'(Cmd, backward) ->
          Pending = ~reverse(~get_nested_items(Cmd, Target))
      ; Pending = []
      ),
      Do = defs(Cmd, Defs2, Grade, Bundle)
    ).

% The trait of the steps of the grade of the command (if any)
cmd_trait(Cmd, Trait) :-
    cmd_grade(Cmd, Grade),
    'grade.trait'(Grade, Trait).

% Grade for the command
cmd_grade(Cmd, Grade) :-
    ( 'cmd.grade'(Cmd, Grade) -> true
    ; Grade = none % the 'none' grade
    ).

% Comment for the given action Do
cmd_comment(Cmd, Do, Pending, Comment) :-
    ( Do = defs(_,[],_,_), Pending = [] -> Comment = []
    ; Do = defs(_,[],_,_), Pending = [item_alias(_)] -> Comment = []
    ; 'cmd.comment'(Cmd, Comment0) -> Comment = Comment0
    ; Comment = []
    ).

cmd_do(nothing). % TODO: plug here commands for workspaces?
cmd_do(do(Cmd, Target)) :- 'cmd.do'(Cmd, Target).
cmd_do(hook(Target, Trait, Cmd)) :- obj_invoke(Target, Trait, Cmd).
cmd_do(defs(Cmd, Defs2, Grade, Bundle)) :- defs_do(Defs2, Grade, Bundle, Cmd).

% (Bundle is the top context)
defs_do([], _Grade, _Bundle, _Cmd).
defs_do([X|Xs], Grade, Bundle, Cmd) :-
    'grade.prim_do'(Grade, X, Bundle, Cmd),
    defs_do(Xs, Grade, Bundle, Cmd).

% (child(_);item_alias(_)), with full targets, in order and
% without repetitions (an item may be declared in the manifest and in
% the hooks), except items with explicit_only and optional items that
% are off
get_nested_items(Cmd, Target, Defs) :-
    findall(Def, get_nested_item(Cmd, Target, Def), Defs0),
    Defs = ~remove_repeated(Defs0).

get_nested_item(Cmd, Target, Def) :-
    ( (Target as bundledef_item).'$children'(_, X),
      obj_implements(X, bundledef_item),
      \+ (X as bundledef_item).explicit_only,
      item_for_cmd(Cmd, X),
      Def = child(X)
    ; (Target as bundledef_item).item_alias(X),
      Def = item_alias(X)
    ).

remove_repeated([]) := [].
remove_repeated([X|Xs]) := [X| ~remove_repeated(~delete(Xs, X))].

items_to_targets([], []).
items_to_targets([X|Xs], [Y|Ys]) :-
    ( X = child(Y) -> true
    ; X = item_alias(Y) -> true
    ; fail
    ),
    items_to_targets(Xs, Ys).

target_deps(Cmd, Target, Deps) :-
    findall(P, target_dep(Cmd, Target, P), Deps).

% Dependencies of a bundle or bundles under a workspace
target_dep(_Cmd, Target, Dep) :-
    target_is_workspace(Target), !,
    workspace_bundles(Target, Dep).
target_dep(Cmd, Target, Dep) :-
    split_target(Target, Bundle, Item),
    ( Item = '' -> bundle_dep(Bundle, Dep)
    ; item_dep_props(Target, Dep, Props),
      % (an optional dependency, only when the item is on)
      ( member(optional, Props) -> item_for_cmd(Cmd, Dep) ; true )
    ).

% The item X is visited by the command Cmd: it is on, or Cmd also runs
% on what is off (e.g., clean removes what an earlier build of an item
% now off left, and needs no configuration of its flag)
item_for_cmd(Cmd, X) :-
    ( 'cmd.runs_when_off'(Cmd) -> true
    ; item_on(X)
    ).

:- use_module(ciaobld(bundlehooks/item_flags), [item_dep_props/3, item_on/1]).

% Special case for the root build structure
% TODO: add as the 'initial' dependency for every bundle? (with reference counting)
% TODO: generalize for all workspaces
clean_root_target(_Target) :-
    builder_cmd_for_grade(clean, bin, 'core.engine'), % TODO: clean with 'core'?
    % TODO: clean all builddir except configuration?
    builddir_clean(core, pbundle), % TODO: 'core' hardwired
    builddir_clean(core, bin). % TODO: 'core' hardwired

% ---------------------------------------------------------------------------
% Kinds of targets (workspaces, bundles, or items of a bundle)

% (bundle or item of a bundle)
check_no_workspace(Target) :-
    ( \+ target_is_workspace(Target) -> true
    ; throw(error_msg("Operation not allowed on workspaces.", []))
    ).

% (workspace or bundle)
check_no_part(Target) :-
    ( target_is_workspace(Target) -> true
    ; target_is_bundle(Target) -> true
    ; throw(error_msg("Operation not allowed on bundle parts.", []))
    ).

:- export(root_target/1).
:- pred root_target/1 # "Target for the whole CIAOROOT workspace.".
root_target(Target) :- ciao_root(Target).

:- use_module(engine(internals), [ciao_root/1, ciao_path/1]).

:- export(target_is_workspace/1).
% The target is a (known) workspace
target_is_workspace(Target) :- ciao_path(Target).
target_is_workspace(Target) :- ciao_root(Target).

% ---------------------------------------------------------------------------
% Dependencies of a bundle

:- use_module(engine(internals), ['$bundle_srcdir'/2]). % TODO: Do not use bundle_srcdir here? add manifest_srcdir for build-time?
:- use_module(library(pathnames), [path_get_relative/3]).
:- use_module(ciaobld(builder_flags), [get_builder_flag/2]).

% ParentBundle depends on Bundle (limited by the value of the
% 'recursive' builder flag)
bundle_dep(ParentBundle, Bundle) :-
    bundle_dep_(ParentBundle, Bundle),
    ( get_builder_flag(recursive, all_workspaces) -> true
    ; get_builder_flag(recursive, same_workspace) ->
        bundle_share_workspace(ParentBundle, Bundle)
    ; fail
    ).

% (from the registry: the manifest of Bundle may not be loaded yet,
% e.g., the fragments of a host in forward_deps/3)
bundle_dep_(Bundle, Dep) :-
    bundle_dep(Bundle, Dep, Props),
    '$bundle_id'(Dep), % (so that missing (optional) bundles are ignored)
    ( member(optional, Props), bundle_has_config(Bundle) ->
        active_optional_dep(Bundle, Dep) % (see bundle_group.pl)
    ; true
    ).

:- use_module(library(bundle/bundle_info), [bundle_dep/3]).
:- use_module(library(bundle/bundle_paths), [bundle_path/4]).

:- export(bundle_share_workspace/2).
% Two bundles are in the same workspace if they have the same builddir
bundle_share_workspace(BundleA, BundleB) :-
    A = ~bundle_path(BundleA, builddir, '.'),
    B = ~bundle_path(BundleB, builddir, '.'),
    A == B.

% ---------------------------------------------------------------------------
% Bundles in a workspace
%
% For covenience we fix some particular order for system bundles
% (bundles at ciao_root/1). See fix_order_sys_bundle/1.
%
% NOTE: order really does not matter since bundle dependencies are
%   taken into acoount, but it is clear for some user operations like
%   configuring bundles.

workspace_bundles(Wksp, Bundle) :- ciao_root(Wksp), !,
    sys_bundles(Bundle).
workspace_bundles(Wksp, Bundle) :-
    known_bundle(Bundle),
    bundle_in_workspace(Wksp, Bundle).

bundle_in_workspace(Wksp, Bundle) :-
    % SrcDir is relative to Wksp
    '$bundle_srcdir'(Bundle, SrcDir),
    path_get_relative(Wksp, SrcDir, _).

sys_bundles(Bundle) :- fix_order_sys_bundle(Bundle), known_bundle(Bundle).
sys_bundles(Bundle) :-
    ciao_root(CiaoRoot),
    known_bundle(Bundle),
    \+ fix_order_sys_bundle(Bundle),
    bundle_in_workspace(CiaoRoot, Bundle).

fix_order_sys_bundle(builder).
fix_order_sys_bundle(core).

is_sys_bundle(Bundle) :-
    ciao_root(CiaoRoot),
    known_bundle(Bundle),
    bundle_in_workspace(CiaoRoot, Bundle).

% ---------------------------------------------------------------------------
% Ensures that we have a configuration for the given target

:- use_module(ciaobld(bundle_configure), [bundle_has_config/1, bundle_config_stale/1]).

% (also when its configuration lacks a flag that the builder derives,
% e.g., of an optional item added since: the recorded input is replayed;
% not for a command that also runs on what is off, e.g., clean, which
% reads no item flag, see item_for_cmd/2)
ensure_configured(Cmd, Target) :-
    split_target(Target, Bundle, _Item),
    ( member(B, ~bundle_group(Bundle)), % (a host and its fragments)
      ( \+ bundle_has_config(B) -> true
      ; \+ 'cmd.runs_when_off'(Cmd),
        ensure_load_manifest(B),
        bundle_config_stale(B)
      ) ->
        % Configure with default values
        builder_cmd(configure([]), Bundle)
        % throw(error_msg("Cannot do '~w' on bundle '~w' without a configuration. Please run 'configure' before.", [Cmd, Bundle]))
    ; true
    ).

% ---------------------------------------------------------------------------
% Set the default recursive flag (it depends on targets)

:- use_module(ciaobld(builder_flags), [set_builder_flag/2]).

%:- export(set_default_recursive/1).
set_default_recursive(Targets) :-
    ( member(X, Targets), root_target(X) ->
        % For root_target, enable recursive by default
        % TODO: use same_workspace for other workspaces?
        set_builder_flag(recursive, all_workspaces)
    ; true
    ).

% ===========================================================================
:- doc(section, "_Grades").

% use_grade(Grade): Grade is selected (multidet)
:- data use_grade/1.

% grade_ready(Grade): Grade is ready (all its required tools are compiled, etc.)
:- data grade_ready/1.

grade_cleanup :-
    retractall_fact(use_grade(_)),
    retractall_fact(grade_ready(_)).

enable_grade(Value) :-
    ( use_grade(Value) -> true
    ; assertz_fact(use_grade(Value)),
      ensure_grade_loaded(Value) % TODO: Better do on demand!
    ).

maybe_enable_default_grades :-
    ( \+ use_grade(_) -> % enable defaults
        % NOTE: do not change order!
        enable_grade(bin),
        enable_grade(docs)
    ; true
    ).

% ---------------------------------------------------------------------------
% Grade loader

:- use_module(engine(runtime_control), [current_module/1]).
:- use_module(ciaobld(grade_holder)).

% (builtin grades)
% TODO: remove some?
:- use_module(ciaobld(grade_bin), []). % bin grade commands
:- use_module(ciaobld(grade_docs), []). % docs grade commands
:- use_module(ciaobld(grade_analyze), []). % analyze grade commands

% NOTE: it assumes that GRADE is implemented in module grade_<GRADE>.pl
ensure_grade_loaded(Grade) :-
    atom_concat('grade_', Grade, GradeMod),
    ( current_module(GradeMod) -> % loaded or statically linked
        true
    ; grade_holder:do_use_module(ciaobld(GradeMod))
    ).

% ---------------------------------------------------------------------------
% Selection of grades (bin, docs, etc.)

:- use_module(ciaobld(config_common), [with_docs/1]).

enabled_grade(none) :- !.
enabled_grade(custom) :- !. % TODO: better way?
enabled_grade(custom_bin) :- !. % TODO: better way?
enabled_grade(custom_docs) :- !. % TODO: better way?
enabled_grade(test) :- !. % TODO: implement
enabled_grade(analyze) :- !. % TODO: implement
enabled_grade(bench) :- !. % TODO: implement
%
enabled_grade(docs) :-
    \+ with_docs(yes), % TODO: better way?
    !,
    fail.
enabled_grade(Grade) :-
    use_grade(Grade),
    !.

% ---------------------------------------------------------------------------
% Prepare requirements for grades (e.g., ciaoc, lpdoc)
%
% This is required to insert the implicit dependencies between a
% bundle and some specific tool available in another bundle.
%
% NOTE: If 'recursive' flag does not allow the bundle recursion to
%   reach a system bundle, we assume that the grade is prepared.

% TODO: very similar to load_compilation_module!

ensure_grade_ready(Grade, _Target) :-
    grade_ready(Grade), !.
ensure_grade_ready(Grade, Target) :-
    ( \+ reach_sys_bundle(Target) ->
        % (assume grade is prepared)
        % TODO: show error if not available?
        true
    ; prepare_grade(Grade, Target)
    ),
    assertz_fact(grade_ready(Grade)).

% Prepare the grade
prepare_grade(Grade, ParentTarget) :-
    ( % (failure-driven loop)
      'grade.requires'(Grade, ReqGrade, ReqTarget),
        \+ ParentTarget = ReqTarget,
        builder_cmd_for_grade(build, ReqGrade, ReqTarget),
        fail
    ; true
    ).

% Check if a system bundles is reachable from Target given the current
% value of the 'recursive' flag:
%
%  a) no recursion limit is selected (recursive=all_workspaces)
%  b) recurse on the same workspace (recursive=same_workspace)
%     and Target contains a system bundle
%  c) target is the 'core' bundle itself
%
% This is used for grade requirements and it does not consider bundle
% dependencies.

reach_sys_bundle(_Target) :-
    get_builder_flag(recursive, all_workspaces), !.
reach_sys_bundle(Target) :-
    get_builder_flag(recursive, same_workspace),
    ( root_target(Target) -> true % contain system bundles
    ; target_is_workspace(Target) -> fail % do not contain system bundle
    ; split_target(Target, Bundle, _Item),
      is_sys_bundle(Bundle) % is a system bundle
    ).
reach_sys_bundle(core). % (depends on itself) % TODO: 'core' hardwired

% ---------------------------------------------------------------------------
% Obtain primitive targets ("defs") for the grade

% Primitive targets for this grade (when no hook is provided)
grade_defs(custom, Target, _Defs) :- !, % TODO: better idea?
    % Hooks are mandatory for this grade
    throw(error(bundlehook_undefined(Target,custom_run/2), builder_cmd/2)).
grade_defs(Grade, Target, Defs) :-
    ( 'grade.prim_kind'(Grade, GradeKind) ->
        findall(Def, grade_defs_(GradeKind, Target, Def), Defs)
    ; Defs = [] % TODO: custom_bin (for prepare_build_bin), custom_docs (for prepare_build_docs), bench
    ).

grade_defs_(bin, Target, Def) :- !,
    bintgt(Def), % (enumerate primitive targets)
    obj_invoke(Target, bundledef_bin, Def).
grade_defs_(docs, Target, Def) :- !,
    docstgt(Def), % (enumerate primitive targets)
    obj_invoke(Target, bundledef_docs, Def).
grade_defs_(test, Target, Def) :- !,
    testtgt(Def), % (enumerate primitive targets)
    obj_invoke(Target, bundledef_tasks, Def).

%:- export(bintgt/1).
:- regtype bintgt(X) # "@var{X} is a primitive target for @tt{bin} grade kind".
% (Path is relative to bundle)
bintgt(lib(_Path)). % Source and compiled
bintgt(lib_force_build(_Path)). % Force build of _Path (use in combination with lib/1)
bintgt(src(_Path)). % Only source code
bintgt(assets(_Path)). % Other files (under _Path)
bintgt(assets(_Path, _Files)). % Explicit files under Path
bintgt(cmd(_)). % A command (module with main/{0,1})
bintgt(cmd(_, _)). % A command (module with main/{0,1})
bintgt(cmd_raw(_, _, _)).
bintgt(eng(_, _)). % An engine

%:- export(docstgt/1).
:- regtype docstgt(X) # "@var{X} is a primitive target for @tt{docs} grade kind".
docstgt(readme(_,_)).
docstgt(manual(_,_)).

%:- export(testtgt/1).
:- regtype testtgt(X) # "@var{X} is a primitive target for @tt{test} grade kind".
testtgt(test_dir(_)).

% ===========================================================================
:- doc(section, "Definition of builder commands").

% ---------------------------------------------------------------------------

% Do nothing (it just needs rescan -- done by ciao_builder.pl)
'cmd.needs_rescan'(rescan_bundles).
'cmd.rescan_force'(rescan_bundles).
'cmd.no_manifest_load'(rescan_bundles).
'cmd.do.decl'(rescan_bundles).
'cmd.do'(rescan_bundles, _Target) :- !.

% ---------------------------------------------------------------------------
% fetch, rm

:- use_module(ciaobld(bundle_fetch), [bundle_fetch/2, bundle_rm/1]).

% Fetch the given bundle
'cmd.needs_rescan'(fetch).
'cmd.allow_unknown_targets'(fetch).
'cmd.no_manifest_load'(fetch).
'cmd.do.decl'(fetch).
'cmd.do'(fetch, Target) :-
    check_no_workspace(Target),
    check_no_part(Target),
    bundle_fetch(Target, _Fetched).

% Remove a downloaded bundle
'cmd.no_manifest_load'(rm).
'cmd.do.decl'(rm).
'cmd.do'(rm, Target) :- !,
    check_no_workspace(Target),
    check_no_part(Target),
    bundle_rm(Target).

% ---------------------------------------------------------------------------
% get (fetch+full_install)

'cmd.needs_rescan'(get(_)).
'cmd.allow_unknown_targets'(get(_)).
'cmd.no_manifest_load'(get(_)).
'cmd.do.decl'(get(_)).
'cmd.do'(get(Flags), Target) :- !,
    bundle_fetch(Target, Fetched0), % builder_cmd(fetch, Target),
    % TODO: reorder looking at dependencies! (indeed, this should be done automatically in cmd_on_set)
    Fetched1 = ~reverse(Fetched0),
    %
    ( \+ bundle_has_config(core), % TODO: 'core' hardwired
      is_sys_bundle(Target) ->
        % Special case for './ciao-boot.sh get ...' when the system
        % has not been configured/built before
        % TODO: reimplement adding unconfigured from deps instead?
        root_target(Tgt),
        Fetched = [Tgt],
        BundleSet = set(~findall(B, workspace_bundles(Tgt, B))),
        % For root_target, fix default recursive (recursive by default)
        set_default_recursive(Fetched) % TODO: ugly?
    ; Fetched = Fetched1,
      BundleSet = set(Fetched)
    ),
    % TODO: extend BundleSet with more bundles that may be specified in flags?
    bundleset_configure(BundleSet, Flags),
    builder_cmd_on_set(build, Fetched),
    builder_cmd_on_set(install, Fetched),
    bundle_update_done. % (for the next ciao update)

% ---------------------------------------------------------------------------

'cmd.needs_rescan'(full_install(_)).
'cmd.rescan_closure'(full_install(_)).
'cmd.no_manifest_load'(full_install(_)).
'cmd.do.decl'(full_install(_)).
'cmd.do'(full_install(Flags), Target) :- !,
    builder_cmd(configure(Flags), Target),
    builder_cmd(build, Target),
    builder_cmd(install, Target).

% ---------------------------------------------------------------------------
% Promote bootstrap compiler (dangerous!)

:- use_module(ciaobld(interactive_aux), [ask_yesno/1]).
:- use_module(ciaobld(config_common), [default_eng_def/1]).
:- use_module(ciaobld(ciaoc_aux), [promote_bootstrap/1, check_bootstrap_engine_config/0]).
:- use_module(ciaobld(messages_aux), [normal_message/2]).

% TODO: implement promotion of other engine?
'cmd.comment'(boot_promote, ["promoting bootstrap"]).
'cmd.needs_config'(boot_promote).
'cmd.do.decl'(boot_promote).
'cmd.do'(boot_promote, Target) :- !,
    ( Target = 'core.engine' ->
        true
    ; throw(error_msg("Invalid target ~w. Only 'core.engine' is supported for bootstrap promotion.", [Target]))
    ),
    %
    ask_promote_bootstrap(~default_eng_def).

% TODO: Create a backup/ directory with a NODISTRIBUTE flag?
% TODO: Should it be an operation of core.ciaoc?
%
% NOTE: It only saves the static ciaoc (but it could save other
% bootstrapping data like documentation in the future).

ask_promote_bootstrap(Eng) :-
    check_bootstrap_engine_config, % (fail before asking, not after)
    normal_message("The current compiler, including automatically generated C code for the", []),
    normal_message("emulator will become the next bootstrap system.", []),
    %
    normal_message("(Warning: do promote unless you are completely sure)", []),
    normal_message("", []),
    ( ask_yesno("Are you sure?"),
      ask_yesno("Really?") ->
        promote_bootstrap(Eng),
        normal_message("Bootstrap compiler promoted", [])
    ; normal_message("Promotion canceled", [])
    ).

% ---------------------------------------------------------------------------
% configure

:- use_module(ciaobld(bundle_configure), [bundleset_configure/2, bundleset_groups/2]).
:- use_module(ciaobld(bundle_switch), [apply_switches/3, try_enable_bundles/2]).

'cmd.comment'(configure(_), ["configuring", "configured"]).
'cmd.needs_rescan'(configure(_)).
'cmd.rescan_closure'(configure(_)).
'cmd.no_manifest_load'(configure(_)).
'cmd.do.decl'(configure(_)).
'cmd.do'(configure(Flags), Target) :- !,
    check_no_part(Target),
    % Invoke configuration (pre: bundles have been scanned)
    % TODO: configure dependencies too? (same workspace? missing config?)
    ( target_is_workspace(Target) ->
        Bs = ~findall(B, workspace_bundles(Target, B)),
        Named = []
    ; Bs = [Target],
      Named = [Target]
    ),
    % --disable B and --enable B, first (see bundle_switch.pl)
    ( get_builder_flag(configure_disable, Off) -> true ; Off = [] ),
    ( get_builder_flag(configure_enable, On) -> true ; On = [] ),
    check_known_bundles(~append(Off, On)),
    apply_switches(Off, On, Bs),
    % (the new ones among all those configured: Bs with their groups,
    % e.g., a fragment that a fresh checkout activates again)
    set(Configured) = ~bundleset_groups(set(Bs)),
    New = ~findall(B, ( member(B, Configured), \+ bundle_has_config(B) )),
    bundleset_configure(set(Bs), Flags),
    % Try to enable the named bundles, those given a flag or --enable
    % here, and the new ones, but not those given --disable; one given
    % --enable that cannot be enabled is an error
    try_enable_bundles(~tried_bundles(Named, Flags, On, New, Off), On).

% The bundles that configure tries to enable: Named, those of the flags
% given in Flags (not the recorded input), On, and New (no previous
% configuration), but not those in Off, each once
tried_bundles(Named, Flags, On, New, Off) := Bs :-
    Given = ~findall(B, member(flag(B:_, _), Flags)),
    Bs0 = ~sort(~append(Named, ~append(Given, ~append(On, New)))),
    Bs = ~findall(B, ( member(B, Bs0), \+ member(B, Off) )).

check_known_bundles(Bs) :-
    ( member(B, Bs), \+ known_bundle(B) ->
        throw(error_msg("unknown bundle `~w' (in --disable or --enable)", [B]))
    ; true
    ).

% ---------------------------------------------------------------------------
% configclean

:- use_module(ciaobld(builder_aux), [builddir_clean/2]).

% Clean the bundle configuration
% TODO: split in a configclean for each (sub)bundle or workspace
% Warning! configclean is the last cleaning step. If you clean all
%      the configuration files then many scripts will not run.
'cmd.comment'(configclean, ["cleaning [config]", "cleaned [config]"]).
'cmd.needs_config'(configclean).
'cmd.no_manifest_load'(configclean).
'cmd.do.decl'(configclean).
'cmd.do'(configclean, Target) :- !,
    ( root_target(Target) -> % TODO: generalize for all workspaces
        builddir_clean(core, config) % TODO: 'core' hardwired
    ; target_is_workspace(Target) -> true
    ; split_target(Target, Bundle, ''), % (a bundle, not an item)
      % (its configuration, and its switch --disable: as the flags given
      % to configure, see bundle_switch.pl)
      builddir_clean(Bundle, config),
      forget_disable(Bundle)
    ; true
    ).

:- use_module(ciaobld(bundle_switch), [forget_disable/1]).

% ---------------------------------------------------------------------------
% list, describe, set, get flags

:- use_module(ciaobld(bundle_configure),
    [config_list_flags/1,
     config_describe_flag/1,
     config_force_flag/2,
     config_get_flag/2,
     config_show_input/1]).

'cmd.do.decl'(config_list_flags).
'cmd.do'(config_list_flags, Target) :- !,
    check_no_workspace(Target),
    check_no_part(Target),
    config_list_flags(Target).

'cmd.do.decl'(config_describe_flag(_)).
'cmd.do'(config_describe_flag(Flag), Target) :- !,
    check_no_workspace(Target),
    check_no_part(Target),
    config_describe_flag(Flag).

'cmd.do.decl'(config_force_flag(_, _)).
'cmd.do'(config_force_flag(Flag, Value), Target) :- !,
    check_no_workspace(Target),
    check_no_part(Target),
    config_force_flag(Flag, Value).

'cmd.do.decl'(config_get_flag(_)).
'cmd.do'(config_get_flag(Flag), Target) :- !,
    check_no_workspace(Target),
    check_no_part(Target),
    display(~config_get_flag(Flag)), nl.

'cmd.no_manifest_load'(config_show_input).
'cmd.do.decl'(config_show_input).
'cmd.do'(config_show_input, Target) :- !,
    check_no_part(Target),
    ( target_is_workspace(Target) ->
        BundleSet = set(~findall(B, workspace_bundles(Target, B)))
    ; BundleSet = set([Target])
    ),
    config_show_input(BundleSet).

% ---------------------------------------------------------------------------
% build/clean

'cmd.needs_rescan'(build).
'cmd.rescan_closure'(build).
%'cmd.needs_config'(build).
%'cmd.recursive'(build, forward). % TODO: enable?
'cmd.do.decl'(build).
'cmd.do'(build, Target) :- !,
    % (for all enabled grades -- except special ones like 'none', etc.)
    Grades = ~findall(Grade, use_grade(Grade)),
    builder_cmd_for_grades(build, Grades, Target).

% Deletes all intermediate files, but leaves configuration settings
% 'cmd.recursive'(clean, backward). % TODO: enable?
'cmd.do.decl'(clean).
'cmd.do'(clean, Target) :- !,
    % (reverse order of grades)
    Grades = ~reverse(~findall(Grade, use_grade(Grade))),
    builder_cmd_for_grades(clean, Grades, Target).

% ---------------------------------------------------------------------------
% distclean

:- use_module(ciaobld(builder_aux), [builddir_clean/2]).

% Like 'clean' but also removes configuration settings; for the whole
% system, everything that configuring and building created: build/ and
% the bootstrap build area in it, build/tmpcomp/ (the bootstrap compiler in the
% sources, core/bootstrap, stays)
'cmd.needs_config'(distclean).
'cmd.do.decl'(distclean).
'cmd.do'(distclean, Target) :- !,
    builder_cmd(clean, Target),
    builder_cmd(configclean, Target). % Clean config (this must be the last step)
'cmd.do_after.decl'(distclean).
'cmd.do_after'(distclean, Target) :- !,
    ( root_target(Target) -> % TODO: generalize for all workspaces
        % TODO: make sure that no binary is left after 'clean' (outside builddir)
        builddir_clean(core, bundlereg), % TODO: 'core' hardwired
        builddir_clean(core, all), % TODO: 'core' hardwired
        % (last: a distclean of ciao-boot.sh runs from there; its running
        % files can be removed, as those of build/ above)
        builddir_clean(core, boot)
    ; true
    ).

% ---------------------------------------------------------------------------
% install/uninstall

%'cmd.needs_grade_ready'(install).
'cmd.needs_rescan'(install).
'cmd.rescan_closure'(install).
%'cmd.recursive'(install, forward). % TODO: enable?
'cmd.do.decl'(install).
'cmd.do'(install, Target) :- !,
    % (with --prefix, copy for all enabled grades -- except special
    % ones like 'none', etc.; without it, install in place: nothing
    % to copy, see 'cmd.needs_inst_prefix')
    Grades = ~findall(Grade, use_grade(Grade)),
    builder_cmd_for_grades(install, Grades, Target),
    ( inst_prefix(_), \+ get_builder_flag(activate, no) ->
        activate_inst
    ; true
    ),
    ( install_registers -> builder_cmd(register, Target) ; true ).

:- use_module(library(bundle/bundle_flags), [get_bundle_flag/2]).

% install registers (for the user): the --register/--no-register
% option, else no for a copy to a prefix (e.g., root installing to
% /usr/local), else the auto_register flag
install_registers :-
    ( get_builder_flag(register, Value) -> true
    ; inst_prefix(_) -> Value = no
    ; Value = ~get_bundle_flag(builder:auto_register)
    ),
    Value = yes.

%'cmd.recursive'(uninstall, backward). % TODO: enable?
'cmd.do.decl'(uninstall).
'cmd.do'(uninstall, Target) :- !,
    % (unregister when install would register)
    ( install_registers -> builder_cmd(unregister, Target) ; true ),
    ( inst_prefix(_), inst_is_active ->
        WasActive = yes,
        deactivate_inst
    ; WasActive = no
    ),
    % (reverse order of grades)
    Grades = ~reverse(~findall(Grade, use_grade(Grade))),
    builder_cmd_for_grades(uninstall, Grades, Target),
    % (what is left of an active installation stays active)
    ( WasActive = yes, inst_has_cmds -> activate_inst ; true ).

% ---------------------------------------------------------------------------
% activate/deactivate (an installed version at a prefix)

builder_cmd_nobndl(activate) :- !,
    activation_prefix,
    activate_inst.
builder_cmd_nobndl(deactivate) :- !,
    activation_prefix,
    deactivate_inst.

% ---------------------------------------------------------------------------
% register/unregister

'cmd.grade'(register, bin).
'cmd.recursive'(register, forward).

'cmd.grade'(unregister, bin).
'cmd.recursive'(unregister, backward).

% ---------------------------------------------------------------------------
% bench

'cmd.comment'(bench, ["benchmarking"]).
'cmd.grade'(bench, bench). % TODO: implement grade
'cmd.recursive'(bench, forward).
'grade.trait'(bench, bundledef_tasks).

% ---------------------------------------------------------------------------
% test

'cmd.comment'(test, ["testing"]).
'cmd.grade'(test, test).
'cmd.recursive'(test, forward).
'grade.trait'(test, bundledef_tasks).
'grade.prim_kind'(test, test) :- !.
% test_dir/1: the unit tests under the directory (recursively)
'grade.prim_do'(test, test_dir(Path), Bundle, test) :- !,
    runtests_dir(Bundle, Path).

:- use_module(ciaobld(ciaoc_aux), [runtests_dir/2]).

% ---------------------------------------------------------------------------
% analyze

'cmd.comment'(analyze, ["analyzing"]).
'cmd.grade'(analyze, analyze). % TODO: implement grade
'cmd.recursive'(analyze, forward).

% ---------------------------------------------------------------------------
% custom_run

'cmd.grade'(custom_run(_,_), custom).
'grade.trait'(custom, bundledef_tasks).

% ---------------------------------------------------------------------------
% third_party commands

:- use_module(ciaobld(foreign_install), [
    auto_install/2, uninstall/1, activate/1, deactivate/1,
    installed/1, activated/1, store_record/2, store_record_mismatch/2,
    foreign_deps_install/1]).
:- use_module(ciaobld(foreign_config),
    [foreign_dep_detect/2, foreign_dep_usable/2, foreign_dep_mode/3,
     foreign_dep_choice/2, foreign_dep_source/3, foreign_dep_depends/3,
     foreign_dep_indirect/2, foreign_dep_user/3, foreign_dep_block/3,
     foreign_dep_has_source/2, foreign_dep_packages/4, foreign_dep_path/2,
     version_query/4]).
:- use_module(ciaobld(bundlehooks/foreign_dep_flags), [dep_flag/3]).
:- use_module(ciaobld(foreign_custom), [package_installed/2]).
:- use_module(library(lists), [length/2]).

% For Bundle (all its foreign dependencies if Lib is '', else only Lib):
% per dependency whether it is indirect (and for which blocks), its
% dependencies, its flag L.origin and choice, the system's copy found
% and our own copy (its version, a source for the platform, installed,
% active)
show_foreign_info(Bundle, _Lib) :-
    \+ obj_defines(Bundle, bundledef_config, foreign_dep(_, _)),
    !,
    format("~w: no foreign dependencies (blocks foreign_dep(L) { ... })~n", [Bundle]).
show_foreign_info(Bundle, Lib) :-
    format("~w:~n", [Bundle]),
    ( % (failure-driven loop)
      obj_defines(Bundle, bundledef_config, foreign_dep(_, _)),
      obj_invoke(Bundle, bundledef_config, foreign_dep(L, _)),
      ( Lib == '' -> true ; L == Lib ),
        ( foreign_dep_indirect(Bundle, L) ->
            format("  ~w: indirect, for ~w~n", [L, ~findall(U, foreign_dep_user(Bundle, L, U))])
        ; true
        ),
        ( foreign_dep_depends(Bundle, L, Ds), Ds = [_|_] ->
            format("  ~w: depends on ~w~n", [L, Ds])
        ; true
        ),
        ( foreign_dep_mode(Bundle:L, Mode, Fixed) ->
            ( Fixed = yes -> atom_concat(Mode, ' (fixed)', ModeTxt)
            ; atom_concat('origin=', Mode, ModeTxt)
            ),
            foreign_dep_choice(Bundle:L, Choice),
            ( Choice = none(Why) -> format("  ~w: ~w: none (~s)~n", [L, ModeTxt, Why])
            ; Choice = system(with(U)) -> format("  ~w: ~w: system (with ~w)~n", [L, ModeTxt, U])
            ; Choice = not_needed -> format("  ~w: ~w: not needed~n", [L, ModeTxt])
            ; format("  ~w: ~w: ~w~n", [L, ModeTxt, Choice])
            )
        ; format("  ~w: origin not configured (see ciao configure)~n", [L])
        ),
        show_foreign_system(Bundle, L),
        show_foreign_own(Bundle, L),
        fail
    ; true
    ).

% (the system's copy found)
show_foreign_system(Bundle, L) :-
    foreign_dep_packages(Bundle, L, _, _), !. % (packages: no system copy)
show_foreign_system(Bundle, L) :-
    foreign_dep_block(Bundle, L, Dat),
    obj_invoke(Dat, foreign_dep, cmd(Cmd)), !,
    ( foreign_dep_path(Bundle:L, Path) ->
        format("  ~w: system: the command ~w at ~w", [L, Cmd, Path]),
        ( foreign_dep_detect(Bundle:L, found(_, V)), V \== unknown ->
            format(" (version ~w)", [V])
        ; true
        ),
        foreign_dep_usable(Bundle:L, U),
        version_note(Bundle, L, U)
    ; format("  ~w: system: the command ~w was not found (flag ~w:~w)~n",
             [L, Cmd, Bundle, ~dep_flag(path, L)])
    ).
show_foreign_system(Bundle, L) :-
    foreign_dep_detect(Bundle:L, D),
    foreign_dep_usable(Bundle:L, U),
    ( D = found(Prefix, Version) ->
        format("  ~w: system: found", [L]),
        ( Version == unknown -> true ; format(" ~w", [Version]) ),
        ( Prefix == unknown -> true ; format(" at ~w", [Prefix]) ),
        version_note(Bundle, L, U)
    ; D = not_found -> format("  ~w: system: not found~n", [L])
    ; format("  ~w: system: no detection in its block~n", [L])
    ).

% (why a found system copy is not used, if so)
version_note(_, _, too_old(_, Req)) :- !,
    format(" (older than ~w: not used)~n", [Req]).
version_note(Bundle, L, no_version(V)) :- !,
    format(" (its version cannot be read, ~s: not used)~n", [~version_query(Bundle, L, V)]).
version_note(_, _, _) :- nl.

% (our own copy)
show_foreign_own(Bundle, L) :-
    foreign_dep_packages(Bundle, L, M, Ps), !,
    findall(P, (member(P, Ps), package_installed(M, P)), Is),
    length(Ps, N), length(Is, NI),
    format("  ~w: own: ~w packages ~w, ~w of ~w installed~n", [L, M, Ps, NI, N]).
show_foreign_own(Bundle, L) :-
    \+ foreign_dep_has_source(Bundle, L), !. % (a command, or no source)
show_foreign_own(Bundle, L) :-
    foreign_dep_source(Bundle, L, Src),
    ( Src = source(V) -> format("  ~w: own: ~w, a source for this platform", [L, V])
    ; format("  ~w: own: no source for this platform", [L])
    ),
    ( installed(Bundle:L) ->
        format(", installed", []),
        ( store_record_mismatch(Bundle:L, mismatch(B2, _, _)) ->
            format(" (for ~w.~w, with other properties)", [B2, L])
        ; store_record(Bundle:L, record(B2, _)), B2 \== Bundle ->
            format(" (shared with ~w.~w)", [B2, L])
        ; true
        )
    ; true
    ),
    ( activated(Bundle:L) -> format(", active", []) ; true ),
    nl.
% TODO: reuse 'build' command for this?

% Bundle has foreign libraries (blocks foreign_dep(L) { ... })
foreign_target_bundle(Bundle) :-
    ( obj_defines(Bundle, bundledef_config, foreign_dep(_, _)) -> true
    ; throw(error_msg("`~w' has no foreign libraries (blocks foreign_dep(L) { ... })", [Bundle]))
    ).

% Target is Bundle.Lib, a foreign library of Bundle (a block
% foreign_dep(Lib) { ... } of its hooks)
foreign_target(Target, Bundle, Lib) :-
    split_target(Target, Bundle, Lib),
    ( obj_defines(Bundle, bundledef_config, foreign_dep(_, _)) ->
        Ls = ~findall(L, obj_invoke(Bundle, bundledef_config, foreign_dep(L, _)))
    ; Ls = []
    ),
    ( member(Lib, Ls) -> true
    ; Ls = [] ->
        throw(error_msg("`~w' has no foreign libraries (blocks foreign_dep(L) { ... })", [Bundle]))
    ; Lib == '' ->
        throw(error_msg("expected <bundle>.<lib>; the foreign libraries of `~w' are ~w", [Bundle, Ls]))
    ; throw(error_msg("`~w' has no foreign library `~w'; its foreign libraries are ~w", [Bundle, Lib, Ls]))
    ).

% foreign:info B or B.L (see show_foreign_info/2)
'cmd.do.decl'(foreign_info(_)).
'cmd.do'(foreign_info(_Args), Target) :- !,
    split_target(Target, Bundle, L),
    ( L == '' -> true ; foreign_target(Target, _, _) ),
    show_foreign_info(Bundle, L).

'cmd.do.decl'(foreign_install(_)).
'cmd.do'(foreign_install(_Args), Target) :- !,
    split_target(Target, Bundle, L),
    ( L == '' -> % (all those whose choice is own)
        foreign_target_bundle(Bundle),
        foreign_install:foreign_deps_install(Bundle)
    ; foreign_target(Target, _, _),
      foreign_install:auto_install(Bundle, L)
    ).

'cmd.do.decl'(foreign_uninstall(_)).
'cmd.do'(foreign_uninstall(_Args), Target) :- !,
    foreign_target(Target, Bundle, L),
    foreign_install:uninstall(Bundle:L).

'cmd.do.decl'(foreign_activate(_)).
'cmd.do'(foreign_activate(_Args), Target) :- !,
    foreign_target(Target, Bundle, L),
    foreign_install:activate(Bundle:L).

'cmd.do.decl'(foreign_deactivate(_)).
'cmd.do'(foreign_deactivate(_Args), Target) :- !,
    foreign_target(Target, Bundle, L),
    foreign_install:deactivate(Bundle:L).

% ---------------------------------------------------------------------------
% gen_pbundle

% Backends for pbundle (distribution) generation 
% TODO: disable 'unused module' warnings
:- use_module(ciaobld(pbundle_generator), []).
%
:- use_module(ciaobld(pbundle_gen_win32), []).
:- use_module(ciaobld(pbundle_gen_rpm), []).
:- use_module(ciaobld(pbundle_gen_mac), []).
:- use_module(ciaobld(pbundle_gen_src), []).
:- use_module(ciaobld(pbundle_gen_bin), []).

% (hooks for gen_pbundle)
:- include(ciaobld(pbundle_gen_hookdefs)).

'cmd.do.decl'(gen_pbundle).
'cmd.do'(gen_pbundle, Target) :- !,
    check_no_part(Target),
    % TODO: 'src' and 'bin' Kind have WRONG names ('nothing' implies tgz and tbz)
    ( get_builder_flag(kind, Kind) ->
        true
    ; throw(bug_in_gen_pbundle)
    ),
    gen_pbundle_hook(Kind, Target, []).

% ---------------------------------------------------------------------------
% gen_commit_info

:- use_module(ciaobld(bundle_hash), [bundle_gen_commit_info/1]).

% Useful to include commit info in source distributions
'cmd.do.decl'(gen_commit_info).
'cmd.do'(gen_commit_info, Target) :- !,
    check_no_workspace(Target),
    check_no_part(Target),
    bundle_gen_commit_info(Target).

% ---------------------------------------------------------------------------
% Show bundle info

:- use_module(ciaobld(manifest_compiler), [bundle_info/1, bundle_info_src/1]).

'cmd.do.decl'(info).
'cmd.do'(info, Target) :- !,
    check_no_workspace(Target),
    check_no_part(Target),
    ( get_builder_flag(info_src, true) ->
        bundle_info_src(Target)
    ; bundle_info(Target)
    ).

% ---------------------------------------------------------------------------
% Show bundle documentation

:- use_module(ciaobld(lpdoc_aux), [show_doc/3]).
:- use_module(ciaobld(manifest_compiler), [main_file_relpath/2]).

% TODO: add command to locate path of a given command (use cmd_path)

%   invoke_lpdoc(['--autogen_warning=yes',
%                 '--allow_markdown=no',
%                 '--syntax_highlight=no',
%                 ~atom_concat('--output_dir=', DocDir),
%                 '-t', 'ascii',
%                 SrcPath2]),

% Show bundle documentation
% TODO: allow only one manual per bundle, allow manuals on items
'cmd.do.decl'(doc).
'cmd.do'(doc, Target) :- !,
    check_no_workspace(Target),
    check_no_part(Target),
    split_target(Target, Bundle, _Item),
    DocFormat = html, % TODO: customize?
    % just open all manuals
    ( % (failure-driven loop)
      (Target as bundledef_docs).manual(_Base, Props),
        show_doc(Bundle, ~main_file_relpath(Props), DocFormat),
        fail
    ; true
    ).
