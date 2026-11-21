:- module(_, [], [fsyntax, hiord, assertions, regtypes, isomodes]).

:- doc(title, "Binary grade").
:- doc(author, "Jose F. Morales").

:- doc(module, "This module contains command definitions for the
   @tt{bin} grade, which builds/clean/install/uninstall binaries from
   sources.").

:- use_module(ciaobld(builder_cmds), [builder_cmd/2, target_is_workspace/1]).
:- use_module(ciaobld(manifest_compiler), [target_is_bundle/1, main_file_path/3]).

% ---------------------------------------------------------------------------

:- include(ciaobld(cmd_hooks)).

% ---------------------------------------------------------------------------

% Any target requires 'core.ciaobase' (this ensures that it is
% compiled first)
'grade.requires'(bin, bin, 'core.ciaobase').

% ---------------------------------------------------------------------------
% build/clean (bin)

'grade.cmd'(bin, build, build_bin).
'grade.cmd'(bin, clean, clean_bin).

'cmd.comment'(build_bin, ["building [bin]", "built [bin]"]).
'cmd.grade'(build_bin, bin).
'cmd.needs_grade_ready'(build_bin).
'cmd.needs_rescan'(build_bin).
'cmd.rescan_closure'(build_bin).
'cmd.needs_config'(build_bin).
'cmd.recursive'(build_bin, forward).
'cmd.do_before.decl'(build_bin).
'cmd.do_before'(build_bin, Target) :- !,
    % (the foreign dependencies of a bundle first, see foreign_install)
    ( target_is_bundle(Target) -> foreign_deps_install(Target) ; true ),
    builder_cmd(prepare_build_bin, Target).

:- use_module(ciaobld(foreign_install), [foreign_deps_install/1]).

'cmd.comment'(prepare_build_bin, ["preparing build [bin]", "prepared build [bin]"]).
'cmd.grade'(prepare_build_bin, custom_bin).

:- use_module(ciaobld(builder_aux), [builddir_clean/2]).
:- use_module(ciaobld(ciaoc_aux), [clean_tree/1]).
:- use_module(library(bundle/bundle_paths), [bundle_path/3]).
:- use_module(library(pathnames), [path_concat/3]).

% Like 'clean', but keeps documentation targets.
% (This reverses the 'build_bin' and part of 'build_docs' actions:
% the commands of the bundle, and its compiled modules)
'cmd.comment'(clean_bin, ["cleaning [bin]", "cleaned [bin]"]).
'cmd.grade'(clean_bin, bin).
'cmd.needs_config'(clean_bin).
'cmd.recursive'(clean_bin, backward).
'cmd.do_after.decl'(clean_bin).
'cmd.do_after'(clean_bin, Target) :- !,
    ( target_is_workspace(Target) -> true
    ; target_is_bundle(Target) ->
        do_clean_bundle(Target) 
    ; true 
    ).

% TODO: make it fine grained, implement clean_bin on primtgts
do_clean_bundle(Bundle) :-
    % TODO: clean only on lib, etc. areas (not externals/ etc.)
    % clean_tree(~bundle_path(Bundle, 'Manifest')) % TODO: only if it is a directory!
    clean_tree(~bundle_path(Bundle, '.')).

% ---------------------------------------------------------------------------
% install/uninstall (bin)

:- use_module(ciaobld(install_aux), [
  install_bin_dirs/1, uninstall_bin_dirs/1,
  install_bundle_tree/1,
  install_bundlereg/1, uninstall_bundlereg/1,
  install_cachedir/1, uninstall_cachedir/1
]).

'grade.cmd'(bin, install, install_bin).
'grade.cmd'(bin, uninstall, uninstall_bin).

'cmd.comment'(install_bin, ["installing [bin]", "installed [bin]"]).
'cmd.grade'(install_bin, bin).
'cmd.needs_inst_prefix'(install_bin).
%'cmd.needs_grade_ready'(install_bin).
'cmd.needs_rescan'(install_bin).
'cmd.rescan_closure'(install_bin).
'cmd.recursive'(install_bin, forward).
'cmd.do_before.decl'(install_bin).
'cmd.do_before'(install_bin, Target) :- !,
    ( target_is_workspace(Target) -> true
    ; target_is_bundle(Target) ->
        install_bin_dirs(Target),
        install_bundle_tree(Target)
    ; true
    ).
'cmd.do_after.decl'(install_bin).
'cmd.do_after'(install_bin, Target) :- !,
    ( target_is_workspace(Target) -> true
    ; target_is_bundle(Target) ->
        install_bundlereg(Target), % Activate
        install_cachedir(Target)
    ; true
    ).

'cmd.comment'(uninstall_bin, ["uninstalling [bin]", "uninstalled [bin]"]).
'cmd.grade'(uninstall_bin, bin).
'cmd.needs_inst_prefix'(uninstall_bin).
'cmd.recursive'(uninstall_bin, backward).
'cmd.do_before.decl'(uninstall_bin).
'cmd.do_before'(uninstall_bin, Target) :- !,
    ( target_is_workspace(Target) -> true
    ; target_is_bundle(Target) -> 
        uninstall_cachedir(Target),
        uninstall_bundlereg(Target) % Deactivate
    ; true
    ).
'cmd.do_after.decl'(uninstall_bin).
'cmd.do_after'(uninstall_bin, Target) :- !,
    ( target_is_workspace(Target) -> true
    ; target_is_bundle(Target) -> uninstall_bin_dirs(Target) % TODO: uninstall 'initial' bundle?
    ; true
    ).

% ---------------------------------------------------------------------------
% Primitive targets for bin grade

:- use_module(library(lists), [member/2, append/3]).
:- use_module(library(pathnames), [path_concat/3, path_split/3]).
:- use_module(library(bundle/bundle_paths), [bundle_path/3]).
:- use_module(ciaobld(messages_aux), [normal_message/2]).
% (build)
:- use_module(ciaobld(ciaoc_aux), [
    build_libs/3,
    cmd_build/1,
    build_eng_boot/1
]).
:- use_module(library(objtraits/objtraits_rt), [obj_invoke/3, obj_defines/3]).
:- use_module(library(aggregates), [findall/3]).
% (clean)
:- use_module(ciaobld(config_common), [cmd_path/4, libcmd_path/4]).
:- use_module(library(system), [file_exists/1]).
:- use_module(library(system_extra), [del_file_nofail/1]).

% The directories (absolute) that a lib/1 directory Dir of Bundle
% leaves out: those of the hook skip_lib/1 of Bundle, and the lib/1
% directories of its items (they build them) other than Dir
skip_lib_dirs(Bundle, Dir) := Ds :-
    ( obj_defines(Bundle, bundledef_bin, skip_lib(_)) ->
        Ds0 = ~findall(D, ( obj_invoke(Bundle, bundledef_bin, skip_lib(P)),
                            bundle_path(Bundle, P, D) )) % (not ~bundle_path: it would run before findall)
    ; Ds0 = []
    ),
    Ds1 = ~findall(D, ( bundle_item(Bundle, I),
                        obj_defines(I, bundledef_bin, lib(_)),
                        obj_invoke(I, bundledef_bin, lib(P)),
                        bundle_path(Bundle, P, D),
                        \+ D == Dir )),
    Ds = ~append(Ds0, Ds1).

:- use_module(ciaobld(bundlehooks/item_flags), [bundle_item/2]).
:- use_module(ciaobld(car_maker), [
    eng_build/1,
    eng_clean/1
]).
% (installation)
:- use_module(ciaobld(install_aux), [
    eng_active_bld/1,
    instdir_install/1,
    instdir_uninstall/1
]).

'grade.prim_kind'(bin, bin) :- !.
'grade.trait'(bin, bundledef_bin).
'grade.trait'(custom_bin, bundledef_bin). % (prepare_build_bin)
'grade.prim_do'(bin, Prim, Bundle, Cmd) :- !,
    prim(Prim, Bundle, Cmd).

% NOTE: install_bin and uninstall_bin need an installation prefix
% (see install_aux:inst_prefix/1)

% Commands with no default action in bin grade
prim(_, _, prebuild_bin) :- !. % (default is nop)
prim(_, _, register) :- !. % (default is nop)
prim(_, _, unregister) :- !. % (default is nop)
% lib/1 (without its subdirectories in skip_lib_dirs/3)
prim(lib(Path), Bundle, build_bin) :- !,
    Dir = ~bundle_path(Bundle, Path),
    build_libs(Bundle, Dir, ~skip_lib_dirs(Bundle, Dir)).
prim(lib(_), _Bundle, clean_bin) :- !.
% (lib/1, src/1, assets/1,2 are installed and uninstalled with the
% bundle directory, see install_bundle_tree/1 and uninstall_bin_dirs/1)
prim(lib(_), _Bundle, install_bin) :- !.
prim(lib(_), _Bundle, uninstall_bin) :- !.
% lib_force_build/1
prim(lib_force_build(Path), Bundle, build_bin) :- !, % TODO: hack for library/clpq, library/clpr (see core bundle)
    build_libs(Bundle, ~bundle_path(Bundle, Path), []).
prim(lib_force_build(_), _Bundle, clean_bin) :- !.
prim(lib_force_build(_), _Bundle, install_bin) :- !. % TODO: assume installed with lib()
prim(lib_force_build(_), _Bundle, uninstall_bin) :- !. % TODO: assume installed with lib()
% src/1
prim(src(_Path), _Bundle, build_bin) :- !. % (only for install_bin)
prim(src(_Path), _Bundle, clean_bin) :- !.
prim(src(_), _Bundle, install_bin) :- !.
prim(src(_), _Bundle, uninstall_bin) :- !.
% assets/1
prim(assets(_Path), _Bundle, build_bin) :- !.
prim(assets(_Path), _Bundle, clean_bin) :- !.
prim(assets(_), _Bundle, install_bin) :- !.
prim(assets(_), _Bundle, uninstall_bin) :- !.
% assets/2
prim(assets(_Path, _List), _Bundle, build_bin) :- !.
prim(assets(_Path, _List), _Bundle, clean_bin) :- !.
prim(assets(_, _), _Bundle, install_bin) :- !.
prim(assets(_, _), _Bundle, uninstall_bin) :- !.
% cmd_raw/3
prim(cmd_raw(_K, _File, _Props), _Bundle, build_bin) :- !.
prim(cmd_raw(_K, _File, _Props), _Bundle, clean_bin) :- !.
prim(cmd_raw(K, File, Props), Bundle, install_bin) :- !,
    instdir_install(cmd_copy(K, Bundle, File)),
    ( member(link_as(Link), Props) ->
        instdir_install(cmd_alias(K, Bundle, File, Link))
    ; true
    ).
prim(cmd_raw(K, File, Props), Bundle, uninstall_bin) :- !,
    ( member(link_as(Link), Props) ->
        instdir_uninstall(cmd_alias(K, Bundle, File, Link))
    ; true
    ),
    instdir_uninstall(cmd_copy(K, Bundle, File)).
% cmd/1: executable commands
prim(cmd(Path), Bundle, Cmd) :- atom(Path), !,
    path_split(Path, _, Name0),
    ( atom_concat(Name, '.pl', Name0) -> true
    ; Name = Name0
    ),
    prim(cmd(Name, [main=Path]), Bundle, Cmd).
prim(cmd(Name, Opts), Bundle, build_bin) :- !,
    cmd_build(~get_cmd_def(Bundle, Name, Opts)).
prim(cmd(Name, Opts), Bundle, clean_bin) :- !,
    cmd_def_kind(Opts, K),
    ( member(libexec, Opts) ->
        File = ~libcmd_path(Bundle, K, Name)
    ; File = ~cmd_path(Bundle, K, Name)
    ),
    ( file_exists(File) ->
        normal_message("cleaning ~w (command)", [Name]),
        del_file_nofail(File)
    ; true
    ).
prim(cmd(Name, Opts), Bundle, install_bin) :- !,
    % TODO: show the same kind of messages that are used when compiling libraries
    cmd_def_kind(Opts, K),
    ( member(libexec, Opts) ->
        normal_message("installing ~w (libexec)", [Name]),
        instdir_install(libcmd_copy(K, Bundle, Name))
    ; normal_message("installing ~w (command)", [Name]),
      instdir_install(cmd_copy(K, Bundle, Name))
    ).
prim(cmd(Name, Opts), Bundle, uninstall_bin) :- !,
    % TODO: show the same kind of messages that are used when compiling libraries
    cmd_def_kind(Opts, K),
    ( member(libexec, Opts) ->
        normal_message("uninstalling ~w (libexec)", [Name]),
        instdir_uninstall(libcmd_copy(K, Bundle, Name))
    ; normal_message("uninstalling ~w (command)", [Name]),
      instdir_uninstall(cmd_copy(K, Bundle, Name))
    ).
% eng/2: engines
% TODO: mimic 'cmd'! (this is a very similar case)
prim(eng(EngMainSpec, EngOpts), Bundle, build_bin) :- !,
    Eng = eng_def(Bundle, EngMainSpec, EngOpts),
    eng_build(Eng),
    % (its boot archive, see eng_boot_main/2; core's is made after
    % ciaoc, see core.hooks.pl)
    ( Bundle == core -> true ; build_eng_boot(Eng) ),
    % Activate
    eng_active_bld(Eng).
prim(eng(EngMainSpec, EngOpts), Bundle, clean_bin) :- !,
    eng_clean(eng_def(Bundle, EngMainSpec, EngOpts)).
prim(eng(EngMainSpec, EngOpts), Bundle, install_bin) :- !,
    Eng = eng_def(Bundle, EngMainSpec, EngOpts),
    instdir_install(eng_contents(Eng)),
    instdir_install(eng_active(Eng)).
prim(eng(EngMainSpec, EngOpts), Bundle, uninstall_bin) :- !,
    Eng = eng_def(Bundle, EngMainSpec, EngOpts),
    instdir_uninstall(eng_active(Eng)),
    instdir_uninstall(eng_contents(Eng)).
% (Error)
prim(X, _Bundle, Cmd) :-
    throw(error(unknown_primitive_target(X, Cmd), prim/3)).

get_cmd_def(Bundle, Name, Opts) := Def :-
    ( AbsPath = ~main_file_path(Bundle, Opts) -> true
    ; throw(cmd_requires_main(Name, Opts))
    ),
    Def = cmd_def(Bundle, AbsPath, Name, Opts).

% Properties of commands
% TODO: move to ciaoc_aux?
cmd_def_kind(Props, Kind) :-
    ( member(kind=Kind, Props) -> true ; Kind=plexe ).

