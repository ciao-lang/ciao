:- module(_, [], [assertions, fsyntax, hiord]).

:- doc(title,  "Installation").
:- doc(author, "The Ciao Development Team").

:- doc(module, "This module implements basic operations for installing
   and uninstalling the contents of a bundle (source and binaries).

   An installation to a prefix copies files from the build area to the
   installation area (@tt{inst_ciao_root}, i.e.,
   @tt{<prefix>/ciao/<version>}); activation (a separate operation,
   see @pred{activate_inst/0}) creates the symbolic links to it from
   the standard directories of the prefix (e.g.,
   @tt{/usr/local/bin}).

   A staged installation (e.g., for a package) is an installation to
   the staging directory (@tt{--prefix}), without registration: the
   installation has no paths of its location.").

:- use_module(library(pathnames), [path_concat/3, path_dirname/2]).
:- use_module(library(bundle/bundle_paths), [bundle_path/3, bundle_path/4]).
:- use_module(library(messages), [warning_message/2]).
:- use_module(library(source_tree), [copy_file_tree/4, remove_glob/2]).
:- use_module(library(system_extra), [create_rel_link/2, perms_dir_mode/2]).
:- use_module(library(system), [mkpath/2]).
:- use_module(library(system_extra), [ignore_nosuccess/1, warn_on_nosuccess/1]).
:- use_module(library(system), [delete_directory/1, file_exists/1, directory_files/2]).
:- use_module(library(lists), [member/2, append/3]).

:- use_module(ciaobld(builder_aux), [remove_dir_nofail/1]). % TODO: system?
:- use_module(ciaobld(builder_aux), [lookup_workspace/3]).
:- use_module(ciaobld(config_common), [concat_ext/3, cmd_path/4, libcmd_path/4]).

% ===========================================================================
:- doc(section, "Paths for installation").

:- use_module(engine(internals), ['$bundle_prop'/2]).

:- export(perms/1).
% Define this to be the permissions for installed execs/dirs and data files:
perms(perms(rwX, rwX, rX)).

:- export(inst_prefix/1).
% The prefix of the installation: the --prefix option of the
% (un)install command; fails if none (install in place: no copy)
inst_prefix := Prefix :-
    get_builder_flag(prefix, Prefix),
    \+ Prefix = ''.

%:- export(inst_ciao_root_base/1).
% Base directory for CIAOROOT in global installation (<prefix>/ciao)
inst_ciao_root_base := ~path_concat(~inst_prefix, 'ciao').

% TODO: allow customization!
% TODO: cache?
:- export(inst_ciao_root/1).
% CIAOROOT for global installation (separted by the system version)
% (aka INST_CIAOROOT)
% E.g., <inst_ciao_root_base>/VERS
inst_ciao_root := Path :-
    Path0 = ~inst_ciao_root_base,
    ( % TODO: allow 'master' or 'HEAD'
      '$bundle_prop'(core, version(Version)) ->
        path_concat(Path0, Version, Path)
    ; throw(core_no_version)
    ).

:- export(inst_bundle_path/3).
% (like bundle_path/3 but relative to INST_CIAOROOT, with the layout
% of the workspace of the bundle, e.g., core, bndls/lpdoc)
inst_bundle_path(Bundle, Rel) := R :-
    R0 = ~path_concat(~inst_ciao_root, ~bundle_wksp_relpath(Bundle)),
    ( Rel = '.' ->
        R = R0
    ; R = ~path_concat(R0, Rel)
    ).

% Path of the directory of Bundle in its workspace
bundle_wksp_relpath(Bundle) := RelPath :-
    ( lookup_workspace(~bundle_path(Bundle, '.'), _, RelPath0),
      \+ RelPath0 = '' ->
        RelPath = RelPath0
    ; RelPath = Bundle
    ).

:- export(inst_builddir_path/2).
% Subpath of INST_CIAOROOT/build
inst_builddir_path(Rel) := R :-
    R0 = ~path_concat(~inst_ciao_root, 'build'),
    ( Rel = '.' ->
        R = R0
    ; R = ~path_concat(R0, Rel)
    ).

:- export(inst_cmd_path/4).
% Path for an executable command in global installations
% (e.g., INST_CIAOROOT/build/bin/<CMD>)
inst_cmd_path(_Bundle, Kind, File) := Path :-
    BinDir = ~inst_builddir_path('bin'),
    Path = ~path_concat(BinDir, ~concat_ext(Kind, File)).

:- export(inst_cmd_path/4).
% Path for a libexec command in global installations
% (e.g., INST_CIAOROOT/build/libexec/<CMD>)
inst_libcmd_path(_Bundle, Kind, File) := Path :-
    BinDir = ~inst_builddir_path('libexec'),
    Path = ~path_concat(BinDir, ~concat_ext(Kind, File)).

% ===========================================================================
:- doc(section, "Final paths (the installation, if any, else the tree)").
% (for registration: the installed copy when there is an installation
% prefix, see inst_prefix/1)

:- export(final_cmd_path/4).
% (for an installation, its activation link, which does not change
% when another version is activated)
final_cmd_path(Bundle, Kind, File) := Path :-
    ( inst_prefix(_) ->
        Path = ~active_cmd_path(Kind, File)
    ; Path = ~cmd_path(Bundle, Kind, File)
    ).

:- export(final_bundle_path/3).
final_bundle_path(Bundle, Rel) := Path :-
    ( inst_prefix(_) ->
        Path = ~inst_bundle_path(Bundle, Rel)
    ; Path = ~bundle_path(Bundle, Rel)
    ).

:- export(final_builddir_path/3).
final_builddir_path(Bundle, Rel) := Path :-
    ( inst_prefix(_) ->
        Path = ~inst_builddir_path(Rel) % TODO: Bundle ignored! This may be a problem if we have a global installation that installs bundles locally
    ; Path = ~bundle_path(Bundle, builddir, Rel)
    ).

% ===========================================================================
:- doc(section, "Paths for activation").

:- export(active_bindir/1).
% Directory for activation of binaries
% (default <prefix>/bin)
active_bindir := ~path_concat(~inst_prefix, 'bin').

:- export(active_docdir/2).
% Paths for doc activation
active_docdir(manl) := ~path_concat(~inst_prefix, 'share/man').
active_docdir(info) := ~path_concat(~inst_prefix, 'share/info').
% (other docs are kept in builddir, see activate_inst/0)

:- export(active_doc_entry/3).
:- pred active_doc_entry(Ext, F, Rel) # "@var{Rel} is the path,
   relative to its @pred{active_docdir/2}, of the activation link of
   the manual file @var{F} (named as in @tt{build/doc}), of suffix
   @var{Ext}. @apl{man} only finds a page in the directory of its
   section, named with the section as suffix: a man page goes in
   @tt{manl/} as @tt{<name>.l}.".

active_doc_entry(Ext, F, Rel) :-
    Ext = '.manl', atom_concat(Name, '.manl', F), !,
    atom_concat(Name, '.l', Page),
    path_concat('manl', Page, Rel).
active_doc_entry(_, F, F).

:- export(emacs_site_link/1).
% Activation link for the Ciao Emacs mode (relative to the prefix)
emacs_site_link := 'share/emacs/site-lisp/ciao-site-file.el'.

:- export(active_lib_path/2).
% Activation link of an installed file used from outside the
% installation (e.g., <prefix>/share/emacs/site-lisp/ciao-site-file.el)
active_lib_path(Rel) := ~path_concat(~inst_prefix, Rel).

:- export(active_cmd_path/3).
% Executable path in global installations for the active version
% (e.g., <prefix>/bin/ciaoc -> INST_CIAOROOT/build/bin/ciaoc)
active_cmd_path(Kind, File) := Path :-
    Path = ~concat_ext(Kind, ~path_concat(~active_bindir, File)).

% ---------------------------------------------------------------------------
% Support for versioned executable names (currently deprecated)

%% :- use_module(engine(internals), ['$bundle_prop'/2, '$bundle_id'/1]).
%% :- use_module(library(version_strings), [version_split_patch/3]).
%%
%% :- data version_nopatch_/2.
%% version_nopatch(Bundle, V) :-
%%      ( version_nopatch_(Bundle, V0) -> V = V0
%%      ; '$bundle_prop'(Bundle, version(Version)) ->
%%          version_split_patch(Version, V0, _),
%%          assertz_fact(version_nopatch_(Bundle, V0)),
%%          V = V0
%%      ; fail
%%      ).
%%
%% :- export(concat_ver/3).
%% % Obtain 'A-Ver' where Ver is the version of Bundle.
%% concat_ver(Bundle, A) := ~atom_concat([A, '-', ~version_nopatch(Bundle)]).

% ===========================================================================
:- doc(section, "Installation/uninstallation of directory layout").

:- export(install_bin_dirs/1).
install_bin_dirs(Bundle) :-
    instdir_install(dir(~inst_ciao_root_base)),
    instdir_install(dir(~inst_ciao_root)),
    instdir_install(dir(~inst_bundle_path(Bundle, '.'))).

% The files of Bundle, with the layout of its workspace: all that is
% installable (sources, Manifest, compiled files of an in-tree build,
% assets; also NODISTRIBUTE parts, which the built system may use),
% and the bundle catalog mark if the bundle is in one (see
% wksp_bundle_dirs/3)
:- export(install_bundle_tree/1).
install_bundle_tree(Bundle) :-
    BundleDir = ~bundle_path(Bundle, '.'),
    instdir_install(dir_rec(BundleDir, ~inst_bundle_path(Bundle, '.'))),
    ( path_split(BundleDir, CatalogDir, _),
      path_split(CatalogDir, _, 'bndls'),
      Mark = ~path_concat(CatalogDir, 'BUNDLE_CATALOG'),
      file_exists(Mark) ->
        InstMark = ~path_concat(~path_concat(~inst_ciao_root, 'bndls'), 'BUNDLE_CATALOG'),
        instdir_install(file(Mark, InstMark))
    ; true
    ).

% The bundle catalog mark (see install_bundle_tree/1), once no bundle
% is left in the catalog
uninstall_catalog_if_empty :-
    Bndls = ~path_concat(~inst_ciao_root, 'bndls'),
    ( file_exists(Bndls),
      directory_files(Bndls, Fs),
      \+ ( member(F, Fs), \+ F = '.', \+ F = '..', \+ F = 'BUNDLE_CATALOG' ) ->
        instdir_uninstall(file(~path_concat(Bndls, 'BUNDLE_CATALOG'))),
        instdir_uninstall(dir_if_empty(Bndls))
    ; true
    ).

:- export(uninstall_bin_dirs/1).
uninstall_bin_dirs(Bundle) :-
    instdir_uninstall(dir_rec(~inst_bundle_path(Bundle, '.'))),
    uninstall_catalog_if_empty,
    uninstall_builddir_if_empty,
    instdir_uninstall(dir_if_empty(~inst_ciao_root)),
    instdir_uninstall(dir_if_empty(~inst_ciao_root_base)).

% The foreign libraries of the commands (build/lib, next to the build/bin
% or build/libexec of the command From, see compiler/nativelink/nativelink__foreign),
% into the build/lib of the installation (all of them: shared by the
% commands; removed with the last command, see
% uninstall_foreign_libdir/0)
install_foreign_libdir(From) :-
    path_split(From, BinDir, _),
    path_split(BinDir, BuildDir, _),
    LibDir = ~path_concat(BuildDir, 'lib'),
    ( file_exists(LibDir) ->
        InstLibDir = ~inst_builddir_path('lib'),
        instdir_install(dir(InstLibDir)),
        directory_files(LibDir, Fs),
        ( member(F, Fs), \+ F = '.', \+ F = '..',
            install_bin_file(~path_concat(LibDir, F), ~path_concat(InstLibDir, F)),
            fail
        ; true
        )
    ; true
    ).

% The build/lib of the installation, once no command is left in its
% build/bin and build/libexec
uninstall_foreign_libdir :-
    ( ( member(D, ['bin', 'libexec']),
        Dir = ~inst_builddir_path(D),
        file_exists(Dir),
        directory_files(Dir, Fs),
        member(F, Fs), \+ F = '.', \+ F = '..' ) ->
        true
    ; InstLibDir = ~inst_builddir_path('lib'),
      ( file_exists(InstLibDir) -> instdir_uninstall(dir_rec(InstLibDir)) ; true )
    ).

% The build directory of the installation, once no bundle is left
% (each of its subdirectories if empty, and the Info 'dir' file of
% build/doc if it has no entries)
uninstall_builddir_if_empty :-
    uninstall_foreign_libdir,
    BuildDir = ~inst_builddir_path('.'),
    InfoDirFile = ~path_concat(~inst_builddir_path('doc'), 'dir'),
    ( info_dir_file_without_entries(InfoDirFile) ->
        instdir_uninstall(file(InfoDirFile))
    ; true
    ),
    ( file_exists(BuildDir) ->
        directory_files(BuildDir, Fs),
        ( member(F, Fs), \+ F = '.', \+ F = '..',
            instdir_uninstall(dir_if_empty(~path_concat(BuildDir, F))),
            fail
        ; true
        ),
        instdir_uninstall(dir_if_empty(BuildDir))
    ; true
    ).

:- use_module(library(stream_utils), [file_to_string/2]).

% File is an Info 'dir' file whose menu has no entries
info_dir_file_without_entries(File) :-
    file_exists(File),
    file_to_string(File, Str),
    \+ ( append(_, "\n* "||Rest, Str), \+ append("Menu:", _, Rest) ).

% ===========================================================================
:- doc(section, "Installation/uninstallation of registry files").
% Bundle registry and flags installation

% (a bundlereg has no paths to the bundle, so the installed one is the
% same as in the workspace; see manifest_compiler:make_bundlereg/3)

:- use_module(engine(internals), [bundlereg_filename/3]).
:- use_module(engine(internals), [get_bundlereg_dir/2]).
:- use_module(library(bundle/bundle_flags),
    [bundle_flags_file/2, bundlecfg_filename/3]).

:- use_module(ciaobld(manifest_compiler), [make_bundlereg/3]).

:- export(install_bundlereg/1).
install_bundlereg(Bundle) :-
    BundleDir = ~bundle_path(Bundle, '.'),
    %
    BundleRegDir = ~inst_bundlereg_dir,
    instdir_install(dir(BundleRegDir)),
    %
    RegFile = ~bundlereg_filename(Bundle, BundleRegDir),
    make_bundlereg(Bundle, BundleDir, RegFile),
    %
    CfgFile = ~bundle_flags_file(Bundle),
    InsCfgFile = ~bundlecfg_filename(Bundle, BundleRegDir),
    instdir_install(file(CfgFile, InsCfgFile)).

:- export(uninstall_bundlereg/1).
uninstall_bundlereg(Bundle) :-
    BundleRegDir = ~inst_bundlereg_dir,
    RegFile = ~bundlereg_filename(Bundle, BundleRegDir),
    InsCfgFile = ~bundlecfg_filename(Bundle, BundleRegDir),
    instdir_uninstall(file(RegFile)),
    instdir_uninstall(file(InsCfgFile)).

%:- export(inst_bundlereg_dir/1).
% bundlereg dir of the installation
inst_bundlereg_dir(BundleRegDir) :-
    inst_ciao_root(Wksp),
    get_bundlereg_dir(Wksp, BundleRegDir).

% ===========================================================================
:- doc(section, "Installation/uninstallation of cachedir files").

:- use_module(ciaobld(ciaoc_aux), [cachedir_prefix/2]).
:- use_module(library(streams)). % TODO: remove

:- export(install_cachedir/1).
install_cachedir(Bundle) :-
    ( bundle_cachedir_glob(Bundle, CacheDir, Glob) ->
        % out-of-tree build
        InstCacheDir = ~inst_cachedir,
        instdir_install(dir(InstCacheDir)),
        instdir_install(dir_prefix(CacheDir, Glob, InstCacheDir))
    ; true % in-tree build
    ).

:- export(uninstall_cachedir/1).
uninstall_cachedir(Bundle) :-
    ( bundle_cachedir_glob(Bundle, _CacheDir, Glob) ->
        % out-of-tree build
        InstCacheDir = ~inst_cachedir,
        instdir_uninstall(dir_prefix(Glob, InstCacheDir))
    ; true % in-tree build
    ).

bundle_cachedir_glob(Bundle, CacheDir, Glob) :-
    BundleDir = ~bundle_path(Bundle, '.'),
    cachedir_prefix(BundleDir, Prefix), % (may fail)
    % out-of-tree build
    path_split(Prefix, CacheDir, RelPrefix),
    Glob = ~atom_concat(RelPrefix, '.*'). % (e.g., lpdoc.*)

inst_cachedir(CacheDir) :-
    inst_ciao_root(Wksp),
    path_concat(Wksp, 'build/cache', CacheDir).

% ===========================================================================
:- doc(section, "Installation/uninstallation of files and directories").

:- use_module(ciaobld(builder_flags), [get_builder_flag/2]).

:- export(instdir_install/1).
% Creates a directory in the installation area
instdir_install(dir(Dir)) :-
    ( mkpath(Dir, ~perms_dir_mode(~perms)) -> % TODO: owner?
        true
    ; throw(error_msg("Could not create ~w", [Dir]))
    ).
% (copy all)
instdir_install(dir_rec(FromDir, ToDir)) :-
    copy_file_tree(installable_precomp(full),
                   FromDir, ToDir, ~perms).
% (copy all except .po and .itf)
instdir_install(src_dir_rec(FromDir, ToDir)) :-
    copy_file_tree(installable_precomp(src),
                   FromDir, ToDir, ~perms).
% (copy all matching a glob pattern)
instdir_install(dir_prefix(FromDir, Glob, ToDir)) :-
    copy_file_tree([file_p-match(name, glob(Glob))],
                   FromDir, ToDir, ~perms).
%
instdir_install(bin_file(From, To)) :-
    install_bin_file(From, To).
%
instdir_install(file(From, To)) :-
    install_file(From, To).
%
instdir_install(lib_file(Bundle, Path)) :-
    From = ~bundle_path(Bundle, Path),
    To = ~inst_bundle_path(Bundle, Path),
    install_file(From, To).
%
instdir_install(cmd_copy(Kind, Bundle, File)) :-
    From = ~cmd_path(Bundle, Kind, File),
    To = ~inst_cmd_path(Bundle, Kind, File),
    instdir_install(dir(~inst_builddir_path('bin'))),
    install_bin_file(From, To),
    install_foreign_libdir(From).
%
instdir_install(cmd_alias(Kind, Bundle, Src, Dest)) :-
    % another name for an installed command (in the installed
    % build/bin, so that activation links it too)
    From = ~inst_cmd_path(Bundle, Kind, Src),
    To = ~inst_cmd_path(Bundle, Kind, Dest),
    ignore_nosuccess(create_rel_link(From, To)).
%
instdir_install(lib_link(Bundle, Path, ActRel)) :-
    % activation link ActRel (under the prefix) to the installed Path of
    % Bundle
    From = ~inst_bundle_path(Bundle, Path),
    To = ~active_lib_path(ActRel),
    path_split(To, ToDir, _),
    mkpath(ToDir, ~perms_dir_mode(~perms)),
    ignore_nosuccess(create_rel_link(From, To)).
%
instdir_install(libcmd_copy(Kind, Bundle, File)) :-
    From = ~libcmd_path(Bundle, Kind, File),
    To = ~inst_libcmd_path(Bundle, Kind, File),
    instdir_install(dir(~inst_builddir_path('libexec'))),
    install_bin_file(From, To),
    install_foreign_libdir(From).
%
% TODO: control engine 'activation' operation?
%
instdir_install(eng_contents(Eng)) :- !,
    % Install engine (including C headers)
    instdir_install(dir(~inst_eng_path(engdir, Eng))), % TODO: set_file_perms or set_exec_perms?
    %
    LocalEng = ~eng_path(exec, Eng),
    InstEng = ~inst_eng_path(exec, Eng),
    % Install exec
    instdir_install(dir(~inst_eng_path(objdir_anyarch, Eng))), % TODO: set_file_perms or set_exec_perms?
    instdir_install(dir(~inst_eng_path(objdir, Eng))), % TODO: set_file_perms or set_exec_perms?
    instdir_install(bin_file(LocalEng, InstEng)),
    % Install the boot archive (in the directory of the engine, shared by
    % its configurations; made for the default one, see core.hooks.pl)
    LocalArchive = ~eng_path(boot_archive, Eng),
    ( file_exists(LocalArchive) ->
        instdir_install(file(LocalArchive, ~inst_eng_path(boot_archive, Eng)))
    ; true
    ),
    % Install headers
    HDir = ~eng_path(hdir, Eng),
    InstEngHDir = ~inst_eng_path(hdir, Eng),
    instdir_install(src_dir_rec(HDir, InstEngHDir)),
    % Install the engine as a static library and its configuration
    % (for C code that embeds it, see ciao-config)
    instdir_install(file(~eng_path(lib_a, Eng), ~inst_eng_path(lib_a, Eng))),
    instdir_install(dir(~inst_eng_path(cfgdir, Eng))),
    instdir_install(file(~path_concat(~eng_path(cfgdir, Eng), 'config_sh'),
                         ~path_concat(~inst_eng_path(cfgdir, Eng), 'config_sh'))).
instdir_install(eng_active(Eng)) :- !, % Activate engine (for multi-platform)
    eng_active_inst(Eng).

:- export(instdir_uninstall/1).
instdir_uninstall(cmd_alias(Kind, Bundle, _Src, Dest)) :-
    instdir_uninstall(file(~inst_cmd_path(Bundle, Kind, Dest))).
%
instdir_uninstall(cmd_copy(Kind, Bundle, File)) :-
    instdir_uninstall(file(~inst_cmd_path(Bundle, Kind, File))).
%
instdir_uninstall(lib_link(_Bundle, _Path, ActRel)) :-
    instdir_uninstall(file(~active_lib_path(ActRel))).
%
instdir_uninstall(libcmd_copy(Kind, Bundle, File)) :-
    instdir_uninstall(file(~inst_libcmd_path(Bundle, Kind, File))).
%
instdir_uninstall(file(File)) :-
    del_file_nofail(File).
%
instdir_uninstall(dir_rec(Dir)) :-
    safe_remove_dir_nofail(Dir).
%
instdir_uninstall(src_dir_rec(Dir)) :-
    safe_remove_dir_nofail(Dir).
%
instdir_uninstall(dir_prefix(Prefix, Dir)) :-
    Glob = ~atom_concat(Prefix, '.*'), % (e.g., lpdoc.*)
    remove_glob(Dir, Glob).
%
instdir_uninstall(dir(Dir)) :-
    warn_on_nosuccess(delete_directory(Dir)).
%
instdir_uninstall(dir_if_empty(Dir)) :-
    ignore_nosuccess(delete_directory(Dir)).
%
instdir_uninstall(lib_file(Bundle, Path)) :-
    To = ~inst_bundle_path(Bundle, Path),
    instdir_uninstall(file(To)).
instdir_uninstall(eng_contents(Eng)) :- !,
    % Uninstall engine
    instdir_uninstall(file(~inst_eng_path(exec, Eng))),
    instdir_uninstall(file(~inst_eng_path(boot_archive, Eng))),
    % Uninstall C headers
    InstEngHDir = ~inst_eng_path(hdir, Eng),
    instdir_uninstall(src_dir_rec(InstEngHDir)),
    % Uninstall the static library and the configuration
    instdir_uninstall(file(~inst_eng_path(lib_a, Eng))),
    InstCfgDir = ~inst_eng_path(cfgdir, Eng),
    instdir_uninstall(file(~path_concat(InstCfgDir, 'config_sh'))),
    instdir_uninstall(dir_if_empty(InstCfgDir)),
    instdir_uninstall(dir_if_empty(~path_dirname(InstCfgDir))),
    %
    instdir_uninstall(dir_if_empty(~inst_eng_path(objdir, Eng))),
    instdir_uninstall(dir_if_empty(~inst_eng_path(objdir_anyarch, Eng))),
    instdir_uninstall(dir_if_empty(~inst_eng_path(engdir, Eng))).
instdir_uninstall(eng_active(Eng)) :- !,
    % TODO: only if it coincides with the active version (better, do unactivation before)
    instdir_uninstall(file(~active_inst_eng_path(exec, Eng))),
    instdir_uninstall(file(~active_inst_eng_path(exec_anyarch, Eng))).

:- use_module(library(pathnames), [path_get_relative/3]).

% Remove dir recursively (with some additional safety checks)
safe_remove_dir_nofail(Dir) :-
    ( path_get_relative(~inst_ciao_root, Dir, _) ->
        % Inside inst_ciao_root
        remove_dir_nofail(Dir)
    ; % TODO: use a install_manifest.txt file (common practice)
      warning_message("Refusing to remove directories recursively outside the Ciao installation base: ~w", [Dir])
    ).

:- use_module(library(compiler/nativelink/eng_defs), [active_bld_eng_path/3]).

:- export(eng_active_bld/1).
% Create links for multi-platform engine selection (for build)
eng_active_bld(Eng) :-
    % E.g., ciaoengine.<OSARCH> -> <OSARCH>/ciaoengine
    A = ~eng_path(exec, Eng),
    B = ~active_bld_eng_path(exec, Eng),
    ignore_nosuccess(create_rel_link(A, B)),
    % Link for active exec_anyarch (E.g., ciaoengine -> ciaoengine.<OSARCH>)
    C = ~active_bld_eng_path(exec_anyarch, Eng),
    ignore_nosuccess(create_rel_link(B, C)).

% Like eng_active_bld/1, but for installed engines
eng_active_inst(Eng) :-
    % Link for active exec (E.g., ciaoengine.<OSARCH> -> ciaoengine-1.15/objs/<OSARCH>/ciaoengine) % TODO: 'activation' as a different operation?
    A = ~inst_eng_path(exec, Eng),
    B = ~active_inst_eng_path(exec, Eng),
    ignore_nosuccess(create_rel_link(A, B)),
    % Link for active exec_anyarch (E.g., ciaoengine -> ciaoengine.<OSARCH>)
    C = ~active_inst_eng_path(exec_anyarch, Eng),
    ignore_nosuccess(create_rel_link(B, C)).

% ---------------------------------------------------------------------------
% (special for engines)
% TODO: generalize a-la OptimComp to executables with native code
%   (which can also be bytecode loaders, etc.)

:- use_module(library(compiler/nativelink/eng_defs),
    [eng_path/3, eng_mainmod/2, rel_eng_path/3, path_under/3,
     active_eng_name/3]).

:- export(inst_eng_path/3).
% Engine directory layout in global installs (as eng_path/3 in the
% build area)
% TODO: Missing installation of lib_so
inst_eng_path(D, Eng) :=
    ~path_under(~path_concat(~inst_builddir_path(eng), ~eng_mainmod(Eng)),
                ~rel_eng_path(D, Eng)).

% Paths for the active engine and multi-platform engine selection
% (in global installation).
% TODO: define properly the 'activation' operation
active_inst_eng_path(D, Eng) :=
    ~path_concat(~inst_eng_path(objdir_anyarch, Eng), ~active_eng_name(D, Eng)).

% ---------------------------------------------------------------------------

:- use_module(library(system_extra), [
    del_file_nofail/1,
    set_file_perms/2,
    set_exec_perms/2]).
:- use_module(library(system), [copy_file/3]).

install_file(From, To) :-
    del_file_nofail(To),
    copy_file(From, To, [overwrite]),
    warn_on_nosuccess(set_file_perms(To, ~perms)).

install_bin_file(From, To) :-
    del_file_nofail(To),
    copy_file(From, To, [overwrite]),
    warn_on_nosuccess(set_exec_perms(To, ~perms)).

% ===========================================================================
:- doc(section, "Installation/uninstallation of documentation").

:- use_module(library(pathnames), [path_split/3, path_splitext/3]).
:- use_module(library(system), [file_exists/1]).
:- use_module(library(source_tree),
    [copy_file_or_dir/2, remove_file_or_dir/1]).

:- use_module(ciaobld(lpdoc_aux),
    [bld_manual_path/4,
     inst_manual_path/4]).

% % TODO: (not needed)
% versioned_manual_base(Bundle, Base) := R :-
%   ( V = ~bundle_version(Bundle) ->
%       R = ~atom_concat([Base, '-', V])
%   ; R = Base
%   ).

:- export(register_built_doc/3).
% Register a generated manual directly from the build directory,
% without copying or linking it into an installation prefix.
register_built_doc(Bundle, ManualBase, DocFormat) :-
    From = ~bld_manual_path(Bundle, ManualBase, DocFormat),
    ( file_exists(From) ->
        register_doc(DocFormat, From)
    ; true
    ).

:- export(unregister_built_doc/3).
% (undo register_built_doc/3)
unregister_built_doc(Bundle, ManualBase, DocFormat) :-
    From = ~bld_manual_path(Bundle, ManualBase, DocFormat),
    ( file_exists(From) ->
        unregister_doc(DocFormat, From)
    ; true
    ).

:- export(install_doc/3).
% Install manual `ManualBase` (name and version) from given `Bundle`
% and format `DocFormat`. Do nothing if manual is not generated.
install_doc(Bundle, ManualBase, DocFormat) :-
    From = ~bld_manual_path(Bundle, ManualBase, DocFormat),
    ( file_exists(From) ->
        % Copy
        Target = ~inst_manual_path(Bundle, ManualBase, DocFormat),
        path_split(Target, TargetDir, _),
        mkpath(TargetDir, ~perms_dir_mode(~perms)),
        copy_file_or_dir(From, TargetDir), % Assumes that filename is the same!
        install_doc_images(DocFormat, From, Target),
        % (the activation links are made by activate_inst/0)
        % Register Target (it has a different Info 'dir' file)
        register_doc(DocFormat, Target)
    ; true % message(warning, ['File ', From, ' not generated yet. Skipping copy'])
    ).

% An info file refers to its images by a path relative to itself, and
% Emacs resolves that against the directory where it found the file. So
% the directory of images is installed next to the info file, and linked
% next to its activation link in the shared infodir, just as the info
% file itself is. A manual without images has no such directory.
install_doc_images(info, From, Target) :- !,
    ImgFrom = ~manual_img_dir(From),
    ( file_exists(ImgFrom) ->
        path_split(Target, TargetDir, _),
        copy_file_or_dir(ImgFrom, TargetDir)
    ; true
    ).
install_doc_images(_, _, _).

link_doc_images(info, Target, ActTarget) :- !,
    ImgTarget = ~manual_img_dir(Target),
    ( file_exists(ImgTarget) ->
        ignore_nosuccess(create_rel_link(ImgTarget, ~manual_img_dir(ActTarget)))
    ; true
    ).
link_doc_images(_, _, _).

% Directory of the images of a manual, named after the manual itself.
% Has to agree with info_img_dir/1 in lpdoc.
manual_img_dir(ManualPath) := ImgDir :-
    path_splitext(ManualPath, Base, _),
    ImgDir = ~atom_concat(Base, '-figs').

:- export(uninstall_doc/3).
% Uninstall manual `ManualBase` (name and version) from given `Bundle`
% and format `DocFormat`. Do nothing if manual is not generated.
uninstall_doc(Bundle, ManualBase, DocFormat) :-
    % (the activation links are removed by deactivate_inst/0)
    Target = ~inst_manual_path(Bundle, ManualBase, DocFormat),
    ( file_exists(Target) ->
        % Unregister Target (it has a different Info 'dir' file)
        unregister_doc(DocFormat, Target),
        % Remove if needed
        uninstall_doc_images(DocFormat, Target),
        remove_file_or_dir(Target)
    ; true
    ).

% (undo install_doc_images/3 and link_doc_images/3)
uninstall_doc_images(info, Target) :- !,
    ImgTarget = ~manual_img_dir(Target),
    ( file_exists(ImgTarget) -> remove_file_or_dir(ImgTarget) ; true ).
uninstall_doc_images(_, _).

:- use_module(ciaobld(info_installer)).

register_doc(info, Target) :- !,
    % Add to the Info 'dir' file
    path_split(Target, TargetDir, _), % assume 'dir' file is here
    dirfile_install_info(Target, TargetDir).
register_doc(manl, Target) :- !,
    % Link it as man expects (so that the directory can be in MANPATH)
    Link = ~man_page_link(Target),
    mkpath(~path_dirname(Link), ~perms_dir_mode(~perms)),
    ignore_nosuccess(create_rel_link(Target, Link)).
register_doc(_, _).

unregister_doc(info, Target) :- !,
    % Remove from the Info 'dir' file
    path_split(Target, TargetDir, _), % assume 'dir' file is here
    dirfile_uninstall_info(Target, TargetDir).
unregister_doc(manl, Target) :- !,
    Link = ~man_page_link(Target),
    instdir_uninstall(file(Link)),
    instdir_uninstall(dir_if_empty(~path_dirname(Link))).
unregister_doc(_, _).

:- pred man_page_link(Target, Link) # "@var{Link} is the path of the
   link @tt{manl/<name>.l} next to the man page @var{Target}
   (@tt{<name>.manl}), which is where @apl{man} looks for it when its
   directory is in @tt{MANPATH}.".

man_page_link(Target) := Link :-
    path_split(Target, TargetDir, F),
    Link = ~path_concat(TargetDir, ~active_doc_entry('.manl', F)).

% ===========================================================================
:- doc(section, "Activation").
% The installed version Root = <prefix>/ciao/<vers> is the active one
% at <prefix> through links into it: <prefix>/bin (each entry of
% Root/build/bin), <prefix>/share/man and <prefix>/share/info (the man
% and info manuals of Root/build/doc; info ones with their figures and
% an entry in the Info 'dir' file) and the Emacs mode (see
% emacs_site_link/1). Registration names these links, so it does not
% change when another version is activated.

:- use_module(library(system), [file_property/2]).
:- use_module(library(pathnames), [path_norm/2, path_is_absolute/1]).
:- use_module(engine(internals), ['$bundle_id'/1]).

:- export(activate_inst/0).
% Activate the installation of this version at inst_prefix/1 (the
% links into other versions at that prefix are removed first)
activate_inst :-
    remove_links_into(~inst_ciao_root_base),
    Root = ~inst_ciao_root,
    link_entries(~path_concat(Root, 'build/bin'), ~active_bindir, ''),
    DocDir = ~path_concat(Root, 'build/doc'),
    link_entries(DocDir, ~active_docdir(manl), '.manl'),
    link_entries(DocDir, ~active_docdir(info), '.info'),
    ( '$bundle_id'(ciao_emacs),
      file_exists(~inst_bundle_path(ciao_emacs, 'elisp/ciao-site-file.el')) ->
        instdir_install(lib_link(ciao_emacs, 'elisp/ciao-site-file.el', ~emacs_site_link))
    ; true
    ).

:- export(activation_prefix/0).
% Ensure an installation prefix for activate/deactivate: the --prefix
% option, else the prefix of the running system when it is an
% installation (<prefix>/ciao/<vers>); the installation of this version
% must exist there
activation_prefix :-
    ( inst_prefix(_) -> true
    ; ciao_root(Root),
      path_split(Root, D, _),
      path_split(D, Prefix, 'ciao') ->
        set_builder_flag(prefix, Prefix)
    ; throw(error_msg("This system is not an installation (use --prefix=DIR)", []))
    ),
    ( file_exists(~inst_ciao_root) -> true
    ; throw(error_msg("No installation of this version at ~w", [~inst_prefix]))
    ).

:- use_module(engine(internals), [ciao_root/1]).
:- use_module(ciaobld(builder_flags), [set_builder_flag/2]).

:- export(inst_has_cmds/0).
% The installation of this version at inst_prefix/1 has commands
% (e.g., left after uninstalling some of its bundles)
inst_has_cmds :-
    Dir = ~inst_builddir_path('bin'),
    file_exists(Dir),
    directory_files(Dir, Fs),
    member(F, Fs), \+ F = '.', \+ F = '..',
    !.

:- export(deactivate_inst/0).
% Remove the activation links into the installation of this version
% at inst_prefix/1 (if it is the active one)
deactivate_inst :-
    remove_links_into(~inst_ciao_root).

:- export(inst_is_active/0).
% The installation of this version at inst_prefix/1 is the active one
inst_is_active :-
    Dir = ~active_bindir,
    file_exists(Dir),
    directory_files(Dir, Fs),
    member(F, Fs),
    link_into(~path_concat(Dir, F), ~inst_ciao_root),
    !.

% Link each entry of FromDir with suffix Ext ('' for all) into ToDir
% (as active_doc_entry/3 names it there)
link_entries(FromDir, ToDir, Ext) :-
    ( file_exists(FromDir) ->
        directory_files(FromDir, Fs),
        ( member(F, Fs), \+ F = '.', \+ F = '..',
          atom_concat(_, Ext, F),
            From = ~path_concat(FromDir, F),
            To = ~path_concat(ToDir, ~active_doc_entry(Ext, F)),
            mkpath(~path_dirname(To), ~perms_dir_mode(~perms)),
            ignore_nosuccess(create_rel_link(From, To)),
            ( Ext = '.info' ->
                link_doc_images(info, From, To),
                register_doc(info, To)
            ; true
            ),
            fail
        ; true
        )
    ; true
    ).

% Remove the activation links that point into Dir (and their Info
% 'dir' entries). Man pages were linked directly in share/man before
% they went in share/man/manl.
remove_links_into(Dir) :-
    ( ( ActDir = ~active_bindir
      ; ActDir = ~path_concat(~active_docdir(manl), 'manl')
      ; ActDir = ~active_docdir(manl)
      ; ActDir = ~active_docdir(info)
      ; ActDir = ~path_dirname(~active_lib_path(~emacs_site_link))
      ),
      file_exists(ActDir),
      directory_files(ActDir, Fs),
      member(F, Fs),
        Link = ~path_concat(ActDir, F),
        link_into(Link, Dir),
        ( atom_concat(_, '.info', F) -> unregister_doc(info, Link) ; true ),
        del_file_nofail(Link),
        fail
    ; true
    ).

% Link is a symbolic link to a path under Dir
link_into(Link, Dir) :-
    file_property(Link, linkto(Target0)),
    ( path_is_absolute(Target0) -> Target1 = Target0
    ; Target1 = ~path_concat(~path_dirname(Link), Target0)
    ),
    path_norm(Target1, Target),
    atom_concat(Dir, Rest, Target),
    ( Rest = '' -> true ; atom_concat('/', _, Rest) ),
    !.
