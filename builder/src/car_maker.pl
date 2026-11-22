:- module(_, [], [assertions, fsyntax, hiord, dcg]).

:- doc(title,  ".car file maker").

:- doc(author, "Jose F. Morales").
:- doc(author, "The Ciao Development Team").

:- doc(module, "This module implements a minimalistic build system for
   the engine, which includes an incremental build system for C code,
   some of them automatically generated from @lib{emugen}. The output
   can be both native executables, dynamic, and/or static libraries.

   See @lib{eng_defs} and @tt{build_car.sh} for more details.").

:- use_module(library(lists), [member/2]).
:- use_module(library(terms), [atom_concat/2]).
:- use_module(library(system), [file_exists/1]).
:- use_module(library(system_extra), [del_file_nofail/1, relpath/3]).
%
:- use_module(library(pathnames), [path_concat/3, path_split/3, path_get_relative/3]).
:- use_module(library(bundle/bundle_paths), [bundle_path/3]).
%
:- use_module(library(sh_process), [sh_process_call/3]).
:- use_module(ciaobld(messages_aux), [normal_message/2]).
:- use_module(ciaobld(ciaoc_aux), [invoke_boot_ciaoc/2]).
:- use_module(ciaobld(eng_defs),
    [eng_bundle/2,
     eng_mainmod/2,
     eng_mainbase/2,
     eng_srcdirs/2,
     eng_opts/2,
     eng_h_alias/2,
     eng_cfg/2,
     active_eng_name/3, % (only for message)
     eng_path/3]).

% ===========================================================================
:- doc(section, "Build of Engines").

:- use_module(engine(io_basic), [display/2]). % TODO: use messages lib

:- export(eng_build/1).
eng_build(Eng0) :-
    % Static dependencies
    eng_add_static_objs(Eng0, Eng),
    normal_message("compiling ~w (engine)", [~active_eng_name(exec, Eng)]),
    % The configuration of the car of the engine: the init file, the
    % version files, and meta_sh (from the bundle flags)
    eng_create_init(Eng),
    eng_prebuild_version_info(Eng),
    create_eng_meta_sh(Eng, ~bundle_flags_sh_file,
                       ~path_concat(~eng_path(cfgdir, Eng), 'meta_sh')),
    % then the car itself: the generated C, the engine compiled and its
    % boot archive
    eng_car(Eng).

% Add objects for static modules
eng_add_static_objs(Eng0, Eng) :-
    Eng0 = eng_def(Bundle, EngMainSpec, EngOpts0),
    ( member(static_mods(StatMods), EngOpts0) ->
        display(user_error, 'WARNING: static_mods(_) assumes that libraries are already compiled!\n'), % TODO: fix, enrich exprs
        get_static(StatMods, StatBases, AddObjs),
        EngOpts = [static_bases(StatBases), static_objs(AddObjs)|EngOpts0]
    ; EngOpts = EngOpts0
    ),
    Eng = eng_def(Bundle, EngMainSpec, EngOpts).

:- export(eng_clean/1).
% Clean the engine (including .pl sources)
eng_clean(Eng) :-
    % Clean the engine build area (none if the engine was never built,
    % e.g., the wasm engines without emscripten), and its generated C
    % (src/, include/: the car extension compiles the engine module
    % again when they are missing, see nativelink__car)
    EngDir = ~eng_path(engdir, Eng),
    ( file_exists(EngDir) ->
        build_car(Eng, clean, []),
        remove_dir_nofail(~path_concat(EngDir, 'src')),
        remove_dir_nofail(~path_concat(EngDir, 'include'))
    ; true
    ).

:- use_module(library(source_tree), [remove_dir/1]).
remove_dir_nofail(Dir) :-
    ( file_exists(Dir) -> remove_dir(Dir) ; true ).

% The car of Eng in its directory (see nativelink__car): made by the
% bootstrap compiler, as no ciaoc of this build exists yet for core's
% engine
:- use_module(ciaobld(builder_aux), [ensure_bootbuilddir/2]).
eng_car(Eng) :-
    In = ~atom_concat(~eng_mainbase(Eng), '.pl'),
    path_split(In, Dir, _),
    % (the bootstrap compiler writes in the bundle workspace's build-boot/)
    ensure_bootbuilddir(~eng_bundle(Eng), 'cache'),
    % (-x: the libraries that its boot archive packs are compiled if
    % needed, e.g., those of the runtime of the WebAssembly engine)
    % TODO: the bootstrap compiler's --car DIR; after the next promote,
    %   --car -o DIR
    invoke_boot_ciaoc(['-x', '--car', ~eng_path(engdir, Eng),
                       '--eng-cfg', ~eng_cfg(Eng), In], [cwd(Dir)]).

:- use_module(engine(stream_basic), [absolute_file_name/2]).
:- use_module(engine(internals), [a_filename/2]). % ('.a' static lib)

get_static([], [], []).
get_static([Spec|Specs], [Base|Bases], [FileA|FilesA]) :-
    absolute_file_name(Spec, File),
    atom_concat(Base, '.pl', File),
    a_filename(Base, FileA),
    file_exists(FileA),
    !,
    get_static(Specs, Bases, FilesA).
get_static([_Spec|Specs], Bases, FilesA) :-
    % module does not seem to have foreign code (.a)
    get_static(Specs, Bases, FilesA).

% ---------------------------------------------------------------------------
% Create engine initialization code

%:- export(eng_create_init/1).
% Generates engine initialization code
eng_create_init(Eng) :-
    F = ~path_concat(~eng_path(cdir, Eng), 'eng_static_mod.c'),
    EngOpts = ~eng_opts(Eng),
    eng_static_mod_c(EngOpts, Text, []),
    mkpath_and_update(Text, F).

% (included by eng_main.c: init_everything(), passed to the engine with
% eng_set_init_everything(), see eng_registry.c)
eng_static_mod_c(EngOpts) --> { member(static_bases(Bases), EngOpts) }, !,
    "#define ENG_HAS_INIT_EVERYTHING 1\n",
    "static void init_everything(void) {\n",
    stat_mod_inits(Bases),
    "}\n".
eng_static_mod_c(_EngOpts) --> [].

stat_mod_inits([]) --> [].
stat_mod_inits([Base|Bases]) --> stat_mod_init(Base), stat_mod_inits(Bases).

% Generate C code to register and initialize the static module
stat_mod_init(Base) -->
    { path_split(Base, _, Mod) },
    % TODO: identifier mangling/demanging for Mod as C identifier (share with foreign interface)
    % TODO: escape Mod as string
    "{ ",
    "void ", atm(Mod), "_init(char *module);", " ",
    "define_c_static_mod(\"", atm(Mod), "\");",
    atm(Mod), "_init(\"", atm(Mod), "\");",
    " }\n".

% ---------------------------------------------------------------------------
:- doc(section, "Sysdep configuration step (see config-sysdep.sh)").

% NOTE: Part of this code is implemented in builder/sh_code (since it
%   is needed for bootstrap)

:- use_module(engine(internals), [get_bundlereg_dir/2]).

:- export(bundle_flags_sh_file/1).
% File where config-sysdep.sh expects the bundle flags (in .sh format,
% through meta_sh)
% (see bundle_flags_file/2)
bundle_flags_sh_file := Path :-
    ciao_root(CiaoRoot),
    get_bundlereg_dir(CiaoRoot, BundleRegDir),
    path_concat(BundleRegDir, 'core.bundlecfg_sh', Path). % TODO: hardwired 'core'

% Create meta_sh for config-sysdep and engine build
% TODO: At least $eng_name and $eng_h_alias should be created at the
%   same time than 'eng_info_mk'; the others are resolved names and
%   cannot; all should be customizable from ciaoengine.pl (in some
%   form).

create_eng_meta_sh(Eng, CfgInput, EngMetaSh) :-
    path_dirname(EngMetaSh, CfgDir),
    eng_meta_sh(Eng, CfgDir, CfgInput, Text, []),
    mkpath_and_update(Text, EngMetaSh).

% Paths in meta_sh are relative to its directory CfgDir when both are
% in the Ciao root, as $bld_cfgdir/<path> ($bld_cfgdir is defined where
% meta_sh is loaded, in build_car.sh and config-sysdep.sh), so that a
% moved tree needs no new configuration
meta_sh_path(CfgDir, Path) := RelPath :-
    ciao_root(Root),
    path_get_relative(Root, CfgDir, _),
    ( Path = Root -> true ; path_get_relative(Root, Path, _) ),
    !,
    relpath(CfgDir, Path, RelPath0),
    path_concat('$bld_cfgdir', RelPath0, RelPath).
meta_sh_path(_, Path) := Path.

meta_sh_paths([], _) := [].
meta_sh_paths([P|Ps], CfgDir) := [~meta_sh_path(CfgDir, P)| ~meta_sh_paths(Ps, CfgDir)].

% TODO: Document: many dirs with .c and .h are "materalized" into a single code view during build_car.sh
eng_meta_sh(Eng, CfgDir, CfgInput) -->
    { EngMainMod = ~eng_mainmod(Eng) },
    { EngSrcDirs = ~meta_sh_paths(~eng_srcdirs(Eng), CfgDir) },
    { EngOpts = ~eng_opts(Eng) },
    % engine name
    sh_def('eng_name', EngMainMod),
    % sub-directory in include/ for engine headers
    { eng_h_alias(Eng, HAlias) },
    sh_def('eng_h_alias', HAlias), % TODO: allow many? (alias=path:alias=...)
    % directory for engine source (not autogenerated)
    % TODO: separate with ':' like paths?
    { EngSrcPath = ~atom_concat_with_blanks(EngSrcDirs) },
    sh_def('eng_srcpath', EngSrcPath),
    % use STAT_LIBS (system static libs)
    ( { member(add_stat_libs, EngOpts) } ->
        sh_def('eng_use_stat_libs', yes)
    ; sh_def('eng_use_stat_libs', no)
    ),
    % cross compilation
    ( { member(cross(CrossOs, CrossArch), EngOpts) } ->
        sh_def('eng_cross_os', CrossOs),
        sh_def('eng_cross_arch', CrossArch)
    ; []
    ),
    % explicit engine options (cdefs/1, see emit_cdefs)
    { member(cdefs(Ds), EngOpts) -> EngCDefs = ~atom_concat_with_blanks(Ds)
    ; EngCDefs = ''
    },
    sh_def('eng_cdefs', EngCDefs),
    % static .a for foreign code
    { member(static_objs(AddObjs0), EngOpts) ->
        AddObjs = ~atom_concat_with_blanks(~meta_sh_paths(AddObjs0, CfgDir))
    ; AddObjs = ''
    },
    sh_def('eng_addobj', AddObjs),
    % extra configuration (config_sh) for static foreign code
    { member(static_cfgs(AddCfgs0), EngOpts) ->
        AddCfgs = ~atom_concat_with_blanks(~meta_sh_paths(~cfgdirs(AddCfgs0), CfgDir))
    ; AddCfgs = ''
    },
    sh_def('eng_addcfg', AddCfgs),
    % Input for configuration
    sh_def('eng_core_config', ~meta_sh_path(CfgDir, CfgInput)).

cfgdirs([], []).
cfgdirs([at_bundle(B, Spec)|Xs], [Y|Ys]) :-
    Eng = eng_def(B, Spec, []), % TODO: not necessarily an engine! fix
    Y = ~eng_path(cfgdir, Eng),
    cfgdirs(Xs, Ys).

% TODO: Missing escape (if needed)
sh_def(Var,Val) -->
    atm(Var),
    "=\"", atm(Val),
    "\"\n".

atm(X) --> { atom_codes(X, Cs) }, str(Cs).

num(X) --> { number_codes(X, Cs) }, str(Cs).

str([]) --> [].
str([C|Cs]) --> [C], str(Cs).

% TODO: duplicated
atom_concat_with_blanks(L) := ~atom_concat(~separate_with_blanks(L)).

separate_with_blanks([]) := [] :- !.
separate_with_blanks([A]) := [A] :- !.
separate_with_blanks([A, B|Cs]) := [A, ' '|~separate_with_blanks([B|Cs])] :- !.

% ===========================================================================
:- doc(section, "_Version info for engine").

:- use_module(library(bundle/bundle_info), [bundle_version/2]).
:- use_module(library(version_strings), [version_parse/4, version_split_patch/3]).
:- use_module(ciaobld(bundle_hash), [bundle_commit_info/3]).

% TODO: see generate_version_auto/2

%:- export(eng_prebuild_version_info/1).
% Prepare version.c and version.h with version information.
%
% TODO: Write the part that generates the commit/version info in
%   Prolog -- write a dummy version for bootstrapping
%
eng_prebuild_version_info(Eng) :-
    VerBundle = core, % bundle used to extract version
    gen_eng_version_h(VerBundle, Eng),
    gen_eng_version_c(VerBundle, Eng).

gen_eng_version_h(VerBundle, Eng) :-
    H = ~path_concat(~eng_path(hdir, Eng), ~eng_h_alias(Eng)),
    VerH = ~path_concat(H, 'version.h'),
    version_h(VerBundle, TextH, []),
    mkpath_and_update(TextH, VerH).

gen_eng_version_c(VerBundle, Eng) :-
    VerC = ~path_concat(~eng_path(cdir, Eng), 'version.c'),
    version_c(VerBundle, TextC, []),
    mkpath_and_update(TextC, VerC).

% (version.h, included by most of the engine, changes only with the
% version; what changes with each commit is in version.c)
version_h(Bundle) -->
    { Version = ~bundle_version(Bundle) },
    "#ifndef _CIAO_VERSION_H\n",
    "#define _CIAO_VERSION_H\n",
    "#define CIAO_VERSION_STRING \"Ciao ", atm(Version), "\"\n",
    { version_parse(Version, Major, Minor, Patch) },
    "#define CIAO_MAJOR_VERSION ", num(Major), "\n",
    "#define CIAO_MINOR_VERSION ", num(Minor), "\n",
    "#define CIAO_PATCH_NUMBER ", num(Patch), "\n",
    "#endif /* _CIAO_VERSION_H */\n".

% (the version shown by the engine, with the commit if known)
version_string(Bundle) -->
    { CommitDate = ~bundle_commit_info(Bundle, date) },
    { CommitDesc = ~bundle_commit_info(Bundle, desc) },
    { \+ CommitDesc = 'Unknown' },
    !,
    "Ciao ", atm(CommitDesc), " (", atm(CommitDate), ")".
version_string(Bundle) -->
    % No commit info
    { Version = ~bundle_version(Bundle) },
    "Ciao ", atm(Version).

version_c(Bundle) -->
    { Version = ~bundle_version(Bundle) },
    { version_split_patch(Version, VersionNopatch, Patch) },
    { CommitBranch = ~bundle_commit_info(Bundle, branch) },
    { CommitId = ~bundle_commit_info(Bundle, id) },
    { CommitDate = ~bundle_commit_info(Bundle, date) },
    { CommitDesc = ~bundle_commit_info(Bundle, desc) },
    % TODO: Use just version? (do not define ciao_patch, commit info, etc.)
    "char *ciao_version = \"", atm(VersionNopatch), "\";\n",
    "char *ciao_patch = \"", atm(Patch), "\";\n",
    "char *ciao_commit_branch = \"", atm(CommitBranch), "\";\n",
    "char *ciao_commit_id = \"", atm(CommitId), "\";\n",
    "char *ciao_commit_date = \"", atm(CommitDate), "\";\n",
    "char *ciao_commit_desc = \"", atm(CommitDesc), "\";\n",
    "char *ciao_version_string = \"", version_string(Bundle), "\";\n".

% ===========================================================================
:- doc(section, "_Interface to build_car.sh").

% Target = build|clean|... (see build_car.sh for details)

build_car(Eng, Target, Env0) :-
    EngDir = ~eng_path(engdir, Eng),
    EngCfg = ~eng_cfg(Eng),
    Env = ['ENG_CFG' = EngCfg|Env0],
    sh_process_call(~build_car_sh, [Target, EngDir], [env(Env)]).

:- use_module(engine(internals), [ciao_root/1]).

build_car_sh := ~bundle_path(core, 'lib/compiler/nativelink/car/build_car.sh').

% ---------------------------------------------------------------------------
:- doc(section, "Detect OS and architecture").
% TODO: This may not need to execute sh code (we can precompute on bootstrap)

:- export(sysconf_os/1).
% Detect the current operating system.
sysconf_os(OS) :-
    get_sysconf(['--os'], OS).

% (See scan_bootstrap_opts.sh)

:- export(sysconf_arch/3).
% Detect the current architecture. Select 32 or 64 bits if M32 or M64
% is 'yes', respectively.
sysconf_arch(M32, M64, Arch) :-
    get_sysconf(['--arch'], Arch0),
    ( M32 = yes -> arch32(Arch0, Arch)
    ; M64 = yes -> arch64(Arch0, Arch)
    ; Arch = Arch0
    ).

arch32('Sparc64', 'Sparc') :- !.
arch32('x86_64', 'i686') :- !.
arch32('ppc64', 'ppc') :- !.
arch32('ppc64le', 'ppc') :- !.
arch32(Arch, Arch). % assume 32-bit

arch64('Sparc64', 'Sparc64') :- !.
arch64('x86_64', 'x86_64') :- !.
arch64('ppc64', 'ppc64') :- !.
arch64('ppc64le', 'ppc64le') :- !.
arch64(_, empty). % force error % TODO: emit error instead?

ciao_sysconf_sh := ~bundle_path(core, 'lib/compiler/nativelink/car/config-sysdep/ciao_sysconf').

get_sysconf(Args, Val) :-
    sh_process_call(~ciao_sysconf_sh, Args,
                    [stderr(stdout), stdout(string(Val0)), status(_)]),
    atom_codes(Val, Val0).

% ---------------------------------------------------------------------------

:- use_module(library(pathnames), [path_dirname/2]).
:- use_module(library(system_extra), [mkpath/1]).
:- use_module(ciaobld(builder_aux), [update_file_from_string/3]).

% Make sure that the path to F exists and write Text to F, preserving
% the timestamp if the contents did not change.
mkpath_and_update(Text, F) :-
    path_dirname(F, D),
    mkpath(D),
    update_file_from_string(Text, F, _).

