:- module(_, [], [assertions, fsyntax, dcg]).

:- doc(title, "Car maker").
:- doc(author, "Jose F. Morales").
:- doc(author, "The Ciao Development Team").

:- doc(module, "The configuration of the car of an engine, which
   @apl{ciaoc} @tt{--car} writes (see @lib{nativelink__car}),
   the clean of a car (@tt{--car-clean}), and the detection of the
   platform, next to the car scripts (@tt{car/}).  It uses only modules
   that @apl{ciaoc} links (the builder gives the options of the engine,
   @tt{--eng-opts}, see @lib{eng_defs}; the version files and the flags in sh format of the
   engines are in the engine sources, see @tt{engine.hooks.pl}).").

:- use_module(library(lists), [member/2, append/3]).
:- use_module(library(aggregates), [findall/3]).
:- use_module(library(terms), [atom_concat/2]).
:- use_module(library(pathnames),
    [path_concat/3, path_split/3, path_splitext/3, path_dirname/2,
     path_get_relative/3, path_relative_to/3]).
:- use_module(library(system),
    [file_exists/1, mkpath/1, directory_files/2, file_property/2,
     delete_file/1, delete_directory/1]).
:- use_module(library(stream_utils), [update_file/2]).
:- use_module(library(bundle/bundle_paths),
    [bundle_path/3, bundle_path/4, ext_absolute_file_name/3]).
:- use_module(library(process), [process_call/3]).
:- use_module(engine(internals), [ciao_root/1, a_filename/2]).
:- use_module(engine(stream_basic), [absolute_file_name/2]).
:- use_module(engine(messages_basic), [message/2]).
:- use_module(engine(system_info), [get_os/1, get_arch/1]).

% ---------------------------------------------------------------------------
:- doc(section, "The configuration of an engine car").

:- export(write_car_config/4).
:- pred write_car_config(Dir, Cfg, EngFile, EngOpts) # "Write in the
   car @var{Dir} of the engine module @var{EngFile}, for the engine
   configuration @var{Cfg}, what its native build reads:
   @tt{cfg/Cfg/meta_sh} (for @tt{config-sysdep.sh} and
   @tt{build_car.sh}) and @tt{src/eng_static_mod.c} (the init of its
   static modules), by the options of the engine @var{EngOpts} (see
   @lib{eng_defs}); each file only if it changes.".

write_car_config(Dir, Cfg, EngFile, Opts0) :-
    add_static_objs(Opts0, Opts),
    eng_static_mod_c(Opts, InitText, []),
    mkpath_and_update(InitText, ~path_concat(~path_concat(Dir, 'src'), 'eng_static_mod.c')),
    CfgDir = ~path_concat(~path_concat(Dir, 'cfg'), Cfg),
    eng_meta_sh(EngFile, Opts, Cfg, CfgDir, MetaText, []),
    mkpath_and_update(MetaText, ~path_concat(CfgDir, 'meta_sh')).

% The objects of the static modules (static_mods(Specs): their .a, of
% those that have foreign code)
add_static_objs(Opts0, Opts) :-
    ( member(static_mods(StatMods), Opts0) ->
        message(warning, ['static_mods(_) assumes that libraries are already compiled']), % TODO: fix, enrich exprs
        get_static(StatMods, StatBases, AddObjs),
        Opts = [static_bases(StatBases), static_objs(AddObjs)|Opts0]
    ; Opts = Opts0
    ).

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

% (included by eng_main.c: init_everything(), passed to the engine with
% eng_set_init_everything(), see eng_registry.c)
eng_static_mod_c(Opts) --> { member(static_bases(Bases), Opts) }, !,
    "#define ENG_HAS_INIT_EVERYTHING 1\n",
    "static void init_everything(void) {\n",
    stat_mod_inits(Bases),
    "}\n".
eng_static_mod_c(_Opts) --> [].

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

% TODO: At least $eng_name and $eng_h_alias should be created at the
%   same time than 'eng_info_mk'; the others are resolved names and
%   cannot; all should be customizable from ciaoengine.pl (in some
%   form).
% TODO: Document: many dirs with .c and .h are "materalized" into a single code view during build_car.sh
eng_meta_sh(EngFile, Opts, Cfg, CfgDir) -->
    { path_splitext(EngFile, EngBase, _),
      path_split(EngBase, EngSrcDir, EngMainMod) },
    % engine name
    sh_def('eng_name', EngMainMod),
    % sub-directory in include/ for engine headers
    { member(h_alias(HAlias), Opts) -> true ; HAlias = ciao },
    sh_def('eng_h_alias', HAlias), % TODO: allow many? (alias=path:alias=...)
    % directories of the engine sources (not generated): that of the
    % engine module, then those of usepath(Spec)
    % TODO: separate with ':' like paths?
    { findall(D, ( member(usepath(Spec), Opts),
                   ext_absolute_file_name(Spec, EngSrcDir, D) ), Others),
      EngSrcPath = ~atom_concat_with_blanks(~meta_sh_paths([EngSrcDir|Others], CfgDir)) },
    sh_def('eng_srcpath', EngSrcPath),
    % use STAT_LIBS (system static libs)
    ( { member(add_stat_libs, Opts) } ->
        sh_def('eng_use_stat_libs', yes)
    ; sh_def('eng_use_stat_libs', no)
    ),
    % cross compilation
    ( { member(cross(CrossOs, CrossArch), Opts) } ->
        sh_def('eng_cross_os', CrossOs),
        sh_def('eng_cross_arch', CrossArch)
    ; []
    ),
    % explicit engine options (cdefs/1, see emit_cdefs)
    { member(cdefs(Ds), Opts) -> EngCDefs = ~atom_concat_with_blanks(Ds)
    ; EngCDefs = ''
    },
    sh_def('eng_cdefs', EngCDefs),
    % static .a for foreign code
    { member(static_objs(AddObjs0), Opts) ->
        AddObjs = ~atom_concat_with_blanks(~meta_sh_paths(AddObjs0, CfgDir))
    ; AddObjs = ''
    },
    sh_def('eng_addobj', AddObjs),
    % extra configuration (config_sh) for static foreign code
    { member(static_cfgs(AddCfgs0), Opts) ->
        AddCfgs = ~atom_concat_with_blanks(~meta_sh_paths(~cfgdirs(AddCfgs0, Cfg), CfgDir))
    ; AddCfgs = ''
    },
    sh_def('eng_addcfg', AddCfgs),
    % the flags in sh format (see engine.hooks.pl)
    sh_def('eng_core_config', ~meta_sh_path(CfgDir, ~bundle_path(core, 'engine/ciaoengine_config.auto.sh'))).

% The cfg dirs, for Cfg, of the cars at_bundle(B, Spec) (in the build
% directory of B, as eng_defs:eng_path/3)
cfgdirs([], _, []).
cfgdirs([at_bundle(B, Spec)|Xs], Cfg, [Y|Ys]) :-
    path_split(~bundle_path(B, Spec), _, Mod), % TODO: not necessarily an engine! fix
    Y = ~path_concat(~path_concat(~path_concat(~bundle_path(B, builddir, 'eng'), Mod), 'cfg'), Cfg),
    cfgdirs(Xs, Cfg, Ys).

% Paths in meta_sh are relative to its directory CfgDir when both are
% in the Ciao root, as $bld_cfgdir/<path> ($bld_cfgdir is defined where
% meta_sh is loaded, in build_car.sh and config-sysdep.sh), so that a
% moved tree needs no new configuration
meta_sh_path(CfgDir, Path) := RelPath :-
    ciao_root(Root),
    path_get_relative(Root, CfgDir, _),
    ( Path = Root -> true ; path_get_relative(Root, Path, _) ),
    !,
    path_relative_to(CfgDir, Path, RelPath0),
    path_concat('$bld_cfgdir', RelPath0, RelPath).
meta_sh_path(_, Path) := Path.

meta_sh_paths([], _) := [].
meta_sh_paths([P|Ps], CfgDir) := [~meta_sh_path(CfgDir, P)| ~meta_sh_paths(Ps, CfgDir)].

% TODO: Missing escape (if needed)
sh_def(Var,Val) -->
    atm(Var),
    "=\"", atm(Val),
    "\"\n".

atm(X) --> { atom_codes(X, Cs) }, str(Cs).

str([]) --> [].
str([C|Cs]) --> [C], str(Cs).

atom_concat_with_blanks(L) := ~atom_concat(~separate_with_blanks(L)).

separate_with_blanks([]) := [] :- !.
separate_with_blanks([A]) := [A] :- !.
separate_with_blanks([A, B|Cs]) := [A, ' '|~separate_with_blanks([B|Cs])] :- !.

% Make sure that the path to F exists and write Text to F, preserving
% the timestamp if the contents did not change.
mkpath_and_update(Text, F) :-
    path_dirname(F, D),
    mkpath(D),
    update_file(Text, F).

% ---------------------------------------------------------------------------
:- doc(section, "The clean of a car").

:- export(car_clean/1).
:- pred car_clean(Dir) # "Clean the car @var{Dir}: the objects and the
   configuration of each of its engine configurations (@tt{objs/},
   @tt{cfg/}) and its generated C (@tt{src/}, @tt{include/}: the car
   extension compiles the engine module again when they are missing,
   see @lib{nativelink__car}); its boot archive stays.".

car_clean(Dir) :-
    ( member(Sub, ['objs', 'cfg', 'src', 'include']),
        remove_tree(~path_concat(Dir, Sub)),
        fail
    ; true
    ).

% Remove Path (a file, a link, or a directory with its contents; nothing
% if it does not exist)
remove_tree(Path) :-
    ( file_property(Path, linkto(_)) ->
        delete_file(Path)
    ; file_exists(Path), file_property(Path, type(directory)) ->
        directory_files(Path, Fs),
        ( member(F, Fs), \+ F = '.', \+ F = '..',
            remove_tree(~path_concat(Path, F)),
            fail
        ; true
        ),
        delete_directory(Path)
    ; file_exists(Path) ->
        delete_file(Path)
    ; true
    ).

car_script(Rel) := ~path_concat(~bundle_path(core, 'lib/compiler/nativelink/car'), Rel).

% ---------------------------------------------------------------------------
:- doc(section, "Detect OS and architecture").
% TODO: This may not need to execute sh code (we can precompute on bootstrap)

:- doc(subsection, "Targets and debug levels").

% A target is <arch>-<os> (e.g., aarch64-darwin, wasm32-emscripten), with
% Ciao's names of architectures and its names of operating systems in
% lowercase, or native (that of this engine)

:- export(target_values/3).
:- pred target_values(Target, OS, Arch) # "@var{OS} and @var{Arch} (the
   values of @tt{core:os} and @tt{core:arch}) of the target
   @var{Target} (@tt{native}: those of the running engine); fails if it
   is not a known target.".

target_values(native, OS, Arch) :- !,
    get_os(OS),
    get_arch(Arch).
target_values(Target, OS, Arch) :-
    atom_codes(Target, Cs),
    append(ArchCs, [0'-|OsCs], Cs),
    \+ member(0'-, OsCs),
    atom_codes(TArch, ArchCs),
    atom_codes(TOS, OsCs),
    target_os(TOS, OS),
    target_arch(TArch, Arch),
    !.

:- export(target_name/3).
:- pred target_name(OS, Arch, Target) # "@var{Target} is the target of
   @var{OS} and @var{Arch} (values of @tt{core:os}, @tt{core:arch}).".

target_name(OS, Arch, Target) :-
    target_os(TOS, OS),
    target_arch(TArch, Arch),
    !,
    atom_concat([TArch, '-', TOS], Target).

% (the names of OS and architectures, in a target and in core:os,
% core:arch; see config-sysdep/ciao_sysconf)
target_os(darwin, 'DARWIN').
target_os(linux, 'LINUX').
target_os(win32, 'Win32').
target_os(bsd, 'BSD').
target_os(solaris, 'Solaris').
target_os(emscripten, 'EMSCRIPTEN').

target_arch(sparc, 'Sparc').
target_arch(sparc64, 'Sparc64').
target_arch(A, A) :- target_arch_(A).

target_arch_(alpha).
target_arch_(ppc).
target_arch_(ppc64).
target_arch_(ppc64le).
target_arch_(i686).
target_arch_(x86_64).
target_arch_(arm).
target_arch_(armv4l).
target_arch_(armv5tel).
target_arch_(aarch64).
target_arch_(wasm32).
target_arch_(wasm64).
target_arch_(wasm32p64).

:- export(known_targets/1).
% (for messages)
known_targets(Ts) :-
    findall(T, ( target_arch(TA, _), target_os(TO, _),
                 atom_concat([TA, '-', TO], T) ), Ts).

:- export(debug_level/1).
% The debug levels of an engine (as core:debug_level)
debug_level(nodebug).
debug_level(debug).
debug_level(profile).
debug_level('profile-debug').
debug_level('paranoid-debug').

:- export(cfg_name/4).
:- pred cfg_name(OS, Arch, Level, Name) # "@var{Name} is the name of the
   engine configuration for @var{OS}, @var{Arch} and the debug level
   @var{Level}: @tt{<OS><Arch>}, followed by @tt{-<Level>} unless it is
   @tt{nodebug} (the key of @tt{cfg/}, @tt{objs/} in a car).".

cfg_name(OS, Arch, Level, Name) :-
    atom_concat(OS, Arch, OSArch),
    ( Level == nodebug -> Name = OSArch
    ; atom_concat([OSArch, '-', Level], Name)
    ).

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
arch64('aarch64', 'aarch64') :- !.
arch64(_, empty). % force error % TODO: emit error instead?

get_sysconf(Args, Val) :-
    process_call(~car_script('config-sysdep/ciao_sysconf'), Args,
                 [stderr(stdout), stdout(string(Val0)), status(_)]),
    atom_codes(Val, Val0).
