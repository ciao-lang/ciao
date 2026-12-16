:- module(eng_defs, [], [assertions, fsyntax]).

:- doc(title, "Engine maker: defs and paths").
% TODO: merge with third-party install?
:- doc(author, "Jose F. Morales").
:- doc(author, "The Ciao Development Team").

:- doc(module, "

This module defines engine specifications for @em{engine}
builds. Engines are defined using the @lib{emugen} package, and
declared in bundles with @tt{eng(F, Opts)}, a target of the bundle or
of one of its items (e.g., @tt{engine.eng('engine/ciaoengine', [])} in
the manifest of @tt{core}), see @ref{ciao:Bundles and workspaces}. An engine
specification @tt{eng_def(Bundle, F, Opts)} has these options:

@begin{itemize}
@item @tt{target(Target)}: the target of the engine, @tt{<arch>-<os>}
   (e.g., @tt{wasm32-emscripten}) or @tt{host} (the default: that of
   the running engine), see @pred{target_values/3}
@item @tt{debug_level(Level)}: its debug level (default @tt{nodebug})
@item @tt{absmach_opts(Defs)}: the options of its abstract machine, as
   C defines (as @tt{-D} flags without the prefix, e.g.,
   @tt{['BIG_ARITY=0']}); they are part of
   @tt{configure.<CIAO_CFG>.h}, not of @pred{eng_cfg/2}, so at most one
   engine for each platform and debug level can use them
@item @tt{stageF}: the engine of stage F, the last stage of the boot
   (internal; its build directory is @tt{build/tmpcomp/stageF/eng/})
@end{itemize}

The engine module @tt{F} gives the options of its build that do not
depend on the variant, with @tt{:- engine_opts(Opts)} (see
@lib{emugen}):

@begin{itemize}
@item @tt{usepath(Spec)}: another (symbolic) source path for locating
   C and header files (e.g., @tt{at_bundle(core, 'engine')}, for an
   engine built from the sources of the core engine)
@item @tt{h_alias(Alias)}: subdirectory for headers (i.e., name
   used to include header for this engine @tt{#include <ciao/...>})
@item @tt{add_stat_libs}, @tt{static_mods(Specs)},
   @tt{static_cfgs(Specs)}: link statically against C system libraries
   and the foreign code of the modules @tt{Specs} (experimental, see
   @lib{carmaker})
@end{itemize}

@section{Engine build directory layout}

Sections at the engine build directory layout:
@begin{verbatim}
  hdir: generated C headers (the headers of the sources are in
        <src>/ciao/, included as <ciao/...>)
  cdir: generated C source files (make finds the sources through VPATH)
  cfgdir: sysdep config files
  objdir: sysdep compiled object files
  engdir: root directory for engine build
  exec: engine as an executable
  lib_so: engine as a C shared library
  lib_a: engine as a C static library
(for engine activation)
  objdir_anyarch: compiled object files root
  exec_anyarch: engine as an executable -- link to active architecture
@end{verbatim}

NOTE: This hierarchy is assumed by other tools and code like
  @tt{build_car.sh}. Please be careful if introducing any change.

Example: directory hierarchy at @tt{build/eng/ciaoengine/} (the C
sources of the engine are found through @tt{VPATH}; @tt{src} has only
the generated ones):
@begin{verbatim}
cfg
cfg/DARWINaarch64
cfg/DARWINaarch64/config_mk
cfg/DARWINaarch64/config_sh
cfg/DARWINaarch64/meta_sh
cfg/DARWINaarch64/sysdep_key
include
include/ciao
include/ciao/*.h
objs
objs/ciaoengine
objs/ciaoengine.DARWINaarch64
objs/DARWINaarch64
objs/DARWINaarch64/ciaoengine
objs/DARWINaarch64/libciaoengine.a
objs/DARWINaarch64/*.o
objs/DARWINaarch64/*.P
src
src/*.c
@end{verbatim}
").

% TODO: store 'exec','exec_anyarch' section in some engine bindir?

% NOTE: Synchronize with build_car.sh definitions for bootstrap

:- use_module(library(lists), [member/2, append/3]).
:- use_module(library(aggregates), [findall/3]).
:- use_module(library(terms), [atom_concat/2]).
:- use_module(library(pathnames), [path_concat/3, path_split/3]).
:- use_module(library(system), [file_exists/1]).

:- use_module(library(bundle/bundle_paths),
    [bundle_path/3, bundle_path/4]).
:- use_module(engine(stream_basic), [absolute_file_name/3]).
:- use_module(engine(system_info),
    [get_so_ext/1, get_a_ext/1, get_os/1, get_arch/1]).

% ===========================================================================

:- export(eng_cfg/2).
% Identifier for this build (platform + debug_level, see
% cfg_name/4)
eng_cfg(Eng) := EngCfg :-
    ( member(stageF, ~eng_opts(Eng)) ->
        EngCfg = 'BOOT' % (special case, see 'boot_eng_cfg' in builder_boot.sh)
    ; target_values(~eng_target(Eng), OS, Arch),
      cfg_name(OS, Arch, ~eng_debug_level(Eng), EngCfg)
    ).

:- export(eng_target/2).
% The target of Eng (its target/1 option, else host)
eng_target(Eng) := Target :-
    ( member(target(Target0), ~eng_opts(Eng)) -> Target = Target0
    ; Target = host
    ).

:- export(eng_debug_level/2).
% The debug level of Eng (its debug_level/1 option, else nodebug)
eng_debug_level(Eng) := Level :-
    ( member(debug_level(Level0), ~eng_opts(Eng)) -> Level = Level0
    ; Level = nodebug
    ).


:- export(eng_dbg/2).
% Suffix for debug_level
eng_dbg(Eng) := EngDbg :-
    EngOpts = ~eng_opts(Eng),
    ( member(stageF, EngOpts) ->
        EngDbg = '' % (special case, see 'boot_eng_cfg' in builder_boot.sh)
    ; DebugLevel = ~eng_debug_level(Eng),
      ( DebugLevel = 'nodebug' -> EngDbg = ''
      ; EngDbg = ~atom_concat('-', DebugLevel)
      )
    ).

% ===========================================================================
% Eng def accessors

:- export(eng_mainspec/2).
eng_mainspec(eng_def(_Bundle, EngMainSpec, _EngOpts), EngMainSpec).

:- export(eng_opts/2).
eng_opts(eng_def(_Bundle, _EngMainSpec, EngOpts), EngOpts).

:- export(eng_bundle/2).
eng_bundle(eng_def(Bundle, _EngMainSpec, _EngOpts), Bundle).

% ===========================================================================
% Paths for source/generated/build/instalation items

:- export(eng_mainmod/2).
eng_mainmod(Eng) := Mod :-
    path_split(~eng_mainbase(Eng), _, Mod).

:- export(eng_mainbase/2).
% Base (source without .pl) of the main engine module
eng_mainbase(Eng) := Base :-
    Bundle = ~eng_bundle(Eng),
    EngMainSpec = ~eng_mainspec(Eng),
    Base = ~bundle_path(Bundle, EngMainSpec).

:- export(eng_srcdirs/2).
% Path for location of C sources: the directory of the engine module
% (those of its usepath/1 options, in the engine module, are in the
% meta_sh of its car, see opts_srcdirs/3)
eng_srcdirs(Eng) := [EngSrcDir] :-
    path_split(~eng_mainbase(Eng), EngSrcDir, _).

:- export(opts_srcdirs/3).
% The source directories of an engine whose module is in SrcDir, with
% options Opts: SrcDir, then those of usepath(Spec), resolved from SrcDir
opts_srcdirs(SrcDir, Opts) := [SrcDir|Others] :-
    findall(Dir, ( member(usepath(Spec), Opts),
                   absolute_file_name(Spec, Dir,
                       [relative_to(SrcDir), file_errors(fail)]) ), Others).

:- export(eng_h_alias/2).
% Alias for .h files (for #include directives from C)
% (E.g., "#include <ciao/...>")
eng_h_alias(Eng, HAlias) :-
    opts_h_alias(~eng_opts(Eng), HAlias).

:- export(opts_h_alias/2).
% The subdirectory of include/ for the headers of an engine with
% options Opts (default: ciao)
opts_h_alias(Opts, HAlias) :-
    ( member(h_alias(HAlias0), Opts) -> HAlias = HAlias0
    ; HAlias = ciao
    ).

:- export(eng_path/3).
% Engine directory layout in build area
eng_path(D, Eng) := ~eng_cfg_path(D, Eng, ~eng_cfg(Eng)).

:- export(eng_cfg_path/4).
% eng_cfg_path(D, Eng, Cfg, Path): as eng_path/3, for the configuration
% named Cfg (e.g., one given to ciaoc, see cfg_name/4)
eng_cfg_path(D, Eng, Cfg) := ~path_under(~base_eng_path(Eng), ~rel_eng_path(D, Eng, Cfg)).

base_eng_path(Eng) := Path :-
    EngMainMod = ~eng_mainmod(Eng),
    Bundle = ~eng_bundle(Eng),
    % (the engine of stage F, in a build directory of its own, see
    % get_stageFdir in autoboot.sh)
    ( member(stageF, ~eng_opts(Eng)) ->
        Path0 = ~bundle_path(Bundle, builddir, 'tmpcomp/stageF/eng')
    ; Path0 = ~bundle_path(Bundle, builddir, eng)
    ),
    Path = ~path_concat(Path0, EngMainMod).

:- export(path_under/3).
% Dir/Rel, or Dir if Rel is ''
path_under(Dir, '') := Dir :- !.
path_under(Dir, Rel) := ~path_concat(Dir, Rel).

% ---------------------------------------------------------------------------

:- export(rel_eng_path/3).
% The path of D in the directory of the engine Eng (e.g., its build
% directory, see eng_path/3, or an installed one); '' for engdir
rel_eng_path(D, Eng) := ~rel_eng_path(D, Eng, ~eng_cfg(Eng)).

:- export(rel_eng_path/4).
% (the same, for the configuration named Cfg)
% TODO: Add exec_sh and exec_bat (for exec_headers)
rel_eng_path(D, Eng, Cfg) := Path :-
    EngMainMod = ~eng_mainmod(Eng),
    eng_bin(D, EngMainMod, Cfg, BaseD, Base),
    !,
    Path = ~path_concat(~rel_eng_path2(BaseD, Cfg), Base).
rel_eng_path(D, _Eng, Cfg) := ~rel_eng_path2(D, Cfg).

rel_eng_path2(cfgdir, Cfg) := ~path_concat('cfg', Cfg) :- !.
rel_eng_path2(objdir, Cfg) := ~path_concat('objs', Cfg) :- !.
% (the boot archive, in the directory of the engine, shared by its
% configurations: see include_archive() in eng_start.c and exemaker)
rel_eng_path2(boot_archive, _) := 'ciaoengine.boot' :- !.
rel_eng_path2(D, _) := ~rel_eng_path1(D).

rel_eng_path1(engdir) := ''.
rel_eng_path1(cdir) := 'src'.
rel_eng_path1(hdir) := 'include'.
rel_eng_path1(objdir_anyarch) := 'objs'.

% TODO: .so and .a ext depend on the target
eng_bin(exec, M, Cfg, objdir, ~atom_concat(M, ~cfg_exec_ext(Cfg))).
eng_bin(lib_so, M, _Cfg, objdir, ~atom_concat(['lib', M, ~get_so_ext])).
eng_bin(lib_a, M, _Cfg, objdir, ~atom_concat(['lib', M, ~get_a_ext])).

% The extension of an engine executable of the configuration Cfg, by its
% OS: .exe (Win32), .js (EMSCRIPTEN), none otherwise; BOOT (stage F,
% see eng_cfg/2) is of this host
cfg_exec_ext(Cfg) := Ext :-
    ( cfg_values(Cfg, OS, _, _) -> true
    ; get_os(OS)
    ),
    ( OS == 'Win32' -> Ext = '.exe'
    ; OS == 'EMSCRIPTEN' -> Ext = '.js'
    ; Ext = ''
    ).

% ---------------------------------------------------------------------------

:- export(active_bld_eng_path/3).
% Paths for the active engine and multi-platform engine selection
% (in build area).
%
% TODO: define properly the 'activation' operation
active_bld_eng_path(D, Eng) := Path :-
    Name = ~active_eng_name(D, Eng),
    Path = ~path_concat(~eng_path(objdir_anyarch, Eng), Name).

:- export(active_eng_name/3).
% Active engine name (for multi-platform build and installation)
active_eng_name(D, Eng) := Name :-
    EngMainMod = ~eng_mainmod(Eng),
    Cfg = ~eng_cfg(Eng),
    ( D = exec ->         % E.g., ciaoengine.<OSARCH>
        Name0 = ~atom_concat([EngMainMod, '.', Cfg])
    ; D = exec_anyarch -> % E.g., ciaoengine[-debug_level]
        % Name0 = EngMainMod
        % Note: add debug_level so that there can coexists several builds
        Name0 = ~atom_concat(EngMainMod, ~eng_dbg(Eng))
    ; fail
    ),
    Name = ~atom_concat(Name0, ~cfg_exec_ext(Cfg)).

% ---------------------------------------------------------------------------
:- doc(section, "Engines of this build").

% (the core engine ciaoengine, or one named Name, in core's build
% directory)

:- export(get_engine_file/2).
% The executable of the engine of this build for the configuration
% named Cfg, if it exists
get_engine_file(Cfg, Path) :-
    Path = ~eng_cfg_path(exec, ~build_eng(ciaoengine), Cfg),
    file_exists(Path).

:- export(get_engine_dir/2).
% (the directory of get_engine_file/2)
get_engine_dir(Cfg, Dir) :-
    get_engine_file(Cfg, Path),
    path_split(Path, Dir, _).

:- export(get_engine_base_dir/1).
% The directory of the engine, shared by its configurations (e.g.,
% .../build/eng/ciaoengine)
get_engine_base_dir(Dir) :-
    get_engine_base_dir(ciaoengine, Dir).

:- export(get_engine_base_dir/2).
% (the same for the engine Name of this build)
get_engine_base_dir(Name, Dir) :-
    Dir = ~eng_cfg_path(engdir, ~build_eng(Name), '').

build_eng(Name) := eng_def(core, Name, []).

% ===========================================================================
:- doc(section, "Targets, debug levels, configuration names").


% A target is <arch>-<os> (e.g., aarch64-darwin, wasm32-emscripten), with
% Ciao's names of architectures and its names of operating systems in
% lowercase, or host (that of the running engine)

:- export(target_values/3).
:- pred target_values(Target, OS, Arch) # "@var{OS} and @var{Arch} (the
   values of @tt{core:os} and @tt{core:arch}) of the target
   @var{Target} (@tt{host}: those of the running engine); fails if it
   is not a known target.".

target_values(host, OS, Arch) :- !,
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

:- export(cfg_values/4).
:- pred cfg_values(Name, OS, Arch, Level) # "The inverse of
   @pred{cfg_name/4} (e.g., @tt{DARWINaarch64-debug}: @tt{'DARWIN'},
   @tt{aarch64}, @tt{debug}); fails for a name that is not of a known
   target (e.g., @tt{BOOT}).".

cfg_values(Name, OS, Arch, Level) :-
    target_os(_, OS),
    atom_concat(OS, Rest, Name),
    ( atom_concat(Arch0, Rest1, Rest), atom_concat('-', Level0, Rest1) ->
        Arch = Arch0, Level = Level0
    ; Arch = Rest, Level = nodebug
    ),
    target_arch(_, Arch),
    debug_level(Level),
    !.
