:- module(nativelink__car, [], [assertions, fsyntax]).

:- doc(title, "Native link: cars").
:- doc(author, "The Ciao Development Team").

:- doc(module, "A car is an engine with what it runs, in one directory:
   the C of the engine that @lib{emugen} generates from the engine
   module (@tt{src/}, @tt{include/}), its boot archive
   (@tt{ciaoengine.boot}), the engine compiled for a configuration
   (@tt{objs/CFG/}), if asked, and a program (@tt{PROG.sta}), if it has
   a @tt{main/0,1} (e.g., the bootstrap compiler, whose engine is built
   wherever it is used).  The engine part is the car's own if a module
   of the program defines an engine, else a copy of that of another car.  @apl{ciaoc} @tt{--car} makes one with this
   module, loaded by @lib{exemaker} as a compilation module (it is not
   part of @apl{ciaoc}; it defines the hook @tt{car_make/2}).  Before
   the native build of an engine car, its configuration is written here
   too (@tt{cfg/CFG/meta_sh}, @tt{src/eng_static_mod.c}, see
   @lib{carmaker}), from the options of the engine: those of its engine
   module (@tt{engine_opts/1}, which @lib{emugen} writes in
   @tt{src/eng_opts.pl}), then those of @tt{--eng-opts};
   the version files and the flags in sh format are in the engine
   sources.  The native build
   is done by the scripts of @tt{car/} (@tt{build_car.sh},
   @tt{config-sysdep/}).  @tt{--car-clean} cleans a car.").

:- use_module(library(lists), [member/2, append/3]).
:- use_module(library(pathnames), [path_concat/3, path_splitext/3, path_split/3]).
:- use_module(library(system), [file_exists/1, delete_file/1]).
:- use_module(library(sh_process), [sh_process_call/3]).
:- use_module(library(bundle/bundle_paths), [bundle_path/3]).
:- use_module(engine(internals), [po_filename/2, itf_filename/2]).
:- use_module(engine(messages_basic), [message/2]).
:- use_module(library(compiler), [make_po/1]).
:- use_module(library(compiler/emugen/emugen_tr), [set_car_dir/1]).
:- use_module(library(compiler/exemaker), [make_archive/2, make_exec/2]).
:- use_module(library(compiler/c_itf),
    [process_files_from/7, processed/2, get_file_itf/3, decl/2,
     make_po_file/1, base_name/2, file_data/3, exports/5]).
:- use_module(library(aggregates), [findall/3]).
:- use_module(library(read), [read/2]).
:- use_module(engine(stream_basic), [open/3, close/1]).
:- use_module(engine(runtime_control), [set_prolog_flag/2]).
:- use_module(library(stream_utils), [file_to_string/2, string_to_file/2]).
:- use_module(library(system), [mkpath/1]).

:- use_module(library(compiler/nativelink/carmaker),
    [write_car_config/4, car_clean/1]).
:- use_module(library(compiler/nativelink/eng_defs), [target_values/3]).

:- multifile car_make/2.
% car_make(Dir, clean): the clean of the car Dir (see
% carmaker:car_clean/1).
car_make(Dir, clean) :- !,
    car_clean(Dir).
% car_make(Dir, car(File, EngCar, Cfg, EngOpts)): Dir is the car of File.  Its
% engine part is that of the engine a module of the closure of File
% defines (the module whose .itf records engine_stubmain/1, see
% emugen.pl): its generated C, the engine compiled for Cfg (none if '')
% and its boot archive, of what that module uses; if none does, a copy
% of that of the engine car EngCar (given(Dir) or default(Dir)).  The
% program, if File has a main/0,1, is linked against that boot archive.
% Cfg is cfg(Name, OS, Arch, Given), the configuration Name of the target
% OS, Arch (Given: yes if --target or --debug-level said it, else no,
% the host's), or '' (none: only the C and the boot archive).
% The configuration of the car is written before the engine is compiled,
% from the options of the engine module (see engine_opts_of_car/2), then
% EngOpts (see eng_defs).
car_make(Dir, car(File, EngCar, Cfg, EngOpts)) :-
    % (before the closure is compiled: an engine module compiled there
    % writes its C in the car)
    set_car_dir(Dir),
    closure_engines(File, EngFiles, HasMain),
    ( EngFiles = [] ->
        ( ( Cfg == '' ; Cfg = cfg(_, _, _, no) ) -> true
        ; message(error, ['--target, --debug-level: ', File, ' defines no engine']),
          fail
        ),
        ( EngCar = given(EngDir) -> true ; EngCar = default(EngDir) ),
        copy_engine_part(EngDir, Dir)
    ; EngFiles = [EngFile] ->
        ( EngCar = default(_) -> true
        ; message(error, ['--absmach: ', File, ' defines its engine (', EngFile, ')']),
          fail
        ),
        engine_part(Dir, EngFile, Cfg, EngOpts)
    ; message(error, ['more than one engine defined in the closure of ', File, ': ', EngFiles]),
      fail
    ),
    ( HasMain = yes -> link_program(Dir, File) ; true ).
% EngFiles: the engine modules of the closure of File; HasMain: File
% exports main/0 or main/1 (the .itf data of level 1, its declarations
% and exports, are read on demand)
closure_engines(File, EngFiles, HasMain) :-
    process_files_from([File], po, any, make_po_file, car_none, car_none, car_none),
    findall(F, ( processed(B, po),
                 get_file_itf(1, B, any),
                 decl(B, engine_stubmain(_)),
                 file_data(B, F, _) ), EngFiles),
    base_name(File, Base),
    get_file_itf(1, Base, any),
    ( ( exports(Base, main, 0, _, _) ; exports(Base, main, 1, _, _) ) ->
        HasMain = yes
    ; HasMain = no
    ).

car_none(_) :- fail.

% The engine part of the car Dir, of its engine module EngFile
engine_part(Dir, EngFile, Cfg0, EngOpts0) :-
    engine_c(Dir, EngFile),
    ( Cfg0 == '' -> true
    ; Cfg0 = cfg(Cfg, OS, Arch, _),
      engine_opts_of_car(Dir, ModOpts),
      append(ModOpts, EngOpts0, EngOpts1),
      target_opts(OS, Arch, EngOpts1, EngOpts),
      write_car_config(Dir, Cfg, EngFile, EngOpts),
      build_engine(Dir, Cfg)
    ),
    make_archive([EngFile], ~path_concat(Dir, 'ciaoengine.boot')).

% The options of the engine module of the car Dir (src/eng_opts.pl,
% written by emugen with the C, see engine_c/2)
engine_opts_of_car(Dir, Opts) :-
    open(~path_concat(Dir, 'src/eng_opts.pl'), read, S),
    read(S, T),
    close(S),
    ( T = engine_opts(Opts) -> true
    ; message(error, ['not engine options in ', Dir, '/src/eng_opts.pl: ', T]),
      fail
    ).

% The options of the engine for the target OS, Arch: cross(OS, Arch)
% (eng_cross_os, eng_cross_arch in meta_sh) when it is not that of the
% running engine
target_opts(OS, Arch, Opts0, Opts) :-
    findall(O, ( member(O, Opts0), \+ O = cross(_, _) ), Opts1),
    ( target_values(host, OS, Arch) -> Opts = Opts1
    ; Opts = [cross(OS, Arch)|Opts1]
    ).

% The engine part of the car Dir, a copy of that of the engine car EngCar
copy_engine_part(EngCar, Dir) :-
    ( engine_c_present(EngCar) -> true
    ; message(error, ['not an engine car: ', EngCar]),
      fail
    ),
    ( car_part(F),
        copy_changed(~path_concat(EngCar, F), ~path_concat(Dir, F)),
        fail
    ; true
    ).

% The program File, linked static, with no exec header, against the
% boot archive of the car Dir
link_program(Dir, File) :-
    path_splitext(File, Base0, _),
    path_split(Base0, _, Name),
    set_prolog_flag(executables, static),
    set_prolog_flag(exec_prefix, none),
    set_prolog_flag(exec_engine_dir, Dir),
    make_exec([File], ~path_concat(Dir, ~atom_concat(Name, '.sta'))).

% (the engine part of a car that is copied: the generated C and the
% boot archive)
car_part(F) :- engine_c_file(F).
car_part('ciaoengine.boot').

% To is a copy of From, written only if it changed (as emugen does)
copy_changed(From, To) :-
    file_to_string(From, S),
    ( file_exists(To), file_to_string(To, S0), S0 == S -> true
    ; path_split(To, Dir, _),
      mkpath(Dir),
      string_to_file(S, To)
    ).

% The C that emugen generates from the engine module, in Dir: emugen
% writes it when the module is compiled, so the compile is forced if
% Dir lacks some of it
engine_c(Dir, EngFile) :-
    set_car_dir(Dir),
    ( engine_c_present(Dir) -> true
    ; path_splitext(EngFile, EngBase, _),
      delete_if_exists(~po_filename(EngBase)),
      delete_if_exists(~itf_filename(EngBase))
    ),
    make_po([EngFile]),
    ( engine_c_present(Dir) -> true
    ; message(error, ['no engine C in ', Dir, ' after compiling ', EngFile]),
      fail
    ).

% (the files that emugen generates: see native_export in
% engine(ciaoengine_common), and src/eng_opts.pl)
engine_c_file('src/wamloop.c').
engine_c_file('src/eng_info_mk').
engine_c_file('src/eng_info_sh').
engine_c_file('src/eng_opts.pl').
engine_c_file('include/ciao/instrdefs.h').
engine_c_file('include/ciao/absmachdef.h').

engine_c_present(Dir) :-
    \+ ( engine_c_file(F), \+ file_exists(~path_concat(Dir, F)) ).

delete_if_exists(F) :-
    ( file_exists(F) -> delete_file(F) ; true ).

% The engine of the car Dir compiled for Cfg: the platform configuration
% (config-sysdep.sh, from its meta_sh), then the native build
% (build_car.sh); sh scripts, with sh where they cannot be run by
% themselves (e.g., Windows)
build_engine(Dir, Cfg) :-
    sh_process_call(~car_script('config-sysdep/config-sysdep.sh'), [Dir, Cfg],
                    [cwd(~bundle_path(core, '.')), status(St1)]),
    St1 == 0,
    sh_process_call(~car_script('build_car.sh'), [build, Dir],
                    [env(['ENG_CFG' = Cfg]), status(St2)]),
    St2 == 0.

car_script(Rel) := ~path_concat(~bundle_path(core, 'lib/compiler/nativelink/car'), Rel).
