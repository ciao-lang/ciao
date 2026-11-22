:- module(nativelink__car, [], [assertions, fsyntax]).

:- doc(title, "Native link: cars").
:- doc(author, "The Ciao Development Team").

:- doc(module, "A car is an engine with what it runs, in one directory:
   the C of the engine that @lib{emugen} generates from the engine
   module (@tt{src/}, @tt{include/}), the engine compiled for a
   configuration (@tt{objs/CFG/}) and its boot archive
   (@tt{ciaoengine.boot}).  @apl{ciaoc} @tt{--car DIR} makes one with
   this module, loaded by @lib{exemaker} as a compilation module (it is
   not part of @apl{ciaoc}; it defines the hook @tt{car_make/4}).  The
   configuration of the car is written before (@tt{cfg/CFG/meta_sh},
   the version files and the init file, by the builder): a car does not
   depend on how it was configured.  The native build is done by the
   scripts of @tt{car/} (@tt{build_car.sh}, @tt{config-sysdep/}).").

:- use_module(library(lists), [member/2]).
:- use_module(library(pathnames), [path_concat/3, path_splitext/3]).
:- use_module(library(system), [file_exists/1, delete_file/1]).
:- use_module(library(process), [process_call/3]).
:- use_module(library(bundle/bundle_paths), [bundle_path/3]).
:- use_module(engine(internals), [po_filename/2, itf_filename/2]).
:- use_module(engine(messages_basic), [message/2]).
:- use_module(library(compiler), [make_po/1]).
:- use_module(library(compiler/emugen/emugen_tr), [set_car_dir/1]).
:- use_module(library(compiler/exemaker), [make_archive/2]).

:- multifile car_make/4.
% car_make(Dir, EngFile, Cfg, Programs): Dir is the car of the engine
% module EngFile: its generated C, the engine compiled for Cfg (none if
% Cfg is ''), and its boot archive (of <EngFile>_boot.pl)
car_make(Dir, EngFile, Cfg, []) :- !,
    engine_c(Dir, EngFile),
    ( Cfg == '' -> true
    ; build_engine(Dir, Cfg)
    ),
    path_splitext(EngFile, EngBase, _),
    make_archive([~atom_concat(EngBase, '_boot.pl')],
                 ~path_concat(Dir, 'ciaoengine.boot')).
car_make(_, _, _, [_|_]) :-
    message(error, ['--car takes only the engine module']),
    fail.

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

% (the files that emugen generates, see native_export in
% engine(ciaoengine_common))
engine_c_file('src/wamloop.c').
engine_c_file('src/eng_info_mk').
engine_c_file('src/eng_info_sh').
engine_c_file('include/ciao/instrdefs.h').
engine_c_file('include/ciao/absmachdef.h').

engine_c_present(Dir) :-
    \+ ( engine_c_file(F), \+ file_exists(~path_concat(Dir, F)) ).

delete_if_exists(F) :-
    ( file_exists(F) -> delete_file(F) ; true ).

% The engine of the car Dir compiled for Cfg: the platform configuration
% (config-sysdep.sh, from its meta_sh), then the native build
% (build_car.sh)
build_engine(Dir, Cfg) :-
    process_call(~car_script('config-sysdep/config-sysdep.sh'), [Dir, Cfg],
                 [cwd(~bundle_path(core, '.')), status(St1)]),
    St1 == 0,
    process_call(~car_script('build_car.sh'), [build, Dir],
                 [env(['ENG_CFG' = Cfg]), status(St2)]),
    St2 == 0.

car_script(Rel) := ~path_concat(~bundle_path(core, 'lib/compiler/nativelink/car'), Rel).
