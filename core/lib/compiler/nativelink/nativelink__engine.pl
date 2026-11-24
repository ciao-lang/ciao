:- module(nativelink__engine, [], [assertions, fsyntax]).

:- doc(title, "Native link: the engine of a car").
:- doc(author, "The Ciao Development Team").

:- doc(module, "The native build of the engine of a car, for
   @apl{ciaoc} @tt{--car --eng-cfg CFG}: loaded by @lib{nativelink__car}
   as a compilation module only then (the ciaocs of the boot, which
   build their engines with the scripts themselves, never load it; it
   defines the hook @tt{car_build_engine/2}).  It runs the scripts of
   @tt{car/}: @tt{config-sysdep/config-sysdep.sh}, the platform
   configuration from the @tt{meta_sh} of the configuration, then
   @tt{build_car.sh}.").

:- use_module(library(pathnames), [path_concat/3]).
:- use_module(library(process), [process_call/3]).
:- use_module(library(bundle/bundle_paths), [bundle_path/3]).

:- multifile car_build_engine/2.
% The engine of the car Dir compiled for Cfg
car_build_engine(Dir, Cfg) :-
    process_call(~car_script('config-sysdep/config-sysdep.sh'), [Dir, Cfg],
                 [cwd(~bundle_path(core, '.')), status(St1)]),
    St1 == 0,
    process_call(~car_script('build_car.sh'), [build, Dir],
                 [env(['ENG_CFG' = Cfg]), status(St2)]),
    St2 == 0.

car_script(Rel) := ~path_concat(~bundle_path(core, 'lib/compiler/nativelink/car'), Rel).
