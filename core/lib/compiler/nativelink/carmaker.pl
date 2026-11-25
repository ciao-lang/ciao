:- module(_, [], [assertions, fsyntax]).

:- doc(title, "Car maker").
:- doc(author, "Jose F. Morales").
:- doc(author, "The Ciao Development Team").

:- doc(module, "The parts of making the car of an engine that do not
   need the builder (which does the rest, in @tt{car_maker}), next to
   the car scripts (@tt{car/}): the detection of the platform.").

:- use_module(library(bundle/bundle_paths), [bundle_path/3]).
:- use_module(library(sh_process), [sh_process_call/3]).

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
arch64('aarch64', 'aarch64') :- !.
arch64(_, empty). % force error % TODO: emit error instead?

ciao_sysconf_sh := ~bundle_path(core, 'lib/compiler/nativelink/car/config-sysdep/ciao_sysconf').

get_sysconf(Args, Val) :-
    sh_process_call(~ciao_sysconf_sh, Args,
                    [stderr(stdout), stdout(string(Val0)), status(_)]),
    atom_codes(Val, Val0).
