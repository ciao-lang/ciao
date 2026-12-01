:- module(_, [], [assertions, regtypes, isomodes, hiord, fsyntax]).

:- doc(title, "Run Ciao executables as child processes").

:- doc(author, "Jose F. Morales").

:- doc(module, "This module allows the execution of Ciao compiled
   programs (@tt{.cpx}) as child processes (see @lib{process}).").

:- use_module(library(lists), [member/2, append/3, select/3]).
:- use_module(library(process)).
:- use_module(library(system), [getenvstr/2]).
:- use_module(library(bundle/bundle_paths), [bundle_path/3]).
:- use_module(engine(internals), [ciao_root/1]).

:- export(cpx_process_option/1).
:- regtype cpx_process_option/1.
cpx_process_option(stageF). % Use the engine of stage F
cpx_process_option(cfgdefault_eng). % Use the configured default engine
cpx_process_option(X) :- process_option(X).

:- export(cpx_process_call/3).
:- pred cpx_process_call(Cmd, Args, Opts) :
    ( atm(Cmd), list(process_arg, Args), list(cpx_process_option, Opts) )
   # "Execute a Ciao binary @var{Cmd} in a child process, on the engine
      of this process (in its configuration).  If @tt{cfgdefault_eng} is
      added to @var{Opts} then it uses the configured default engine
      (that of the build, see @pred{config_common:default_eng_def/1}).
      If @tt{stageF} is added to @var{Opts} then it uses the engine of
      stage F (made at boot, see autoboot.sh), with the headers of the
      configured default engine: so what it compiles goes to the cache
      of the build (the cache of the build directory of those headers,
      see @pred{internals:update_cache_dir/0}), and its foreign code is
      compiled for the configured default engine, which runs it.".

cpx_process_call(Cmd, Args, Opts) :-
    ( select(stageF, Opts, Opts1) ->
        Env = ~stageFciao_env
    ; select(cfgdefault_eng, Opts, Opts1) ->
        Env = ~cfgdefaultciao_env
    ; Opts1 = Opts,
      Env = ~runningciao_env
    ),
    cpx_process_call_(Cmd, Args, ~merge_env(Env, Opts1)).

% Run CiaoExec with the engine, as its '#!/bin/sh' header would do
% (also for executables without that header, and for non-POSIX
% systems); 'CIAOENGINE' env var must be specified in a env(_) option
% in Opts
cpx_process_call_(CiaoExec, Args, Opts) :-
    ( member(env(Env), Opts),
      member('CIAOENGINE'=CiaoEngine, Env) -> true
    ; throw(error(unknown_ciaoengine, cpx_process_call_/3))
    ),
    cpx_engine_args(CiaoExec, Args, Args2),
    process_call(CiaoEngine, Args2, Opts).

:- export(cpx_process_command/4).
% Obtain the native command for a .cpx when the caller owns process creation.
cpx_process_command(CiaoExec, Args, Engine, EngineArgs) :-
    Engine = ~eng_path(exec, ~default_eng_def),
    cpx_engine_args(CiaoExec, Args, EngineArgs).

cpx_engine_args(CiaoExec, Args, EngineArgs) :-
    append(Args, ['-C'|~rtopts], Args1),
    append(Args1, ['-b', CiaoExec], EngineArgs).

% Runtime options for the engine (CIAORTOPTS, split into words as the
% header does)
rtopts(Opts) :-
    ( getenvstr('CIAORTOPTS', Cs) -> words(Cs, Opts) ; Opts = [] ).

words(Cs, Ws) :- blanks(Cs, Cs1), words_(Cs1, Ws).

words_([], []) :- !.
words_(Cs, [W|Ws]) :-
    word(Cs, WCs, Cs1),
    atom_codes(W, WCs),
    words(Cs1, Ws).

word([C|Cs], [C|WCs], Rest) :- \+ blank(C), !, word(Cs, WCs, Rest).
word(Cs, [], Cs).

blanks([C|Cs], Rest) :- blank(C), !, blanks(Cs, Rest).
blanks(Cs, Cs).

blank(0' ).
blank(0'\t).
blank(0'\n).

% Opts2 is Opts with env(Env) merged with its env(_) option, if any
% (whose entries override those of Env)
merge_env(Env, Opts, Opts2) :-
    ( select(env(Env0), Opts, Opts1) ->
        Env2 = ~append(Env0, ~env_without(Env, Env0))
    ; Env2 = Env, Opts1 = Opts
    ),
    Opts2 = [env(Env2)|Opts1].

% The entries of Env whose names are not in Env0
env_without([], _, []).
env_without([Name=Value|Env], Env0, Env2) :-
    ( member(Name=_, Env0) -> Env2 = Env3 ; Env2 = [Name=Value|Env3] ),
    env_without(Env, Env0, Env3).

% ---------------------------------------------------------------------------
% Environments for selecting the engine of this process, the configured
% default engine, or the engine of stage F

:- use_module(library(compiler/nativelink/eng_defs),
    [eng_path/3, rel_eng_path/4, cfg_name/4]).
:- use_module(ciaobld(config_common), [default_eng_def/1, stageF_eng_def/1]).
:- use_module(engine(system_info), [get_os/1, get_arch/1, eng_debug_level/1, eng_dir/1]).
:- use_module(library(pathnames), [path_concat/3, path_split/3]).

stageFciao_env := Env :-
    % TODO: (un)define CIAOPATH? 
    Env = ['CIAOALIASPATH' = '',
           'CIAOROOT' = ~ciao_root,
           % TODO: CIAOHDIR (the headers of another engine than the
           %   one that runs it) is used to compute the build directory
           %   (its cache, see internals:update_cache_dir/0); select the
           %   build directory explicitly instead
           'CIAOHDIR' = ~eng_path(hdir, ~default_eng_def),
           'CIAOENGINE' = ~eng_path(exec, ~stageF_eng_def)].

cfgdefaultciao_env := Env :-
    Eng = ~default_eng_def,
    % TODO: (un)define CIAOPATH? 
    Env = ['CIAOALIASPATH' = '',
           'CIAOROOT' = ~ciao_root,
           'CIAOHDIR' = ~eng_path(hdir, Eng),
           'CIAOENGINE' = ~eng_path(exec, Eng)].

runningciao_env := Env :-
    running_engine(HDir, Exec),
    % TODO: (un)define CIAOPATH?
    Env = ['CIAOALIASPATH' = '',
           'CIAOROOT' = ~ciao_root,
           'CIAOHDIR' = HDir,
           'CIAOENGINE' = Exec].

% The engine of this process, in its configuration (its headers and
% executable, in its directory, see system_info:eng_dir/1)
running_engine(HDir, Exec) :-
    ( eng_dir(Dir) -> true
    ; throw(error(existence_error(engine_dir, running_engine), running_engine/2))
    ),
    path_split(Dir, _, Name),
    get_os(OS),
    get_arch(Arch),
    eng_debug_level(Level),
    cfg_name(OS, Arch, Level, Cfg),
    HDir = ~path_concat(Dir, 'include'),
    Exec = ~path_concat(Dir, ~rel_eng_path(exec, eng_def(core, Name, []), Cfg)).
