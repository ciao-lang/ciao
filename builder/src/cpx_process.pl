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
cpx_process_option(X) :- process_option(X).

:- export(cpx_process_call/3).
:- pred cpx_process_call(Cmd, Args, Opts) :
    ( atm(Cmd), list(process_arg, Args), list(cpx_process_option, Opts) )
   # "Execute a Ciao binary @var{Cmd} in a child process. It setups
      the environment to use the current local engine. If @tt{stageF} is
      added to @var{Opts} then it uses the engine of stage F (made at
      boot, see autoboot.sh), with the headers of the local engine: so
      what it compiles goes to the cache of the build (the cache of the
      build directory of those headers, see
      @pred{internals:update_cache_dir/0}), and its foreign code is
      compiled for the local engine, which runs it.".

cpx_process_call(Cmd, Args, Opts) :-
    ( select(stageF, Opts, Opts1) ->
        Env = ~stageFciao_env
    ; Opts1 = Opts,
      Env = ~localciao_env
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
    append(Args, ['-C'|~rtopts], Args1),
    append(Args1, ['-b', CiaoExec], Args2),
    process_call(CiaoEngine, Args2, Opts).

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
% Default environments for selecting the local or stage F engines

:- use_module(library(compiler/nativelink/eng_defs), [eng_path/3]).
:- use_module(ciaobld(config_common), [default_eng_def/1, stageF_eng_def/1]).

stageFciao_env := Env :-
    % TODO: (un)define CIAOPATH? 
    Env = ['CIAOALIASPATH' = '',
           'CIAOROOT' = ~ciao_root,
           'CIAOHDIR' = ~eng_path(hdir, ~default_eng_def),
           'CIAOENGINE' = ~eng_path(exec, ~stageF_eng_def)].

localciao_env := Env :-
    Eng = ~default_eng_def,
    % TODO: (un)define CIAOPATH? 
    Env = ['CIAOALIASPATH' = '',
           'CIAOROOT' = ~ciao_root,
           'CIAOHDIR' = ~eng_path(hdir, Eng),
           'CIAOENGINE' = ~eng_path(exec, Eng)].

