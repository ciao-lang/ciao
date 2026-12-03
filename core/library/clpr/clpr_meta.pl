:- module(clpr_meta,
    [clpr_meta/1,
     clpr_entailed/1,
     '.=.'/2, '.<>.'/2, '.<.'/2, '.=<.'/2, '.>.'/2, '.>=.'/2,
     '{}'/1,
     entailed/1,
     dump/3]).

:- use_package(assertions).

% RH: deactiavte unittests
%:- use_package(nativeprops).
%:- use_packgae(unittestdecls).

:- use_module(library(clpr/solver_r), 
    [normalize/4, 
     var_with_def/5, 
     solve_lin/2, 
     solve_ineq_lt/2,
     solve_ineq_le/2]).

clpr_meta(X):- 
    clpqr_meta(X).
clpr_entailed(X):- 
    clpqr_entailed(X).

:- pred {C} # "Posts the constraints @var{C}, a conjunction of
   comparisons written with the ISO operators (@tt{2*X+Y =:= 10, X >= 1})
   or with the dot ones; @tt{=} is @tt{=:=}. Any other goal is an
   error. Only for compatibility: the packages that give blocks to
   @tt{@{...@}} (e.g., @lib{statevars}, @lib{loops}) take it first.".
{C} :-
    clpqr_braces(C).

:- pred entailed(C) # "The store entails the constraints @var{C}: one, a
   conjunction or a list of them, written as in @pred{@{@}/1}. Anything
   else is an error.".
entailed(C) :-
    check_conjs(C),
    clpqr_entailed(C).

:- multifile dump_constraints/3.

:- pred dump(Target, NewVars, Constraints) # "Same as
   @pred{dump_constraints/3}, with one solution.".
dump(Target, NewVars, Constraints) :-
    dump_constraints(Target, NewVars, Constraints), !.

:- use_module(library(lists), [append/3]).


:- include(library(clpqr/clpqr_meta)).

%:- load_test_package(clpr).
%:- test clpr_meta(Constraint) : (Constraint = (A .>=. B, A .<.B)) + fails.
