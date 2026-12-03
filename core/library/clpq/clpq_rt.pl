:- module(clpq_rt, 
    [ free_or_number/1,
      nonzero/1,
% RH: why it is clpr_freeze and not clpq_freeze ?
      clpr_freeze/2,
      solve_generic_0/2,
      solve_generic_1/4,
      solve_generic_2/6,
      solve_generic_3/8,
      solve_generic_4/10,
      solve_generic_5/12,
      solve_generic_n/4],
    [ assertions, 
      library(clpq/clpq_src),
      library(clpqr/clpqr_options)
    ]).

:- use_module(library(clpq/solver_q)).
:- use_module(library(clpq/clpq_dump), [clpqr_dump_constraints/3]).  

:- use_module(library(clpq/clpq_attr)).

:- include(library(clpqr/clpqr_rt)).

% (test of the compiled qualified constraints, see clpqr_tr.pl)
free_or_number(X) :- ( var(X) -> true ; number(X) -> true ; X = rat(_,_) ).

:- include(library(clpqr/clpqr_attr_hooks)).

:- pred mixed_unification(V1, V2, E) # "@var{E} is the unification of
   @var{V1}, a variable of CLP(Q), and @var{V2}, one of CLP(R), with
   the variable of CLP(Q) first.".
mixed_unification(V1, V2, (V1 = V2)).
