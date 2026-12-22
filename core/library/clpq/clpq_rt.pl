:- module(clpq_rt, 
    [ equate/2,
      equate_float/2,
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
:- use_module(library(clpq/clpq_dump),
    [clpqr_dump_constraints/3, remeta_hom/4]).

:- use_module(library(clpq/clpq_attr)).

:- include(library(clpqr/clpqr_rt)).

% (for equate/2 and the unification hooks)
free_or_number(X) :- var(X), !.
free_or_number(X) :- number(X), !.
free_or_number(rat(_,_)).

:- include(library(clpqr/clpqr_attr_hooks)).

% Copies of states made by the search rules (library(sr/sr_copy))
:- multifile '$sr_copy_solver'/1.
'$sr_copy_solver'(clpq).
:- multifile '$sr_copy_broken'/2.
'$sr_copy_broken'(clpq, Vs) :- unsorted_copy(Vs).
:- multifile '$sr_copy_fix'/2.
'$sr_copy_fix'(clpq, Vs) :- resort_copy(Vs).

:- pred mixed_unification(V1, V2, E) # "@var{E} is the unification of
   @var{V1}, a variable of CLP(Q), and @var{V2}, one of CLP(R), with
   the variable of CLP(Q) first.".
mixed_unification(V1, V2, (V1 = V2)).
