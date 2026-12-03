:- module(clpq_tr, [translate_clpqr/2
      % , translate_hash/2
         ],[]).

:- include(library(clpqr/clpqr_ops)).

:- use_module(library(clpq/clpq_compiler), [compile_constr/4]).
:- use_module(library(clpq/clpq_rt), []). % To define attribute hooks

:- use_module(library(terms_vars), [varsbag/3]).

constr_module(clpq_meta).

interp_constr(C, clpq_meta(C)).

% Modules of the goals given by compile_constr/4 (and free_or_number/1):
% they are needed if the package of the other solver is also used
goal_module(F/_, M) :- rt_goal(F), !, M = clpq_rt.
goal_module(F/_, M) :- solver_goal(F), !, M = solver_q.

:- include(library(clpqr/clpqr_tr)).
