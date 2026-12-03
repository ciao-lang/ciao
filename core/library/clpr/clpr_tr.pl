:- module(clpr_tr, [translate_clpqr/2
      % , translate_hash/2
         ],[]).

:- include(library(clpqr/clpqr_ops)).

:- use_module(library(clpr/clpr_compiler), [compile_constr/4]).
:- use_module(library(clpr/clpr_rt), []). % To define attribute hooks

:- use_module(library(terms_vars), [varsbag/3]).

constr_module(clpr_meta).

interp_constr(C, clpr_meta(C)).

% Modules of the goals given by compile_constr/4 (and free_or_number/1):
% they are needed if the package of the other solver is also used
goal_module(F/_, M) :- rt_goal(F), !, M = clpr_rt.
goal_module(F/_, M) :- solver_goal(F), !, M = solver_r.
goal_module(attach_attribute/2, clpr_attr).

:- include(library(clpqr/clpqr_tr)).
