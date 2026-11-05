:- package(objtraits).

% Package for modules that declare traits (:- trait/2, :- trait_alias/2,
% see objtraits_tr) or include their declarations to call them: the
% declarations of their dispatch predicates, the calls (X as T).m(...),
% and the run time (see objtraits_rt); the tables for objtraits_rt only
% in the module that says :- trait_tables.  A strict superset of
% library(traits) (in progress): the same names and operators.
:- include(library(traits/traits_ops)).
:- load_compilation_module(library(objtraits/objtraits_tr)).
:- add_sentence_trans(objtraits_tr:trait_sent/3, 320).
:- add_goal_trans(objtraits_tr:trait_goal/3, 8110).
:- use_module(library(objtraits/objtraits_rt)).
