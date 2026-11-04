:- package(objtraits).

% Package for modules that declare traits (:- trait/2, :- trait_alias/2,
% see objtraits_tr): their dispatch predicates and tables, and the run
% time (see objtraits_rt).  A strict superset of library(traits) (in
% progress): the same names and operators.
:- include(library(traits/traits_ops)).
:- load_compilation_module(library(objtraits/objtraits_tr)).
:- add_sentence_trans(objtraits_tr:trait_sent/3, 320).
:- use_module(library(objtraits/objtraits_rt)).
