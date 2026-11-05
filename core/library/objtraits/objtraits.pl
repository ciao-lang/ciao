:- package(objtraits).

% Package for modules that define traits (:- trait/2, :- trait_alias/2,
% see objtraits_tr), implement them (:- impl(T, D), (D as T).m(...)
% heads) or call them ((X as T).m(...)); a trait is defined in one
% module and imported by the others, as in Rust; the same names and
% operators as library(traits).  (:- trait_tables and :- trait_calls_only
% mark the modules that include the declarations of the traits of the
% builder instead, until they import them.)
:- include(library(traits/traits_ops)).
:- load_compilation_module(library(objtraits/objtraits_tr)).
:- add_sentence_trans(objtraits_tr:trait_sent/3, 320).
% (implementations, after the translations of other packages, e.g.,
% fsyntax, and their entries in pass 2)
:- add_sentence_trans(objtraits_tr:impl_sent/3, 900).
:- add_clause_trans(objtraits_tr:impl_clause/3, 750).
:- add_goal_trans(objtraits_tr:trait_goal/3, 8110).
% The traits of a defining module, in its .itf (see objtraits_tr)
:- new_declaration('itf$trait'/2, on).
:- new_declaration('itf$trait_alias'/2, on).
:- new_declaration('itf$allow_undefined'/1, on).
:- use_module(library(objtraits/objtraits_rt)).
