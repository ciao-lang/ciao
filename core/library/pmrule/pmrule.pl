:- package(pmrule).

% Pattern-matching rules (see pmrule_doc.pl)

:- include(library(pmrule/ops)).

:- load_compilation_module(library(pmrule/pmrule_tr)).
:- add_sentence_trans(pmrule_tr:sent/3, 605).

