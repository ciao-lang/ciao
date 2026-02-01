:- package(id).

:- use_module(library(id/id_rt)).

:- load_compilation_module(library(id/id_tr)).
:- add_sentence_trans(id_tr:sent_tr/3, 750). % TODO: Right priority?
:- add_clause_trans(id_tr:body_tr/3, 750). % TODO: Right priority?
