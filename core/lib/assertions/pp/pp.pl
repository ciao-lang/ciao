:- package(pp).

% Setting preprocessor flags within a module.
:- new_declaration(set_pp_flag/2).

% Enable preprocessing
% TODO: this implementation is a hack
:- load_compilation_module(library(assertions/pp/pp_tr)).
:- add_sentence_trans(pp_tr:pp_sent/3, 170). % (just after condcomp, doccomments)
