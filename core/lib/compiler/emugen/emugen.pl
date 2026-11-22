:- package(emugen).

:- load_compilation_module(library(compiler/emugen/emugen_tr)).
:- add_sentence_trans(emugen_tr:emugen_sent/3, 750).

% (in the .itf: it marks the module that defines an engine, see
% nativelink__car)
:- new_declaration(engine_stubmain/1, on).

:- include(library(compiler/emugen/emugen_ops)).

