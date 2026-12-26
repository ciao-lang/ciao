:- package(iso).
% (a goal that refers to a predicate that is not defined, or not
% imported, compiles with no message and does what the unknown flag says
% when it runs, as ISO has it)
:- set_prolog_flag(unresolved_preds, silent).

:- use_package(dcg).
%:- use_package('dcg/dcg_phrase').
%:- use_package(dynamic). % TODO: refine imports to ISO subset (and includes datafacts)
:- use_package(datafacts). % TODO: refine imports to ISO subset
:- op(1150, fx, [(dynamic)]). % TODO: dynamic.pl conflicts with dynamic_rt, fix
% Use the plain (non-source-preserving) dynamic predicates: single store,
% correct ISO "logical update view". The source-preserving dynamic_clauses
% package has logical-update-view and store-consistency bugs (see
% core/lib/dynamic_clauses/KNOWN_BUGS.md).
:- use_package(dynamic). % TODO: refine imports to ISO subset (and includes datafacts)

%:- use_module(engine(hiord_rt), [call/1]).
:- use_package(hiord). % TODO: refine imports to ISO subset (required for call/N)
:- use_module(engine(basic_props), [callable/1]). % TODO: move to engine(term_typing)

%:- use_package(runtime_ops). % TODO: avoid loading operators:op/3
:- load_compilation_module(library(runtime_ops/runtime_ops_tr)).
:- add_sentence_trans(runtime_ops_tr:runtime_op/2, 210).


:- use_module(engine(runtime_control)). % TODO: refine imports to ISO subset

:- use_module(library(aggregates)).
:- use_module(library(sort), [sort/2, keysort/2]).
:- use_module(library(iso_misc)).
:- use_module(library(terms_check), [subsumes_term/2]).
:- use_module(library(terms_vars), [term_variables/2]).
:- use_module(library(cyclic_terms), [acyclic_term/1]).

:- use_module(library(format)).

:- if(defined(optim_comp)).
:- else.
:- use_module(library(compiler)). % TODO: refine imports to ISO subset
:- endif.
:- use_module(library(system)). % TODO: refine imports to ISO subset

:- use_module(engine(atomic_basic), [
    atom_codes/2, atom_length/2, atom_concat/3,
    char_code/2, atom_chars/2, number_chars/2
]).
:- use_module(library(read), [read/1, read/2, read_term/2, read_term/3]).
:- use_module(library(operators), [op/3, current_op/3]).

% IO predicates
:- use_module(engine(stream_basic), [
    open/3, open/4,
    close/1, close/2,
    set_input/1, set_output/1, current_input/1, current_output/1,
    flush_output/1,
    absolute_file_name/2,
    stream_property/2, set_stream_position/2,
    % TODO: ISO?
    character_count/2, line_count/2, line_position/2,
    flush_output/0,
    current_stream/3
]).
:- use_module(engine(io_basic), [
    % TODO: refine imports to ISO subset
    get_code/1, get_code/2, peek_code/1, peek_code/2,
    put_code/1, put_code/2,
    get_char/1, get_char/2, peek_char/1, peek_char/2,
    put_char/1, put_char/2,
    get_byte/1, get_byte/2, peek_byte/1, peek_byte/2,
    put_byte/1, put_byte/2,
    nl/0, nl/1,
    tab/1, tab/2,
    at_end_of_stream/0, at_end_of_stream/1,
    display/1, display/2,
    displayq/1, displayq/2
]).

:- use_module(library(write), [
    write/1, write/2,
    writeq/1, writeq/2,
    write_canonical/1, write_canonical/2,
    write_term/2, write_term/3,
    print/1, print/2, printq/1, printq/2,
    portray_clause/1, portray_clause/2,
    numbervars/3
]).

