:- package(iso_strict).
% (a goal that refers to a predicate that is not defined, or not
% imported, compiles with no message and does what the unknown flag says
% when it runs, as ISO has it)
:- set_prolog_flag(unresolved_preds, silent).
% The predicates of ISO-Prolog (ISO/IEC 13211-1 and its technical
% corrigenda) and nothing else.  The compiler does not add the prelude
% for this package (see no_prelude/1 in c_itf): its ISO predicates are
% imported here.
% TODO: the strict mode of ISO also restricts flags, evaluable functors
%   and options (open/4, read_term/3, write_term/3), and the operators
%   that ISO does not have (e.g., xor, which ISO has only as an
%   evaluable functor)

:- use_package(initial).

% Control constructs, unification, terms
:- use_module(engine(basiccontrol), [
    true/0, fail/0, false/0, (!)/0, (',')/2, (;)/2, (->)/2, (\+)/1,
    repeat/0
]).
:- use_module(engine(exceptions), [catch/3, throw/1, halt/0, halt/1]).
:- use_module(engine(term_basic), [
    (=)/2, (\=)/2, functor/3, arg/3, (=..)/2, copy_term/2
]).
:- use_module(engine(term_typing), [
    var/1, nonvar/1, atom/1, number/1, integer/1, float/1, atomic/1,
    ground/1
]).
:- use_module(engine(term_compare), [
    (==)/2, (\==)/2, (@<)/2, (@>)/2, (@=<)/2, (@>=)/2, compare/3
]).
:- use_module(engine(basic_props), [callable/1]).
:- use_module(library(iso_misc), [
    compound/1, once/1, sub_atom/5, unify_with_occurs_check/2
]).
:- use_module(library(terms_check), [subsumes_term/2]).
:- use_module(library(terms_vars), [term_variables/2]).
:- use_module(library(cyclic_terms), [acyclic_term/1]).
:- use_module(library(sort), [sort/2, keysort/2]).

% Meta-calls
:- use_module(engine(hiord_rt), [call/1, call/2]).

% Arithmetic
:- use_module(engine(arithmetic), [
    (is)/2, (=:=)/2, (=\=)/2, (<)/2, (=<)/2, (>)/2, (>=)/2
]).

% Atoms and numbers
:- use_module(engine(atomic_basic), [
    atom_length/2, atom_concat/3, atom_codes/2, number_codes/2,
    char_code/2, atom_chars/2, number_chars/2
]).

% Database
:- op(1150, fx, [(dynamic)]).
:- use_module(library(dynamic/dynamic_rt), [
    asserta/1, assertz/1, retract/1, retractall/1, abolish/1,
    clause/2, current_predicate/1
]).

% All solutions
:- use_module(library(aggregates), [findall/3, bagof/3, setof/3]).

% Flags
:- use_module(engine(runtime_control), [
    set_prolog_flag/2, current_prolog_flag/2
]).

% Operators (an op/3 directive also takes effect at run time)
:- use_module(library(operators), [op/3, current_op/3]).
:- load_compilation_module(library(runtime_ops/runtime_ops_tr)).
:- add_sentence_trans(runtime_ops_tr:runtime_op/2, 210).

% Streams and input/output
:- use_module(engine(stream_basic), [
    open/3, open/4, close/1, close/2,
    set_input/1, set_output/1, current_input/1, current_output/1,
    flush_output/0, flush_output/1,
    stream_property/2, set_stream_position/2
]).
:- use_module(engine(io_basic), [
    get_code/1, get_code/2, peek_code/1, peek_code/2,
    put_code/1, put_code/2,
    get_char/1, get_char/2, peek_char/1, peek_char/2,
    put_char/1, put_char/2,
    get_byte/1, get_byte/2, peek_byte/1, peek_byte/2,
    put_byte/1, put_byte/2,
    nl/0, nl/1,
    at_end_of_stream/0, at_end_of_stream/1
]).
:- use_module(library(read), [read/1, read/2, read_term/2, read_term/3]).
:- use_module(library(write), [
    write/1, write/2, writeq/1, writeq/2,
    write_canonical/1, write_canonical/2,
    write_term/2, write_term/3
]).
