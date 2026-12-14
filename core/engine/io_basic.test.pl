:- module(_, [], [assertions, nativeprops]).

:- doc(title, "Tests for char_type/2 and code_type/2 of io_basic.pl").

:- use_module(engine(io_basic), [char_type/2, code_type/2]).

% (the tests are on these: the test wrapper does not see the predicates
% of io_basic, which the dialects import by lists)
:- export(code_type_t/2).
code_type_t(C, T) :- code_type(C, T).
:- export(char_type_t/2).
char_type_t(C, T) :- char_type(C, T).

:- test code_type_t(C, T) : (C = 0'_, T = prolog_var_start) + not_fails.
:- test code_type_t(C, T) : (C = 0x394, T = prolog_var_start) + not_fails # "Δ".
:- test code_type_t(C, T) : (C = 0x3B1, T = prolog_atom_start) + not_fails # "α".
:- test code_type_t(C, T) : (C = 0x301, T = prolog_identifier_continue) + not_fails
   # "A combining mark continues a name".
:- test code_type_t(C, T) : (C = 0'+, T = prolog_symbol) + not_fails.
:- test code_type_t(C, T) : (C = 0x2264, T = prolog_symbol) + fails
   # "≤ is solo, not a symbol character that glues".
:- test code_type_t(C, T) : (C = 0x2028, T = prolog_layout) + not_fails # "LS".
:- test code_type_t(C, T) : (C = 0xA0, T = prolog_layout) + fails # "NBSP".
:- test char_type_t(C, T) : (T = quote('»')) => (C = '«') + not_fails.
:- test char_type_t(C, T) : (C = '‹', T = quote(D)) => (D = '›') + not_fails.
:- test char_type_t(C, T) : (C = '“', T = quote(_)) + fails
   # "the curly quotes are not quote pairs".
:- test char_type_t(C, T) : (T = paren('〉')) => (C = '〈') + not_fails.
:- test code_type_t(C, T) : (C = 0'a, T = foo)
   + exception(error(domain_error(char_type, foo), _)).
:- test char_type_t(C, T) : (T = prolog_layout)
   + exception(error(instantiation_error, _)).
