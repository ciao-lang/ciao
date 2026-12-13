:- module(_, [], [foreign_interface, assertions]).

%:- use_module(library(streams)).
:- use_module(library(between)).
:- use_module(unicode_gen).

:- use_foreign_source(engine(rune)).

% Version using generated table (compressed)
:- export(rune_table_class/2).
:- trust pred rune_table_class(in(R), go(T)) :: c_int * c_int + (returns(T), foreign).

:- export(test_lookup_rune/0).
:- test test_lookup_rune + not_fails # "Rune class lookup is consistent with table".

% (runes above 0x7F: rune_lowtbl classifies the others)
test_lookup_rune :-
    prepare_tables,
    \+ ( between(0x80,0x110000,C), \+ rune_ok(C) ).

:- export(rune_close_bracket/2).
:- trust pred rune_close_bracket(in(R), go(T)) :: c_int * c_int + (returns(T), foreign).

:- export(test_brackets/0).
:- test test_brackets + not_fails # "Closing brackets of some opening ones".

test_brackets :-
    rune_close_bracket(0'(, 0')),
    rune_close_bracket(0x2329, 0x232A), % angle brackets
    rune_close_bracket(0x300C, 0x300D), % corner brackets
    rune_close_bracket(0xFF62, 0xFF63), % the last pair
    rune_close_bracket(0'a, -1),
    rune_close_bracket(0x232A, -1), % a closing one
    rune_close_bracket(0x201A, -1). % Ps with no pair

rune_ok(C) :-
    gen_rune_class(C,X),
    rune_table_class(C,Y),
%    (X==Y->true;display(mismatch(C,X,Y)),nl,fail).
    X==Y.
