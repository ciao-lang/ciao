:- module(_, [], [assertions, nativeprops, hiord]).

:- doc(title, "Tests for between.pl").

:- use_module(library(between), [between/3]).
:- use_module(library(aggregates), [findall/3]).
:- use_module(library(iso_misc), [call_det/2]).

:- export(between_last/0).
:- test between_last + not_fails
   # "No choicepoint is left for the last value".
between_last :-
    sols(1, 3, [1-false, 2-false, 3-true]),
    sols(3, 3, [3-true]),
    sols(3, 1, []),
    sols(0.5, 2.5, [1-false, 2-true]),
    sols(-1, 0, [-1-false, 0-true]).

:- export(between_inf/0).
:- test between_inf + not_fails
   # "No last value with an infinite maximum".
between_inf :-
    between(1, 0.Inf, N), N >= 1000, !.

sols(Min, Max, Xs) :-
    findall(N-D, call_det(between(Min, Max, N), D), Xs).
