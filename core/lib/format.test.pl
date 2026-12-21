:- module(_, [], [assertions, nativeprops]).

:- doc(title, "Tests for format.pl").

:- use_module(library(format_to_string), [format_to_string/3]).
:- use_module(library(lists), [length/2, append/3]).

% (GitHub #105: at most 1023 digits were written after the point)
:- export(float_digits/1).
:- test float_digits(N) => (N = 1026) + (not_fails, no_exception)
   # "~Nf writes N digits after the point, also beyond 1023".
float_digits(N) :-
    format_to_string("~1024f", [1.0], S),
    length(S, N).

:- export(float_digits_last/0).
:- test float_digits_last + not_fails
   # "~1024f of the smallest float ends in its digit 1024 (the 3 of the
      issue), ~1023f one before".
float_digits_last :-
    format_to_string("~1024f", [5.0e-324], S),
    append(_, "057026370903", S),
    format_to_string("~1023f", [5.0e-324], S1),
    append(_, "205702637090", S1).

:- export(float_digits_long/1).
:- test float_digits_long(N) => (N = 2310) + (not_fails, no_exception)
   # "~2000f of 1.0e308: 309 digits, the point, and 2000 digits".
float_digits_long(N) :-
    format_to_string("~2000f", [1.0e308], S),
    length(S, N).
