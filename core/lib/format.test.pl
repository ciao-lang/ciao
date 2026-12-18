:- module(_, [], [assertions, nativeprops]).

:- doc(title, "Tests for format.pl").

:- use_module(library(format_to_string), [format_to_string/3]).
:- use_module(library(lists), [length/2]).

% (GitHub #105: at most 1023 digits are written after the point)
:- export(float_digits/1).
:- test float_digits(N) => (N = 1026) + (not_fails, no_exception, xfail)
   # "~Nf writes N digits after the point, also beyond 1023".
float_digits(N) :-
    format_to_string("~1024f", [1.0], S),
    length(S, N).
