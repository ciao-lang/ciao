:- module(_, [], [assertions, nativeprops]).

:- doc(title, "Tests for random.pl").

:- use_module(library(random), [random/3]).
:- use_module(library(between), [between/3]).

% (GitHub #76: with a bignum bound the number is always 0)
% Each draw is below 2^90 with probability 2^-11, so this fails by
% chance with probability 2^-88.
:- export(bignum_bound/0).
:- test bignum_bound + (not_fails, no_exception, xfail)
   # "random/3 with a bignum bound draws from the whole interval".
bignum_bound :-
    High is 1<<101,
    Big is 1<<90,
    between(1, 8, _),
    random(0, High, X),
    X >= Big,
    !.
