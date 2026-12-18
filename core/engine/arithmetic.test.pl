:- module(_, [], [assertions, nativeprops]).

:- doc(title, "Tests for arithmetic.pl").

% (GitHub #77: the bignum is not rounded to the nearest float)
:- export(bignum_to_float/1).
:- test bignum_to_float(X) => (X == 1.6615349947311452e35)
   + (not_fails, no_exception, xfail)
   # "float/1 of a bignum is the nearest float".
bignum_to_float(X) :- X is float(166153499473114502559719956244594689).
