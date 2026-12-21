:- module(_, [], [assertions, nativeprops]).

:- doc(title, "Tests for term_basic.pl").

:- use_module(library(lists), [length/2]).

% ---------------------------------------------------------------------------
% =../2 (term_basic.c)

:- export(univ_construct_gc/0).
:- test univ_construct_gc + not_fails
   # "T =.. [f|L] with a list long enough to collect or grow the heap
      builds f/N with the elements of L as arguments".
univ_construct_gc :-
    N = 1000000,
    length(L, N),
    T =.. [f|L],
    functor(T, f, N),
    T =.. [_|L2],
    L2 == L.

% ---------------------------------------------------------------------------
% copy_term/2 (term_basic.c)

:- export(copy_term_big_struct/0).
:- test copy_term_big_struct + not_fails
   # "copy_term/2 of a structure with more arguments than the free heap
      copies all of them (fresh variables, the same sharing); the sizes
      go from 50,000 to about 3,000,000 arguments, so that some exceed
      the free heap whatever its size".
copy_term_big_struct :-
    copy_sizes(50000, 3000000).

copy_sizes(N, Max) :- N > Max, !.
copy_sizes(N, Max) :-
    copy_big(N),
    N1 is N*13//10,
    copy_sizes(N1, Max).

copy_big(N) :-
    length(L, N),
    T =.. [f|L],
    copy_term(g(T,T), g(T1,T2)),
    T1 == T2,
    functor(T1, f, N),
    T1 =.. [_|L1],
    fresh_vars(L1, L).

fresh_vars([], []).
fresh_vars([X|Xs], [Y|Ys]) :- var(X), X \== Y, fresh_vars(Xs, Ys).
