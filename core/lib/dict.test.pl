:- module('dict.test', _, [assertions, nativeprops]).

:- doc(title, "Tests for dictionaries").

:- use_module(library(dict)).
:- use_module(library(between), [between/3]).
:- use_module(library(aggregates), [findall/3]).

:- test from_list + not_fails
   # "All sizes up to 70, balanced: same elements, least depth.".

from_list :-
    \+ ( between(0, 70, N), \+ from_list_n(N) ).

from_list_n(N) :-
    findall(I-v(I), (between(1, N, J), I is (J*37) mod 71), KVs),
    dic_from_list(KVs, D),
    \+ ( between(1, N, J), I is (J*37) mod 71, \+ (dic_get(D, I, V), V == v(I)) ),
    \+ dic_get(D, 0, _),
    \+ dic_get(D, 71, _),
    depth(D, Depth),
    N < 1<<Depth,
    ( Depth = 0 -> true ; N >= 1<<(Depth-1) ).

depth(D, 0) :- var(D), !.
depth(dic(_,_,L,R), N) :-
    depth(L, NL),
    depth(R, NR),
    N is max(NL, NR)+1.

:- test from_list_repeated(V) => (V == a) + not_fails
   # "The first value of a repeated key.".

from_list_repeated(V) :-
    dic_from_list([k-a, j-x, k-b, l-y, k-c], D),
    dic_get(D, k, V).

:- test from_list_vars + not_fails
   # "Variables as keys; adding elements later.".

from_list_vars :-
    dic_from_list([Y-y, X-x, Z-z, X-w], D),
    dic_get(D, X, VX), VX == x,
    dic_get(D, Y, VY), VY == y,
    dic_get(D, Z, VZ), VZ == z,
    \+ dic_get(D, _, _),
    dic_lookup(D, _, new, Occ), Occ == new.
