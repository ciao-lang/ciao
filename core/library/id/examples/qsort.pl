:- module(qsort,[qsort/2],[id]).

:- iterative(qsort/2).
qsort(X,Y) :- 
    qsortd(X,Y-[]).

:- iterative(qsortd/2).
qsortd([],L-L).
qsortd([X|Y],L-R):-
    split(X,Y,I,D),
    qsortd(I,L-[X|S]),
    qsortd(D,S-R).

% (dfs, cuts allowed)
split(_,[],[],[]).
split(X,[H|B],[H|R],D):- 
    H < X,!, % TODO: use clpq?
    split(X,B,R,D).
split(X,[H|B],I,[H|D]) :-
    split(X,B,I,D).
