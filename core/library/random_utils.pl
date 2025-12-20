:- module(_, [], [assertions]).

%! \title Random operations on data structures
%
%  \author Jose F. Morales
%
%  \module This module provides random operations on data structures
%  (currently only lists). 
%  
%  Predicates prefixed by `random_` produce a randomized solution.
%
%  Predicates ending in `_rand` produce, on backtracking, a uniformly
%  random permutation of all their solutions.

:- use_module(library(random), [random/3]).
:- use_module(library(sort), [sort/2]).
:- use_module(library(lists), [member/2]).

:- export(random_permutation/2).
:- pred random_permutation(Xs, Ys) : list(Xs) => list(Ys)
   # "@var{Ys} is a random permutation of @var{Xs}". % semidet
% Implement random list permitation in O(n*log(n))
%   https://en.wikipedia.org/wiki/Schwartzian_transform
random_permutation(Xs, Ys) :-
    decorate(Xs, Xs2),
    sort(Xs2, Xs3),
    undecorate(Xs3, Ys).

decorate([], []).
decorate([X|Xs], [K-X|Ys]) :-
    random(0, 0x7FFFFFFF, K), % TODO: anything better?
    decorate(Xs, Ys).
    
undecorate([], []).
undecorate([_-X|Xs], [X|Ys]) :-
    undecorate(Xs, Ys).

:- export(random_range/3).
:- pred random_range(Min, Max, Xs): (int(Min), int(Max)) => list(Xs)
   # "@var{Xs} is a random permutation of integers between @var{Min}
   and @var{Max}".

random_range(Min, Max, Xs) :-
    range(Min, Max, Xs0),
    random_permutation(Xs0, Xs).

% ---------------------------------------------------------------------------
%! # Randomized operations

:- export(member_rand/2).
:- pred member_rand(X, Xs): list(Xs)
   # "Randomized version of @pred{member/2}. Equivalent to
   @tt{random_permutation(Xs, Ys), member(X, Ys)}".

member_rand(X, Xs) :-
    random_permutation(Xs, Ys),
    member(X, Ys).

:- export(between_rand/3).
:- pred between_rand(Min, Max, X): (int(Min), int(Max)) => int(X)
   # "Randomized version of @pred{between/3}. Equivalent to
   @tt{random_range(Min, Max, Xs), member(X, Xs)}".

between_rand(Min, Max, X) :-
    random_range(Min, Max, Xs),
    member(X, Xs).

% ---------------------------------------------------------------------------
% TODO: move somewhere else?

range(Min, Max, Xs) :- Min > Max, !, Xs = [].
range(Min, Max, [Min|Xs]) :-
    Min1 is Min + 1,
    range(Min1, Max, Xs).

