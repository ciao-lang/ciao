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
%  Predicates ending in `_<<Strategy>>` uses a particular strategy to
%  enumerate all solutions on backtracking:
%
%   - `rand`: uniformly random permutation (without replacement)
%   - `affine`: affine random permutation (uniform as permutation,
%      but not as a random process, only considers φ(n)*n permutations).
%   - `sample_k(K)`: sample K elements (with replacement, incomplete)

:- doc(stability, beta).

:- use_module(library(random), [random/3]).
:- use_module(library(sort), [sort/2]).
:- use_module(library(between), [between/3]).
:- use_module(library(lists), [member/2]).

:- export(random_permutation/2).
:- pred random_permutation(Xs, Ys) : list(Xs) => list(Ys)
   # "@var{Ys} is a random permutation (without replacement) of @var{Xs}". % semidet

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
:- pred random_range(Min, Max, Xs) : (int(Min), int(Max)) => list(Xs)
   # "@var{Xs} is a random permutation (without replacement) of
   integers between @var{Min} and @var{Max}".

random_range(Min, Max, Xs) :-
    range(Min, Max, Xs0),
    random_permutation(Xs0, Xs).

% ---------------------------------------------------------------------------
%! # Randomized operations

:- export(member_rand/2).
:- pred member_rand(X, Xs) : list(Xs)
   # "Randomized version of @pred{member/2}. Equivalent to
   @tt{random_permutation(Xs, Ys), member(X, Ys)}".

member_rand(X, Xs) :-
    random_permutation(Xs, Ys),
    member(X, Ys).

:- export(between_rnd/4).
:- pred between_rnd(Strategy, Min, Max, X) : (nonvar(Strategy), int(Min), int(Max)) => int(X)
   # "Randomized version of @pred{between/3} using @var{Strategy}
     (@tt{rand}, @tt{affine}, @tt{sample_k(K)}".

between_rnd(rand, Min, Max, X) :- between_rand(Min, Max, X).
between_rnd(affine, Min, Max, X) :- between_affine(Min, Max, X).
between_rnd(sample_k(K), Min, Max, X) :- between_sample_k(K, Min, Max, X).

:- export(between_rand/3).
:- pred between_rand(Min, Max, X) : (int(Min), int(Max)) => int(X)
   # "Randomized version of @pred{between/3}. Equivalent to
   @tt{random_range(Min, Max, Xs), member(X, Xs)}".

between_rand(Min, Max, X) :-
    random_range(Min, Max, Xs),
    member(X, Xs).

:- export(between_affine/3).
:- pred between_affine(Min, Max, X) : (int(Min), int(Max)) => int(X)
   # "Randomized version of @pred{between/3} using affine permutations
   (O(1) memory usage, no repetitions, but limits to a tiny structured
   subset of all possible permutations)".

% Let N = Max - Min + 1
% Choose affine permutation parameters:
%  - D coprime with N (ensure invertibility)
%  - A arbitrary in [0, N-1]
% Elements of permutation are obtained by the map k -> (D*k + A) mod N

between_affine(Min, Max, X) :-
    N is Max - Min + 1,
    N > 0,
    affine_params(N, Params),
    %
    N1 is N - 1,
    between(0, N1, K), 
    affine_nth(Params, K, Xk),
    X is Min + Xk.

:- export(affine_params/2).
:- pred affine_params(N, Params) : int(N) => term(Params)
   # "Generate the parameters of a random affine permutation of the
   integers @tt{0..N-1}.".

affine_params(N, affine_params(N, D, A)) :-
    N1 is N - 1,
    ( repeat, random(1,N1,D0), 1 =:= gcd(D0, N) -> D = D0 ; fail ),
    random(0, N1, A).

:- export(affine_nth/3).
:- pred affine_nth(Params, K, X) : (term(Params), int(K)) => int(X)
   # "Obtain the @var{K}-th element of the random affine permutation
   defined by @var{Params}. The operation runs in constant time and
   does not allocate memory.".

affine_nth(affine_params(N, D, A), K, X) :-
    X is (A+K*D) mod N.

:- export(between_sample_k/4).
:- pred between_sample_k(K, Min, Max, X) : (int(K), int(Min), int(Max)) => int(X)
   # "Randomized variant of @pred{between/3} based on sampling with
   replacement.  Generates @var{K} elements (O(1) memory usage,
   possible repetitions)".

between_sample_k(K, Min, Max, X) :-
    between(1, K, _), % repeat
    random(Min, Max, X).

% ---------------------------------------------------------------------------
% TODO: move somewhere else?

range(Min, Max, Xs) :- Min > Max, !, Xs = [].
range(Min, Max, [Min|Xs]) :-
    Min1 is Min + 1,
    range(Min1, Max, Xs).

