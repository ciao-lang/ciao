:- module(_, [], [assertions, regtypes]).

%! \title Random operations on data structures
%
%  \author Jose F. Morales
%
%  \module This module provides random operations on data structures
%  (currently only lists). 
%  
%  Predicates prefixed by `random_` produce a randomized solution
%  (using uniformly random permutations).
%
%  Predicates ending in `_rnd` enumerates all solutions using a
%  particular strategy (see @regtype{rndstg/1}). 
%
%  Predicates ending in `_<<Strategy>>` uses a particular strategy (to
%  enumerate all solutions on backtracking.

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
%! # Generic random interface

:- regtype rndstg/1 # "Random permutation strategy: 
  - `rand`: uniformly random permutation (without replacement)
  - `affine`: affine random permutation (uniform as permutation, but
     not as a random process, linear and only considers φ(n)*n
     permutations).
  - `hash`: hash-based random permutation based on a Feistel network
     (non-linear, if N=2^k, then the number of possible permutations
     is roughly (2^(k/2))^(r*2^(k/2))).
  - `sample_k(K)`: sample K elements (with replacement, incomplete)
".
rndstg(rand).
rndstg(affine).
rndstg(hash).
rndstg(sample_k(K)) :- int(K).

:- export(between_rnd/4).
:- pred between_rnd(Strategy, Min, Max, X) : (rndstg(Strategy), int(Min), int(Max)) => int(X)
   # "Randomized version of @pred{between/3} using @var{Strategy}
     (@tt{rand}, @tt{affine}, @tt{sample_k(K)}".

between_rnd(rand, Min, Max, X) :- between_rand(Min, Max, X).
between_rnd(affine, Min, Max, X) :- between_affine(Min, Max, X).
between_rnd(hash, Min, Max, X) :- between_hash(Min, Max, X).
between_rnd(sample_k(K), Min, Max, X) :- between_sample_k(K, Min, Max, X).

% ---------------------------------------------------------------------------
%! # Randomized using uniform random permutation

:- export(member_rand/2).
:- pred member_rand(X, Xs) : list(Xs)
   # "Randomized version of @pred{member/2}. Equivalent to
   @tt{random_permutation(Xs, Ys), member(X, Ys)}".

member_rand(X, Xs) :-
    random_permutation(Xs, Ys),
    member(X, Ys).

:- export(between_rand/3).
:- pred between_rand(Min, Max, X) : (int(Min), int(Max)) => int(X)
   # "Randomized version of @pred{between/3}. Equivalent to
   @tt{random_range(Min, Max, Xs), member(X, Xs)}".

between_rand(Min, Max, X) :-
    random_range(Min, Max, Xs),
    member(X, Xs).

% ---------------------------------------------------------------------------
%! # Randomized using affine permutations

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

:- export(affine_params/2). % TODO: provide Seed (optional?)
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

% ---------------------------------------------------------------------------
%! # Randomized using sampling

:- export(between_sample_k/4).
:- pred between_sample_k(K, Min, Max, X) : (int(K), int(Min), int(Max)) => int(X)
   # "Randomized variant of @pred{between/3} based on sampling with
   replacement.  Generates @var{K} elements (O(1) memory usage,
   possible repetitions)".

between_sample_k(K, Min, Max, X) :-
    between(1, K, _), % repeat
    random(Min, Max, X).

% ---------------------------------------------------------------------------
%! # Randomized using hash-based pseudorandom permutation

:- export(between_hash/3).
:- pred between_hash(Min, Max, X) : (int(Min), int(Max)) => int(X)
   # "Randomized version of @pred{between/3} using hash permutations
   (O(1) memory usage, no repetitions, more random looking than affine)".

between_hash(Min, Max, X) :-
    N is Max - Min + 1,
    N > 0,
    hash_params(N, Params),
    %
    N1 is N - 1,
    between(0, N1, K), 
    hash_nth(Params, K, Xk),
    X is Min + Xk.

:- export(hash_params/2). % TODO: provide Seed (optional?)
hash_params(N, hash(N, Seed, LogN)) :-
    ceil_log2(N, LogN0),
    % Feistel network requires LogN to be even! (see Test 1)
    ( LogN0 /\ 1 =:= 1 -> LogN is LogN0 + 1 ; LogN = LogN0 ),
    random(0, 0xFFFFFFFF, Seed).

:- export(hash_nth/3).
% X is the Ith element in the hash based permutation of 0..N-1 from seed Seed
hash_nth(hash(N, Seed, LogN), I, X) :-
    hash_nth_(I, N, Seed, LogN, X).

% Cycle-walking (repeat when X is greater or equal than N)
hash_nth_(X0, N, Seed, LogN, X) :-
    prp(X0, Seed, LogN, X1),
    ( X1 < N -> X = X1
    ; hash_nth_(X1, N, Seed, LogN, X)
    ).

% Smallest power of two to fit N
ceil_log2(N, K) :- N =< 1, !, K = 0.
ceil_log2(N, K) :-
    '$msb'(N, K0),
    ( N /\ (N-1) =:= 0 -> % N is a power of 2
        K = K0
    ; K is K0 + 1
    ).

% A 4-round Feistel network
prp(X, Seed, K, X2) :-
    Half is K // 2,
    Mask is (1 << Half) - 1,
    L0 is X >> Half,
    R0 is X /\ Mask,
    round(0, Seed, Mask, L0, R0, L1, R1),
    round(1, Seed, Mask, L1, R1, L2, R2),
    round(2, Seed, Mask, L2, R2, L3, R3),
    round(3, Seed, Mask, L3, R3, L4, R4),
    X2 is (L4 << Half) \/ R4.

round(Round, Seed, Mask, L0, R0, L, R) :-
    Key0 is Seed + Round,
    mix32(Key0, Key),
    Rs is R0 # Key,
    mix32(Rs, Mix),
    F is Mix /\ Mask,
    L = R0,
    R is L0 # F.

% Non-cryptographic integer mixing function (MurmurHash3 finalizer)
mix32(X0, X) :-
    Mask = 0xffffffff,
    X1 is (X0 + 0x9e3779b9) /\ Mask,
    X2 is ((X1 # (X1 >> 16)) * 0x85ebca6b) /\ Mask,
    X3 is ((X2 # (X2 >> 13)) * 0xc2b2ae35) /\ Mask,
    X is X3 # (X3 >> 16).

% % Test 1: check that all values can be obtained on first call
% :- export(test1/0).
% test1 :-
%     ( between(1, 100, N), between(0, N, R),
%         ( between(1,1000,_), ( between_rnd(hash, 0, N, I) -> true ; fail ), I=R -> true
%         ; throw(could_not_get(N, R))
%         ),
%         fail
%     ; true
%     ).

% % Test 2: check we obtain all values
% :- use_module(library(aggregates), [findall/3]).
% :- use_module(library(sort), [sort/2]).
% :- use_module(library(lists), [length/2]).
% :- export(test2/0).
% test2 :-
%     ( between(1, 100, N),
%         findall(I, between_rnd(hash, 0, N, I), Is),
%         sort(Is, Is2),
%         length(Is2, Len),
%         ( Len =:= N+1 -> true
%         ; throw(missing(Is, N, Len))
%         ),
%         fail
%     ; true
%     ).

% ---------------------------------------------------------------------------
% TODO: move somewhere else?

range(Min, Max, Xs) :- Min > Max, !, Xs = [].
range(Min, Max, [Min|Xs]) :-
    Min1 is Min + 1,
    range(Min1, Max, Xs).

% ---------------------------------------------------------------------------
%! # Randomized clause access

% TODO: add space for weights to support adaptive?
% TODO: engine-level support?
% TODO: using 'refs' breaks logical-view semantics! wrong if refs change (e.g., during retract, etc.)

% % [Chains as data predicates]
% TODO: reusable for caching in gen_chain/2, but it must be indexable by call pattern (trie-like? like tabling?)
% TODO: caching with data predicates require invalidations
%
% :- use_package(datafacts).
% 
% :- data chain/3.
% :- data cnt/1.
% 
% :- use_module(library(dynamic/dynamic_rt), ['$clause'/3]).
% 
% cnt_reset :-
%     retractall_fact(cnt(_)),
%     assertz_fact(cnt(0)).
% 
% cnt_inc :-
%     retract_fact(cnt(C0)),
%     C1 is C0 + 1,
%     assertz_fact(cnt(C1)).
% 
% add_chain('$ref'(Ptr, Rank)) :-
%     cnt(Cnt),
%     assertz_fact(chain(Cnt, Ptr, Rank)),
%     cnt_inc.
% 
% gen_chain(Head, Cnt) :-
%     retractall_fact(chain(_,_,_)),
%     cnt_reset,
%     ( '$clause'(Head, _, Ref), % NOTE: use indexing to reduce total count
%         add_chain(Ref),
%         fail
%     ; true
%     ),
%     cnt(Cnt).
% 
% :- export(clause_rnd/3).
% :- meta_predicate clause_rnd(?,fact,?).
% :- pred clause_rnd(Strategy, Head, Body) : rndstg(Strategy)
%    # "Randomized version of @pred{clause/3} using @var{Strategy}
%      for clause selection".
% 
% clause_rnd(Strategy, Head, Body) :-
%     % TODO: abort if Head is not compiled as interpreted
%     gen_chain(Head, Cnt),
%     Cnt1 is Cnt - 1,
%     between_rnd(Strategy, 0, Cnt1, Id),
%     current_fact(chain(Id, Ptr, Rank)),
%     '$clause'(Head, Body, '$ref'(Ptr, Rank)).

% [Findall-based chains: reentrant]

:- use_module(library(aggregates), [findall/3]).
:- use_module(library(dynamic/dynamic_rt), ['$clause'/3]).

:- export(clause_rnd/2).
:- meta_predicate clause_rnd(fact,?).
:- pred clause_rnd(Head, Body) : rndstg(Strategy)
   # "Randomized version of @pred{clause/3}".

clause_rnd(Head, Body) :-
    % TODO: abort if Head is not compiled as interpreted
    findall(Ref, '$clause'(Head, _, Ref), Refs),
    member_rand(Ref, Refs),
    '$clause'(Head, Body, Ref).
