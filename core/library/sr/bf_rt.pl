% TODO:
%  - define bf_rt as a module and add meta declaration for '$bf' and '$expand_resolvent'
%  - merge with af_rt.pl

% TODO: HERE!! do a version with a hand-made findall/3... collects all in a list
% TODO: customize; steps in dfs; % TODO: add A* heuristics, etc.? 
% TODO: should u/3 should be local for each search state or independent?

%:- compilation_fact(orig).
%:- compilation_fact(data).
:- compilation_fact(mixed).

:- if(defined(orig)).

:- use_module(library(aggregates), [findall/4]).

'$sr_call'(bf, P) :- '$bf'([u([P],P)|L],L,P).

'$bf'(X, Y, _):- X == Y, !, fail. % No (more) solutions.
'$bf'([u([], Goal)|_], _, Goal).
'$bf'([u(Resolvent, U_Goal)|Us], Urest, Goal):-
    '$expand_resolvent'(Resolvent, U_Goal, Urest, NewUrest),
    '$bf'(Us, NewUrest, Goal).

'$expand_resolvent'([], _, X, X).
'$expand_resolvent'([A|Rest], Goal, Us, Us_):-
    ( '$bfpred'(A) ->
        aggregates:findall(u(Body,Goal), '$bfcl'(A, Body, Rest), Us, Us_)
    ; aggregates:findall(u(Rest,Goal), A, Us, Us_)
    ).
:- elif(defined(data)).
:- use_package(datafacts).
:- use_package(hiord).
:- data u/2.

'$sr_call'(bf, P) :-
    retractall_fact(u(_,_)),
    assertz_fact(u([P],P)),
    '$bf'(P).

'$bf'(Goal) :-
    retract_fact(u(Resolvent, U_Goal)), !,
    ( Resolvent = [],
      Goal = U_Goal
    ; '$expand_resolvent'(Resolvent, U_Goal),
      '$bf'(Goal)
    ).

'$expand_resolvent'([], _).
'$expand_resolvent'([A|Rest], Goal):-
    ( '$bfpred'(A) ->
        ( '$bfcl'(A, Body, Rest),
          assertz_fact(u(Body,Goal)),
          fail
        ; true
        )
    ; ( call(A),
        assertz_fact(u(Rest,Goal)),
        fail
      ; true
      )
    ).
:- elif(defined(mixed)).

% Depth before switch to bfs
% TODO: some heuristic, depends on problem!
ldepth(1, df).
% ldepth(1, id).
% ldepth(3, id).
% ldepth(6, df).
% ldepth(1000, id).
% ldepth(1000, df).

:- use_package(datafacts).
:- use_package(hiord).

:- use_module(library(between)).

:- data u/3. % TODO: add number/id to resolvent? 

% TODO: commit as 'mf' (mixed bfs dfs id random)

% [RANDOM]
% TODO: two-list data for amortized O(1) priority queue? buckets?
%   or a linked list with clause Ref
% TODO: use clause Ref if I need clause ids (compute them on the fly like a cache)
% TODO: for random search: for infinite search spaces you cannot do exhaustive: you can do random until some depth and park resolvents; or do iterative deepening (reconstruct resolvents)
%   - ldepth: allow id_then_bf, df_then_id_then_bf, df_then_fail... and bf is just parking the resolvent; allow parking with randomized priority?

'$sr_call'(bf, P) :-
    retractall_fact(u(_,_,_)),
    assertz_fact(u([P],P,0)),
    '$bf'(P).

'$bf'(Goal) :-
    retract_fact(u(Resolvent, U_Goal, Depth)), !,
    '$expand_resolvent'(Resolvent, U_Goal, Depth, Goal).

'$expand_resolvent'(Resolvent, Goal, Depth, Goal0) :-
    ldepth(L, Sr),
    er(Sr, L, Resolvent, Goal, Depth, Goal0).
'$expand_resolvent'(_, _, _, Goal0) :-
    % continue expanding resolvents
    '$bf'(Goal0).

er(id, L, Resolvent, Goal, Depth, Goal0) :- !,
    % id, switch to bfs if depthlim is reached
    between(1, L, CurrL),
    DepthLim is Depth + CurrL,
    call_depth_cc(Resolvent, Depth, DepthLim, Depth1, Body),
    ( Body = [] ->
        Depth1 >= DepthLim, % only if solution at depth limit
        Goal = Goal0
    ; CurrL = L, % switch to bfs only on last iteration level
      assertz_fact(u(Body,Goal,Depth1)), % postpone and fail
      fail
    ).
er(df, L, Resolvent, Goal, Depth, Goal0) :- !,
    % df, switch to bfs if depthlim is reached
    DepthLim is Depth + L,
    call_depth_cc(Resolvent, Depth, DepthLim, Depth1, Body),
    ( Body = [] ->
%        display(got_sol_at_depth(Depth, Depth1)), nl,
        Goal = Goal0
    ; assertz_fact(u(Body,Goal,Depth1)), % postpone and fail % TODO: rename as enqueue_resolvent?
      fail
    ).

:- use_module(library(streams)).

% call that residuates when we reach a depth limit (otherwise continue with same resolvent)
% TODO: combine with compiled iterative deepening and/or async package
call_depth_cc([], Depth, _DepthLim, Depth, []).
call_depth_cc([A|Rest], Depth, DepthLim, DepthR, Body) :-
    Depth1 is Depth + 1, % TODO: idea: instead of advancing 1, get it from A?
    ( '$bfpred'(A), use_rnd(RndStg) ->
        clause_rnd(RndStg, '$bfcl'(A, Body0, Rest), _)
    ; '$bfpred'(A) ->
        '$bfcl'(A, Body0, Rest)
    ; cc_pred(A)  ->
        cc_call(A, Body0, Rest) % TODO: useful to avoid repetitions and/or limit the number of solutions
%        ( A = ACurr, Body0 = Rest % TODO: parameter: get N random solutions? or use DepthLim 
%        ; Body0 = [ANext|Rest]
%        )
    ; call(A), Body0 = Rest
    ),
    ( Depth1 >= DepthLim -> % limit for dfs or found some solution
        Body = Body0, DepthR = Depth1
    ; call_depth_cc(Body0, Depth1, DepthLim, DepthR, Body)
    ).

%use_rnd(rand).
%use_rnd(affine).
%use_rnd(hash).
use_rnd(_) :- fail.
clause_rnd(_,_,_) :- fail.

:- discontiguous(cc_pred/1).
:- discontiguous(cc_call/3).

% TODO: this is async/fiber package!
cc_pred(choice(_,_,_)).
cc_call(choice(A,_,X), R, R) :- X = A.
cc_call(choice(_,B,X), R, R) :- X = B.

% (consume one resolution step)
cc_pred(ryield).
cc_call(ryield, R, R).

% :- use_module(library(random)).
% :- use_module(library(between)).
% 
% % TODO: problem: random shuffle of a integer interval
% %  - solutions: random, no memory, may repeat (needs limit, not complete)
% %  - affine permutations (only a few permutations) (N⋅φ(N), with φ the Euler's totient function)
% 
% % Clause selection:
% %
% % - Deterministic order:
% %     pros: simple
% %     cons: worst-case pathological behaviour
% % - Pure random:
% %     pros: cheap, no memory, good for monte carlo / stochastic sampling
% %     cons: no coverage guarantee, can miss branches forever, bad for systematic search
% % - Fisher-Yates shuffle: 
% %     for each node, shuffle children once, explore in that order
% %     pros: no repetition, uniform over all permutations, simple, works fine with DFS, BFS, IDDFS
% 

:- endif.
