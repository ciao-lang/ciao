% (included file)
% requires:
%   goal_trans/3
%   clause_translations/3
%   goal_trans_changed/1 (called when the goal translations of a module
%     change)

% Good priority for a translation
% TODO: allow symbolic priorities?
%check_priority(default_priority) :- !.
check_priority(Prior) :- number(Prior), !.

:- use_module(library(aggregates), [findall/3]).

% ---------------------------------------------------------------------------

% (Tr for goal translations, called directly)
meta_spec_goal_trans(M, S, Tr) :-
    term_to_meta(T/A, S),
    atom(T),
    functor(Tr, T, A),
    ( A = 3 -> arg(3, Tr, M) ; A = 2 ).

% (Tr for do_translation/4)
meta_spec_trans(M, S, Tr) :-
    term_to_meta(T/A, S),
    atom(T),
    create_trans(A, T, M, Tr).

create_trans(2, T,_M, T).
create_trans(3, T, M, Tr) :-
    functor(Tr, T, 1),
    arg(1, Tr, M).
create_trans(4, T, M, Tr) :-
    functor(Tr, T, 2),
    arg(1, Tr, M).

% ---------------------------------------------------------------------------

% (exported)
:- meta_predicate add_goal_trans(+, spec, +).
add_goal_trans(M, S, Prior) :-
    check_priority(Prior),
    meta_spec_goal_trans(M, S, Tr),
    findall(K-V, goal_trans(M, V, K), KVs0),
    retractall_fact(goal_trans(M,_,_)),
    pqueue_insert(KVs0, Prior, Tr, KVs),
    add_all_goal_trans(KVs, M),
    goal_trans_changed(M).
 
% (exported)
del_goal_trans(M) :-
    retractall_fact(goal_trans(M,_,_)),
    goal_trans_changed(M).

add_all_goal_trans([], _).
add_all_goal_trans([Prior-Tr|KVs], M) :-
    assertz_fact(goal_trans(M, Tr, Prior)),
    add_all_goal_trans(KVs, M).

% ---------------------------------------------------------------------------

% (exported)
:- meta_predicate add_clause_trans(+, spec, +).
add_clause_trans(M, S, Prior) :-
    check_priority(Prior),
    ( Prior > 100000 -> Phase = after_mexp ; Phase = before_mexp ),
    meta_spec_trans(M, S, Tr),
    ( retract_fact(clause_translations(M,Phase,Ts0)) -> true ; Ts0 = [] ),
    pqueue_insert(Ts0, Prior, Tr, Ts),
    asserta_fact(clause_translations(M,Phase,Ts)).

% (exported)
del_clause_trans(M) :-
    retractall_fact(clause_translations(M,_,_)).

% ---------------------------------------------------------------------------
% Priority queues (for storing transformations in order)

% TODO: move to sort? or define other adt?
:- use_module(library(sort), [keysort/2]).

% (exported)
% Insert in order
pqueue_insert(A, K, V, B) :-
    % TODO: allow symbolic priorities?
%       ( K0 = default_priority -> K = 500 ; K = K0 ),
%       display(user_error, pi0(A, K, V)), nl(user_error),
    pqueue_insert0(A, K, V, B).
%       display(user_error, pi1(B)), nl(user_error).
    
pqueue_insert0([], K, V, KVs) :- !, KVs = [K-V].
pqueue_insert0(KVs0, K, V, KVs) :-
    KVs0 = [KV0|KVs1], KV0 = K0-_,
    ( K < K0 ->
        KVs = [K-V|KVs0]
    ; KVs = [KV0|RestKVs],
      pqueue_insert0(KVs1, K, V, RestKVs)
    ).

% (exported)
% Obtain all the values of the priority queue
pqueue_values([], []).
pqueue_values([_-V|Xs], [V|Vs]) :-
    pqueue_values(Xs, Vs).


