:- module(pmrule_tr, [], [datafacts]).

%! \title Pattern-matching rules (translation module)
%  \author Jose F. Morales
%
%  \module Translation module for the \lib{pmrule} package.

%! \bug check that compile_match/5 is correct and efficient
%  \bug add documentation, measure performance (it should be fast)
%  \bug use in regtype instantiation checks
%  \bug make priority of "=>" operator compatible with assertions (change assertions?)

:- use_module(library(lists), [append/3]).
:- use_module(library(aggregates), [findall/3]).
:- use_module(library(dict)).
:- use_module(engine(basic_props), [callable/1]).

:- include(library(pmrule/ops)).

:- compilation_fact(use_no_matching_head).
:- compilation_fact(optimize_match).

:- data pmrule_add_no_match/3.
:- data pmrule_nocommit/3. % N/A has a ?=> rule or an ordinary clause

:- export(sent/3).
% sent(0, _, Mod) :- !, % no need for initialization
sent(end_of_file, Cs, Mod) :- !,
    emit_pmrule_no_match(Mod, Cs, [end_of_file]),
    cleanup_db(Mod).
sent((?- _), _, _) :- !, fail.
sent((:- _), _, _) :- !, fail.
sent((PG ?=> Body), Cs, Mod) :- nonvar(PG), PG = (Pattern, Guard), nonvar(Pattern), !,
    emit_pmrule(Pattern, Guard, nocut, Body, Cs, Mod).
sent((PG => Body), Cs, Mod) :- nonvar(PG), PG = (Pattern, Guard), nonvar(Pattern), !,
    emit_pmrule(Pattern, Guard, cut, Body, Cs, Mod).
sent((Pattern ?=> Body), Cs, Mod) :- nonvar(Pattern), !,
    emit_pmrule(Pattern, true, nocut, Body, Cs, Mod).
sent((Pattern => Body), Cs, Mod) :- nonvar(Pattern), !,
    emit_pmrule(Pattern, true, cut, Body, Cs, Mod).
sent(Cl, _, Mod) :- % an ordinary clause: noted, and left as it is
    clause_pred(Cl, N, A),
    mark_nocommit(N, A, Mod),
    fail.

% The predicate N/A of an ordinary clause (A counts the value of a
% functional head, Head := Value)
clause_pred(Cl, N, A) :-
    ( nonvar(Cl), Cl = (H :- _) -> true ; H = Cl ),
    ( nonvar(H), H = ':='(F, _) -> Inc = 1 ; F = H, Inc = 0 ),
    callable(F),
    functor(F, N, A0),
    A is A0 + Inc.

emit_pmrule(Pattern0, Guard, Cut, Body, Cs, Mod) :-
    ( Pattern0 = ':='(Pattern, Ret) -> % allow fsyntax notation (requires fsyntax package)
        functor(Pattern, N, A0), A is A0 + 1,
        Head2 = ':='(Head,Ret)
    ; Pattern = Pattern0,
      functor(Pattern, N, A),
      Head2 = Head
    ),
    mark_pmrule(N, A, Mod),
    ( Cut = nocut -> mark_nocommit(N, A, Mod) ; true ),
    emit_pmrule_(Pattern, Guard, Cut, Body, Head, Body2),
    Cs = [(Head2 :- Body2)].

emit_pmrule_(Pattern, Guard, Cut, Body, Head, Body2) :-
    ( Guard == true -> GBody = CBody
    ; GBody = (Guard, CBody)
    ),
    ( Cut = cut -> CBody = (!, Body)
    ; CBody = Body
    ),
    compile_match(Pattern, Head, Match),
    ( Match == true -> Body2 = GBody
    ; Body2 = (Match, GBody)
    ).

cleanup_db(Mod) :-
    retractall_fact(pmrule_add_no_match(_,_,Mod)),
    retractall_fact(pmrule_nocommit(_,_,Mod)).

% Annotate that this predicate requires a no_match rule
mark_pmrule(N, A, Mod) :-
    ( pmrule_add_no_match(N, A, Mod) -> true
    ; assertz_fact(pmrule_add_no_match(N, A, Mod))
    ).

mark_nocommit(N, A, Mod) :-
    ( pmrule_nocommit(N, A, Mod) -> true
    ; assertz_fact(pmrule_nocommit(N, A, Mod))
    ).

% Emit final clauses that emit errors: a call to which no rule applies
% raises an error if every clause of the predicate is a => rule, and
% fails otherwise (a ?=> rule or an ordinary clause does not commit, so
% the error clause would be reached by backtracking after its solutions)
emit_pmrule_no_match(Mod, Cs, Cs0) :-
    findall(C, no_match_cl(Mod, C), Cs1),
    append(Cs1, Cs0, Cs).

:- if(defined(optimize_match)).
:- else.
no_match_cl(_Mod, C) :- % (hack to include dependency)
    C = (:- use_module(library(terms_check), [subsumes_term/2])).
:- endif.
:- if(defined(use_no_matching_head)).
no_match_cl(Mod, C) :-
    pmrule_add_no_match(N, A, Mod),
    \+ pmrule_nocommit(N, A, Mod),
    functor(Head, N, A),
    ( C = (:- discontiguous(N/A))
    ; C = (Head :- throw(error(no_matching_head, N/A)))
    ).
:- else.
no_match_cl(_Mod, _C) :- fail.
:- endif.

% compile_match(Pattern, Head, Match):
%   Unfold and specialize in Match the following goal:
%     subsumes_term(Pattern, Head), Pattern = Head
%   assuming that all variables in Pattern are fresh.
%
%   The algorithm is similar to the head unification flattening
%   algorithm (e.g., head(f(f(Y))) ==> head(X) :- X=f(T),T=f(Y)) with
%   following differences:
%     - Insert nonvar/1 checks before each <var>=<term> unification
%     - When a pattern-side variables is used twice, use ==/2 instead
%       of =/2. Since pattern variables are fresh, there is no need to
%       use the general subsumes_term/2 predicate here.

:- if(defined(optimize_match)).

:- export(compile_match/3).
compile_match(Pattern, Head, Match) :-
    compile_match__(Pattern, _Seen, Head, Eq, []),
    list_to_conj(Eq, Match).

compile_match_(X, Seen, Y, Eq, Eq0) :- var(X), !,
    dic_lookup(Seen, X, yes, Occ),
    ( Occ = new -> X = Y, Eq = Eq0
    ; Eq = [X==Y|Eq0]
    ).
compile_match_(X, Seen, V, Eq, Eq0) :-
    Eq = [nonvar(V), V=Y|Eq1],
    compile_match__(X, Seen, Y, Eq1, Eq0).

compile_match__(X, Seen, Y, Eq, Eq0) :-
    functor(X,F,Ar),
    functor(Y,F,Ar),
    compile_match_args(1, Ar, X, Seen, Y, Eq, Eq0).

compile_match_args(I, Ar, _X, _Seen, _Y, Eq, Eq0) :- I > Ar, !,
    Eq = Eq0.
compile_match_args(I, Ar, X, Seen, Y, Eq, Eq0) :-
    arg(I, X, Xi),
    arg(I, Y, Yi),
    compile_match_(Xi, Seen, Yi, Eq, Eq1),
    I1 is I + 1,
    compile_match_args(I1, Ar, X, Seen, Y, Eq1, Eq0).

% List to conjunction
list_to_conj([], A) :- !, A = true.
list_to_conj([A], A) :- !.
list_to_conj([A|As], (A,Bs)) :-
    list_to_conj(As, Bs).

:- else. /* not optimized */

compile_match(Pattern, Head, Match) :-
    functor(Pattern, N, A),
    functor(Head, N, A),
    Match = (subsumes_term(Pattern, Head), Pattern = Head).

:- endif.
