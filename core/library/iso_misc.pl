:- module(iso_misc, [
    once/1, forall/2, call_det/2,
    compound/1,
    sub_atom/5
], [assertions, isomodes]).

:- doc(title, "Miscellaneous ISO Prolog predicates").

:- doc(author, "Daniel Cabeza").
:- doc(author, "Jose F. Morales").

:- doc(module, "This module implements some miscellaneous ISO
   Prolog predicates.").

:- use_module(engine(hiord_rt), [call/1]).
:- use_module(library(between)).

% ---------------------------------------------------------------------------

% TODO: expand this control structure (see hiord_inline)
:- meta_predicate(once(goal)).
:- doc(once(G),"Finds the first solution of goal @var{G} (if any).
   @pred{once/1} behaves as @pred{call/1}, except that no further
   solutions are explored on backtracking.").
:- pred once(+cgoal) + iso.

once(G) :- call(G), !.

% TODO: expand this control structure (see hiord_inline)
:- meta_predicate forall(goal,goal).
:- doc(forall(Generate,Test), "@pred{Test} succeeds for all solutions
   to @pred{Generate}").

:- pred forall(+cgoal, +cgoal). % (not iso)
forall(Generate, Test) :-
    \+ (Generate, \+ Test).

% TODO: expand this control structure (see hiord_inline)
:- meta_predicate call_det(goal,?).
:- doc(call_det(G,Det), "Call goal @var{G} and unify @var{Det} with
   @tt{true} if no additional choice-points has been created, or
   @tt{false} otherwise"). % TODO: compatible with gprolog, document?

:- pred call_det(+cgoal, ?atm). % (not iso)
call_det(G, Det) :-
    '$metachoice'(C0),
    call(G),
    '$metachoice'(C1),
    ( C1 == C0 -> Det = true
    ; Det = false
    ).

% ---------------------------------------------------------------------------

% TODO: implement as a builtin
:- doc(compound(T),"@var{T} is currently instantiated to a compound
    term.").

:- pred compound(?term) => struct + iso.

%:- trust success compound(A) => struct(A). % no way to be detected at CT

compound(T) :-
    nonvar(T),
    functor(T, _, A), A > 0.

% ---------------------------------------------------------------------------

:- doc(sub_atom(Atom, Before, Length, After, Sub_atom), "Is true
   iff atom @var{Atom} can be broken into three pieces, @var{AtomL},
   @var{Sub_atom} and @var{AtomR} such that @var{Before} is the number
   of characters of the name of @var{AtomL}, @var{Length} is the
   number of characters of the name of @var{Sub_atom} and @var{After}
   is the number of characters of the name of @var{AtomR}").

:- pred sub_atom(+atm, ?int, ?int, ?int, ?atm) + iso.

sub_atom(Atom, Before, Length, After, Sub_atom) :-
    % ISO argument checking (ISOcore#8.16.2.3)
    ( var(Atom) -> throw(error(instantiation_error, sub_atom/5-1))
    ; \+ atom(Atom) -> throw(error(type_error(atom, Atom), sub_atom/5-1))
    ; true
    ),
    subatom_check_index(Before, sub_atom/5-2),
    subatom_check_index(Length, sub_atom/5-3),
    subatom_check_index(After, sub_atom/5-4),
    ( nonvar(Sub_atom), \+ atom(Sub_atom) ->
        throw(error(type_error(atom, Sub_atom), sub_atom/5-5))
    ; true
    ),
    ( var(Sub_atom) -> true
    ; atom_length(Sub_atom, SL), Length = SL
    ),
    atom_length(Atom, N),
    subatom_split(Before, Length, After, N),
    sub_atom(Atom, Before, Length, Sub_atom).

% Before+Length+After = N, by increasing Before, then Length.  Only
% enumerates the values that cannot be computed from the known ones.
subatom_split(Before, Length, After, N) :- integer(Before), !,
    R is N-Before,
    subatom_split2(Length, After, R).
subatom_split(Before, Length, After, N) :- integer(Length), !,
    R is N-Length,
    subatom_split2(Before, After, R).
subatom_split(Before, Length, After, N) :- integer(After), !,
    R is N-After,
    subatom_split2(Before, Length, R).
subatom_split(Before, Length, After, N) :-
    between(0, N, Before),
    R is N-Before,
    subatom_split2(Length, After, R).

% X+Y = N, by increasing X
subatom_split2(X, Y, N) :- integer(X), !, Y is N-X, Y >= 0.
subatom_split2(X, Y, N) :- integer(Y), !, X is N-Y, X >= 0.
subatom_split2(X, Y, N) :- between(0, N, X), Y is N-X.

% An index argument (Before/Length/After) of sub_atom/5 must be a
% non-negative integer when instantiated (ISOcore#8.16.2.3).
subatom_check_index(X, Loc) :-
    ( var(X) -> true
    ; \+ integer(X) -> throw(error(type_error(integer, X), Loc))
    ; X < 0 -> throw(error(domain_error(not_less_than_zero, X), Loc))
    ; true
    ).

% ---------------------------------------------------------------------------

:- if(defined(optim_comp)).
% TODO: defined in term_basic.pl 
:- else.
:- export(unify_with_occurs_check/2).
:- doc(unify_with_occurs_check(X, Y), "Attempts to compute and
   apply a most general unifier of the two terms @var{X} and @var{Y}.
   Is true iff @var{X} and @var{Y} are unifiable.").
:- pred unify_with_occurs_check(?term, ?term) + iso.
:- impl_defined([unify_with_occurs_check/2]). % term_support.c
:- endif.

% NOTE: This version is faster than the Prolog version (and probably
% slower than a native implementation)
% unify_with_occurs_check(X, X) :- \+ cyclic_term(X).

% NOTE: prolog version
%
%% unify_with_occurs_check(X,Y) :- var(X), !, uwoc_var(Y, X).
%% unify_with_occurs_check(X,Y) :- atomic(X), !, X=Y.
%% unify_with_occurs_check(X,Y) :- uwoc_struct(Y, X).
%% 
%% uwoc_var(V1, V) :- var(V1), !, V1 = V.
%% uwoc_var(A, V) :- atomic(A), !, A = V.
%% uwoc_var(S, V) :- nooccurs(S, V), S = V.
%% 
%% uwoc_struct(V, S) :- var(V), !, nooccurs(S, V), S = V.
%% uwoc_struct(A,_S) :- atomic(A), !, fail.
%% uwoc_struct(S1, S2) :-
%%         functor(S1, F, A),
%%         functor(S2, F, A),
%%         uwoc_args(A, S1, S2).
%% 
%% uwoc_args(0, _, _) :- !.
%% uwoc_args(A, S1, S2) :-
%%         arg(A, S1, S1a),
%%         arg(A, S2, S2a),
%%         unify_with_occurs_check(S1a,S2a),
%%         A1 is A-1,
%%         uwoc_args(A1, S1, S2).
%% 
%% nooccurs(S, V) :-
%%         functor(S, _, A),
%%         noocurrs_args(A, S, V).
%% 
%% noocurrs_args(0, _, _) :- !.
%% noocurrs_args(A, S, V) :-
%%         arg(A, S, Sa),
%%         noocurrs_(Sa, V),
%%         A1 is A-1,
%%         noocurrs_args(A1, S, V).
%% 
%% noocurrs_(V1, V) :- var(V1), !, V1 \== V.
%% noocurrs_(A, _V) :- atomic(A), !.
%% noocurrs_(S, V) :-
%%         functor(S, _, A),
%%         noocurrs_args(A, S, V).
