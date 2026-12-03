:- include(library(clpqr/clpqr_ops)).

:- set_prolog_flag(multi_arity_warnings, off).

clpqr_meta(A) :- var(A), !, fail.
clpqr_meta((A,B)) :- !, clpqr_meta(A), clpqr_meta(B).
clpqr_meta((A;B)) :- !, ( clpqr_meta(A) ; clpqr_meta(B) ).
clpqr_meta([]) :- !.
clpqr_meta(X) :- X = [_|_], !, clpqr_meta_list(X).
clpqr_meta(A) :-
    translate_meta_clp(A).

% (just for backwards compatibility)
clpqr_meta_list([]) :- !.
clpqr_meta_list([A|As]) :- !,
    clpqr_meta(A),
    clpqr_meta_list(As).

translate_meta_clp(A.=.B) :- !,
    translate_meta_clp_aux(.=.,  A-B).
translate_meta_clp(A.<>.B) :- !,
    translate_meta_clp_aux(.<>., A-B).
translate_meta_clp(A.<.B) :- !,
    translate_meta_clp_aux(.<.,  A-B).
translate_meta_clp(A.=<.B) :- !,
    translate_meta_clp_aux(.=<., A-B).
translate_meta_clp(A.>.B) :- !,
    translate_meta_clp_aux(.<.,  B-A).
translate_meta_clp(A.>=.B) :- !,
    translate_meta_clp_aux(.=<., B-A).

:- pred '.=.'(A, B) # "Constraint @var{A} @tt{.=.} @var{B}, with @var{A}
   and @var{B} interpreted at run time. Literal calls are compiled by the
   package; this predicate serves calls through @pred{call/1} and
   meta-interpreters.".
A .=. B :- translate_meta_clp(A .=. B).
:- pred '.<>.'(A, B) # "As @pred{'.=.'/2}, for @var{A} @tt{.<>.} @var{B}.".
A .<>. B :- translate_meta_clp(A .<>. B).
:- pred '.<.'(A, B) # "As @pred{'.=.'/2}, for @var{A} @tt{.<.} @var{B}.".
A .<. B :- translate_meta_clp(A .<. B).
:- pred '.=<.'(A, B) # "As @pred{'.=.'/2}, for @var{A} @tt{.=<.} @var{B}.".
A .=<. B :- translate_meta_clp(A .=<. B).
:- pred '.>.'(A, B) # "As @pred{'.=.'/2}, for @var{A} @tt{.>.} @var{B}.".
A .>. B :- translate_meta_clp(A .>. B).
:- pred '.>=.'(A, B) # "As @pred{'.=.'/2}, for @var{A} @tt{.>=.} @var{B}.".
A .>=. B :- translate_meta_clp(A .>=. B).

translate_meta_clp_aux(Type, Diff) :-
    normalize(Diff, K, I, H),
    translate_meta_clp_aux_aux(Type, K, I, H).

translate_meta_clp_aux_aux(.<>., K, I, H) :- var_with_def(_, nz, K, I, H).
translate_meta_clp_aux_aux(.=. , _, I, H) :- solve_lin(H, I).
translate_meta_clp_aux_aux( .<., _, I, H) :- solve_ineq_lt(H, I).
translate_meta_clp_aux_aux(.=<., _, I, H) :- solve_ineq_le(H, I).


/*
clpqr_entailed(+B)    : succeeds if the store implies B

 We want to check if the store A entails the list (conjunction) of constraints
 B=[b_1,...,b_m]

   - checking "(A ==> B) <==> true" can be done by checking that
     "~(A ==> B) <==> false"

   - ~(A ==> B) = (A /\ ~B) = (A /\ ~b_1) \/  ... \/ (A /\ ~b_m)

   - in order to conclude that "~(A ==> B)" is false, it's enough to check that
     A/\~b_i is false for i=1..m
*/


:- pred clpqr_entailed(B) # "The store entails the constraints @var{B}:
   one, a conjunction or a list of them, with the dot operators or the
   ISO ones (see @pred{clpqr_braces/1}).".
clpqr_entailed(B) :-
    entailed_list(B, L),
    all_neg_fail(L).

:- pred entailed_list(B, L) # "@var{L} is the list of the constraints
   @var{B}, with the dot operators.".
entailed_list(B, _) :- var(B), !, fail.
entailed_list([], L) :- !, L = [].
entailed_list([C|Cs], L) :- !,
    entailed_list(C, L0),
    entailed_list(Cs, L1),
    append(L0, L1, L).
entailed_list((C1, C2), L) :- !,
    entailed_list(C1, L0),
    entailed_list(C2, L1),
    append(L0, L1, L).
entailed_list(C, [D]) :-
    iso_dot(C, D).

:- pred clpqr_braces(C) # "Posts the constraints @var{C}, a conjunction
   of comparisons written with the ISO operators (@tt{=:=} or @tt{=},
   @tt{=\\=}, @tt{<}, @tt{=<}, @tt{>}, @tt{>=}) or with the dot ones.".
clpqr_braces(C) :-
    check_conj(C),
    iso_dot(C, D),
    clpqr_meta(D).

:- pred check_conj(C) # "@var{C} is a constraint or a conjunction of
   them, as in @pred{clpqr_braces/1}. Raises an error otherwise: other
   goals would fail, or be taken as entailed.".
check_conj(C) :- var(C), !,
    throw(error(instantiation_error, 'clpq/clpr')).
check_conj((A, B)) :- !, check_conj(A), check_conj(B).
check_conj(C) :- iso_dot(C, D), neg_c(D, _), !.
check_conj(C) :-
    throw(error(type_error(constraint, C), 'clpq/clpr')).

:- pred check_conjs(C) # "As @pred{check_conj/1}, for @var{C} or the
   elements of the list @var{C}.".
check_conjs(C) :- nonvar(C), C = [], !.
check_conjs(C) :- nonvar(C), C = [C1|Cs], !,
    check_conj(C1),
    check_conjs(Cs).
check_conjs(C) :- check_conj(C).

:- pred iso_dot(C, D) # "@var{D} is @var{C} with its ISO comparison
   operators replaced by the dot ones.".
iso_dot(C, D) :- var(C), !, D = C.
iso_dot((A, B), (A1, B1)) :- !, iso_dot(A, A1), iso_dot(B, B1).
iso_dot(A =:= B, A .=. B) :- !.
iso_dot(A = B, A .=. B) :- !.
iso_dot(A =\= B, A .<>. B) :- !.
iso_dot(A < B, A .<. B) :- !.
iso_dot(A =< B, A .=<. B) :- !.
iso_dot(A > B, A .>. B) :- !.
iso_dot(A >= B, A .>=. B) :- !.
iso_dot(C, C).

all_neg_fail([]).
all_neg_fail([C|_Cs]) :-
    neg_c(C,Neg_C),
    clpqr_meta([Neg_C]),
    !,
    fail.
all_neg_fail([_C|Cs]) :-
    all_neg_fail(Cs).

neg_c(A .>.  B,  A .=<. B).
neg_c(A .<.  B,  A .>=. B).
neg_c(A .=.  B,  A .<>. B).
neg_c(A .<>. B,  A .=.  B).
neg_c(A .>=. B,  A .<.  B).
neg_c(A .=<. B,  A .>.  B).

