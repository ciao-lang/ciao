:- use_module(engine(hiord_rt), ['$meta_call'/1]).

:- use_package(dcg).

:- if(defined(clpqr__use_multi_attributes)).


:- use_package(attr).

attr_unify_hook(Attr1, Other):-
    (
        nonvar(Other) ->
        verify_attribute(Attr1, Other)
    ;
        get_attr_local(Other, Attr2) ->
        combine_attributes(Attr1, Attr2)
    ;
        put_attr_local(Other, Attr1)
    ).

attribute_goals(_) --> [].

dump_constraints(Term, Copy) --> 
    {clpqr_dump_constraints(Term, Copy, Constraints)}, 
    insert(Constraints).

insert([H|T]) --> [H], insert(T).
insert([]) --> [].


% (each solver has its own attribute, they can be together)
mixed_error(_, _) :- fail.

:- else. % if(defined(clpqr__use_multi_attributes)).


:- multifile 
    verify_attribute/2,
    combine_attributes/2.

% The engine keeps one attribute per variable, for all solvers, and runs
% these hooks for every attribute. Those of CLP(Q) and CLP(R) have
% different names (see expand_q and expand_r), so each solver only acts
% on its own.

:- pred mixed_error(V1, M2) # "Raises the error of unifying a variable
   of this solver, @var{V1}, and one of the other, with attribute
   @var{M2}. Its culprit is, on a copy, the unification (the variable
   of CLP(Q) first) followed by the constraints of both variables, if
   any.".
mixed_error(V1, M2) :-
    ( arg(1, M2, V), var(V) -> V2 = V ; true ), % (not in float_val/1)
    mixed_unification(V1, V2, E),
    ( dump_constraints(E, E1, Cs) -> true ; E1 = (_ = _), Cs = [] ),
    conj_list(Cs, E1, U),
    throw(error(permission_error(unify, 'variables of CLP(Q) and CLP(R)', U),
                'clpq/clpr')).

:- pred conj_list(Gs, G, Conj) # "@var{Conj} is the conjunction of
   @var{G} and the goals of the list @var{Gs}.".
conj_list([], G, G).
conj_list([G1|Gs], G, (G, Conj)) :-
    conj_list(Gs, G1, Conj).

:- multifile dump_constraints/3. % Hook in the toplevel

:- use_module(library(attrdump), [copy_extract_attr_nc/3, reinstall_attributes/1]).
:- use_module(library(lists), [append/3]).
:- use_module(library(sort), [keysort/2]).
:- use_module(library(terms_vars), [term_variables/2]).

% clpqr_dump_constraints/3 gives the attributes of other solvers
% (e.g., those of CLP(FD), which uses library(attr)) as raw
% attach_attribute/2 goals on the copy. We put them back on the copy
% and give them instead as the goals of those solvers: by their
% dump_constraints/3 hooks (e.g., CLP(R) for CLP(Q)), or else by their
% attribute_goals//1 (e.g., CLP(FD)), as the toplevel does when CLP(Q/R)
% is not loaded (see answer_constraints/3 in
% library(toplevel/prettysols)). With no constraints of its own, this
% hook fails and leaves Term to them.
% Term is acyclic (clpqr_dump_constraints/3 needs it).
dump_constraints(Term, Copy, Constraints):-
    clpqr_dump_constraints(Term, Copy0, Cs0),
    split_foreign_attributes(Cs0, Foreign, Own),
    ( Foreign = [] ->
        Copy = Copy0,
        Constraints = Cs0
    ; Own \== [],
      reinstall_attributes(Foreign),
      ( dump_constraints(Copy0-Own, Copy-Own1, Cs1) -> true
      ; copy_extract_attr_nc(Copy0-Own, Copy-Own1, Cs1)
      ),
      copy_var_pairs(Term, Copy, Pairs, []),
      order_goals(Cs1, Pairs, Cs2),
      append(Own1, Cs2, Constraints)
    ).

split_foreign_attributes([], [], []).
split_foreign_attributes([C|Cs], Foreign, Own) :-
    ( C = attach_attribute(_, _) ->
        Foreign = [C|Foreign1], Own = Own1
    ; Foreign = Foreign1, Own = [C|Own1]
    ),
    split_foreign_attributes(Cs, Foreign1, Own1).

% Pairs CV-TV of the variables CV of Copy (a copy of Term) and the
% variables TV of Term at the same place.
copy_var_pairs(T, C, Ps, Ps0) :- var(T), !,
    ( var(C) -> Ps = [C-T|Ps0] ; Ps = Ps0 ).
copy_var_pairs(T, C, Ps, Ps0) :-
    nonvar(C), \+ atomic(T),
    functor(T, N, A), functor(C, N, A), !,
    copy_var_pairs_args(A, T, C, Ps, Ps0).
copy_var_pairs(_, _, Ps, Ps).

copy_var_pairs_args(0, _, _, Ps, Ps) :- !.
copy_var_pairs_args(I, T, C, Ps, Ps0) :-
    arg(I, T, TI),
    arg(I, C, CI),
    copy_var_pairs(TI, CI, Ps, Ps1),
    I1 is I-1,
    copy_var_pairs_args(I1, T, C, Ps1, Ps0).

% The goals Gs (on Copy) in the order in which the toplevel gives them
% when CLP(Q/R) is not loaded: by the age of the variable of Term for
% the first variable of each goal (keysort/2 is stable, and goals
% without such a variable go last).
order_goals(Gs, Pairs, Sorted) :-
    goal_keys(Gs, Pairs, KGs),
    keysort(KGs, SKGs),
    strip_keys(SKGs, Sorted).

goal_keys([], _, []).
goal_keys([G|Gs], Pairs, [K-G|KGs]) :-
    ( term_variables(G, [V|_]), copy_var(Pairs, V, TV) ->
        K = TV
    ; K = '$last'
    ),
    goal_keys(Gs, Pairs, KGs).

copy_var([CV-TV|Ps], V, T) :-
    ( CV == V -> T = TV ; copy_var(Ps, V, T) ).

strip_keys([], []).
strip_keys([_-G|KGs], [G|Gs]) :-
    strip_keys(KGs, Gs).

:- endif. % if(defined(clpqr__use_multi_attributes)).


verify_attribute(frozen(X,System,User), Value) :-
    detach_attribute(X),
    X = Value,
    '$meta_call'(System),
    '$meta_call'(User).
% A constrained variable is only unified with a number of the solver
% (no expression is evaluated): if its value is known, as when bound,
% anything else fails; otherwise it is a type error
verify_attribute(float_val(F), Term) :-
    free_or_number(Term),
    arith_eval(F=:=Term).
verify_attribute(term_wrap(Self,T), Const) :-
    check_number(Const),
    normalize(T-Const, _, I, H),
    solve_lin(H, I),
    ground_meta(Self, Const).
verify_attribute(eqn_var(_Self,_,Lin,_Ref,_Nl), Const) :-
    check_number(Const),
    get_attribute(Lin, I+H),
    arith_eval(I-Const, I1),
    % this leads to a redundant collect_equate_eqs ...
    solve_lin(H, I1).

check_number(X) :- free_or_number(X), !.
check_number(X) :-
    throw(error(type_error(number, X), 'clpq/clpr')).

% first level dispatch
%
combine_attributes(frozen(X,Gs,Gu), M2) :-
    combine_attributes_frz(M2, X, Gs, Gu).
combine_attributes(float_val(T1),     M2) :-
    combine_attributes_f(M2, T1).
combine_attributes(term_wrap(S1,T1), M2) :-
    combine_attributes_t(M2, S1, T1).
combine_attributes(eqn_var(S,A,Lin,D,E), M2) :-
    combine_attributes_e(M2, S,A,Lin,D,E).

% second level dispatch (the last clause is for the attributes of the
% other solver; the cuts in the others are for it)
%
combine_attributes_frz(frozen(X2,G2s,G2u), X1, G1s, G1u) :- !,
    detach_attribute(X1),
    X1 = X2,
    join_goals(G1s, G2s, Gs),
    join_goals(G1u, G2u, Gu),
    update_attribute(X1, frozen(X1,Gs,Gu)).
combine_attributes_frz(float_val(F), X1, G1s, G1u) :- !,
    combine_attributes_frz_f(F, X1, G1s, G1u).
combine_attributes_frz(term_wrap(X,Term), X1, G1s, G1u) :- !,
    combine_attributes_frz_t(X, Term, X1, G1s, G1u).
combine_attributes_frz(eqn_var(X2,_,_,Ref,Ga), X1, G1s, G1u) :- !,
    combine_attributes_frz_e(X2, Ref, Ga, X1, G1s, G1u).
combine_attributes_frz(M2, V1, _, _) :- other_solver_attr(M2), mixed_error(V1, M2).
%
combine_attributes_f(float_val(T2),     T1) :- !, arith_eval(T2=:=T1).
combine_attributes_f(frozen(X,S,U), F) :- !,
    combine_attributes_frz_f(F, X, S, U).
combine_attributes_f(term_wrap(S2,T2), T1) :- !,
    normalize(T2-T1, _, I, H),
    solve_lin(H, I),
    ground_meta(S2, T1).
combine_attributes_f(eqn_var(_,_,Lin,_,_), T1) :- !,
    get_attribute(Lin, I+H),
    arith_eval(I-T1, Inh),
    solve_lin(H, Inh).
combine_attributes_f(M2, _) :- other_solver_attr(M2), mixed_error(_, M2).
%
combine_attributes_t(float_val(T2), S1, T1) :- !,
    normalize(T1-T2, _, I, H),
    solve_lin(H, I),
    ground_meta(S1, T2).
combine_attributes_t(frozen(Y,G1s,G1u), X, Term) :- !,
    combine_attributes_frz_t(X, Term, Y, G1s, G1u).
combine_attributes_t(term_wrap(S2,T2), S1, T1) :- !,
    detach_attribute(S1),                                   % unwrap
    detach_attribute(S2), normalize(T2, S2),                % unwrap
    normalize(T1-S2, _, I, H),
    solve_lin(H, I),
    S1 = S2.
combine_attributes_t(eqn_var(S2,_,Lin,_,_), S1, T1) :- !,
    get_attribute(Lin, I+H),
    detach_attribute(S1),                         % unwrap
    S1 = S2,                                      % they are equal now
    normalize(T1, Tk, Ti, Th),
    arith_eval(Tk*Ti-I, I1),
    add_linear_ff(Th, Tk, H, -1, H1),
    solve_lin(H1, I1).
combine_attributes_t(M2, V1, _) :- other_solver_attr(M2), mixed_error(V1, M2).
%
combine_attributes_e(frozen(X1,G1s,G1u), X2, _, _, Ref, Ga) :- !,
    combine_attributes_frz_e(X2, Ref, Ga, X1, G1s,G1u).
combine_attributes_e(float_val(T2), _,  _, Lin2, _, _) :- !,
    get_attribute(Lin2, I+H),
    arith_eval(I-T2, Inh),
    solve_lin(H, Inh).
combine_attributes_e(term_wrap(S2,T2), S1, _, Lin2, _, _) :- !,
    get_attribute(Lin2, I+H),
    detach_attribute(S2),                         % unwrap
    S1 = S2,                                      % they are equal now
    normalize(T2, Tk, Ti, Th),
    arith_eval(Tk*Ti-I, I1),
    add_linear_ff(Th, Tk, H, -1, H1),
    solve_lin(H1, I1).
combine_attributes_e(eqn_var(_M1,_T1,Lin1,_Ref1,_Nl1), _M2, _, Lin2, _, _) :- !,
    get_attribute(Lin1, I1+H1),
    get_attribute(Lin2, I2+H2),
    arith_eval(I1 - I2, I),
    add_linear_ff(H1, 1, H2, -1, H),
    solve_lin(H, I).
combine_attributes_e(M2, V1, _, _, _, _) :- other_solver_attr(M2), mixed_error(V1, M2).

combine_attributes_frz_f(F, X, Gs, Gu) :-
    update_attribute(X, float_val(F)),
    '$meta_call'(Gs),
    '$meta_call'(Gu).

combine_attributes_frz_t(X, Term, Y, G1s, G1u) :-
    detach_attribute(X),
    detach_attribute(Y),
    X = Y,
    normalize(Term, X),
    get_attribute(X, eqn_var(_,_,_,Ref,Ga)),
    ( get_attribute(Ga, (G2s,G2u)) ->
        join_goals(G1s, G2s, Gs),
        join_goals(G1u, G2u, Gu),
        update_attribute(Ga, (Gs,Gu))
    ; attach_attribute(Ga, (G1s,G1u)),
      get_attribute(Ref, p(T,De,Det,In,Int)),
      EqsType is T \/ 2'01,
      update_attribute(Ref, p(EqsType,De,Det,In,Int))
    ).

combine_attributes_frz_e(X2, Ref, Ga, X1, G1s, G1u) :-
    detach_attribute(X1),
    X1 = X2,
    ( get_attribute(Ga, (G2s,G2u)) ->
        join_goals(G1s, G2s, Gs),
        join_goals(G1u, G2u, Gu),
        update_attribute(Ga, (Gs,Gu))
    ; attach_attribute(Ga, (G1s,G1u)),
      get_attribute(Ref, p(T,De,Det,In,Int)),
      EqsType is T \/ 2'01,
      update_attribute(Ref, p(EqsType,De,Det,In,Int))
    ).

%%% Print hooks

:- import(write, [print/1]).

:- multifile portray_attribute/2.

portray_attribute(float_val(F),_) :- print(F).
portray_attribute(term_wrap(_,T), _) :-
    normalize(T, I, H),
    H = [],                   % only if ground
    print(I).

:- multifile portray/1.

portray(rat(N,D)) :-
    print(N/D).
portray(eqn_var(Self,A,B,R,Nl)) :-
    print(eqn_var(Self,A,B,R,Nl)).

%%% Copies

:- use_module(library(lists), [length/2]).
:- use_module(library(terms_vars), [varsbag/3]).

% Linear forms are kept sorted by the standard order of their variables,
% and a copy of a store (e.g., made by findall/3) may give these a
% different order.
% TODO: do not depend on this order: only the copies made by sr/bf and
%   sr/af are repaired (see library(sr/sr_copy))

:- pred unsorted_copy(Vs) # "Some linear form of the store reachable from
   the variables @var{Vs} of a fresh copy is not sorted.".
unsorted_copy(Vs) :-
    unsorted_lins(Vs, [], [], [_|_]).

:- pred resort_copy(Vs) # "Sorts again the linear forms of the store
   reachable from the variables @var{Vs} of a fresh copy.".
resort_copy(Vs) :-
    unsorted_lins(Vs, [], [], Ls),
    sort_lins(Ls).

:- pred unsorted_lins(Vs, Cs, Fs, Ls) # "@var{Ls} are the unsorted linear
   forms (the variables with them as attribute) of the classes of the
   variables @var{Vs}, and of the variables of their delayed goals, but for
   the classes @var{Cs} and the frozen variables @var{Fs} already seen.".
unsorted_lins([], _, _, []).
unsorted_lins([V|Vs], Cs, Fs, Ls) :-
    ( get_attribute(V, eqn_var(_,_,_,Ref,_)) ->
        ( in_eq(Ref, Cs) ->
            unsorted_lins(Vs, Cs, Fs, Ls)
        ; get_attribute(Ref, p(_,De,Det,In,Int)),
          class_lins(De, Det, Gs, Gs1, Ls, Ls1),
          class_lins(In, Int, Gs1, [], Ls1, Ls2),
          varsbag(Gs, Vs1, Vs),
          unsorted_lins(Vs1, [Ref|Cs], Fs, Ls2)
        )
    ; get_attribute(V, frozen(_,S,U)), \+ in_eq(V, Fs) ->
        varsbag(S-U, Vs1, Vs),
        unsorted_lins(Vs1, Cs, [V|Fs], Ls)
    ; unsorted_lins(Vs, Cs, Fs, Ls)
    ).

:- pred class_lins(Xs, T, Gs, Gs0, Ls, Ls0) # "For the variables of the
   difference list @var{Xs}-@var{T}, @var{Gs}-@var{Gs0} are their delayed
   goals and @var{Ls}-@var{Ls0} their unsorted linear forms.".
class_lins(Xs, T, Gs, Gs, Ls, Ls) :- Xs == T, !.
class_lins([X|Xs], T, Gs, Gs0, Ls, Ls0) :-
    ( var(X), get_attribute(X, eqn_var(_,_,Lin,_,Ga)) ->
        ( var(Lin), get_attribute(Lin, _+Hom), \+ sorted_hom(Hom) ->
            Ls = [Lin|Ls1]
        ; Ls = Ls1
        ),
        ( var(Ga), get_attribute(Ga, (S,U)) -> Gs = [S-U|Gs1] ; Gs = Gs1 )
    ; Gs = Gs1, Ls = Ls1
    ),
    class_lins(Xs, T, Gs1, Gs0, Ls1, Ls0).

:- pred sort_lins(Ls) # "Sorts the linear forms @var{Ls}.".
sort_lins([]).
sort_lins([Lin|Ls]) :-
    get_attribute(Lin, I+Hom),
    length(Hom, N),
    remeta_hom(N, Hom, [], Hom1),
    update_attribute(Lin, I+Hom1),
    sort_lins(Ls).

:- pred sorted_hom(Hom) # "The variables of the linear form @var{Hom} are
   in descending standard order.".
sorted_hom([]).
sorted_hom([V*_|Hs]) :-
    sorted_hom_(Hs, V).

:- pred sorted_hom_(Hom, V) # "As @pred{sorted_hom/1}, for @var{Hom} after
   variable @var{V}.".
sorted_hom_([], _).
sorted_hom_([V*_|Hs], V0) :-
    compare(>, V0, V),
    sorted_hom_(Hs, V).

:- pred in_eq(X, L) # "@var{X} is identical to an element of @var{L}.".
in_eq(X, [Y|Ys]) :-
    ( X == Y -> true ; in_eq(X, Ys) ).
