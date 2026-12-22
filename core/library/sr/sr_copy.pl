:- module(sr_copy, [sr_fix_copies/2], [assertions]).

:- doc(title, "Repairing copied states of the search rules").

:- doc(module, "The breadth-first search rules copy their states with
   @pred{findall/3}. A constraint solver whose store does not survive a
   copy unchanged registers hooks here, which @pred{sr_fix_copies/2}
   runs on each new state that has variables with attributes.").

:- use_module(library(aggregates), [findall/3]).
:- use_module(engine(attributes), [get_attribute/2]).

:- multifile '$sr_copy_solver'/1.
:- pred '$sr_copy_solver'(Solver) # "Hook: @var{Solver} has clauses of
   the other hooks.".

:- multifile '$sr_copy_broken'/2.
:- pred '$sr_copy_broken'(Solver, Vs) # "Hook: the store of @var{Solver}
   reachable from @var{Vs}, the variables with attributes of a fresh copy
   (they may be repeated), needs @pred{'$sr_copy_fix'/2}.".

:- multifile '$sr_copy_fix'/2.
:- pred '$sr_copy_fix'(Solver, Vs) # "Hook: repairs the store of
   @var{Solver} reachable from @var{Vs}.".

:- pred sr_fix_copies(Us, Us0) # "Runs the hooks of the solvers on each
   state of the difference list @var{Us}-@var{Us0}. The last argument of a
   state, free on call, is bound to @tt{none} if the state has no
   variables with attributes (and there are solvers with hooks).".
sr_fix_copies(Us, Us0) :-
    ( '$sr_copy_solver'(_) -> fix_states(Us, Us0) ; true ).

:- pred fix_states(Us, Us0) # "As @pred{sr_fix_copies/2}, with some hook
   registered.".
fix_states(Us, Us0) :- Us == Us0, !.
fix_states([U|Us], Us0) :-
    ( \+ attr_vars(U, [_|_], []) -> functor(U, _, N), arg(N, U, none)
    ; \+ broken(U, _) -> true % (the usual case, leaves no garbage)
    ; findall(S, broken(U, S), Ss),
      attr_vars(U, Vs, []),
      fix_vars(Ss, Vs)
    ),
    fix_states(Us, Us0).

:- pred broken(U, S) # "The store of solver @var{S} in state @var{U} needs
   to be repaired.".
broken(U, S) :-
    attr_vars(U, Vs, []),
    '$sr_copy_broken'(S, Vs).

:- pred fix_vars(Ss, Vs) # "Runs the hook of each solver of @var{Ss} on
   the variables @var{Vs}.".
fix_vars([], _).
fix_vars([S|Ss], Vs) :-
    ( '$sr_copy_fix'(S, Vs) -> true ; true ),
    fix_vars(Ss, Vs).

:- pred attr_vars(T, Vs, Vs0) # "@var{Vs}-@var{Vs0} is a difference list
   with each occurrence in @var{T} of a variable with an attribute.".
attr_vars(X, Vs, Vs0) :- var(X), !,
    ( get_attribute(X, _) -> Vs = [X|Vs0] ; Vs = Vs0 ).
attr_vars(X, Vs, Vs0) :- atomic(X), !, Vs = Vs0.
attr_vars([X|Xs], Vs, Vs0) :- !,
    ( ground(X) -> Vs = Vs1 ; attr_vars(X, Vs, Vs1) ),
    attr_vars(Xs, Vs1, Vs0).
attr_vars(X, Vs, Vs0) :-
    functor(X, _, N),
    attr_vars_args(1, N, X, Vs, Vs0).

:- pred attr_vars_args(I, N, X, Vs, Vs0) # "As @pred{attr_vars/3}, for
   the arguments @var{I} to @var{N} of @var{X}.".
attr_vars_args(N, N, X, Vs, Vs0) :- !, % (no ground/1: linear in the depth)
    arg(N, X, A),
    attr_vars(A, Vs, Vs0).
attr_vars_args(I, N, X, Vs, Vs0) :-
    arg(I, X, A),
    ( ground(A) -> Vs = Vs1 ; attr_vars(A, Vs, Vs1) ),
    I1 is I + 1,
    attr_vars_args(I1, N, X, Vs1, Vs0).
