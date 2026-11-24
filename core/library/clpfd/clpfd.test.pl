:- module('clpfd.test', _, [assertions, nativeprops, hiord, clpfd]).

:- doc(title, "Tests for the clpfd package").

:- doc(module, "Tests of the user interface of the @lib{clpfd}
   package, including the errors raised for what it does not support.
   A constraint written in a clause body is compiled by the package, and
   one passed to @pred{call/1} is interpreted by @lib{clpfd_rt}; cases
   that depend on this are tested both ways.").

:- use_module(library(aggregates), [findall/3]).
:- use_module(library(sort), [sort/2]).
:- use_module(library(clpfd/fd_term), [dom_term/2]).

% ---------------------------------------------------------------------------
% Helpers

:- pred err(G, E)
   # "@var{E} is the error raised by the goal @var{G}, or @tt{none} if
   @var{G} succeeds. Fails if @var{G} fails.".
:- meta_predicate err(goal, ?).
err(G, E) :-
    catch((call(G), E = none), error(F, C), E = error(F, C)).

:- pred dom(X, D)
   # "@var{D} is the domain of the FD variable or integer @var{X}, as a
   range expression.".
dom(X, D) :-
    ( integer(X) -> D = X
    ; clpfd_rt:wrapper(X, T), fd_term:dom_term(T, D)
    ).

% ---------------------------------------------------------------------------
% Unification

:- test unify_atom(E) => (E = error(type_error(integer, a),
                                    'clpfd_rt:attr_unify_hook'/2-2))
   # "Unifying an FD variable with an atom raises.".
unify_atom(E) :- err((X in 1..3, X = a), E).

:- test unify_float(E) => (E = error(type_error(integer, 1.0),
                                     'clpfd_rt:attr_unify_hook'/2-2))
   # "Unifying an FD variable with a float raises.".
unify_float(E) :- err((X in 1..3, X = 1.0), E).

% ---------------------------------------------------------------------------
% Domains

:- test in_inf(D) => (D = inf..3) # "Domain with an inf bound.".
in_inf(D) :- X in inf..3, dom(X, D).

:- test in_inf_sup(D) => (D = inf..sup) # "Domain inf..sup.".
in_inf_sup(D) :- X in inf..sup, dom(X, D).

:- test in_expr(D) => (D = 0..2)
   # "Ground arithmetic in a bound is evaluated.".
in_expr(D) :- X in 0..3-1, dom(X, D).

:- test in_expr_var(D) => (D = 0..3)
   # "A bound computed from a bound variable.".
in_expr_var(D) :- N = 4, X in 0..N-1, dom(X, D).

:- test in_union(D) => (D = (1..3)\/(7..9)) # "Union of two intervals.".
in_union(D) :- X in (1..3)\/(7..9), dom(X, D).

:- test in_union_inf(D) => (D = (inf..3)\/(7..sup))
   # "Union of two unbounded intervals.".
in_union_inf(D) :- X in (inf..3)\/(7..sup), dom(X, D).

:- test in_union_overlap(D) => (D = inf..5)
   # "Union of two overlapping unbounded intervals.".
in_union_overlap(D) :- X in (inf..3)\/(inf..5), dom(X, D).

:- test in_union_adjacent(D) => (D = 1..5)
   # "Union of two adjacent intervals.".
in_union_adjacent(D) :- X in (1..3)\/(4..5), dom(X, D).

:- test in_union_empty(D) => (D = 5..6)
   # "An empty interval in a union adds nothing.".
in_union_empty(D) :- X in (3..1)\/(5..6), dom(X, D).

:- test in_empty + fails # "An empty domain fails.".
in_empty :- _ in 3..1.

:- test in_narrow(D) => (D = 1..3) # "Propagation on an unbounded domain.".
in_narrow(D) :- X in inf..3, X #> 0, dom(X, D).

:- test in_label(L) => (L = [1,2,3])
   # "Labeling after narrowing an unbounded domain.".
in_label(L) :- X in inf..3, X #> 0, findall(X, label([X]), L).

:- test in_err(D, E) : (D = foo)
   => (E = error(domain_error(clpfd_domain, foo), 'clpfd_rt:in'/2-2))
   # "An atom is not a domain.".
:- test in_err(D, E) : (D = 0..foo)
   => (E = error(domain_error(clpfd_domain, 0..foo), 'clpfd_rt:in'/2-2))
   # "An atom is not a bound.".
:- test in_err(D, E) : (D = inf..inf)
   => (E = error(domain_error(clpfd_domain, inf..inf), 'clpfd_rt:in'/2-2))
   # "inf is not an upper bound.".
:- test in_err(D, E) : (D = sup..3)
   => (E = error(domain_error(clpfd_domain, sup..3), 'clpfd_rt:in'/2-2))
   # "sup is not a lower bound.".
:- test in_err(D, E) : (D = 1.0..3)
   => (E = error(domain_error(clpfd_domain, 1.0..3), 'clpfd_rt:in'/2-2))
   # "A float is not a bound.".
:- test in_err(D, E) : (D = 0..(3/2))
   => (E = error(domain_error(clpfd_domain, 0..(3/2)), 'clpfd_rt:in'/2-2))
   # "A bound must evaluate to an integer.".
:- test in_err(D, E) : (D = (1..3)\/foo)
   => (E = error(domain_error(clpfd_domain, (1..3)\/foo), 'clpfd_rt:in'/2-2))
   # "The whole domain is reported.".
:- test in_err(D, E) : (D = 0..(_+1))
   => (E = error(instantiation_error, 'clpfd_rt:in'/2-2))
   # "A bound expression must be ground.".
in_err(D, E) :- err(_ in D, E).

:- test in_var(E) => (E = error(instantiation_error, 'clpfd_rt:in'/2-2))
   # "The domain must be instantiated.".
in_var(E) :- err(_ in _, E).

:- test in_atom(E) => (E = error(type_error(integer, a), 'clpfd_rt:in'/2-1))
   # "Only a variable or an integer can be in a domain.".
in_atom(E) :- err(a in 1..3, E).

:- test domain_inf(D) => (D = inf..3) # "domain/3 with an inf bound.".
domain_inf(D) :- domain([X], inf, 3), dom(X, D).

:- test domain_err(E) => (E = error(type_error(integer, foo),
                                    'clpfd_rt:domain'/3-3))
   # "domain/3 with a non-integer bound.".
domain_err(E) :- err(domain([_], 1, foo), E).

:- test domain_list(E) => (E = error(type_error(list, foo),
                                     'clpfd_rt:domain'/3-1))
   # "domain/3 with a non-list.".
domain_list(E) :- err(domain(foo, 1, 3), E).

:- test all_different_err(E) => (E = error(type_error(integer, a),
                                           'clpfd_rt:all_different'/1-1))
   # "all_different/1 with a non-integer.".
all_different_err(E) :- err(all_different([_, a]), E).
