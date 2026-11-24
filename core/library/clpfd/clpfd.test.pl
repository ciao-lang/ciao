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

% ---------------------------------------------------------------------------
% Labeling

:- pred three(Vs)
   # "Three variables, the middle one with the most constraints.".
three([X,Y,Z]) :- X in 1..2, Y in 1..2, Z in 1..3, Y #\= Z.

:- test label_opt(Opts, L) : (Opts = [ffc])
   => (L = [[1,1,2],[2,1,2],[1,1,3],[2,1,3],[1,2,1],[2,2,1],[1,2,3],[2,2,3]])
   # "ffc breaks ties by the number of constraints.".
:- test label_opt(Opts, L) : (Opts = [ff])
   => (L = [[1,1,2],[1,1,3],[1,2,1],[1,2,3],[2,1,2],[2,1,3],[2,2,1],[2,2,3]])
   # "ff breaks ties by position.".
label_opt(Opts, L) :- three(Vs), findall(Vs, labeling(Opts, Vs), L).

:- test label_order(Opts, L) : (Opts = [down]) => (L = [4,3,2,1])
   # "step with down.".
:- test label_order(Opts, L) : (Opts = [enum, down]) => (L = [4,3,2,1])
   # "enum with down.".
:- test label_order(Opts, L) : (Opts = [bisect, down]) => (L = [4,3,2,1])
   # "bisect with down.".
:- test label_order(Opts, L) : (Opts = [enum]) => (L = [1,2,3,4])
   # "enum with up.".
label_order(Opts, L) :- X in 1..4, findall(X, labeling(Opts, [X]), L).

:- test label_random(Opts, L) : (Opts = [random_variable(1)])
   => (L = [[1,1],[1,2],[2,1],[2,2]])
   # "random_variable/1 finds all the solutions.".
:- test label_random(Opts, L) : (Opts = [random_value(3)])
   => (L = [[1,1],[1,2],[2,1],[2,2]])
   # "random_value/1 finds all the solutions.".
:- test label_random(Opts, L) : (Opts = [enum, random_value(3)])
   => (L = [[1,1],[1,2],[2,1],[2,2]])
   # "random_value/1 with enum finds all the solutions.".
:- test label_random(Opts, L) : (Opts = [bisect, random_value(3)])
   => (L = [[1,1],[1,2],[2,1],[2,2]])
   # "random_value/1 with bisect finds all the solutions.".
label_random(Opts, L) :-
    X in 1..2, Y in 1..2,
    findall([X,Y], labeling(Opts, [X,Y]), L0),
    sort(L0, L).

:- test label_err(Opts, E) : (Opts = [foo])
   => (E = error(domain_error(labeling_option, foo), 'clpfd_rt:labeling'/2-1))
   # "An unknown option.".
:- test label_err(Opts, E) : (Opts = [_])
   => (E = error(instantiation_error, 'clpfd_rt:labeling'/2-1))
   # "A variable option.".
:- test label_err(Opts, E) : (Opts = [ff|_])
   => (E = error(instantiation_error, 'clpfd_rt:labeling'/2-1))
   # "A partial list of options.".
:- test label_err(Opts, E) : (Opts = foo)
   => (E = error(type_error(list, foo), 'clpfd_rt:labeling'/2-1))
   # "Options that are not a list.".
:- test label_err(Opts, E) : (Opts = [random_value(a)])
   => (E = error(type_error(integer, a), 'clpfd_rt:labeling'/2-1))
   # "A seed that is not an integer.".
:- test label_err(Opts, E) : (Opts = [ff, ff])
   => (E = error(domain_error(nonrepeating_labeling_options, [ff, ff]),
                 'clpfd_rt:labeling'/2-1))
   # "A repeated option.".
label_err(Opts, E) :- X in 1..3, err(labeling(Opts, [X]), E).

:- test label_unbounded(E) => (E = error(instantiation_error,
                                         'clpfd_rt:labeling'/2-2))
   # "Labeling a variable with an infinite domain.".
label_unbounded(E) :- Y in 1..3, err(labeling([], [Y, _]), E).

:- test label_atom(E) => (E = error(type_error(integer, a),
                                    'clpfd_rt:label'/1-1))
   # "Labeling a non-integer.".
label_atom(E) :- err(label([a]), E).

:- test indomain_unbounded(E) => (E = error(instantiation_error,
                                            'clpfd_rt:indomain'/1-1))
   # "indomain/1 on a variable with an infinite domain.".
indomain_unbounded(E) :- err(indomain(_), E).

% ---------------------------------------------------------------------------
% Expressions

:- test bound_before(L)
   => (L = [[1,1,1],[1,2,1],[1,2,2],[2,1,1],[2,1,2],[2,2,1],[2,2,2]])
   # "A variable bound to an expression before the call stands for it.".
bound_before(L) :-
    Vs = [X,Y,Z], domain(Vs, 1, 2),
    A = X + Y, A #> Z,
    findall(Vs, label(Vs), L).

:- test bound_after(E) => (E = error(type_error(integer, 1 + 2),
                                     'clpfd_rt:attr_unify_hook'/2-2))
   # "A constrained variable cannot be bound to an expression.".
bound_after(E) :- err((A #> 0, A = 1 + 2), E).

:- test expr(X) => (X = 11) # "Integer arithmetic.".
expr(X) :- X #= 3+4*2.

:- test expr_rt(X) => (X = 11) # "Integer arithmetic, run time.".
expr_rt(X) :- G = (X #= 3+4*2), call(G).

:- test minus(X) => (X = -2) # "Unary minus.".
minus(X) :- Y in 1..3, X #= -Y, Y = 2.

:- test minus_rt(X) => (X = -2) # "Unary minus, run time.".
minus_rt(X) :- Y in 1..3, G = (X #= -Y), call(G), Y = 2.

:- test sub_rt(X) => (X = 2) # "Subtraction of a constant, run time.".
sub_rt(X) :- G = (X #= Y-1), call(G), Y = 3.

:- test sub_from_const(X) => (X = 7)
   # "A variable subtracted from a constant.".
sub_from_const(X) :- Y in 1..3, X #= 10-Y, Y = 3.

:- test bound_expr(X) => (X = 7)
   # "A variable bound to an expression at run time.".
bound_expr(X) :- E = 3+4, X #= E.

:- test bound_expr_rt(X) => (X = 7)
   # "A variable bound to an expression, run time.".
bound_expr_rt(X) :- E = 3+4, G = (X #= E), call(G).

:- test diseq(L) => (L = [[1,1],[2,0],[3,0],[3,1]])
   # "Disequality with a sum.".
diseq(L) :-
    X in 1..3, Y in 0..1, X #\= Y+1, findall([X,Y], label([X,Y]), L).

:- test diseq_sub(L) => (L = [[1,3],[2,2],[3,2],[3,3]])
   # "Disequality with a difference.".
diseq_sub(L) :-
    X in 1..3, Y in 2..3, X #\= Y-1, findall([X,Y], label([X,Y]), L).

:- test diseq_prod(L) => (L = [1,3]) # "Disequality with a product.".
diseq_prod(L) :- X in 1..3, X #\= 2*Y, Y = 1, findall(X, label([X]), L).

:- test expr_err(E) => (E = error(type_error(evaluable, (//)/2),
                                  'clpfd_rt:#='/2-2))
   # "An unsupported functor raises.".
expr_err(E) :- err(_ #= 7//2, E).

:- test expr_err_rt(G, E) : (G = (_ #= 7//2))
   => (E = error(type_error(evaluable, (//)/2), 'clpfd_rt:#='/2-2))
   # "An unsupported functor raises, run time.".
:- test expr_err_rt(G, E) : (G = (_ #= xor(7,2)))
   => (E = error(type_error(evaluable, xor/2), 'clpfd_rt:#='/2-2))
   # "xor/2 is not an FD expression.".
:- test expr_err_rt(G, E) : (G = (_ #= foo))
   => (E = error(type_error(evaluable, foo/0), 'clpfd_rt:#='/2-2))
   # "An atom is not an FD expression.".
:- test expr_err_rt(G, E) : (G = (_ #= 1.0))
   => (E = error(type_error(integer, 1.0), 'clpfd_rt:#='/2-2))
   # "A float is not an FD expression.".
:- test expr_err_rt(G, E) : (G = (1.0 #< _))
   => (E = error(type_error(integer, 1.0), 'clpfd_rt:#<'/2-1))
   # "A float as a constant operand.".
:- test expr_err_rt(G, E) : (G = (_ #>= f(1)))
   => (E = error(type_error(evaluable, f/1), 'clpfd_rt:#>='/2-2))
   # "The context names the constraint and argument.".
expr_err_rt(G, E) :- err(G, E).

:- test float_err(E) => (E = error(type_error(integer, 1.0),
                                   'clpfd_rt:#='/2-2))
   # "A float in a sum raises.".
float_err(E) :- err((_ #= Y + 1.0, Y = 1), E).

:- test float_lt_err(E) => (E = error(type_error(integer, 1.0),
                                      'clpfd_rt:#<'/2-1))
   # "A float as a constant operand raises.".
float_lt_err(E) :- err((X in 1..3, 1.0 #< X), E).

:- test float_gt_err(E) => (E = error(type_error(integer, 1.0),
                                      'clpfd_rt:#>'/2-2))
   # "Arguments of #>/2 are reported in their own positions.".
float_gt_err(E) :- err(_ #> 1.0, E).

:- test bound_expr_err(E) => (E = error(type_error(evaluable, (//)/2),
                                        'clpfd_rt:#='/2-2))
   # "A variable bound to an unsupported expression raises.".
bound_expr_err(E) :- G = 7//2, err(_ #= G, E).
