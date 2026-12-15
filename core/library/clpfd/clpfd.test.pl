:- module('clpfd.test', _, [assertions, nativeprops, hiord, clpfd]).

:- doc(title, "Tests for the clpfd package").

:- doc(module, "Tests of the user interface of the @lib{clpfd}
   package, including the errors raised for what it does not support.
   A constraint written in a clause body is compiled by the package, and
   one passed to @pred{call/1} is interpreted by @lib{clpfd_rt}; cases
   that depend on this are tested both ways.").

:- use_module(library(aggregates), [findall/3]).
:- use_module(library(sort), [sort/2]).
:- use_module(library(between), [between/3]).
:- use_module(library(lists), [length/2, member/2, nth/3]).
:- use_module(library(attr/attr_rt), [copy_term/3]).

% ---------------------------------------------------------------------------
% Helpers

:- pred err(G, E)
   # "@var{E} is the error raised by the goal @var{G}, or @tt{none} if
   @var{G} succeeds. Fails if @var{G} fails.".
:- meta_predicate err(goal, ?).
err(G, E) :-
    catch((call(G), E = none), error(F, C), E = error(F, C)).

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
in_inf(D) :- X in inf..3, fd_dom(X, D).

:- test in_inf_sup(D) => (D = inf..sup) # "Domain inf..sup.".
in_inf_sup(D) :- X in inf..sup, fd_dom(X, D).

:- test in_expr(D) => (D = 0..2)
   # "Ground arithmetic in a bound is evaluated.".
in_expr(D) :- X in 0..3-1, fd_dom(X, D).

:- test in_expr_var(D) => (D = 0..3)
   # "A bound computed from a bound variable.".
in_expr_var(D) :- N = 4, X in 0..N-1, fd_dom(X, D).

:- test in_union(D) => (D = (1..3)\/(7..9)) # "Union of two intervals.".
in_union(D) :- X in (1..3)\/(7..9), fd_dom(X, D).

:- test in_union_inf(D) => (D = (inf..3)\/(7..sup))
   # "Union of two unbounded intervals.".
in_union_inf(D) :- X in (inf..3)\/(7..sup), fd_dom(X, D).

:- test in_union_overlap(D) => (D = inf..5)
   # "Union of two overlapping unbounded intervals.".
in_union_overlap(D) :- X in (inf..3)\/(inf..5), fd_dom(X, D).

:- test in_union_adjacent(D) => (D = 1..5)
   # "Union of two adjacent intervals.".
in_union_adjacent(D) :- X in (1..3)\/(4..5), fd_dom(X, D).

:- test in_union_empty(D) => (D = 5..6)
   # "An empty interval in a union adds nothing.".
in_union_empty(D) :- X in (3..1)\/(5..6), fd_dom(X, D).

:- test in_empty + fails # "An empty domain fails.".
in_empty :- _ in 3..1.

:- test in_narrow(D) => (D = 1..3) # "Propagation on an unbounded domain.".
in_narrow(D) :- X in inf..3, X #> 0, fd_dom(X, D).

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
domain_inf(D) :- domain([X], inf, 3), fd_dom(X, D).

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

:- test label_var_order(Opts, Order) : (Opts = [forward], Order = [1,2,3])
   + not_fails # "forward labels the variables as given.".
:- test label_var_order(Opts, Order) : (Opts = [backward], Order = [3,2,1])
   + not_fails # "backward labels them from the last.".
:- test label_var_order(Opts, Order) : (Opts = [inout], Order = [3,2,4,1,5])
   + not_fails # "inout, an odd number of variables.".
:- test label_var_order(Opts, Order) : (Opts = [inout], Order = [2,3,1,4])
   + not_fails # "inout, an even number of variables.".
:- test label_var_order(Opts, Order) : (Opts = [inout], Order = [1])
   + not_fails # "inout, one variable.".
:- test label_var_order(Opts, Order) : (Opts = [inout], Order = [])
   + not_fails # "inout, no variables.".
:- test label_var_order(Opts, Order) : (Opts = [ff, backward], Order = [3,2,1])
   + not_fails # "ff breaks ties in the variable order.".
:- pred label_var_order(Opts, Order)
   # "Labeling with @var{Opts} labels the variables in the order of the
   positions @var{Order}: it gives the solutions of labeling them
   rearranged that way, in the same order.".
label_var_order(Opts, Order) :-
    length(Order, N), length(Vs, N), domain(Vs, 1, 2),
    findall(Vs, labeling(Opts, Vs), L),
    findall(Vs, (positions(Order, Vs, Ws), labeling([], Ws)), L1),
    L == L1.

positions([], _, []).
positions([I|Is], Vs, [W|Ws]) :- nth(I, Vs, W), positions(Is, Vs, Ws).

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
:- test label_err(Opts, E) : (Opts = [forward, inout])
   => (E = error(domain_error(consistent_labeling_options, [forward, inout]),
                 'clpfd_rt:labeling'/2-1))
   # "Two variable orders.".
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
% Optimization

:- test optim(G, T, L)
   : (G = (X in -5..9, minimize(labeling([], [X]), X)), T = X)
   => (L = [-5]) # "A negative minimum.".
:- test optim(G, T, L)
   : (G = (X in 3..200000, maximize(labeling([down], [X]), X)), T = X)
   => (L = [200000]) # "A maximum above 99999.".
:- test optim(G, T, L)
   : (G = (X in -9.. -2, maximize(labeling([], [X]), X)), T = X)
   => (L = [-2]) # "A negative maximum.".
:- test optim(G, T, L)
   : (G = (domain([X,Y], 0, 2), X #>= 1,
           minimize(labeling([], [X,Y]), X)), T = X-Y)
   => (L = [1-0,1-1,1-2]) # "All the solutions with the optimal value.".
:- test optim(G, T, L)
   : (G = (X in 0..3, minimize((X #> 5, labeling([], [X])), X)), T = X)
   => (L = []) # "No solution.".
:- test optim(G, T, L)
   : (G = (X in 1..5, minimize(member(X, [4,2,3,2]), X)), T = X)
   => (L = [2,2]) # "A goal that ends with a unification.".
:- pred optim(G, T, L) # "@var{L} has the instances of @var{T} for
   the solutions of @var{G}.".
optim(G, T, L) :- findall(T, G, L).

:- test optim_unbounded(E) => (E = error(instantiation_error,
                                         'clpfd_rt:minimize'/2-2))
   # "minimize/2 with a variable without a lower bound.".
optim_unbounded(E) :- err(minimize(true, _), E).

:- test optim_unbounded_max(E) => (E = error(instantiation_error,
                                             'clpfd_rt:maximize'/2-2))
   # "maximize/2 with a variable without an upper bound.".
optim_unbounded_max(E) :- err((X in 0..sup, maximize(true, X)), E).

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

:- test eq_int(X, Y) => (X = 4, Y = 4)
   # "A variable equal to an expression of integers gets its value.".
eq_int(X, Y) :- D = 3, X #= D + 1, 2*D - 2 #= Y.

:- test eq_int_dom(X) => (X = 3)
   # "An FD variable equal to an expression of integers.".
eq_int_dom(X) :- X in 1..3, D = 5, X #= D - 2.

:- test eq_int_out + fails
   # "An FD variable equal to an expression of integers out of its domain.".
eq_int_out :- X in 1..3, D = 5, X #= D + 2.

:- test eq_int_self + fails
   # "An integer is not equal to itself plus 1.".
eq_int_self :- X = 2, X #= X + 1.

:- test eq_int_expr(Z) => (Z = 5)
   # "A variable bound to an expression equal to an expression of
   integers.".
eq_int_expr(Z) :- Z in 0..9, E = Z + 1, D = 3, E #= D * 2.

:- test eq_int_err(E) => (E = error(type_error(integer, 1.0),
                                    'clpfd_rt:#='/2-1))
   # "A float equal to an expression of integers raises.".
eq_int_err(E) :- A = 1.0, D = 2, err(A #= D + 1, E).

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

:- test expr_err(E) => (E = error(type_error(evaluable, (/)/2),
                                  'clpfd_rt:#='/2-2))
   # "An unsupported functor raises.".
expr_err(E) :- err(_ #= 7/2, E).

:- test expr_err_rt(G, E) : (G = (_ #= 7/2))
   => (E = error(type_error(evaluable, (/)/2), 'clpfd_rt:#='/2-2))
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

:- test bound_expr_err(E) => (E = error(type_error(evaluable, (/)/2),
                                        'clpfd_rt:#='/2-2))
   # "A variable bound to an unsupported expression raises.".
bound_expr_err(E) :- G = 7/2, err(_ #= G, E).

% ---------------------------------------------------------------------------
% Multiplication

:- test mul_neg(X) => (X = -4) # "Multiplication by a negative constant.".
mul_neg(X) :- Y in 1..3, X #= -2*Y, Y = 2.

:- test mul_neg_dom(D) => (D = -6 .. -2)
   # "Domain of a product by a negative constant.".
mul_neg_dom(D) :- Y in 1..3, X #= -2*Y, fd_dom(X, D).

:- test mul_neg_back(D) => (D = 2..3)
   # "Domain of a factor, from a product by a negative constant.".
mul_neg_back(D) :- X in -6 .. -3, X #= -2*Y, fd_dom(Y, D).

:- test mul_mixed(D) => (D = -15..15)
   # "Product of factors of different signs.".
mul_mixed(D) :- Y in 1..5, Z in -3..3, X #= Y*Z, fd_dom(X, D).

:- test mul_mixed_val(X) => (X = -15)
   # "Product of factors of different signs, bound.".
mul_mixed_val(X) :- Y in 1..5, Z in -3..3, X #= Y*Z, Y = 5, Z = -3.

:- test mul_square(X) => (X = 9) # "Square of an unbounded variable.".
mul_square(X) :- X #= Y*Y, Y = 3.

:- test mul_square_dom(D) => (D = inf..sup)
   # "Square of an unbounded variable, unbound.".
mul_square_dom(D) :- X #= Y*Y, fd_dom(X, D).

:- test mul_square_rt(X) => (X = 9)
   # "Square of an unbounded variable, run time.".
mul_square_rt(X) :- G = (X #= Y*Y), call(G), Y = 3.

:- test mul_bounded(X) => (X = 9) # "Square of a bounded variable.".
mul_bounded(X) :- X in 1..100, Y in 1..10, X #= Y*Y, Y = 3.

:- test mul_zero(X) => (X = 0) # "Product by zero.".
mul_zero(X) :- X #= _*Z, Z = 0.

:- test mul_inexact + fails # "An odd product of 2.".
mul_inexact :- X #= 2*_, X = 7.

:- test mul_div(D) => (D = 2..3) # "Domain of a factor of a constant.".
mul_div(D) :- Z in 2..3, 6 #= Y*Z, fd_dom(Y, D).

:- test mul_div_neg(D) => (D = -3 .. -2)
   # "Domain of a factor of a constant, by a negative factor.".
mul_div_neg(D) :- Z in -3 .. -2, 6 #= Y*Z, fd_dom(Y, D).

:- test mul_div_inf(D) => (D = 1..sup)
   # "Domain of a factor of an unbounded product.".
mul_div_inf(D) :- X in 1..sup, Z in 2..3, X #= Y*Z, fd_dom(Y, D).

:- test mul_solutions(L) => (L = [[-2,-1],[-1,-2],[1,2],[2,1]])
   # "Labeling a product.".
mul_solutions(L) :-
    X in -3..3, Y in -3..3, X*Y #= 2, findall([X,Y], label([X,Y]), L).

:- test mul_all(B, S) : (B = b(-6,6,-3,3,-3,3)) => (S = same)
   # "X #= Y*Z on a box around 0 has the solutions of X is Y*Z.".
:- test mul_all(B, S) : (B = b(-10,10,-4,2,-1,5)) => (S = same)
   # "X #= Y*Z on a box of mixed signs has the solutions of X is Y*Z.".
:- test mul_all(B, S) : (B = b(-30,30,-6,-1,-6,-1)) => (S = same)
   # "X #= Y*Z on negative factors has the solutions of X is Y*Z.".
:- test mul_all(B, S) : (B = b(-7,-1,-4,4,1,3)) => (S = same)
   # "X #= Y*Z on a negative product has the solutions of X is Y*Z.".
mul_all(b(L1,H1,L2,H2,L3,H3), S) :-
    findall([X,Y,Z],
            (X in L1..H1, Y in L2..H2, Z in L3..H3, X #= Y*Z, label([X,Y,Z])),
            S0),
    sort(S0, S1),
    findall([X,Y,Z],
            (between(L2,H2,Y), between(L3,H3,Z), X is Y*Z,
             X >= L1, X =< H1),
            T0),
    sort(T0, T1),
    ( S1 == T1 -> S = same ; S = differ(S1, T1) ).

:- test mul_const_all(C, S) : (C = -3) => (S = same)
   # "X #= C*Y with a negative C has the solutions of X is C*Y.".
:- test mul_const_all(C, S) : (C = 0) => (S = same)
   # "X #= C*Y with C = 0 has the solutions of X is C*Y.".
:- test mul_const_all(C, S) : (C = 5) => (S = same)
   # "X #= C*Y with a positive C has the solutions of X is C*Y.".
mul_const_all(C, S) :-
    findall([X,Y], (X in -10..10, Y in -4..4, X #= C*Y, label([X,Y])), S0),
    sort(S0, S1),
    findall([X,Y], (between(-4,4,Y), X is C*Y, X >= -10, X =< 10), T0),
    sort(T0, T1),
    ( S1 == T1 -> S = same ; S = differ(S1, T1) ).

% ---------------------------------------------------------------------------
% Reflection

:- test refl_hole(R) => (R = [1\/3, 2]) # "Domain and size with a hole.".
refl_hole([D, S]) :- X in 1..3, X #\= 2, fd_dom(X, D), fd_size(X, S).

:- test refl_bounds(R) => (R = [inf, 3, inf, 3])
   # "Bounds of an unbounded domain, with both spellings.".
refl_bounds([M1, U1, M2, U2]) :-
    X in inf..3, fd_min(X, M1), fd_max(X, U1), fd_inf(X, M2), fd_sup(X, U2).

:- test refl_unions(D) => (D = (1..3)\/5\/(7..9))
   # "Unions are nested to the left.".
refl_unions(D) :- X in ((1..3)\/5)\/(7..9), fd_dom(X, D).

:- test refl_size_unbounded(S) => (S = sup) # "Size of an infinite domain.".
refl_size_unbounded(S) :- X in 0..sup, fd_size(X, S).

:- test refl_int(R) => (R = [3..3, 1, 3, 3]) # "Reflection on an integer.".
refl_int([D, S, M, U]) :-
    fd_dom(3, D), fd_size(3, S), fd_min(3, M), fd_max(3, U).

:- test refl_fresh(R) => (R = [inf..sup, sup, inf, sup])
   # "Reflection on a fresh variable, which stays fresh.".
refl_fresh([D, S, M, U]) :-
    fd_dom(X, D), fd_size(X, S), fd_min(X, M), fd_max(X, U), \+ fd_var(X).

:- test fd_var_dom # "A variable with a domain is an FD variable.".
fd_var_dom :- X in 1..3, fd_var(X).

:- test fd_var_constraint # "A variable in a constraint is an FD variable.".
fd_var_constraint :- X #> Y, fd_var(X), fd_var(Y).

:- test fd_var_int + fails # "An integer is not an FD variable.".
fd_var_int :- fd_var(3).

:- test fd_var_fresh + fails # "A fresh variable is not an FD variable.".
fd_var_fresh :- fd_var(_).

:- test refl_err(E) => (E = error(type_error(integer, a),
                                  'clpfd_rt:fd_dom'/2-1))
   # "Reflection on a non-integer raises.".
refl_err(E) :- err(fd_dom(a, _), E).

% ---------------------------------------------------------------------------
% Other functions

:- test fun_val(G, X) : (G = (X #= 7 // 2)) => (X = 3)
   # "// truncates.".
:- test fun_val(G, X) : (G = (X #= -7 // 2)) => (X = -3)
   # "// truncates negative quotients.".
:- test fun_val(G, X) : (G = (X #= div(-7, 2))) => (X = -4)
   # "div/2 is floored.".
:- test fun_val(G, X) : (G = (X #= -7 mod 2)) => (X = 1)
   # "mod has the sign of the divisor.".
:- test fun_val(G, X) : (G = (X #= -7 rem 2)) => (X = -1)
   # "rem has the sign of the dividend.".
:- test fun_val(G, X) : (G = (X #= abs(-3) + min(2, 5) - max(1, 0)))
   => (X = 4) # "abs/1, min/2 and max/2.".
:- test fun_val(G, X) : (G = (X #= 2^10)) => (X = 1024)
   # "Exponentiation.".
:- test fun_val(G, X) : (G = (X #= 2^100))
   => (X = 1267650600228229401496703205376)
   # "Exponentiation with bignums.".
:- test fun_val(G, X) : (G = (X #= 0^0)) => (X = 1) # "0^0 is 1.".
:- test fun_val(G, X) : (G = (X #= (-1)^(-3))) => (X = -1)
   # "A negative exponent of -1.".
fun_val(G, _X) :- call(G).

:- test fun_fails(G) : (G = (_ #= 7 // 0)) + fails # "// by 0 fails.".
:- test fun_fails(G) : (G = (_ #= 7 mod 0)) + fails # "mod by 0 fails.".
:- test fun_fails(G) : (G = (_ #= 2^(-1))) + fails
   # "2^(-1) is not an integer.".
:- test fun_fails(G) : (G = (_^2 #= 10)) + fails
   # "10 is not a square.".
fun_fails(G) :- call(G).

:- test fun_compiled(X) => (X = 2) # "A compiled mod.".
fun_compiled(X) :- Y in 10..20, X #= Y mod 5, Y = 17.

:- test fun_dom(G, D) : (G = (abs(X) #= 3, fd_dom(X, D)))
   => (D = -3\/3) # "The base of abs/1 has a hole.".
:- test fun_dom(G, D) : (G = (X^2 #= 9, fd_dom(X, D)))
   => (D = -3\/3) # "The base of an even power has a hole.".
:- test fun_dom(G, D) : (G = (Z in -30..70, X^3 #= Z, fd_dom(X, D)))
   => (D = -3..4) # "The base of an odd power.".
:- test fun_dom(G, D) : (G = (Q in 0..10, 3 #= Q // 2, fd_dom(Q, D)))
   => (D = 6..7) # "The dividend of // by a constant.".
:- test fun_dom(G, D) : (G = (3 #= div(Q, -2), fd_dom(Q, D)))
   => (D = -7 .. -6) # "The dividend of div/2 by a negative constant.".
:- test fun_dom(G, D) : (G = (min(A, _) #= 3, fd_dom(A, D)))
   => (D = 3..sup) # "The arguments of min/2.".
:- test fun_dom(G, D) : (G = (max(A, _) #= 3, fd_dom(A, D)))
   => (D = inf..3) # "The arguments of max/2.".
:- test fun_dom(G, D) : (G = (Z in 0..100, R #= Z mod 7, fd_dom(R, D)))
   => (D = 0..6) # "The values of mod.".
:- test fun_dom(G, D) : (G = (Y in -3..3, _ #= _ // Y, fd_dom(Y, D)))
   => (D = (-3 .. -1)\/(1..3)) # "A divisor is not 0.".
:- test fun_dom(G, D) : (G = (E in 0..3, V #= 2^E, fd_dom(V, D)))
   => (D = 1..8) # "A power with a variable exponent.".
fun_dom(G, _D) :- call(G).

:- test fun_all(F, B, S) : (F = (//), B = b(-7,7,-3,3,-8,8)) => (S = same)
   # "// on a box around 0 has the solutions of is/2.".
:- test fun_all(F, B, S) : (F = div, B = b(-9,-1,-4,4,-10,10)) => (S = same)
   # "div/2 on a box has the solutions of is/2.".
:- test fun_all(F, B, S) : (F = mod, B = b(-7,7,-3,3,-8,8)) => (S = same)
   # "mod on a box has the solutions of is/2.".
:- test fun_all(F, B, S) : (F = rem, B = b(-5,5,-5,-1,-6,6)) => (S = same)
   # "rem on a box has the solutions of is/2.".
:- test fun_all(F, B, S) : (F = min, B = b(-7,7,-3,3,-8,8)) => (S = same)
   # "min/2 on a box has the solutions of is/2.".
:- test fun_all(F, B, S) : (F = max, B = b(-9,-1,-4,4,-10,10)) => (S = same)
   # "max/2 on a box has the solutions of is/2.".
:- test fun_all(F, B, S) : (F = (^), B = b(-3,3,-2,3,-30,30)) => (S = same)
   # "^ on a box with negative exponents has the solutions of is/2.".
:- test fun_all(F, B, S) : (F = (^), B = b(-2,5,0,3,-10,130)) => (S = same)
   # "^ on a box has the solutions of is/2.".
fun_all(F, b(L1,H1,L2,H2,L3,H3), S) :-
    findall([X,Y,Z],
            (X in L1..H1, Y in L2..H2, Z in L3..H3,
             fun_post(F, X, Y, Z), label([X,Y,Z])),
            S0),
    sort(S0, S1),
    findall([X,Y,Z],
            (between(L1,H1,X), between(L2,H2,Y), fun_eval(F, X, Y, Z),
             Z >= L3, Z =< H3),
            T0),
    sort(T0, T1),
    ( S1 == T1 -> S = same ; S = differ(S1, T1) ).

:- pred fun_post(F, X, Y, Z) # "Posts @tt{@var{Z} #= @var{F}(@var{X},
   @var{Y})}.".
fun_post(//, X, Y, Z) :- Z #= X // Y.
fun_post(div, X, Y, Z) :- Z #= div(X, Y).
fun_post(mod, X, Y, Z) :- Z #= X mod Y.
fun_post(rem, X, Y, Z) :- Z #= X rem Y.
fun_post(min, X, Y, Z) :- Z #= min(X, Y).
fun_post(max, X, Y, Z) :- Z #= max(X, Y).
fun_post(^, X, Y, Z) :- Z #= X ^ Y.

:- pred fun_eval(F, X, Y, Z) # "@var{Z} is @var{F}(@var{X}, @var{Y}) for
   integers; fails where it is not an integer.".
fun_eval(//, X, Y, Z) :- Y =\= 0, Z is X // Y.
fun_eval(div, X, Y, Z) :- Y =\= 0, Z is (X - X mod Y) // Y.
fun_eval(mod, X, Y, Z) :- Y =\= 0, Z is X mod Y.
fun_eval(rem, X, Y, Z) :- Y =\= 0, Z is X rem Y.
fun_eval(min, X, Y, Z) :- Z is min(X, Y).
fun_eval(max, X, Y, Z) :- Z is max(X, Y).
fun_eval(^, X, Y, Z) :-
    ( Y >= 0 -> Z is X^Y
    ; X =:= 1 -> Z = 1
    ; X =:= -1 -> ( Y mod 2 =:= 0 -> Z = 1 ; Z = -1 )
    ).

:- test abs_all(B, S) : (B = a(-6,6,2,4)) => (S = same)
   # "abs/1 on a box has the solutions of is/2.".
abs_all(a(L1,H1,L2,H2), S) :-
    findall([X,Z], (X in L1..H1, Z in L2..H2, Z #= abs(X), label([X,Z])), S0),
    sort(S0, S1),
    findall([X,Z], (between(L1,H1,X), Z is abs(X), Z >= L2, Z =< H2), T0),
    sort(T0, T1),
    ( S1 == T1 -> S = same ; S = differ(S1, T1) ).

% ---------------------------------------------------------------------------
% Distance disequality, abs(X-Y) #\= C

:- test absdiff_dom(D) => (D = ((1..2)\/(4..6))\/(8..9))
   # "abs(X-Y) #\\= C removes the values at distance C of a known X.".
absdiff_dom(D) :-
    X in 1..9, Y in 1..9, abs(X-Y) #\= 2, X = 5, fd_dom(Y, D).

:- test absdiff_dom_left(D) => (D = ((1..2)\/(4..6))\/(8..9))
   # "C #\\= abs(X-Y) removes the values at distance C of a known Y.".
absdiff_dom_left(D) :-
    X in 1..9, Y in 1..9, 2 #\= abs(X-Y), Y = 5, fd_dom(X, D).

:- test absdiff_dom_rt(G, X, Y, D) : (G = (abs(X-Y) #\= 2))
   => (D = ((1..2)\/(4..6))\/(8..9))
   # "abs(X-Y) #\\= C prunes as well at run time.".
:- test absdiff_dom_rt(G, X, Y, D) : (G = (2 #\= abs(X-Y)))
   => (D = ((1..2)\/(4..6))\/(8..9))
   # "C #\\= abs(X-Y) prunes as well at run time.".
absdiff_dom_rt(G, X, Y, D) :-
    X in 1..9, Y in 1..9, call(G), X = 5, fd_dom(Y, D).

:- test absdiff_all(R, S) : (R = -1 .. -1) => (S = same)
   # "abs(X-Y) #\\= C with a negative C has all the solutions.".
:- test absdiff_all(R, S) : (R = 0..0) => (S = same)
   # "abs(X-Y) #\\= 0 has the solutions of X =\\= Y.".
:- test absdiff_all(R, S) : (R = 2..2) => (S = same)
   # "abs(X-Y) #\\= C has the solutions of is/2.".
:- test absdiff_all(R, S) : (R = 0..2) => (S = same)
   # "abs(X-Y) #\\= C with an FD variable C has the solutions of is/2.".
absdiff_all(R, S) :-
    findall([X,Y,C], (X in -2..3, Y in -2..3, C in R, abs(X-Y) #\= C,
                      label([X,Y,C])), S0),
    sort(S0, S1),
    R = CL..CH,
    findall([X,Y,C], (between(-2,3,X), between(-2,3,Y), between(CL,CH,C),
                      abs(X-Y) =\= C), T0),
    sort(T0, T1),
    ( S1 == T1 -> S = same ; S = differ(S1, T1) ).

:- test absdiff_expr(L) => (L = [1,3,4,5])
   # "The arguments of abs(X-Y) #\\= C can be expressions.".
absdiff_expr(L) :-
    X in 1..5, abs(X+1 - 2*Y) #\= 3, Y = 3, findall(X, label([X]), L).

:- test absdiff_err(E) => (E = error(type_error(evaluable, a/0),
                                     'clpfd_rt:#\\='/2-1))
   # "An error in abs(X-Y) has the context of its argument.".
absdiff_err(E) :- A = a, err(abs(_ - A) #\= 1, E).

:- test absdiff_err_rt(G, E) : (G = (abs(_ - a) #\= 1))
   => (E = error(type_error(evaluable, a/0), 'clpfd_rt:#\\='/2-1))
   # "An error in abs(X-Y), run time.".
:- test absdiff_err_rt(G, E) : (G = (1 #\= abs(_ - a)))
   => (E = error(type_error(evaluable, a/0), 'clpfd_rt:#\\='/2-2))
   # "An error in abs(X-Y) on the right, run time.".
:- test absdiff_err_rt(G, E) : (G = (abs(_ - _) #\= 1.0))
   => (E = error(type_error(integer, 1.0), 'clpfd_rt:#\\='/2-2))
   # "An error in the distance, run time.".
absdiff_err_rt(G, E) :- err(G, E).

:- test absdiff_copy(S) => (S = same)
   # "A copy keeps abs(X-Y) #\\= C.".
absdiff_copy(S) :-
    copy_same((X in 1..4, Y in 1..4, abs(X-Y) #\= 1), [X,Y], S).

:- test queens_abs(N, C) : (N = 6) => (C = 4)
   # "N-queens with abs(X-Y) #\\= D for the diagonals, N = 6.".
:- test queens_abs(N, C) : (N = 8) => (C = 92)
   # "N-queens with abs(X-Y) #\\= D for the diagonals, N = 8.".
queens_abs(N, C) :-
    findall(Qs, queens_abs_(N, Qs), L),
    length(L, C).

queens_abs_(N, Qs) :-
    length(Qs, N),
    domain(Qs, 1, N),
    safe_abs(Qs),
    labeling([ff], Qs).

safe_abs([]).
safe_abs([Q|Qs]) :- safe_abs_(Qs, Q, 1), safe_abs(Qs).

safe_abs_([], _, _).
safe_abs_([Q|Qs], Q0, D0) :-
    Q0 #\= Q,
    abs(Q0 - Q) #\= D0,
    D1 #= D0 + 1,
    safe_abs_(Qs, Q0, D1).

% ---------------------------------------------------------------------------
% Reification and propositional connectives

:- test reif(G, B) : (G = (X in 1..3, (X #= 1) #<==> B, X #= 1)) => (B = 1)
   # "A reified equality that becomes true.".
:- test reif(G, B) : (G = (X in 1..3, (X #= 1) #<==> B, X #\= 1)) => (B = 0)
   # "A reified equality that becomes false.".
:- test reif(G, B) : (G = (X in 1..3, X #\= 2, (X #= 2) #<==> B)) => (B = 0)
   # "A hole makes a reified equality false.".
:- test reif(G, B) : (G = (X in 0..4, (X #< 5) #<==> B)) => (B = 1)
   # "A reified relation entailed by the bounds.".
:- test reif(G, B) : (G = (X in 0..4, (X #>= 5) #<==> B)) => (B = 0)
   # "A reified relation excluded by the bounds.".
:- test reif(G, B) : (G = ((X in 1..3) #<==> B, X = 5)) => (B = 0)
   # "A reified domain.".
:- test reif(G, B) : (G = (X in 2..3, (X in 1..3) #<==> B)) => (B = 1)
   # "A reified domain entailed by the domain.".
:- test reif(G, B) : (G = (X in 0..10, (X*X #> 50) #<==> B, X = 8))
   => (B = 1) # "A reified relation between expressions.".
:- test reif(G, B) : (G = (((X #= 1) #/\ (Y #= 2)) #<==> B, X = 1, Y = 2))
   => (B = 1) # "A reified conjunction.".
:- test reif(G, B) : (G = (X in 1..3, (X #= 1) #<=> B, X = 1)) => (B = 1)
   # "#<=> is #<==>.".
reif(G, _B) :- call(G).

:- test reif_dom(G, D) : (G = (X in 1..3, (X #= 1) #<==> B, fd_dom(B, D)))
   => (D = 0..1) # "A truth value is in 0..1.".
:- test reif_dom(G, D) : (G = (X in 0..10, (X #< 5) #<==> B, B = 0,
                               fd_dom(X, D)))
   => (D = 5..10) # "A false reified relation posts its negation.".
:- test reif_dom(G, D) : (G = (X in 0..10, (X in 3..5) #<==> B, B = 0,
                               fd_dom(X, D)))
   => (D = (0..2)\/(6..10)) # "A false reified domain posts its complement.".
:- test reif_dom(G, D) : (G = (X in 0..10, (X in 5..sup) #<==> B, B = 0,
                               fd_dom(X, D)))
   => (D = 0..4) # "The complement of an unbounded domain.".
:- test reif_dom(G, D) : (G = (X in 1..3, Y in 1..3, X #= 1 #\/ Y #= 1,
                               fd_dom(X, D)))
   => (D = 1..3) # "A disjunction does not bind its arguments.".
reif_dom(G, _D) :- call(G).

:- test conn(G, X) : (G = (X in 1..3, Y in 1..3, X #= 1 #\/ Y #= 1, Y = 2))
   => (X = 1) # "A disjunction propagates.".
:- test conn(G, X) : (G = ((X #= 0) #<== (Y #> 2), Y = 5)) => (X = 0)
   # "#<== is reverse implication.".
:- test conn(G, X) : (G = ((Y #> 2) #==> (X #= 0), Y = 5)) => (X = 0)
   # "#==> is implication.".
:- test conn(G, X) : (G = ((Y #> 2) #=> (X #= 0), Y = 5)) => (X = 0)
   # "#=> is #==>.".
:- test conn(G, X) : (G = ((X #= 0) #<= (Y #> 2), Y = 5)) => (X = 0)
   # "#<= is #<==.".
:- test conn(G, X) : (G = (#\ X)) => (X = 0) # "Negation.".
:- test conn(G, X) : (G = (B #\ X, B = 1)) => (X = 0) # "Exclusive or.".
conn(G, _X) :- call(G).

:- test reif_undefined + fails
   # "An undefined expression in a reified constraint fails.".
reif_undefined :- (_ #= 1 // Z) #<==> _, Z = 0.

:- test reif_err(G, E) : (G = (_ #<==> 2))
   => (E = error(domain_error(clpfd_reifiable_expression, 2),
                 'clpfd_rt:#<==>'/2))
   # "An integer other than 0 and 1 is not a Boolean expression.".
:- test reif_err(G, E) : (G = (foo #\/ _))
   => (E = error(domain_error(clpfd_reifiable_expression, foo),
                 'clpfd_rt:#\\/'/2))
   # "An atom is not a Boolean expression.".
reif_err(G, E) :- err(G, E).

:- test conn_ops(T) => (T = '#<==>'('#\\/'(a #= 1, '#/\\'(b #= 2, c #= 3)), d))
   # "Priorities of #<==>, #\\/ and #/\\.".
conn_ops(T) :- T = (a #= 1 #\/ b #= 2 #/\ c #= 3 #<==> d).

:- test conn_ops2(T) => (T = '#==>'('#/\\'('#\\'(a), b), '#\\'(c, d)))
   # "Priorities of #==>, #\\ and prefix #\\.".
conn_ops2(T) :- T = (#\ a #/\ b #==> c #\ d).

:- test reif_rel(R, S) : (R = eq) => (S = same)
   # "A reified #= is true exactly when the relation holds.".
:- test reif_rel(R, S) : (R = ne) => (S = same)
   # "A reified #\\= is true exactly when the relation holds.".
:- test reif_rel(R, S) : (R = lt) => (S = same)
   # "A reified #< is true exactly when the relation holds.".
:- test reif_rel(R, S) : (R = le) => (S = same)
   # "A reified #=< is true exactly when the relation holds.".
:- test reif_rel(R, S) : (R = gt) => (S = same)
   # "A reified #> is true exactly when the relation holds.".
:- test reif_rel(R, S) : (R = ge) => (S = same)
   # "A reified #>= is true exactly when the relation holds.".
reif_rel(R, S) :-
    findall([X,Y,B],
            (X in -2..2, Y in -2..2, reif_post(R, X, Y, C), C #<==> B,
             label([X,Y,B])),
            S0),
    sort(S0, S1),
    findall([X,Y,B],
            (X in -2..2, Y in -2..2, B in 0..1, reif_post(R, X, Y, C),
             C #<==> B, label([B,X,Y])),
            S2),
    sort(S2, S3),
    findall([X,Y,B],
            (between(-2,2,X), between(-2,2,Y),
             ( reif_holds(R, X, Y) -> B = 1 ; B = 0 )),
            T0),
    sort(T0, T1),
    ( S1 == T1, S3 == T1 -> S = same ; S = differ(S1, S3, T1) ).

:- pred reif_post(R, X, Y, C) # "@var{C} is the relation @var{R}
   between @var{X} and @var{Y}.".
reif_post(eq, X, Y, (X #= Y)).
reif_post(ne, X, Y, (X #\= Y)).
reif_post(lt, X, Y, (X #< Y)).
reif_post(le, X, Y, (X #=< Y)).
reif_post(gt, X, Y, (X #> Y)).
reif_post(ge, X, Y, (X #>= Y)).

:- pred reif_holds(R, X, Y) # "The relation @var{R} holds between the
   integers @var{X} and @var{Y}.".
reif_holds(eq, X, Y) :- X =:= Y.
reif_holds(ne, X, Y) :- X =\= Y.
reif_holds(lt, X, Y) :- X < Y.
reif_holds(le, X, Y) :- X =< Y.
reif_holds(gt, X, Y) :- X > Y.
reif_holds(ge, X, Y) :- X >= Y.

:- test conn_table(K, S) : (K = and) => (S = same)
   # "Truth table of #/\\.".
:- test conn_table(K, S) : (K = or) => (S = same)
   # "Truth table of #\\/.".
:- test conn_table(K, S) : (K = xor) => (S = same)
   # "Truth table of #\\.".
:- test conn_table(K, S) : (K = imp) => (S = same)
   # "Truth table of #==>.".
:- test conn_table(K, S) : (K = rimp) => (S = same)
   # "Truth table of #<==.".
:- test conn_table(K, S) : (K = eqv) => (S = same)
   # "Truth table of #<==>.".
conn_table(K, S) :-
    findall([P,Q,B], (conn_expr(K, P, Q, E), E #<==> B, label([P,Q,B])), S0),
    sort(S0, S1),
    findall([P,Q,B],
            (member(P, [0,1]), member(Q, [0,1]), conn_value(K, P, Q, B)),
            T0),
    sort(T0, T1),
    ( S1 == T1 -> S = same ; S = differ(S1, T1) ).

:- pred conn_expr(K, P, Q, E) # "@var{E} is the connective @var{K}
   applied to @var{P} and @var{Q}.".
conn_expr(and, P, Q, (P #/\ Q)).
conn_expr(or, P, Q, (P #\/ Q)).
conn_expr(xor, P, Q, (P #\ Q)).
conn_expr(imp, P, Q, (P #==> Q)).
conn_expr(rimp, P, Q, (P #<== Q)).
conn_expr(eqv, P, Q, (P #<==> Q)).

:- pred conn_value(K, P, Q, V) # "@var{V} is the truth value of the
   connective @var{K} for the truth values @var{P} and @var{Q}.".
conn_value(and, P, Q, V) :- V is P*Q.
conn_value(or, P, Q, V) :- V is max(P, Q).
conn_value(xor, P, Q, V) :- V is (P + Q) mod 2.
conn_value(imp, P, Q, V) :- V is max(1 - P, Q).
conn_value(rimp, P, Q, V) :- V is max(1 - Q, P).
conn_value(eqv, P, Q, V) :- V is 1 - abs(P - Q).

% ---------------------------------------------------------------------------
% Attribute goals

:- pred call_all(Gs) # "Calls the goals @var{Gs}.".
call_all([]).
call_all([G|Gs]) :- call(G), call_all(Gs).

:- pred copy_same(G, Vs, S) # "After @var{G}, the variables @var{Vs}
   have the same solutions as a copy of them made with
   @pred{copy_term/3} and its goals (@var{S} is @tt{same}).".
:- meta_predicate copy_same(goal, ?, ?).
copy_same(G, Vs, S) :-
    call(G),
    findall(Vs, label(Vs), S0),
    copy_term(Vs, Cs, Gs),
    call_all(Gs),
    findall(Cs, label(Cs), S1),
    ( S0 == S1 -> S = same ; S = differ(S0, S1) ).

:- test copy_rel(S) => (S = same)
   # "A copy keeps a relation, not only the domains.".
copy_rel(S) :- copy_same((A in 1..9, B in 1..9, A #= B+1), [A,B], S).

:- test copy_rel_fails + fails
   # "A copy rejects what the original rejects.".
copy_rel_fails :-
    A in 1..9, B in 1..9, A #= B+1,
    copy_term([A,B], [C,D], Gs), call_all(Gs),
    call((C = 2, D = 9)).

:- test copy_one(S) => (S = same)
   # "A copy of one variable keeps the domains of the others.".
copy_one(S) :- copy_same((A in 1..9, B in 1..3, B #\= 2, A #= B+1), [A], S).

:- test copy_bound(S) => (S = same)
   # "A constraint is kept when one of its variables is bound.".
copy_bound(S) :- copy_same((X in 0..20, Y in 1..3, Z in 0..9, X #= Y*Z, Y = 3),
                           [X,Z], S).

:- test copy_ground(Gs) => (Gs = [])
   # "A constraint whose variables are bound is not kept.".
copy_ground(Gs) :- X #= Y+1, Y = 3, copy_term(X, _, Gs).

:- test copy_alldiff(S) => (S = same) # "A copy keeps all_different/1.".
copy_alldiff(S) :-
    copy_same((L = [X,Y,Z], X in 1..3, Y in 1..3, Z in 1..3, all_different(L)),
              [X,Y,Z], S).

:- test copy_reif(S) => (S = same) # "A copy keeps a reified constraint.".
copy_reif(S) :- copy_same((X in 1..3, (X #= 1) #<==> B), [X,B], S).

:- test copy_unified(S) => (S = same)
   # "A copy keeps the constraints of unified variables.".
copy_unified(S) :-
    copy_same((X in 1..5, Y in 1..5, Z in 1..5, X #> Y, Y #> Z, X = W),
              [W,Z], S).

:- test copy_rt(S) => (S = same)
   # "A copy keeps a constraint posted at run time.".
copy_rt(S) :-
    copy_same((X in 1..4, Y in 1..4, G = (X #> Y), call(G)), [X,Y], S).

:- test copy_twice(N) => (N = 2) # "Two copies give the same goals.".
copy_twice(N) :-
    X in 1..3, X #> _,
    copy_term(X, _, G1), copy_term(X, _, G2),
    length(G1, N1), length(G2, N2),
    ( N1 == N2 -> N = 2 ; N = 0 ).
