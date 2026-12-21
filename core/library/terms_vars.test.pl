:- module(_, [], [assertions, nativeprops]).

:- doc(title, "Tests for terms_vars.pl").

:- use_module(library(terms_vars), [term_variables/2, term_variables/3]).
:- use_module(library(attr/attr_rt), [put_attr/3, get_attr/3]).
:- use_module(library(lists), [length/2]).

% ---------------------------------------------------------------------------
% term_variables/2,3

:- export(tv_order/0).
:- test tv_order + not_fails
   # "The variables in left-to-right depth-first order, without
      repetitions".
tv_order :-
    term_variables(f(X, g(Y, X), [Z|Y], W), L),
    L == [X, Y, Z, W].

:- export(tv_atomic/0).
:- test tv_atomic + not_fails
   # "An atomic term (also a bignum or a float) has no variables".
tv_atomic :-
    term_variables(a, []),
    term_variables(12345678901234567890123, []),
    term_variables(1.5, []),
    term_variables(f(a, 1.5, 12345678901234567890123), []).

:- export(tv_var/0).
:- test tv_var + not_fails
   # "A variable has itself".
tv_var :-
    term_variables(X, L),
    L == [X].

:- export(tv_tail/0).
:- test tv_tail + not_fails
   # "term_variables/3 ends the list in the given tail".
tv_tail :-
    term_variables(f(X, Y), L, T),
    L = [A, B|T1],
    A == X, B == Y, T1 == T.

:- export(tv_free_after/0).
:- test tv_free_after + not_fails
   # "The variables are still free afterwards".
tv_free_after :-
    T = f(X, g(Y)),
    term_variables(T, _),
    var(X), var(Y), X \== Y.

:- export(tv_attributed/0).
:- test tv_attributed + not_fails
   # "An attributed variable is listed and keeps its attribute (which
      is not visited)".
tv_attributed :-
    put_attr(X, m, a(Y)),
    term_variables(f(X), L),
    L == [X],
    get_attr(X, m, A), A == a(Y).

:- export(tv_cyclic/0).
:- test tv_cyclic + not_fails
   # "A cyclic term ends".
tv_cyclic :-
    T = f(X, T, Y),
    term_variables(T, L),
    L == [X, Y],
    C = [Z|C],
    term_variables(C, L2),
    L2 == [Z].

:- export(tv_big/0).
:- test tv_big + not_fails
   # "A term with more variables than the free heap and trail (from
      50,000 to about 3,000,000 variables)".
tv_big :-
    tv_sizes(50000, 3000000).

tv_sizes(N, Max) :- N > Max, !.
tv_sizes(N, Max) :-
    length(Vs, N),
    T =.. [f|Vs],
    term_variables(T, L),
    L == Vs,
    N1 is N*13//10,
    tv_sizes(N1, Max).

:- export(tv_deep/0).
:- test tv_deep + not_fails
   # "A deep list (the last argument is not recursive)".
tv_deep :-
    length(L, 1000000),
    term_variables(L, L2),
    L2 == L.
