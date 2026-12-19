:- module(_, [], [assertions, nativeprops]).

:- doc(title, "Tests for terms_check.pl").

% (subsumes_term/2 of ISO Cor.2 is tested in the iso_tests bundle)

:- use_module(library(terms_check), [instance/2, subsumes_term/2]).

:- export(instance_yes/0).
:- test instance_yes + not_fails
   # "Instances, also when the terms share variables".
instance_yes :-
    instance(f(a,b), f(_,_)),
    instance(f(A,A), f(_,_)),
    instance(f(_,_), f(_,_)),
    instance(g(f(B)), g(B)),
    instance(f(C,D), f(D,C)),
    instance([1,2.5,"s",100000000000000000000], [_,_,_,_]).

:- export(instance_no/0).
:- test instance_no + not_fails
   # "Not instances; integers are not taken for variables".
instance_no :-
    \+ instance(f(_,_), f(X,X)),
    \+ instance(_, a),
    \+ instance(f(_,0), f(Y,Y)),
    \+ instance(f(0,_), f(Z,Z)),
    \+ instance(f(_,_,1), f(_,V,V)),
    \+ instance(f(_,g(_)), f(W,W)).

:- export(instance_shared/0).
:- test instance_shared + not_fails
   # "Variables in both terms are different ones for instance/2".
instance_shared :-
    instance(f(X,X), f(_,X)),
    instance(f(X,Y), f(Y,X)),
    T = f(X,g(Y),X), instance(T, T),
    \+ instance(f(_,X), f(X,X)),
    \+ instance(f(Y,X,X), f(X,X,Y)),
    \+ instance(f(g(X),b), f(g(X),X)).

% Many variables, on the heap and in the trail, and all unbound after it
:- export(many_vars/0).
:- test many_vars + not_fails # "Long terms; no variable stays bound".
many_vars :-
    vars(100000, Xs), vars(100000, Ys),
    subsumes_term(Xs, Ys),
    subsumes_term(Xs, Xs),
    instance(f(Ys,Ys), f(Xs,Xs)),
    \+ instance(f(Xs,Ys), f(Ys,Ys)),
    \+ subsumes_term([a|Xs], [_|Ys]),
    all_vars(Xs), all_vars(Ys).

vars(0, []) :- !.
vars(N, [_|Xs]) :- N1 is N-1, vars(N1, Xs).

all_vars([]).
all_vars([X|Xs]) :- var(X), all_vars(Xs).
