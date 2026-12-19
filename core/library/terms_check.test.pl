:- module(_, [], [assertions, nativeprops]).

:- doc(title, "Tests for terms_check.pl").

% (subsumes_term/2 of ISO Cor.2 is tested in the iso_tests bundle)

:- use_module(library(terms_check), [instance/2, subsumes_term/2, variant/2]).
:- use_module(library(attr/attr_rt), [put_attr/3]).
:- use_module(library(lists), [member/2]).
:- use_module(engine(hiord_rt), [call/1]).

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

:- export(variants/0).
:- test variants + not_fails
   # "Variants, also when the terms share variables".
variants :-
    variant(f(A,g(B),A), f(_C,g(A),_C)),
    variant(f(A,B), f(B,A)),
    variant(f(_,A), f(A,_)),
    variant(f(1,2.5,x), f(1,2.5,x)),
    \+ variant(f(_,_), f(A,A)),
    \+ variant(f(A,A), f(_,_)),
    \+ variant(f(_,A), f(A,A)),
    \+ variant(f(_,0), f(_,_)),
    \+ variant(_, a).

% (no hook is called: there is none in this module)
:- export(variant_attr/0).
:- test variant_attr + (not_fails, no_exception)
   # "Attributed variables are like the others for variant/2".
variant_attr :-
    put_attr(A, no_hooks, a), put_attr(B, no_hooks, b),
    variant(f(A,A), f(B,B)), variant(A, _), variant(_, A),
    \+ variant(f(A,A), f(A,B)),
    A \== B.

:- export(equivalences/0).
:- test equivalences + not_fails
   # "Definition of instance/2 and subsumes_term/2 with each other, as in
      the manual".
equivalences :-
    \+ ( pair(G, S), \+ same_answers(G, S) ).

same_answers(G, S) :-
    answer(subsumes_term(G, S), A), answer(instance(S-S, G-S), A),
    answer(instance(S, G), B),
    copy_term(G, G1), answer(subsumes_term(G1, S), B).

:- meta_predicate answer(goal, ?).
answer(G, A) :- ( \+ G -> A0 = no ; A0 = yes ), A = A0.

% (all the pairs of these terms, that share variables)
pair(G, S) :- Ts = [X, Y, 0, g(X), g(g(X)), f(X,X), f(X,Y), f(Y,X), f(Y,0), f(g(X),Y)],
    member(G, Ts), member(S, Ts).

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
