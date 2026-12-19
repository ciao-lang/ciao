:- module(terms_check, [], [noprelude, assertions, regtypes, nortchecks]).

:- doc(title,"Term checking utilities").
:- doc(author,"The Ciao Development Team").

:- doc(module,"This module implements a basic set of term checking
   utilities. None of the checks binds any variable.

   @section{Is a term more general than another one?}

   Two predicates check it, with the arguments in different order. They
   only differ when some variable occurs in both terms:

   @begin{itemize}

   @item @tt{subsumes_term(General, Specific)} (ISO) takes it as the same
     variable in both. It tells whether @tt{General = Specific} would
     leave @tt{Specific} as it is. Use it before unifying both terms.

   @item @tt{instance(Specific, General)} takes it as two different
     variables, as if @tt{General} was renamed first. It tells whether
     @tt{Specific} is a particular case of @tt{General}. Use it to
     compare terms as patterns, and as a property in assertions (e.g.,
     @tt{=> instance(X, f(_,_))}).

   @end{itemize}

   None of them tells whether @tt{Specific} has the very same variables
   as @tt{General}: that is @pred{==/2}. In particular, the property
   @tt{instance(X, f(Y))} in an assertion only says that @tt{X} is of the
   form @tt{f(_)}, not that its argument is the variable @tt{Y} of the
   head.

   For example:

@begin{verbatim}
?- subsumes_term(f(A,B), f(a,C)).   % yes
?- instance(f(a,C), f(A,B)).        % yes

?- subsumes_term(g(X), g(f(X))).    % no: X = f(X) would change g(f(X))
?- instance(g(f(X)), g(X)).         % yes: g(f(X)) is a case of g(_)

?- T = f(Z), instance(T, f(Y)).     % yes
?- T = f(Z), T == f(Y).             % no: Z and Y are different
@end{verbatim}

   When no variable occurs in both terms they give the same answer, and
   @pred{instance/2} can be faster: it visits @tt{Specific} only as far
   as @tt{General} goes. If some variable of @tt{General} matches another
   term, @pred{subsumes_term/2} also visits the whole @tt{Specific}, to
   see that the variable is not there.

   Each predicate can be defined with the other one (these definitions
   are equivalent, but slower):

@begin{verbatim}
instance(S, G)      :- copy_term(G, G1), subsumes_term(G1, S).
subsumes_term(G, S) :- instance(S-S, G-S).
@end{verbatim}

   In the first one, @tt{G1} has no variable in common with @tt{S}. In
   the second one, the same replacement of variables has to make @tt{G}
   identical to @tt{S} and leave @tt{S} as it is.").

:- use_module(engine(basiccontrol)).
:- use_module(engine(term_basic)).
:- use_module(engine(term_typing)).
:- use_module(engine(term_compare)).
:- use_module(engine(arithmetic)).

:- if(defined(optim_comp)).
:- '$native_include_c_source'(engine(terms_check)).
:- else.
:- endif.

% ---------------------------------------------------------------------------

:- export(variant/2).
:- doc(variant(Term1,Term2),"@var{Term1} and @var{Term2} are
   identical up to renaming: each one is an instance of the other (see
   @pred{instance/2}; thus a variable that occurs in both terms is taken
   as two different ones). Attributed variables are like any other
   variable here (their attributes are not compared).").
:- if(defined(optim_comp)).
:- '$props'(variant/2, [impnat=cbool(cvariant)]).
:- else.
:- impl_defined(variant/2).
:- endif.

% ---------------------------------------------------------------------------

:- export(ask/2).
:- doc(ask(Term1,Term2),"@var{Term1} and @var{Term2} unify without
    producing bindings for the variables of @var{Term1}. It is the same
    as @pred{instance/2} (it is intended for constraint domains too, but
    this is not implemented).").
:- if(defined(optim_comp)).
:- '$props'(ask/2, [impnat=cbool(cinstance)]).
:- else.
ask(A, B) :- '$instance'(A, B).
:- impl_defined('$instance'/2).
:- endif.

:- export(instance/2).
:- trust prop instance(Term1,Term2) + native
    # "@var{Term1} is an instance of @var{Term2}: some replacement of the
      variables of @var{Term2} makes it identical to @var{Term1}. The
      variables that occur in both terms are taken as different ones
      (see @pred{subsumes_term/2} otherwise).".
:- if(defined(optim_comp)).
:- '$props'(instance/2, [impnat=cbool(cinstance)]).
:- else.
instance(A, B) :- '$instance'(A, B).
:- endif.

:- export(subsumes_term/2).
:- pred subsumes_term(Term1,Term2) + iso
    # "There is a substitution that makes @var{Term1} identical to
      @var{Term2} and does not change @var{Term2}: unifying both terms
      would not bind the variables of @var{Term2}, nor unify two of
      them. A variable that occurs in both terms is the same one (e.g.,
      @tt{subsumes_term(X, f(X))} fails; see @pred{instance/2}
      otherwise).".
:- if(defined(optim_comp)).
:- '$props'(subsumes_term/2, [impnat=cbool(csubsumes)]).
:- else.
:- impl_defined(subsumes_term/2).
:- endif.

/*
% This is the version implemented in Prolog (10 times slower)
% In the future, compilation to C should be able to generate
% much better code for these predicates.
% -- jfran
%
% update: This code buggy!!
%
%   instance(f(X,0), f(X,X)) success (WRONG)

ask(Goal1,Goal2) :-
    \+ \+ (mynumbervars(Goal1,Goal2,0,_N)), !.

instance(Goal1,Goal2):-
    \+ \+ (mynumbervars(Goal1,Goal2,0,_N)), !.

mynumbervars(X,Y,N,N1) :- var(X), !, var(Y), N1 is N+1, X=N,Y=N.
mynumbervars(X,Y,N,N) :- var(Y), !, X = Y.
mynumbervars(A,B,N,N) :- atomic(A),!, A=B.
mynumbervars(F1,F2,N,N1) :-
    functor(F1,F,A),
    functor(F2,F,A),
    mynumbervars6(0,A,F1,F2,N,N1).

mynumbervars6(A,A,_,_,N,N):- !.
mynumbervars6(I,A,F1,F2,N,N1) :-
     I1 is I+1,
     arg(I1,F1,X),
     arg(I1,F2,Y),
     mynumbervars(X,Y,N,N0),
     mynumbervars6(I1,A,F1,F2,N0,N1).
*/

% ---------------------------------------------------------------------------

:- export(most_specific_generalization/3).
:- doc(most_specific_generalization(Term1,Term2,Term),"@var{Term}
    satisfies @tt{instance(@var{Term1},@var{Term})} and
    @tt{instance(@var{Term2},@var{Term})} and there is no term less
    general than @var{Term} (modulo variants) that satisfies it.").

most_specific_generalization(T1,T2,T3) :-
    msg1(T1,T2,T3,_).

msg1(T1,T2,T3,S) :-
    msgDiffer(T1,T2),
    msgOccur(subst(T1,T2,T3),S),
    !.
msg1(T1,T2,T3,S) :-
    nonvar(T1),
    nonvar(T2),
    !,
    T1 =.. [F|Args1],
    T2 =.. [F|Args2],
    msgArgs(Args1,Args2,Args3,S),
    T3 =.. [F|Args3].
msg1(T1,_,T1,_).

msgArgs([X|Xs],[Y|Ys],[Z|Zs],S) :-
    msg1(X,Y,Z,S),
    msgArgs(Xs,Ys,Zs,S).
msgArgs([],[],[],_).

msgDiffer(X,Y) :-
    var(X),
    !,
    X \== Y.
msgDiffer(X,Y) :-
    var(Y),
    !,
    X \== Y.
msgDiffer(X,Y) :-
    functor(X,F,N),
    functor(Y,G,M),
    msgDiffTerm(F,G,N,M).

msgDiffTerm(F,G,_,_) :-
    F \== G,
    !.
msgDiffTerm(_,_,N,M) :-
    N =\= M.

msgOccur(subst(X,Y,Z),[U|_]) :-
    var(U),
    U = subst(X,Y,Z),
    !.
msgOccur(subst(X,Y,Z),[subst(U,V,Z)|_]) :-
    X == U,
    Y == V,
    !.
msgOccur(subst(X,Y,Z),[_|S]) :-
    msgOccur(subst(X,Y,Z),S).

/*
% Old version (buggy)

most_specific_generalization(T1,_T2,T):-
    var(T1), !,
    var(T).
most_specific_generalization(_T1,T2,T):-
    var(T2), !,
    var(T).
most_specific_generalization(T1,T2,T):-
    functor(T1,F,A),
    functor(T2,F,A), !,
    functor(T,F,A),
    msg_each_arg(A,T1,T2,T).
most_specific_generalization(_T1,_T2,T):-
    var(T).

msg_each_arg(0,_T1,_T2,_T):- !.
msg_each_arg(N,T1,T2,T):-
    arg(N,T1,A1),
    arg(N,T2,A2),
    arg(N,T,A),
    N1 is N-1,
    most_specific_generalization(A1,A2,A),
    msg_each_arg(N1,T1,T2,T).
*/

:- export(most_general_instance/3).
:- doc(most_general_instance(Term1,Term2,Term),"@var{Term}
    satisfies @tt{instance(@var{Term},@var{Term1})} and
    @tt{instance(@var{Term},@var{Term2})} and there is no term more
    general than @var{Term} (modulo variants) that satisfies it.").

most_general_instance(T1,T2,T):-
    copy_term(T1,T),
    copy_term(T2,T).

/*
most_general_instance(T1,T2,T):-
    var(T1), !,
    copy_term(T2,T).
most_general_instance(T1,T2,T):-
    var(T2), !,
    copy_term(T1,T).
most_general_instance(T1,T2,T):-
    functor(T1,F,A),
    functor(T2,F,A), !,
    functor(T,F,A),
    mgi_each_arg(A,T1,T2,T).

mgi_each_arg(0,_T1,_T2,_T):- !.
mgi_each_arg(N,T1,T2,T):-
    arg(N,T1,A1),
    arg(N,T2,A2),
    arg(N,T,A),
    N1 is N-1,
    most_general_instance(A1,A2,A),
    mgi_each_arg(N1,T1,T2,T).
*/

% ---------------------------------------------------------------------------

:- if(defined(optim_comp)).
% TODO: defined in term_basic.pl
:- else.
:- regtype unifier_elem/1.
:- doc(doinclude, unifier_elem/1).

unifier_elem(X=Term) :- var(X), term(Term).

:- export(unifier/1).
:- regtype unifier(X) # "@var{X} is a unifier.".
:- doc(unifier/1, "@includedef{unifier/1}").

unifier(Unifier) :- list(unifier_elem, Unifier).

% (defined in engine/term_support.c)
:- export(unifiable/3).
:- trust pred unifiable(X, Y, Unifier) :
   ( term(X), term(Y) ) => unifier(Unifier)
   # "Unifies @var{Unifier} with the most general unifier between
   the terms @var{X} and @var{Y}. Fails if such unifier does
   not exit.".
:- impl_defined(unifiable/3).
:- endif.
