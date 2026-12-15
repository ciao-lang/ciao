%% ---------------------------------------------------------------------------
%% This file is part of the clpfd package for Ciao
%%
%% Copyright (C) 2006-2026 CLIP Group
%%
%% Originally written by:
%%   * Emilio Jesús Gallego Arias
%%
%% Modified by:
%%   * Rémy Haemmerlé
%%   * Jose F. Morales
%%
%% This program is free software; you can redistribute it and/or
%% modify it under the terms of the GNU General Public License
%% as published by the Free Software Foundation; either version 2
%% of the License, or (at your option) any later version.
%%
%% This program is distributed in the hope that it will be useful,
%% but WITHOUT ANY WARRANTY; without even the implied warranty of
%% MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
%% GNU General Public License for more details.
%%
%% You should have received a copy of the GNU General Public License
%% along with this program; if not, write to the Free Software
%% Foundation, Inc., 51 Franklin Street, Fifth Floor, Boston, MA  02110-1301, USA.
%% ---------------------------------------------------------------------------

:- module(clpfd_rt, [in/2], [assertions, regtypes, modes, fsyntax, dcg]).

:- doc(title, "Finite domain solver runtime").

:- doc(author, "Emilio Jes@'{u}s Gallego Arias").
:- doc(author, "R@'{e}my Haemmerl@'{e}").
:- doc(copyright,"@include{FreeDocLicense.lpdoc}").

:- doc(module, "This module provides Finite Domain (FD) constraints and
enumerating predicates for FD variables. See @lib{clpfd_doc} for
more details about the Ciao FD solver.

This module provides two kinds of contraints: @em{basic constraints}
(such as @pred{domain/3}, @pred{all_different/1}, ...) that deal with
FD variables or lists of FD variables, and @em{meta-contraints} (such
as @pred{#=/2}, @pred{#=</2}, ...) that deal with arithmetic
expressions over FD variables, called in the following FD expressions.
Meta-constraints of this module behave as described in package
@lib{clpfd}, except that their arguments are interpreted at run time.

").

:- use_package(library(clpfd/clpfd_debug)).

:- include(library(clpfd/clpfd_ops)).

:- use_module(library(clpfd/fd_utils), [clpfd_error/2]).
:- use_module(library(clpfd/fd_term), [new/1, add_propag/3, in/2, dom_term/2,
    size/2, min/2, max/2, dom_range/2, residuals/2]).
:- use_module(library(lists), [append/3, reverse/2]).
:- use_module(library(terms_vars), [term_variables/2]).
:- use_module(library(clpfd/fd_constraints)).
:- use_module(library(clpfd/fd_functions), [fd_function/3]).

% TODO: Rename to clpfd_var_t
:- export(fdvar/1).
:- export(fd_range_expr/1).
:- export(fd_expr/1).
:- regtype fdvar(X) # "@var{X} is a variable or an integer.".

fdvar(X) :- var(X).
fdvar(X) :- int(X).

:- if((defined(optim_comp), backend(js_backend))).
int(X) :- integer(X). % TODO: define in the right place
:- endif.

:- regtype fd_range_expr(Expr) # "@var{Expr} is a range
expression.".

fd_range_expr(I) :- integer(I).
fd_range_expr(Min .. Max) :- fd_bound_expr(Min), fd_bound_expr(Max).
fd_range_expr(A \/ B) :- fd_range_expr(A), fd_range_expr(B).

:- doc(fd_range_expr/1,"A term denoting a range expression:
@includedef{fd_range_expr/1} an integer stands for a singleton range,
@var{Min..Max} for the closed interval from @var{Min} to @var{Max},
and @var{A\\\\/B} for the union of ranges @var{A} and @var{B}. A bound
is an integer, @tt{inf} (only as @var{Min}), @tt{sup} (only as
@var{Max}), or an integer expression, which is evaluated and must be
ground. Range expressions are used by the @pred{in/2} predicate. A term
that is not a range expression raises
@tt{domain_error(clpfd_domain, Expr)}." ).

:- export(fd_bound_expr/1).
:- regtype fd_bound_expr(B) # "@var{B} is a bound of a range
expression.".

fd_bound_expr(B) :- integer(B).
fd_bound_expr(inf).
fd_bound_expr(sup).
fd_bound_expr(B) :- arithexpression(B).

:- regtype fd_expr(Expr) # "@var{Expr} is an FD expression.".

fd_expr(Var):- var(Var).
fd_expr(I) :- int(I).
fd_expr(Exp1 + Exp2) :- 
    fd_expr(Exp1), fd_expr(Exp2).
fd_expr(Exp1 - Exp2) :- 
    fd_expr(Exp1), fd_expr(Exp2).
fd_expr(- Exp) :- 
    fd_expr(Exp).
fd_expr(Exp1 * Exp2) :-
    fd_expr(Exp1), fd_expr(Exp2).
fd_expr(Exp1 // Exp2) :-
    fd_expr(Exp1), fd_expr(Exp2).
fd_expr(div(Exp1, Exp2)) :-
    fd_expr(Exp1), fd_expr(Exp2).
fd_expr(Exp1 mod Exp2) :-
    fd_expr(Exp1), fd_expr(Exp2).
fd_expr(Exp1 rem Exp2) :-
    fd_expr(Exp1), fd_expr(Exp2).
fd_expr(min(Exp1, Exp2)) :-
    fd_expr(Exp1), fd_expr(Exp2).
fd_expr(max(Exp1, Exp2)) :-
    fd_expr(Exp1), fd_expr(Exp2).
fd_expr(abs(Exp)) :-
    fd_expr(Exp).
fd_expr(Exp1 ^ Exp2) :-
    fd_expr(Exp1), fd_expr(Exp2).

:- doc(fd_expr/1,"A term denoting an arithmetic expression over FD
 variables: @includedef{fd_expr/1} FD expressions are used by
 meta-constraints. @tt{//} is the integer division that truncates
 towards zero and @tt{div/2} the one that rounds down; @tt{rem} and
 @tt{mod} are their remainders, with the sign of the dividend and of
 the divisor respectively. A constraint with a divisor 0 fails. In
 @tt{X^Y}, a negative @var{Y} gives an integer only for @var{X} 1 or
 -1; otherwise the constraint fails. A float in an FD expression raises
 @tt{type_error(integer, Float)}, and any other term (e.g., @tt{X/Y})
 @tt{type_error(evaluable, Name/Arity)}." ).


%% Basic predicates.

:- export('#='/2).
:- doc('#='/2, "Meta-constraint \"equal\".").
:- pred (A #= B) : fd_expr * fd_expr # "Constrains the interpretation of 
   @var{A} to be equal to the interpretation of @var{B}.".

A #= B :-
    linearize_fd(A, 'clpfd_rt:#='/2-1, Al),
    linearize_fd(B, 'clpfd_rt:#='/2-2, Bl),
    'a=b'(Al,Bl),
    clpfd_posted(A #= B).

:- export('#\\='/2).  
:- doc('#\\='/2, "Meta-constraint \"not equal\".").
:- pred (A #\= B) : fd_expr * fd_expr # "Constrains the interpretation of 
   @var{A} to be different from the interpretation of  @var{B}".

A #\= B :-
    diseq(A, B),
    clpfd_posted(A #\= B).

:- pred diseq(?A, ?B) # "Posts @var{A} @tt{#\\\\=} @var{B}. As in
   @pred{clpfd_tr:trans_fd/2}, @tt{abs(X-Y) #\\\\= C} does not go
   through @tt{abs(X-Y)}.".
diseq(A, B) :-
    absdiff(A, X, Y), !,
    linearize_fd(X, 'clpfd_rt:#\\='/2-1, Xl),
    linearize_fd(Y, 'clpfd_rt:#\\='/2-1, Yl),
    linearize_fd(B, 'clpfd_rt:#\\='/2-2, Bl),
    fd_constraints:'|a-b|<>c'(Xl, Yl, Bl).
diseq(A, B) :-
    absdiff(B, X, Y), !,
    linearize_fd(A, 'clpfd_rt:#\\='/2-1, Al),
    linearize_fd(X, 'clpfd_rt:#\\='/2-2, Xl),
    linearize_fd(Y, 'clpfd_rt:#\\='/2-2, Yl),
    fd_constraints:'|a-b|<>c'(Xl, Yl, Al).
diseq(A, B) :-
    linearize_fd(A, 'clpfd_rt:#\\='/2-1, Al),
    linearize_fd(B, 'clpfd_rt:#\\='/2-2, Bl),
    'a<>b'(Al,Bl).

:- pred absdiff(?E, -X, -Y) # "@var{E} is @tt{abs(@var{X}-@var{Y})}.".
absdiff(E, X, Y) :-
    nonvar(E), E = abs(D),
    nonvar(D), D = X - Y.

:- export('#<'/2). 
:- doc('#\\<'/2, "Meta-constraint \"smaller than\".").

:- pred (A #< B) : fd_expr * fd_expr # "Constrains the interpretation of @var{A} to be
smaller than the interpretation of @var{B}.".

A #< B :-
    linearize_fd(A, 'clpfd_rt:#<'/2-1, Al),
    linearize_fd(B, 'clpfd_rt:#<'/2-2, Bl),
    'a<b'(Al,Bl),
    clpfd_posted(A #< B).

:- export('#=<'/2). 
:- doc('#=<'/2, "Meta-constraint \"smaller or equal\".").
:- pred (A #=< B) : fd_expr * fd_expr # "Constrains @var{A} to be
smaller or equal to @var{B}.".

A #=< B :-
    linearize_fd(A, 'clpfd_rt:#=<'/2-1, Al),
    linearize_fd(B, 'clpfd_rt:#=<'/2-2, Bl),
    fd_constraints:'a=<b'(Al,Bl),
    clpfd_posted(A #=< B).

:- export('#>'/2). 
:- doc('#>'/2, "Meta-constraint \"greater than\".").
:- pred (A #> B) : fd_expr * fd_expr # "Constrains the interpretation of 
   @var{A} to be greater than the interpretation of @var{B}.".

A #> B :-
    linearize_fd(A, 'clpfd_rt:#>'/2-1, Al),
    linearize_fd(B, 'clpfd_rt:#>'/2-2, Bl),
    'a<b'(Bl,Al),
    clpfd_posted(A #> B).

:- export('#>='/2). 
:- doc('#>='/2, "Meta-constraint \"greater or equal\".").
:- pred (A #>= B) : fd_expr * fd_expr # "Constrains the interpretation of 
   @var{A} to be greater or equal than the interpretation of @var{B}.".

A #>= B :-
    linearize_fd(A, 'clpfd_rt:#>='/2-1, Al),
    linearize_fd(B, 'clpfd_rt:#>='/2-2, Bl),
    fd_constraints:'a=<b'(Bl,Al),
    clpfd_posted(A #>= B).


:- export(eq_value/3).
:- doc(hide, eq_value/3).
:- pred eq_value(?A, +Ctx, +V) # "The FD expression @var{A} is equal to
   the integer @var{V}; errors have context @var{Ctx}. A variable is
   bound to @var{V} (see @pred{clpfd_tr:trans_fd/2}).".
eq_value(A, _, V) :-
    var(A), !,
    A = V.
eq_value(A, _, V) :-
    integer(A), !,
    A =:= V.
eq_value(A, Ctx, V) :-
    linearize_fd(A, Ctx, Al),
    'a=b'(Al, V).

:- export(linearize_fd/3).
:- pred linearize_fd(?E, +Ctx, -X) # "@var{X} is an FD term constrained
   to the value of the FD expression @var{E}; errors have context
   @var{Ctx}. Follows the cases of @pred{clpfd_tr:compile_fd_expr/4}.".
linearize_fd(A, Ctx, X) :-
    var(A), !,
    wrapper_ctx(A, Ctx, X).
linearize_fd(A, _, X) :-
    integer(A), !,
    X = A.
linearize_fd(A+B, _, C) :-
    integer(A), integer(B), !,
    C is A+B.
linearize_fd(A+B, Ctx, C) :-
    int_operand(A, B, E, T), !,
    linearize_fd(E, Ctx, El),
    fd_term:new(C),
    fd_constraints:'a+t=c'(El, T, C).
linearize_fd(A+B, Ctx, C) :- !,
    linearize_fd(A, Ctx, Al),
    linearize_fd(B, Ctx, Bl),
    fd_term:new(C),
    fd_constraints:'a+b=c'(Al, Bl, C).
linearize_fd(A-B, _, C) :-
    integer(A), integer(B), !,
    C is A-B.
linearize_fd(A-T, Ctx, C) :-
    integer(T), !,
    linearize_fd(A, Ctx, Al),
    fd_term:new(C),
    fd_constraints:'a-t=c'(Al, T, C).
linearize_fd(A-B, Ctx, C) :- !,
    linearize_fd(A, Ctx, Al),
    linearize_fd(B, Ctx, Bl),
    fd_term:new(C),
    fd_constraints:'a-b=c'(Al, Bl, C).
linearize_fd(-A, _, C) :-
    integer(A), !,
    C is -A.
linearize_fd(-A, Ctx, C) :- !,
    linearize_fd(A, Ctx, Al),
    fd_term:new(C),
    fd_constraints:'a-b=c'(0, Al, C).
linearize_fd(A*B, _, C) :-
    integer(A), integer(B), !,
    C is A*B.
linearize_fd(A*B, Ctx, C) :-
    int_operand(A, B, E, T), !,
    linearize_fd(E, Ctx, El),
    fd_term:new(C),
    fd_constraints:'a=b*t'(C, El, T).
linearize_fd(A*B, Ctx, C) :- !,
    linearize_fd(A, Ctx, Al),
    linearize_fd(B, Ctx, Bl),
    fd_term:new(C),
    fd_constraints:'a=b*c'(C, Al, Bl).
linearize_fd(E, Ctx, C) :-
    fd_function(E, F, Args), !,
    linearize_args(Args, Ctx, Xs),
    fd_term:new(C),
    post_function(F, C, Xs).
linearize_fd(F, Ctx, _) :-
    float(F), !,
    clpfd_error(type_error(integer, F), Ctx).
linearize_fd(E, Ctx, _) :-
    functor(E, N, A),
    clpfd_error(type_error(evaluable, N/A), Ctx).

:- pred linearize_args(?Es, +Ctx, -Xs) # "@var{Xs} are FD terms
   constrained to the values of the FD expressions @var{Es}.".
linearize_args([], _, []).
linearize_args([E|Es], Ctx, [X|Xs]) :-
    linearize_fd(E, Ctx, X),
    linearize_args(Es, Ctx, Xs).

:- pred post_function(+F, +C, +Xs) # "Posts the constraint @var{F} of
   @pred{fd_functions:fd_function/3} between @var{C} and @var{Xs}.".
post_function('a=b//c', C, [A, B]) :- fd_constraints:'a=b//c'(C, A, B).
post_function('a=div(b,c)', C, [A, B]) :- fd_constraints:'a=div(b,c)'(C, A, B).
post_function('a=b mod c', C, [A, B]) :- fd_constraints:'a=b mod c'(C, A, B).
post_function('a=b rem c', C, [A, B]) :- fd_constraints:'a=b rem c'(C, A, B).
post_function('a=min(b,c)', C, [A, B]) :- fd_constraints:'a=min(b,c)'(C, A, B).
post_function('a=max(b,c)', C, [A, B]) :- fd_constraints:'a=max(b,c)'(C, A, B).
post_function('a=abs(b)', C, [A]) :- fd_constraints:'a=abs(b)'(C, A).
post_function('a=b^c', C, [A, B]) :- fd_constraints:'a=b^c'(C, A, B).

:- pred int_operand(+A, +B, -E, -T) # "One of @var{A} and @var{B} is the
   integer @var{T} (@var{B} if both are) and @var{E} is the other.".
int_operand(A, B, A, B) :- integer(B), !.
int_operand(A, B, B, A) :- integer(A).


%% Reified constraints and propositional connectives.

:- export('#<==>'/2).
:- doc('#<==>'/2, "Equivalence.").
:- pred (P #<==> Q) # "@var{P} and @var{Q} are both true or both false.
   @var{P} and @var{Q} are Boolean expressions (@pred{fd_bool_expr/1}),
   e.g., @tt{(X #= 1) #<==> B} makes @var{B} the truth value of
   @tt{X #= 1}. Same as @tt{P #<=> Q}.".
P #<==> Q :- post_bool(P #<==> Q, 'clpfd_rt:#<==>'/2).

:- export('#<=>'/2).
:- doc('#<=>'/2, "Equivalence.").
:- pred (P #<=> Q) # "Same as @tt{P #<==> Q}.".
P #<=> Q :- post_bool(P #<=> Q, 'clpfd_rt:#<=>'/2).

:- export('#==>'/2).
:- doc('#==>'/2, "Implication.").
:- pred (P #==> Q) # "If @var{P} is true, so is @var{Q}. Same as
   @tt{P #=> Q}.".
P #==> Q :- post_bool(P #==> Q, 'clpfd_rt:#==>'/2).

:- export('#=>'/2).
:- doc('#=>'/2, "Implication.").
:- pred (P #=> Q) # "Same as @tt{P #==> Q}.".
P #=> Q :- post_bool(P #=> Q, 'clpfd_rt:#=>'/2).

:- export('#<=='/2).
:- doc('#<=='/2, "Reverse implication.").
:- pred (P #<== Q) # "If @var{Q} is true, so is @var{P}. Same as
   @tt{P #<= Q}, which is deprecated (it means @tt{=<} in other
   systems).".
P #<== Q :- post_bool(P #<== Q, 'clpfd_rt:#<=='/2).

:- export('#<='/2).
:- doc('#<='/2, "Reverse implication (deprecated).").
:- pred (P #<= Q) # "Same as @tt{P #<== Q}.".
P #<= Q :- post_bool(P #<= Q, 'clpfd_rt:#<='/2).

:- export('#\\/'/2).
:- doc('#\\/'/2, "Disjunction.").
:- pred (P #\/ Q) # "@var{P} or @var{Q} is true.".
P #\/ Q :- post_bool(P #\/ Q, 'clpfd_rt:#\\/'/2).

:- export('#/\\'/2).
:- doc('#/\\'/2, "Conjunction.").
:- pred (P #/\ Q) # "@var{P} and @var{Q} are true.".
P #/\ Q :- post_bool(P #/\ Q, 'clpfd_rt:#/\\'/2).

:- export('#\\'/2).
:- doc('#\\'/2, "Exclusive or.").
:- pred (P #\ Q) # "Exactly one of @var{P} and @var{Q} is true.".
P #\ Q :- post_bool(P #\ Q, 'clpfd_rt:#\\'/2).

:- export('#\\'/1).
:- doc('#\\'/1, "Negation.").
:- pred (#\ P) # "@var{P} is false.".
#\ P :- post_bool(#\ P, 'clpfd_rt:#\\'/1).

:- export(fd_bool_expr/1).
:- regtype fd_bool_expr(E) # "@var{E} is a Boolean expression.".

fd_bool_expr(B) :- var(B).
fd_bool_expr(0).
fd_bool_expr(1).
fd_bool_expr(A #= B) :- fd_expr(A), fd_expr(B).
fd_bool_expr(A #\= B) :- fd_expr(A), fd_expr(B).
fd_bool_expr(A #< B) :- fd_expr(A), fd_expr(B).
fd_bool_expr(A #=< B) :- fd_expr(A), fd_expr(B).
fd_bool_expr(A #> B) :- fd_expr(A), fd_expr(B).
fd_bool_expr(A #>= B) :- fd_expr(A), fd_expr(B).
fd_bool_expr(X in D) :- fdvar(X), fd_range_expr(D).
fd_bool_expr(#\ P) :- fd_bool_expr(P).
fd_bool_expr(P #/\ Q) :- fd_bool_expr(P), fd_bool_expr(Q).
fd_bool_expr(P #\/ Q) :- fd_bool_expr(P), fd_bool_expr(Q).
fd_bool_expr(P #\ Q) :- fd_bool_expr(P), fd_bool_expr(Q).
fd_bool_expr(P #==> Q) :- fd_bool_expr(P), fd_bool_expr(Q).
fd_bool_expr(P #=> Q) :- fd_bool_expr(P), fd_bool_expr(Q).
fd_bool_expr(P #<== Q) :- fd_bool_expr(P), fd_bool_expr(Q).
fd_bool_expr(P #<= Q) :- fd_bool_expr(P), fd_bool_expr(Q).
fd_bool_expr(P #<==> Q) :- fd_bool_expr(P), fd_bool_expr(Q).
fd_bool_expr(P #<=> Q) :- fd_bool_expr(P), fd_bool_expr(Q).

:- doc(fd_bool_expr/1, "A term denoting a truth value, 1 for true and 0
   for false: @includedef{fd_bool_expr/1} A variable in a Boolean
   expression is constrained to 0..1. The FD expressions in a reified
   constraint are posted as usual, so that, e.g., a divisor in them
   cannot be 0 even if the constraint is false. A term that is not a
   Boolean expression raises
   @tt{domain_error(clpfd_reifiable_expression, Term)}.").

:- doc(bug, "TODO: A reified constraint with an FD expression that is
   undefined (a divisor 0, or an exponent that gives no integer) fails,
   as the expression is posted whatever the truth value. SWI makes the
   constraint false instead; this may be worth doing.").

:- pred post_bool(?E, +Ctx) # "Posts the Boolean expression @var{E} as
   true; errors have context @var{Ctx}.".
post_bool(E, Ctx) :-
    reify_bool(E, Ctx, 1),
    clpfd_posted(E).

:- pred reify_bool(?E, +Ctx, +B) # "@var{B}, the integer 1 or an FD term
   in 0..1, is the truth value of the Boolean expression @var{E}; errors
   have context @var{Ctx}.".
reify_bool(E, Ctx, B) :-
    var(E), !,
    bool_term(E, Ctx, T),
    fd_constraints:'a=b'(T, B).
reify_bool(E, _, B) :-
    ( E == 0 ; E == 1 ), !,
    fd_constraints:'a=b'(E, B).
reify_bool(E, Ctx, B) :-
    reif_relation(E, Rel, L, R), !,
    linearize_fd(L, Ctx, A),
    linearize_fd(R, Ctx, C),
    fd_constraints:reified(Rel, A, C, B).
reify_bool(X in D, Ctx, B) :- !,
    wrapper_ctx(X, Ctx, A),
    ( fd_term:dom_range(D, R) -> fd_constraints:reified(in, A, R, B)
    ; fd_constraints:'a=b'(0, B)
    ).
reify_bool(#\ P, Ctx, B) :- !,
    bool_term(P, Ctx, BP),
    fd_constraints:'a+b=c'(B, BP, 1).
reify_bool(P #/\ Q, Ctx, B) :- B == 1, !,
    reify_bool(P, Ctx, 1),
    reify_bool(Q, Ctx, 1).
reify_bool(P #/\ Q, Ctx, B) :- !,
    bool_sum(P, Q, Ctx, S),
    fd_constraints:reified(le, 2, S, B).
reify_bool(P #\/ Q, Ctx, B) :- !,
    bool_sum(P, Q, Ctx, S),
    fd_constraints:reified(le, 1, S, B).
reify_bool(P #\ Q, Ctx, B) :- !,
    bool_pair(P, Q, Ctx, BP, BQ),
    fd_constraints:reified(ne, BP, BQ, B).
reify_bool(E, Ctx, B) :-
    implication(E, P, Q), !,
    bool_pair(P, Q, Ctx, BP, BQ),
    fd_constraints:reified(le, BP, BQ, B).
reify_bool(E, Ctx, B) :-
    equivalence(E, P, Q), !,
    bool_pair(P, Q, Ctx, BP, BQ),
    fd_constraints:reified(eq, BP, BQ, B).
reify_bool(E, Ctx, _) :-
    clpfd_error(domain_error(clpfd_reifiable_expression, E), Ctx).

:- pred reif_relation(+E, -Rel, -L, -R) # "@var{E} is a relation that is
   @var{Rel} (of @pred{fd_constraints:reified/4}) between the FD
   expressions @var{L} and @var{R}.".
reif_relation(A #= B, eq, A, B).
reif_relation(A #\= B, ne, A, B).
reif_relation(A #< B, lt, A, B).
reif_relation(A #=< B, le, A, B).
reif_relation(A #> B, lt, B, A).
reif_relation(A #>= B, le, B, A).

:- pred implication(+E, -P, -Q) # "@var{E} says that @var{P} implies
   @var{Q}.".
implication(P #==> Q, P, Q).
implication(P #=> Q, P, Q).
implication(Q #<== P, P, Q).
implication(Q #<= P, P, Q).

:- pred equivalence(+E, -P, -Q) # "@var{E} says that @var{P} and @var{Q}
   are equivalent.".
equivalence(P #<==> Q, P, Q).
equivalence(P #<=> Q, P, Q).

:- pred bool_term(?E, +Ctx, -B) # "@var{B} is an FD term in 0..1 or an
   integer 0 or 1, the truth value of the Boolean expression @var{E}.".
bool_term(E, Ctx, B) :-
    var(E), !,
    wrapper_ctx(E, Ctx, B),
    fd_constraints:x_in_range(B, 0, 1).
bool_term(E, _, B) :-
    ( E == 0 ; E == 1 ), !,
    B = E.
bool_term(E, Ctx, B) :-
    fd_term:new(B),
    fd_constraints:x_in_range(B, 0, 1),
    reify_bool(E, Ctx, B).

:- pred bool_pair(?P, ?Q, +Ctx, -BP, -BQ) # "@var{BP} and @var{BQ} are
   the truth values of @var{P} and @var{Q}.".
bool_pair(P, Q, Ctx, BP, BQ) :-
    bool_term(P, Ctx, BP),
    bool_term(Q, Ctx, BQ).

:- pred bool_sum(?P, ?Q, +Ctx, -S) # "@var{S} is the number of true
   expressions among @var{P} and @var{Q}.".
bool_sum(P, Q, Ctx, S) :-
    bool_pair(P, Q, Ctx, BP, BQ),
    fd_term:new(S),
    fd_constraints:'a+b=c'(BP, BQ, S).

%% High level CP implementation.

:- export(domain/3).

:- pred domain(Vars, Min, Max) : list(Vars, fdvar) #
"Constrains each element of @var{Vars} to take its value between
@var{Min} and @var{Max} (included), which are integers, or @tt{inf}
for @var{Min} and @tt{sup} for @var{Max}. This predicate is generally
used to set the initial domain of an interval".

domain(Vars, Min, Max) :-
    domain_bound(Min, inf, 'clpfd_rt:domain'/3-2),
    domain_bound(Max, sup, 'clpfd_rt:domain'/3-3),
    domain_(~wrapper_list(Vars, 'clpfd_rt:domain'/3-1), Min, Max).

:- pred domain_(+Xs, +Min, +Max) # "Each FD term in @var{Xs} is in
   @var{Min}..@var{Max}.".
domain_([], _, _).
domain_([X|Xs], Min, Max) :-
    fd_constraints:x_in_range(X, Min, Max),
    domain_(Xs, Min, Max).

:- pred domain_bound(?B, +Inf, +Ctx) # "@var{B} is an integer or
   @var{Inf}; errors have context @var{Ctx}.".
domain_bound(B, _, Ctx) :-
    var(B), !,
    clpfd_error(instantiation_error, Ctx).
domain_bound(B, _, _) :- integer(B), !.
domain_bound(B, Inf, _) :- B == Inf, !.
domain_bound(B, _, Ctx) :-
    clpfd_error(type_error(integer, B), Ctx).

:- export(in/2).
:- pred (Var in Range) : fdvar * fd_range_expr # "Constrains @var{Var}
to take its value in the domain described by @var{Range}.".

in(X, Range):-
    fd_term:in(~wrapper_ctx(X, 'clpfd_rt:in'/2-1), Range).

:- export(all_different/1).
:- pred all_different(Vars) : list(fdvar) # "Constrains all elements in
@var{Vars} to take distinct values. This is equivalent to posting an
inequality constraint for each pair of variables. This constraint is
triggered when a variable becomes ground, removing its value from the
domain of the other variables.".

all_different(L):-
    fd_constraints:fd_all_different(~wrapper_list(L, 'clpfd_rt:all_different'/1-1)),
    clpfd_posted(all_different(L)).

:- export(labeling/2).

:- pred labeling(Options, Vars) : list * list(fdvar) # "Assigns a value
to each variable in @var{Vars}, and on backtracking all the combinations
of values, as directed by the list of labeling options @var{Options}.
At most one option of each of these groups can be given:

@begin{itemize}

@item Variable selection: @tt{leftmost} (the default) takes the
variables in order, @tt{ff} (first fail) the one with the smallest
domain, @tt{ffc} the one with the smallest domain and, among those,
the one with the most constraints, @tt{min} the one with the smallest
lower bound, @tt{max} the one with the greatest upper bound, and
@tt{random_variable(Seed)} one chosen at random, after seeding the
random generator with the integer @var{Seed}.

@item Value order: @tt{up} (the default) tries the values in ascending
order, @tt{down} in descending order, and @tt{random_value(Seed)} in
random order, after seeding the random generator with the integer
@var{Seed}.

@item Variable order: before labeling, the list of variables is
@tt{forward} (the default) as given, @tt{backward} reversed, or
@tt{inout} from its middle out: e.g., @tt{[X1,X2,X3,X4,X5]} is labeled
as @tt{[X3,X2,X4,X1,X5]}, and @tt{[X1,X2,X3,X4]} as
@tt{[X2,X3,X1,X4]}. The variable selection then works on that list:
it is the order of @tt{leftmost}, and the order in which @tt{ff},
@tt{ffc}, @tt{min} and @tt{max} break ties.

@item Branching: @tt{step} (the default) chooses between giving the
selected variable its first value and excluding that value from its
domain, @tt{enum} chooses among all the values of the variable, and
@tt{bisect} between the lower and the upper half of its domain.

@item Consistency: @tt{upto_ground} (the default) labels all the
variables. @tt{upto_in} and @tt{upto_in(I)} are accepted, and
currently behave as @tt{upto_ground}, with @var{I} = 1.

@end{itemize}

All the variables must have finite domains, or an instantiation error
is raised. An option that is not one of the above raises
@tt{domain_error(labeling_option, Option)}.".

:- use_module(library(clpfd/fd_labeling), [labeling/3]).

:- export(indomain/1).
:- pred indomain(Var) : fdvar # "Assigns a value to @var{Var}, and on
   backtracking all the others in its domain, in ascending order.".
indomain(Var) :- 
    fd_labeling:labeling([], [~wrapper_ctx(Var, 'clpfd_rt:indomain'/1-1)],
                         'clpfd_rt:indomain'/1-1).

:- export(label/1).
:- pred label(Vars) : list(fdvar) # "Same as
   @tt{labeling([], @var{Vars})}.".
label(Vs) :- 
    fd_labeling:labeling([], ~wrapper_list(Vs, 'clpfd_rt:label'/1-1),
                         'clpfd_rt:label'/1-1).

labeling(Options, Vars):-
    fd_labeling:labeling(Options,
                         ~wrapper_list(Vars, 'clpfd_rt:labeling'/2-2),
                         'clpfd_rt:labeling'/2-2).


:- use_module(library(clpfd/fd_optim), [fd_minimize/2, fd_maximize/2]).

:- export(minimize/2).
:- pred minimize(Goal, Var) # "Finds the smallest value of @var{Var}
for which @var{Goal} (usually a call to @pred{labeling/2}) succeeds,
then calls @var{Goal} with @var{Var} equal to that value, giving on
backtracking all its solutions with that value. The smallest value is
found by branch and bound: each time @var{Goal} succeeds the search is
restarted, with @var{Var} smaller than the value found. Fails if
@var{Goal} has no solution, and raises an instantiation error if
@var{Var} has no lower bound when @var{Goal} succeeds (e.g., when
@var{Goal} does not label it).".
:- meta_predicate(minimize(:, ?)).
minimize(Goal, Var):-
    fd_optim:fd_minimize(Goal, ~wrapper_ctx(Var, 'clpfd_rt:minimize'/2-2)).

:- export(maximize/2).
:- pred maximize(Goal, Var) # "Like @pred{minimize/2}, for the
greatest value of @var{Var} (an instantiation error is raised if it
has no upper bound when @var{Goal} succeeds).".
:- meta_predicate(maximize(:, ?)).
maximize(Goal, Var):-
    fd_optim:fd_maximize(Goal, ~wrapper_ctx(Var, 'clpfd_rt:maximize'/2-2)).


:- use_package(attr).

:- export(wrapper/2).
:- pred wrapper(?A, -X) # "@var{X} is the FD term of @var{A}, an
   integer or a variable, which becomes an FD variable.".
wrapper(A, X) :- wrapper_ctx(A, 'clpfd_rt:wrapper'/2-1, X).

:- pred wrapper_ctx(?A, +Ctx, -X) # "As @pred{wrapper/2}; errors have context
   @var{Ctx}.".
wrapper_ctx(X, _, X):- integer(X), !.
wrapper_ctx(A, _, X):- get_attr_local(A, X), !.
wrapper_ctx(A, _, X):- var(A), !,
    fd_term:new(X),
    put_attr_local(A, X),
    fd_term:add_propag(X, res, v(_)),
    % Force instantiation of A when X represents an integer
    fd_term:add_propag(X, val, 'fd_term:integerize'(X, A)).
wrapper_ctx(A, Ctx, _) :-
    clpfd_error(type_error(integer, A), Ctx).

:- pred wrapper_list(?L, +Ctx, -Xs) # "@var{Xs} are the FD terms of the
   elements of the list @var{L}; errors have context @var{Ctx}.".
wrapper_list(L, Ctx, Xs) :- wrapper_list_(L, L, Ctx, Xs).

:- pred wrapper_list_(?L, +L0, +Ctx, -Xs) # "As @pred{wrapper_list/3},
   for a tail @var{L} of @var{L0}.".
wrapper_list_(L, _, Ctx, _) :-
    var(L), !,
    clpfd_error(instantiation_error, Ctx).
wrapper_list_([], _, _, Xs) :- !, Xs = [].
wrapper_list_([H|T], L0, Ctx, Xs) :- !,
    Xs = [X|Xs1],
    wrapper_ctx(H, Ctx, X),
    wrapper_list_(T, L0, Ctx, Xs1).
wrapper_list_(_, L0, Ctx, _) :-
    clpfd_error(type_error(list, L0), Ctx).

attr_unify_hook(IdxVar, Other):-
    ( 
        nonvar(Other) ->
        (
            integer(Other) ->
            fd_constraints:'a=t'(IdxVar, Other)
        ; 
            clpfd_error(type_error(integer, Other),
                        'clpfd_rt:attr_unify_hook'/2-2)
        )
    ; 
        get_attr_local(Other, IdxVar_) ->
        fd_constraints:'a=b'(IdxVar, IdxVar_),
        fd_term:residuals(IdxVar, Rs),
        move_residuals(Rs, IdxVar_)
    ;
        put_attr_local(Other, IdxVar)
    ).

attribute_goals(Var) -->
    fd_group([Var]).

%% Residual constraints: each constraint posted by the user is kept, in a
%% record r(Shown, Goal) shared by all its variables, in the res chain of
%% their FD terms, where a record v(Shown), added when the term is
%% created, marks the variable itself. The attribute goals of a variable
%% are the domains and constraints of all the variables connected to it
%% by constraints, each given once (Shown is bound, a binding undone on
%% backtracking), so that a copy has them even for variables that are
%% not in the term copied. The chain is updated as the others are (not
%% with put_attr/3, which a resumed OR-continuation does not support).

:- pred fd_group(Vs, S0, S) # "@var{S0} has, followed by @var{S}, the
   domains and the constraints, not given yet, of the variables
   @var{Vs} and of those connected to them.".
fd_group([]) --> [].
fd_group([V|Vs]) -->
    ( { unshown_var(V, X, Rs) } ->
        [in(V, ~(fd_term:dom_term(X)))],
        unshown_records(Rs, Vs, Vs1),
        fd_group(Vs1)
    ; fd_group(Vs)
    ).

:- pred unshown_var(V, X, Rs) # "@var{V} is an FD variable, with FD term
   @var{X} and records @var{Rs}, whose domain has not been given yet,
   and is marked as given.".
unshown_var(V, X, Rs) :-
    var(V),
    get_attr_local(V, X),
    fd_term:residuals(X, Rs0),
    reverse(Rs0, [v(Shown)|Rs]),
    var(Shown),
    Shown = shown.

:- pred unshown_records(Rs, Vs0, Vs, S0, S) # "@var{S0} has, followed by
   @var{S}, the constraints of the records @var{Rs} not given yet, which
   are marked as given; @var{Vs} is @var{Vs0} followed by their
   variables.".
unshown_records([], Vs, Vs) --> [].
unshown_records([r(Shown, G)|Rs], Vs0, Vs) -->
    ( { var(Shown) } ->
        { Shown = shown, term_variables(G, GVs), append(Vs0, GVs, Vs1) },
        [G]
    ; { Vs1 = Vs0 }
    ),
    unshown_records(Rs, Vs1, Vs).

:- export(clpfd_posted/1).
:- doc(hide, clpfd_posted/1).
:- pred clpfd_posted(G) # "Keeps the constraint @var{G}, just posted, as
   a residual constraint of its variables.".
clpfd_posted(G) :-
    term_variables(G, Vs),
    keep_residual(Vs, r(_, G)).

:- pred keep_residual(Vs, R) # "Adds the record @var{R} to the residual
   constraints of the FD variables among @var{Vs}.".
keep_residual([], _).
keep_residual([V|Vs], R) :-
    ( get_attr_local(V, X) -> fd_term:add_propag(X, res, R) ; true ),
    keep_residual(Vs, R).

%% Reflection.

:- export(fd_var/1).
:- pred fd_var(X) # "@var{X} is an FD variable: a variable that occurs
   in an FD constraint or has a domain.".
fd_var(X) :-
    var(X),
    get_attr_local(X, _).

:- export(fd_dom/2).
:- pred fd_dom(X, Dom) : fdvar(X) => fd_range_expr(Dom) # "@var{Dom} is
   the current domain of @var{X}, as a range expression
   (@pred{fd_range_expr/1}) with the unions nested to the left:
   @tt{N..N} for an integer @var{N}, and @tt{inf..sup} for a variable
   that is not an FD variable.".
fd_dom(X, Dom) :-
    ( reflect_term(X, 'clpfd_rt:fd_dom'/2-1, T) ->
        fd_term:dom_term(T, Dom0),
        ( integer(Dom0) -> Dom = Dom0..Dom0 ; Dom = Dom0 )
    ; Dom = inf..sup
    ).

:- export(fd_size/2).
:- pred fd_size(X, Size) : fdvar(X) # "@var{Size} is the number of values
   in the current domain of @var{X}, or @tt{sup} if it is infinite.".
fd_size(X, Size) :-
    ( reflect_term(X, 'clpfd_rt:fd_size'/2-1, T) ->
        ( fd_term:size(T, Size0) -> Size = Size0 ; Size = sup )
    ; Size = sup
    ).

:- export(fd_min/2).
:- pred fd_min(X, Min) : fdvar(X) # "@var{Min} is the smallest value in
   the current domain of @var{X}, or @tt{inf} if there is none.".
fd_min(X, Min) :-
    ( reflect_term(X, 'clpfd_rt:fd_min'/2-1, T) ->
        fd_term:min(T, Min)
    ; Min = inf
    ).

:- export(fd_max/2).
:- pred fd_max(X, Max) : fdvar(X) # "@var{Max} is the greatest value in
   the current domain of @var{X}, or @tt{sup} if there is none.".
fd_max(X, Max) :-
    ( reflect_term(X, 'clpfd_rt:fd_max'/2-1, T) ->
        fd_term:max(T, Max)
    ; Max = sup
    ).

:- export(fd_inf/2).
:- pred fd_inf(X, Min) : fdvar(X) # "Same as @pred{fd_min/2}.".
fd_inf(X, Min) :-
    ( reflect_term(X, 'clpfd_rt:fd_inf'/2-1, T) ->
        fd_term:min(T, Min)
    ; Min = inf
    ).

:- export(fd_sup/2).
:- pred fd_sup(X, Max) : fdvar(X) # "Same as @pred{fd_max/2}.".
fd_sup(X, Max) :-
    ( reflect_term(X, 'clpfd_rt:fd_sup'/2-1, T) ->
        fd_term:max(T, Max)
    ; Max = sup
    ).

:- pred reflect_term(?X, +Ctx, -T) # "@var{T} is the FD term of the
   integer or FD variable @var{X}. Fails if @var{X} is a variable that is
   not an FD variable; errors have context @var{Ctx}.".
reflect_term(X, _, T) :-
    var(X), !,
    get_attr_local(X, T).
reflect_term(X, _, T) :-
    integer(X), !,
    T = X.
reflect_term(X, Ctx, _) :-
    clpfd_error(type_error(integer, X), Ctx).

:- pred move_residuals(Rs, X) # "Adds the records @var{Rs} to the
   residual constraints of the FD term @var{X}.".
move_residuals([], _).
move_residuals([R|Rs], X) :-
    ( R = r(_, _) -> fd_term:add_propag(X, res, R) ; true ),
    move_residuals(Rs, X).
