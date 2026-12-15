%% ---------------------------------------------------------------------------
%% This file is part of the clpfd package for Ciao
%%
%% Copyright (C) 2006-2012 CLIP Group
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

:- module(clpfd_tr, [trans_fd/2], [assertions]).

:- doc(title, "Translation of FD constraints").

:- include(.(clpfd_ops)).

:- use_module(library(clpfd/fd_functions), [fd_function/3]).
:- use_module(library(terms_vars), [term_variables/2]).

%% Fixme, define allowable syntax.
% clpfd_expr(Var).

%% Translation of FD constraints:
%%
%% For a constraint E1 RelOp E2:
%%
%% * E1 and E2 are compiled into atomic expressions whose value is
%%   stored in V1 and V2. 
%% * The constraint V1 RelOp V2 is generated.
%% * See the special case of Var #= Expr in the code.
%%
%% There are specific cases for when some expression is a constant.
%%
%% Compiling an expression:
%%
%% * An expression of the form SubExp1 Op SubExp2 is compiled into:
%%   (a) Code C1 and C2 which calculates the value of SubExp1 and
%%       SubExp2 and leaves it into V1 and V2
%%   (b) Code which puts together the values of the subexpressions: 
%%       C #= V1 Op V2
%%
%% * The resulting code is thus (C1, C2, C #= V1 Op V2)


%% I am generating the basic calculating the expressions before the
%% constraint to be compiled in the hope that the expression
%% calculation can fail before being completed.  That may not be the
%% case in the applications which set up constraints which are not
%% supposed to fail, and then labeling is called.  But it may help if
%% the application is generating constraints and instantiating them on
%% the fly.

%% Note that constants are detected at *compile time*.  Groundness
%% analysis could detect which variables are will be bound to a
%% constant at run time and compile the constraints accordingly -- I
%% am not sure how much optimization we can expect from that.
%%
%% So, from a high-level point of view, what I would like to write
%% here is, instead of "integer(T)" is "will_be_integer_at_runtime(T)",
%% for which "integer(T)" is a safe approximation.

:- pred trans_fd(+Goal, -Code) # "@var{Code} posts the FD constraint
   @var{Goal}. Fails if @var{Goal} is not a constraint or contains a term
   that is not an FD expression, which leaves it to the run-time
   version.".
trans_fd(Goal, (Code, clpfd_rt:clpfd_posted(Goal))) :-
    fd_relation(Goal, Rel, A, B),
    atom_concat('clpfd_rt:', Rel, QRel),
    trans_fd_(Rel, A, QRel/2-1, B, QRel/2-2, Code).

:- pred fd_relation(+Goal, -Rel, -A, -B) # "@var{Goal} is the FD
   constraint @var{Rel} between @var{A} and @var{B}.".
fd_relation(A #= B, '#=', A, B).
fd_relation(A #\= B, '#\\=', A, B).
fd_relation(A #< B, '#<', A, B).
fd_relation(A #=< B, '#=<', A, B).
fd_relation(A #> B, '#>', A, B).
fd_relation(A #>= B, '#>=', A, B).

:- pred trans_fd_(+Rel, +A, +CtxA, +B, +CtxB, -Code) # "@var{Code} posts
   @var{A} @var{Rel} @var{B}; errors in @var{A} and @var{B} have
   context @var{CtxA} and @var{CtxB}.".

%% Less than, one of them is a constant
trans_fd_('#<', T, _, B, CB, (CodeB, fd_constraints:'t<b'(T, ResB))) :-
    integer(T), !,
    compile_fd_expr(B, CB, CodeB, ResB).
trans_fd_('#<', A, CA, T, _, (CodeA, fd_constraints:'a<t'(ResA, T))) :-
    integer(T), !,
    compile_fd_expr(A, CA, CodeA, ResA).
%% General case
trans_fd_('#<', A, CA, B, CB, (CodeA, CodeB, fd_constraints:'a<b'(ResA, ResB))) :-
    compile_fd_expr(A, CA, CodeA, ResA),
    compile_fd_expr(B, CB, CodeB, ResB).

%% Greater than in terms of less than
trans_fd_('#>', A, CA, B, CB, R):- trans_fd_('#<', B, CB, A, CA, R).

%% Less or equal: similar to the case above
trans_fd_('#=<', A, CA, T, _, (CodeA, fd_constraints:'a=<t'(ResA,T))) :-
    integer(T), !,
    compile_fd_expr(A, CA, CodeA, ResA).
trans_fd_('#=<', T, _, B, CB, (CodeB, fd_constraints:'t=<b'(T,ResB))) :-
    integer(T), !,
    compile_fd_expr(B, CB, CodeB, ResB).
trans_fd_('#=<', A, CA, B, CB, (CodeA, CodeB, fd_constraints:'a=<b'(ResA,ResB))) :-
    compile_fd_expr(A, CA, CodeA, ResA),
    compile_fd_expr(B, CB, CodeB, ResB).

trans_fd_('#>=', A, CA, B, CB, R) :- trans_fd_('#=<', B, CB, A, CA, R).

%% Equality.  If one side of the equality is a variable, use the
%% translation of expressions for non-variable side and force the
%% variable where the expression result is stored to be the variable
%% in the equaliry constraint.
%trans_fd(X #= Y, Code) :-
%        isolate_var(X, Y, ABT, C), !,
%       compile_fd_expr(ABT, Code, C).

%% A variable equal to an expression of +, - and * (e.g., D1 #= D0+1
%% in a loop) is given the value of the expression, computed with
%% is/2, when its variables are integers at run time,
%% instead of posting the constraint, which would make FD variables of
%% the variable and of the expression only to bind the former.
trans_fd_('#=', A, CA, B, CB, Code) :-
    compile_fd_expr(A, CA, CodeA, ResA),
    compile_fd_expr(B, CB, CodeB, ResB),
    Post = (CodeA, CodeB, fd_constraints:'a=b'(ResA,ResB)),
    ( var(A), int_valued(B, Test) ->
        Code = (Test -> V is B, clpfd_rt:eq_value(A, CA, V) ; Post)
    ; var(B), int_valued(A, Test) ->
        Code = (Test -> V is A, clpfd_rt:eq_value(B, CB, V) ; Post)
    ; Code = Post
    ).

%% Disequality.  Several specialized disequality indexicals are
%% defined in the indexicals library.  I am not sure they are useful
%% in general, but I am translating them anyway.

%% |X-Y| #\= C (e.g., the diagonals of the N-queens) does not go
%% through |X-Y|, whose bounds would prune nothing until X and Y are
%% known, at the cost of many more propagations (see
%% fd_constraints:'|a-b|<>c'/3).
trans_fd_('#\\=', A, CA, B, CB, Code) :-
    absdiff(A, X, Y), !,
    compile_fd_expr(X, CA, CodeX, ResX),
    compile_fd_expr(Y, CA, CodeY, ResY),
    compile_fd_expr(B, CB, CodeB, ResB),
    Code = (CodeX, CodeY, CodeB, fd_constraints:'|a-b|<>c'(ResX, ResY, ResB)).
trans_fd_('#\\=', A, CA, B, CB, Code) :-
    absdiff(B, X, Y), !,
    compile_fd_expr(A, CA, CodeA, ResA),
    compile_fd_expr(X, CB, CodeX, ResX),
    compile_fd_expr(Y, CB, CodeY, ResY),
    Code = (CodeA, CodeX, CodeY, fd_constraints:'|a-b|<>c'(ResX, ResY, ResA)).
trans_fd_('#\\=', A, CA, B, CB, Code) :-
    nonvar(B),
    diseq_special(A, CA, B, CB, Code0), !,
    Code = Code0.
trans_fd_('#\\=', A, CA, B, CB, Code) :-
    nonvar(A),
    diseq_special(B, CB, A, CA, Code0), !,
    Code = Code0.
% General disequality
trans_fd_('#\\=', A, CA, B, CB, (CodeA, CodeB, fd_constraints:'a<>b'(ResA,ResB))) :-
    compile_fd_expr(A, CA, CodeA, ResA),
    compile_fd_expr(B, CB, CodeB, ResB).

:- pred diseq_special(+A, +CA, +B, +CB, -Code) # "@var{Code} posts
   @var{A} @tt{#\\\\=} @var{B} with a specialized indexical, if @var{B} is
   an integer, a sum or a difference.".
diseq_special(A, CA, T, _, (CodeA, fd_constraints:'a<>t'(ResA, T))) :-
    integer(T), !,
    compile_fd_expr(A, CA, CodeA, ResA).
diseq_special(A, CA, X + Y, CB, Code) :-
    detect_integer(X, Y, C, T), !,   % Take care of B + T and T + B
    compile_fd_expr(A, CA, CodeA, ResA),
    compile_fd_expr(C, CB, CodeC, ResC),
    Code = (CodeA, CodeC, fd_constraints:'a<>b+t'(ResA,ResC,T)).
diseq_special(A, CA, X + Y, CB, Code) :- !,
    compile_fd_expr(A, CA, CodeA, ResA),
    compile_fd_expr(X, CB, CodeX, ResX),
    compile_fd_expr(Y, CB, CodeY, ResY),
    Code = (CodeA, CodeX, CodeY, fd_constraints:'a<>b+c'(ResA,ResX,ResY)).
diseq_special(A, CA, X - T, CB, Code) :-
    integer(T), !, % Take care of B - T % TODO: add missing 'a+b<>t' for T - B
    compile_fd_expr(A, CA, CodeA, ResA),
    compile_fd_expr(X, CB, CodeX, ResX),
    Code = (CodeA, CodeX, fd_constraints:'a<>b-t'(ResA,ResX,T)).
diseq_special(A, CA, X - Y, CB, Code) :-
    compile_fd_expr(A, CA, CodeA, ResA),
    compile_fd_expr(X, CB, CodeX, ResX),
    compile_fd_expr(Y, CB, CodeY, ResY),
    Code = (CodeA, CodeX, CodeY, fd_constraints:'a<>b-c'(ResA,ResX,ResY)).

:- pred int_valued(+E, -Test) # "@var{E} is an integer or an expression
   of @tt{+}, @tt{-} and @tt{*} whose value is that of @tt{is/2} if the
   goal @var{Test} succeeds, which tests that its variables are
   integers.".
int_valued(E, Test) :-
    nonvar(E),
    arith_expr(E),
    term_variables(E, Vs),
    int_tests(Vs, Test).

:- pred arith_expr(+E) # "@var{E} is made of variables and integers with
   @tt{+}, @tt{-} and @tt{*}.".
arith_expr(E) :- var(E), !.
arith_expr(E) :- integer(E), !.
arith_expr(A + B) :- arith_expr(A), arith_expr(B).
arith_expr(A - B) :- arith_expr(A), arith_expr(B).
arith_expr(A * B) :- arith_expr(A), arith_expr(B).
arith_expr(- A) :- arith_expr(A).

:- pred int_tests(+Vs, -Test) # "@var{Test} tests that the variables
   @var{Vs} are integers.".
int_tests([], true).
int_tests([V], integer(V)) :- !.
int_tests([V|Vs], (integer(V), Test)) :- int_tests(Vs, Test).

:- pred absdiff(+E, -X, -Y) # "@var{E} is @tt{abs(@var{X}-@var{Y})}.".
absdiff(E, X, Y) :-
    nonvar(E), E = abs(D),
    nonvar(D), D = X - Y.

%% Utility predicates: identify integers and variables in order to
%% select the most appropriate indexical.
:- pred detect_integer(+A, +B, -E, -T) # "One of @var{A} and @var{B} is
   the integer @var{T} (@var{B} if both are) and @var{E} is the
   other.".
detect_integer(A, B, A, B):- integer(B), !.
detect_integer(A, B, B, A):- integer(A), !.

% isolate_var(A, B, A, B):- var(B), !.
% isolate_var(A, B, B, A):- var(A), !.


%% Compilation of expressions: return the code and the variable which
%% will hold the result.

:- pred compile_fd_expr(+E, +Ctx, -Code, -Res) # "@var{Code} constrains
   @var{Res} to the value of the FD expression @var{E}; errors have
   context @var{Ctx}. Fails if @var{E} contains a term that is not an FD
   expression.".

%% A variable, which may be bound to an expression at run time
compile_fd_expr(A, Ctx, clpfd_rt:linearize_fd(A, Ctx, X), X) :- var(A), !.

%% Just an integer.
compile_fd_expr(A, _, true, A) :- integer(A),      !.

%% Addition with a constant or with a general expression.
compile_fd_expr(X+Y, Ctx, (CodeA, fd_term:new(ResC), fd_constraints:'a+t=c'(ResA, T, ResC)), ResC) :-
    detect_integer(X, Y, A, T), !,
    compile_fd_expr(A, Ctx, CodeA, ResA).
compile_fd_expr(A+B, Ctx, (CodeA, CodeB, fd_term:new(Res), fd_constraints:'a+b=c'(ResA, ResB, Res)), Res) :- !,
    compile_fd_expr(A, Ctx, CodeA, ResA),
    compile_fd_expr(B, Ctx, CodeB, ResB).

%% Subtraction: constant and general expression
compile_fd_expr(A-T, Ctx, (CodeA, fd_term:new(Res), fd_constraints:'a-t=c'(ResA, T, Res)), Res) :-
    integer(T), !, % TODO: add missing 'a+c=t' for T-C
    compile_fd_expr(A, Ctx, CodeA, ResA).
compile_fd_expr(A-B, Ctx, (CodeA, CodeB, fd_term:new(Res), fd_constraints:'a-b=c'(ResA, ResB, Res)), Res) :- !,
    compile_fd_expr(A, Ctx, CodeA, ResA),
    compile_fd_expr(B, Ctx, CodeB, ResB).

%% Negation
compile_fd_expr(-A, Ctx, (CodeA, fd_term:new(Res), fd_constraints:'a-b=c'(0, ResA, Res)), Res) :- !,
    compile_fd_expr(A, Ctx, CodeA, ResA).

%% Multiplication by a number and general case
compile_fd_expr(X*Y, Ctx, (CodeB, fd_term:new(Res), fd_constraints:'a=b*t'(Res, VarB, T)), Res) :-
    detect_integer(X, Y, B, T), !,
    compile_fd_expr(B, Ctx, CodeB, VarB).
compile_fd_expr(B*C, Ctx, (CodeB, CodeC, fd_term:new(Res), fd_constraints:'a=b*c'(Res, VarB, VarC)), Res) :- !,
    compile_fd_expr(B, Ctx, CodeB, VarB),
    compile_fd_expr(C, Ctx, CodeC, VarC).

%% Other functions
compile_fd_expr(E, Ctx, (Codes, fd_term:new(Res), fd_constraints:G), Res) :-
    fd_function(E, C, Args), !,
    compile_fd_args(Args, Ctx, Codes, Rs),
    G =.. [C, Res|Rs].

:- pred compile_fd_args(+Es, +Ctx, -Code, -Rs) # "@var{Code} constrains
   each of @var{Rs} to the value of the corresponding expression of
   @var{Es}.".
compile_fd_args([], _, true, []).
compile_fd_args([E|Es], Ctx, (Code, Codes), [R|Rs]) :-
    compile_fd_expr(E, Ctx, Code, R),
    compile_fd_args(Es, Ctx, Codes, Rs).
