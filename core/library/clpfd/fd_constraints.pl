%% ---------------------------------------------------------------------------
%% This file is part of the clpfd package for Ciao
%%
%% Copyright (C) 2006-2013 CLIP Group
%%
%% Originally written by:
%%   * Emilio Jesus Gallego Arias
%%
%% Modified by:
%%   * Remy Haemmerle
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

:- module(fd_constraints,
    [x_in_range/3,
     x_in_y/2,
     'a+b=c'/3,
     'a+t=c'/3,
     'a-b=c'/3,
     'a-t=c'/3,
     'a=b*t'/3,
     'a=b*c'/3,
     'a=b'/2,
     'a=t'/2,
     'a=b'/2,
     'a=<b'/2,
     'a=<t'/2,
     't=<b'/2,
     'a<b'/2,
     'a<t'/2,
     't<b'/2,
     'a<>b'/2,
     'a<>t'/2,
     'a<>b+c'/3,
     'a<>b-c'/3,
     'a<>b+t'/3,
     'a<>b-t'/3,
     '|a-b|<>c'/3,
     'a=b//c'/3,
     'a=div(b,c)'/3,
     'a=b mod c'/3,
     'a=b rem c'/3,
     'a=min(b,c)'/3,
     'a=max(b,c)'/3,
     'a=abs(b)'/2,
     'a=b^c'/3,
     reified/4,
     fd_all_different/1
    ],
    [assertions, regtypes]).

:- use_package(library(clpfd/indexicals)).
:- use_module(library(clpfd/fd_arith)).

:- doc(title,   "Basic indexicals for the Finite Domain library").

:- doc(author,  "Emilio Jes@'{u}s Gallego Arias"). %
:- doc(license, "GPL"). 

:- doc(module,  "This module provides basic term manipulation.").

% Constant range.
x_in_range(X, Min, Max) +:
    X in c(Min)..c(Max).

x_in_y(X, Y) +:
    X in dom(Y).

% Example from German on how to select the modes, this needs much more work.
% :- trust 'a+b=c'(A,B,C) : integer(B) => 'a+b=c'(A,B,C) equiv 'a+t=c'(A,B,C).
%% KK :- trust pred 'a+b=c'(A,B,C) : integer(B) + equiv('a+t=c'(A,B,C)).
%% KK :- calls 'a+t=c'(A,B,C) : integer(B).
%% KK :- pred 'a+t=c'(A,B,C) : integer(B).

% Experimental support for auto-compiling.
:- new_declaration(shape/2).
:- shape('a+b=c', A+B=C).

% Adds three numbers.
'a+b=c'(X, Y, Z) +:
    X in min(Z)-max(Y) .. max(Z)-min(Y),
    Y in min(Z)-max(X) .. max(Z)-min(X),
    Z in min(X)+min(Y) .. max(X)+max(Y).

'a+t=c'(X, Y, Z) +:
    X in min(Z)-c(Y) .. max(Z)-c(Y),
    Z in min(X)+c(Y) .. max(X)+c(Y).

% Subtraction
%% Note (MCL): isn't it easier to put it in terms of addition?
'a-b=c'(X, Y, Z) +:
    X in min(Z)+min(Y) .. max(Z)+max(Y),
    Y in min(X)-max(Z) .. max(X)-min(Z),
    Z in min(X)-max(Y) .. max(X)-min(Y).

'a-t=c'(X, Y, Z) +:
    X in min(Z)+c(Y) .. max(Z)+c(Y),
    Z in min(X)-c(Y) .. max(X)-c(Y).

%% Cannot do pointwise ranges :/
'a=b*t'(X,Y,C) +:
    X in mulmin(Y,C)..mulmax(Y,C),
    Y in divmin(X,C)..divmax(X,C).

'a=b*c'(X,Y,Z) +:
    X in mulmin(Y,Z)..mulmax(Y,Z),
    Y in divmin(X,Z)..divmax(X,Z),
    Z in divmin(X,Y)..divmax(X,Y).

% Functions of FD expressions, with the bounds of fd_arith. A divisor
% is not 0.

'a=b//c'(Z, X, Y) :- 'a<>t'(Y, 0), 'a=b//c_'(Z, X, Y).

'a=b//c_'(Z, X, Y) +:
    Z in fn(tdiv_lo, X, Y)..fn(tdiv_hi, X, Y),
    X in fn(tdiv_inv_lo, Z, Y)..fn(tdiv_inv_hi, Z, Y).

'a=div(b,c)'(Z, X, Y) :- 'a<>t'(Y, 0), 'a=div(b,c)_'(Z, X, Y).

'a=div(b,c)_'(Z, X, Y) +:
    Z in fn(fdiv_lo, X, Y)..fn(fdiv_hi, X, Y),
    X in fn(fdiv_inv_lo, Z, Y)..fn(fdiv_inv_hi, Z, Y).

'a=b mod c'(Z, X, Y) :- 'a<>t'(Y, 0), 'a=b mod c_'(Z, X, Y).

'a=b mod c_'(Z, X, Y) +:
    Z in fn(mod_lo, X, Y)..fn(mod_hi, X, Y).

'a=b rem c'(Z, X, Y) :- 'a<>t'(Y, 0), 'a=b rem c_'(Z, X, Y).

'a=b rem c_'(Z, X, Y) +:
    Z in fn(rem_lo, X, Y)..fn(rem_hi, X, Y).

'a=min(b,c)'(Z, X, Y) +:
    Z in fn(min_lo, X, Y)..fn(min_hi, X, Y),
    X in min(Z)..c(sup),
    Y in min(Z)..c(sup).

'a=max(b,c)'(Z, X, Y) +:
    Z in fn(max_lo, X, Y)..fn(max_hi, X, Y),
    X in c(inf)..max(Z),
    Y in c(inf)..max(Z).

'a=abs(b)'(Z, X) +:
    Z in fn(abs_lo, X)..fn(abs_hi, X),
    X in ((c(0)-max(Z))..(c(0)-min(Z))) \/ (min(Z)..max(Z)).

% With a constant exponent the base is also pruned, by the roots of Z.
'a=b^c'(Z, X, N) :- integer(N), !, 'a=b^t'(Z, X, N).
'a=b^c'(Z, X, Y) :- 'a=b^c_'(Z, X, Y).

'a=b^t'(Z, _, 0) :- !, 'a=t'(Z, 1).
'a=b^t'(Z, X, 1) :- !, 'a=b'(Z, X).
'a=b^t'(Z, X, N) :- N < 0, !,
    'a<>t'(X, 0), x_in_range(X, -1, 1), 'a=b^c_'(Z, X, N).
'a=b^t'(Z, X, N) :- N mod 2 =:= 0, !, 'a=b^even'(Z, X, N).
'a=b^t'(Z, X, N) :- 'a=b^odd'(Z, X, N).

'a=b^c_'(Z, X, Y) +:
    Z in fn(pow_lo, X, Y)..fn(pow_hi, X, Y).

'a=b^even'(Z, X, N) +:
    Z in fn(pow_lo, X, N)..fn(pow_hi, X, N),
    X in ((c(0)-fn(root_hi, Z, N))..(c(0)-fn(root_lo, Z, N)))
         \/ (fn(root_lo, Z, N)..fn(root_hi, Z, N)).

'a=b^odd'(Z, X, N) +:
    Z in fn(pow_lo, X, N)..fn(pow_hi, X, N),
    X in fn(sroot_lo, Z, N)..fn(sroot_hi, Z, N).

% Reification

:- pred reified(Rel, A, C, B) # "@var{B} is the truth value (0 or 1)
   of the relation @var{Rel} between the FD terms @var{A} and @var{C}:
   @tt{eq}, @tt{ne}, @tt{lt} or @tt{le}, or @tt{in}, with @var{C} a
   range.".
reified(Rel, A, C, B) :-
    integer(B), !,
    ( B =:= 1 -> post_rel(Rel, A, C)
    ; B =:= 0 -> post_neg(Rel, A, C)
    ).
reified(Rel, A, C, B) :-
    x_in_range(B, 0, 1),
    fd_term:add_propag(B, val, 'fd_constraints:reif_post'(Rel, A, C, B, _)),
    reif_bounds(Rel, B, A, C).

:- pred reif_post(Rel, A, C, B, Done) # "Posts the relation, or its
   negation, once @var{B} is known, unless @var{Done} says it was
   posted.".
reif_post(Rel, A, C, B, Done) :-
    ( nonvar(Done) -> true
    ; Done = posted,
      fd_term:min(B, V),
      ( V =:= 1 -> post_rel(Rel, A, C) ; post_neg(Rel, A, C) )
    ).

:- pred post_rel(Rel, A, C) # "Posts the relation @var{Rel}.".
post_rel(eq, A, C) :- 'a=b'(A, C).
post_rel(ne, A, C) :- 'a<>b'(A, C).
post_rel(lt, A, C) :- 'a<b'(A, C).
post_rel(le, A, C) :- 'a=<b'(A, C).
post_rel(in, A, R) :- fd_term:tell_range(A, R).

:- pred post_neg(Rel, A, C) # "Posts the negation of the relation
   @var{Rel}.".
post_neg(eq, A, C) :- 'a<>b'(A, C).
post_neg(ne, A, C) :- 'a=b'(A, C).
post_neg(lt, A, C) :- 'a=<b'(C, A).
post_neg(le, A, C) :- 'a<b'(C, A).
post_neg(in, A, R) :-
    fd_range:complement(R, CR),
    fd_term:tell_range(A, CR).

:- pred reif_bounds(Rel, B, A, C) # "@var{B} is 1 when the domains
   of @var{A} and @var{C} entail @var{Rel}, and 0 when they exclude
   it.".
reif_bounds(eq, B, A, C) :- 'reif_eq'(B, A, C).
reif_bounds(ne, B, A, C) :- 'reif_ne'(B, A, C).
reif_bounds(lt, B, A, C) :- 'reif_lt'(B, A, C).
reif_bounds(le, B, A, C) :- 'reif_le'(B, A, C).
reif_bounds(in, B, A, R) :- 'reif_in'(B, A, R).

'reif_eq'(B, A, C) +:
    B in fnd(eq_lo, A, C)..fnd(eq_hi, A, C).

'reif_ne'(B, A, C) +:
    B in fnd(ne_lo, A, C)..fnd(ne_hi, A, C).

'reif_lt'(B, A, C) +:
    B in fn(lt_lo, A, C)..fn(lt_hi, A, C).

'reif_le'(B, A, C) +:
    B in fn(le_lo, A, C)..fn(le_hi, A, C).

'reif_in'(B, A, R) +:
    B in fnd(in_lo, A, R)..fnd(in_hi, A, R).

%       X in dom(Y)*c(C),
%% Umm this could be 
%%      Y in dom(X) //c(C). so if dom(X) = [1,4],[8,10], C= 2 the res wb [1,2], [4,5]
%       Y in {val(X)//c(C)}.

% X < Y
'a=<b'(X, Y) +:
    X in c(inf) .. max(Y),
    Y in min(X) .. c(sup).

'a=<t'(X, Y) +:
    X in c(inf) .. c(Y).

't=<b'(X, Y) +:
    Y in c(X) .. c(sup).

'a<b'(X, Y) +:
    X in c(inf) .. max(Y)-c(1),
    Y in min(X)+c(1) .. c(sup).

'a<t'(X, Y) +:
    X in c(inf) .. c(Y)-c(1).

't<b'(X, Y) +:
    Y in c(X)+c(1) .. c(sup).

% Indexicals optimized for queens.
'a<>b+c'(X, Y, Z) +:
    X in -{val(Y)+val(Z)},
    Y in -{val(X)-val(Z)},
    Z in -{val(X)-val(Y)}.

'a<>b-c'(X, Y, Z) +:
    X in -{val(Y)-val(Z)},
    Y in -{val(X)+val(Z)},
    Z in -{val(Y)-val(X)}.

% Super optimized ones.
'a<>b+t'(X, Y, Z) +:
    X in -{val(Y)+c(Z)},
    Y in -{val(X)-c(Z)}.

'a<>b-t'(X, Y, Z) :-
    'a<>b+t'(Y, X, Z).

:- pred '|a-b|<>c'(X, Y, C) # "The distance between @var{X} and
   @var{Y} is not @var{C}.".
% With C an integer (e.g., the diagonals of the N-queens) this is
% two disequalities: the value of X removes those at distance C from
% the domain of Y, and conversely. Through |X-Y| (as for any other C)
% nothing would be pruned before X and Y are known, since its bounds
% give no holes to X-Y, and each change of the bounds of X or Y would
% propagate through the auxiliary variables.
'|a-b|<>c'(X, Y, C) :-
    integer(C), !,
    '|a-b|<>t'(X, Y, C).
'|a-b|<>c'(X, Y, C) :-
    fd_term:new(D),
    'a-b=c'(X, Y, D),
    fd_term:new(A),
    'a=abs(b)'(A, D),
    'a<>b'(A, C).

'|a-b|<>t'(_, _, T) :- T < 0, !.
'|a-b|<>t'(X, Y, 0) :- !, 'a<>b'(X, Y).
'|a-b|<>t'(X, Y, T) :- 'a<>b+t'(X, Y, T), 'a<>b+t'(Y, X, T).

%  - is not monotonic, so it doesn't work ok.
% diff(X, Y) :+
%       X in -dom(Y).
'a<>b'(X, Y) +:
    X in -{val(Y)},
    Y in -{val(X)}.

%'a<>t'(X, Y) +:
%       X in -{c(Y)}.
% Optimization
'a<>t'(X, Y):-
    fd_term:prune(X, Y).

'a=b'(X, Y) +:
    X in dom(Y),
    Y in dom(X).

'a=t'(X, Y) +:
    X in {c(Y)}.

fd_all_different([]).
fd_all_different([X|Xs]) :-
    diff_with_list(X,Xs),
    fd_all_different(Xs).

diff_with_list(_X,[]).
diff_with_list(X, [Y|Ys]) :-
    'a<>b'(X,Y),
    diff_with_list(X,Ys).


%% Example:
%% x_in_range(X, 1, 200), x_in_range(Y, 90, 1000), 'a<=b'(X, Y), Y = 123, 'a+b=c'(X,Y,Z), X = 3, Z=123.
%% domain([X,Y,Z], 1,10), 'a<b'(X,Y), 'a<b'(Y,Z), 'a+b=c'(X,Y,Z), labeling([X,Y,Z]).
