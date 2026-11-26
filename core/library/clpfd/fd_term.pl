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

:- module(fd_term,
    [
        fd_term_t/1,

        max/2,
        min/2,
        bounds/3,
        size/2,
        dom/2,
        dom_term/2,
        range/2,

        is_singleton/1,
        integerize/2,

        in/2,
        dom_range/2,
        new/1,
        var_id/2,

        prune/2,
        tell_range/2,
        % delay_val/2,
        %
        add_propag/3,
        propag_count/2,
        residuals/2,

        mul_min/3,
        mul_max/3,
        div_min/3,
        div_max/3,
        bounds_min/2,
        bounds_max/2,

        next_in_dom/3,
        enum/2
    ],
    [assertions, regtypes, modes, fsyntax, dcg]).

:- include(library(clpfd/fd_ops)).

:- use_package(library(clpfd/clpfd_debug)).

:- use_module(library(clpfd/fd_utils), [clpfd_error/2]).
:- use_module(library(clpfd/fd_var)).
:- use_module(library(clpfd/fd_range)).
:- use_module(library(clpfd/fd_pchains)).
:- use_module(library(clpfd/clpfd_stats)).

:- use_module(library(clpfd/clpfd_rt), [fd_range_expr/1]). % TODO: move type here? cyclic dep

%% FD solver Core.

%% This part is pure, but relies in an imperative fd_range and fd_var
%% implementation.

%% Finite Domain terms.
:- regtype fd_term_t/1  # "Finite Domain Objects, representing a free/ground FD variable".

fd_term_t := ~fd_var_t  % # "A FD variable"
      |  ~int. % # "A FD integer"

:- pred min(+fd_term_t, -fd_range_bound_t/*-fd_int_t*/) #
    "Returns the minimum value a FD term may take. Not complete.".
min(X, Min):-
    fd_var:get_range(X, Range), !,
    fd_range:min(Range, Min).
min(X, Min) :-
    % trust(fd_int_t(X)), !,
    Min = X.

:- pred max(+fd_term_t, -fd_range_bound_t/*-fd_int_t*/) #
    "Returns the maxium value a FD term may take. Not complete.".
max(X, Max) :-
    fd_var:get_range(X, Range), !,
    fd_range:max(Range, Max).
max(X, Max) :-
    % trust(fd_int_t(X)), !,
    Max = X.

:- pred bounds(+fd_term_t, -fd_range_bound_t/*-fd_int_t*/, -fd_range_bound_t/*-fd_int_t*/) #
    "Returns current bounds for a FD term. Not complete.".
bounds(X, Min, Max) :-
    fd_var:get_range(X, Range), !,
    fd_range:min(Range, Min),
    fd_range:max(Range, Max).
bounds(X, Min, Max) :-
    % trust(fd_int_t(X)), !,
    Min = X, Max = X.

:- pred size(+fd_term_t, -fd_range_bound_t/*-fd_int_t*/) #
    "Returns the size of the range of a FD term".
size(X, Size):-
    fd_var:get_range(X, Range), !,
    fd_range:size(Range, Size).
size(_X, Size):-
    % trust(fd_int_t(_X)), !,
    Size = 1.

:- pred dom(+fd_term_t, -list(int)/*-idx_dom_t*/) #
    "".
dom(X, Dom):-
    fd_var:get_range(X, Range), !,
    fd_range:get_domain(Range, Dom).
dom(X, Dom):-
    % trust(fd_int_t(X)), !,
    Dom = [X].

:- pred dom_term(+fd_term_t, -term).
dom_term(X, Dom):-
    fd_var:get_range(X, Range), !,
    fd_range:get_domain_term(Range, Dom).
dom_term(X, Dom):-
    % trust(fd_int_t(X)), !,
    Dom = X.

:- pred range(+fd_term_t, -fd_range_t).
range(X, Range) :- 
    fd_var:get_range(X, Range), !.
range(X, Range) :-
    % trust(integer(X)), !,
    fd_range:new(X, X, Range).

enum(X, E):-
    fd_var:get_range(X, Range),!,
    fd_range:enum(Range, E).
enum(X, E):-
    % trust(integer(X)), !
    X = E.

% fails for constante
next_in_dom(Order, X, Next):-
    fd_var:get_range(X, Range),
    fd_range:next_in_dom(Order, Range, Next).

is_singleton(X) :- int(X), !.
is_singleton(X) :- !, fd_var:get_range(X, R), fd_range:is_singleton(R).

integerize(X, Y) :-
    int(X), !, X = Y.

integerize(X, Y) :- !,
    fd_var:get_range(X, Range),
    fd_range:singleton_to_bound(Range, Y).

% :- pred delay_val(+fd_term_t, -int).
% delay_val(X, V) :-
%       fd_var:get_range(X, R), !,
%       (
%           fd_range:singleton_to_int(R, V) -> 
%           true
%       ;
%           clpfd_error("Aggg, ground-need analysis failed at compile time: ~n", [])
%       ).
% delay_val(X, V) :- 
%       % trust(integer(X)), !,
%       X = V.

:- pred in(+fd_term_t, ?fd_range_expr/*+idx_dom_t*/).
in(X, Dom):-
    dom_range(Dom, Range),
    tell_range(X, Range).

:- pred dom_range(?Dom, -Range)
   # "@var{Range} is the range denoted by the domain @var{Dom}. Fails if
   it is empty.".
dom_range(Dom, Range) :-
    dom_range_(Dom, Dom, Range0),
    Range0 \== empty,
    Range = Range0.

:- pred dom_range_(?Dom, +Top, -Range)
   # "@var{Range} is the range denoted by @var{Dom}, a subterm of the
   domain @var{Top}, or @tt{empty}.".
dom_range_(D, _, _) :-
    var(D), !,
    clpfd_error(instantiation_error, 'clpfd_rt:in'/2-2).
dom_range_(D1 \/ D2, Top, Range) :- !,
    dom_range_(D1, Top, R1),
    dom_range_(D2, Top, R2),
    range_union(R1, R2, Range).
dom_range_(L .. H, Top, Range) :- !,
    dom_bound(L, inf, Top, Min),
    dom_bound(H, sup, Top, Max),
    ( fd_range:new(Min, Max, Range0) -> Range = Range0 ; Range = empty ).
dom_range_(I, _, Range) :-
    integer(I), !,
    fd_range:new(I, I, Range).
dom_range_(_, Top, _) :-
    clpfd_error(domain_error(clpfd_domain, Top), 'clpfd_rt:in'/2-2).

:- pred dom_bound(?B, +Inf, +Top, -V)
   # "@var{V} is the value of the bound @var{B} of the domain @var{Top}:
   an integer, @var{Inf} (@tt{inf} for a lower bound, @tt{sup} for an
   upper one), or a ground integer expression.".
dom_bound(B, _, _, _) :-
    var(B), !,
    clpfd_error(instantiation_error, 'clpfd_rt:in'/2-2).
dom_bound(B, _, _, V) :-
    integer(B), !,
    V = B.
dom_bound(B, Inf, _, V) :-
    B == Inf, !,
    V = B.
dom_bound(B, _, Top, V) :-
    struct(B), !,
    ( ground(B) -> true
    ; clpfd_error(instantiation_error, 'clpfd_rt:in'/2-2)
    ),
    V0 is B,
    ( integer(V0) -> V = V0
    ; clpfd_error(domain_error(clpfd_domain, Top), 'clpfd_rt:in'/2-2)
    ).
dom_bound(_, _, Top, _) :-
    clpfd_error(domain_error(clpfd_domain, Top), 'clpfd_rt:in'/2-2).

:- pred range_union(+R1, +R2, -R)
   # "@var{R} is the union of @var{R1} and @var{R2}, ranges or
   @tt{empty}.".
range_union(empty, R, R) :- !.
range_union(R, empty, R) :- !.
range_union(R1, R2, R) :-
    fd_range:union(R1, R2, R).

:- pred new(+fd_term_t).
new := ~(fd_var:default).


:- pred var_id(+fd_var_t, -int).
var_id(Var) :=  ~(fd_var:get_id(Var)).


:- pred prune(+fd_term_t, +int).
prune(X, I):-
    fd_var:get_range(X, VarRange), !,
    (
        fd_range:remove(VarRange, I, NewRange) ->
        inc_stat(var_tell_succ),
        tell_range_and_wakeups(X, VarRange, NewRange)
    ;
        inc_stat(var_tell_fail), 
        fail
    ).
prune(X, I):-
    % trust(integer(X)), !, 
    (
        X \= I  ->
        inc_stat(int_tell_succ)
    ;
        inc_stat(int_tell_fail), 
        fail
    ).


:- pred tell_range(+fd_term_t, +fd_range_t).
tell_range(X, TellRange):-
%DEBUG  clpfd_debug("Telling ~p in ~p~n", [~fd_var:get_id(X), Range]),
    fd_var:get_range(X, VarRange), !,
    (
        fd_range:intersect(VarRange, TellRange, NewRange) ->
        inc_stat(var_tell_succ),
        tell_range_and_wakeups(X, VarRange, NewRange)
    ;
        inc_stat(var_tell_fail), 
        fail
    ).
tell_range(X, Range):-
    % trust(integer(X)), !, 
    (
        fd_range:in_range(X, Range) ->
        inc_stat(int_tell_succ)
    ;
        inc_stat(int_tell_fail), 
        fail
    ).


%% THIS IS THE MAIN HOTSPOT

%% Note that we only support linear wakeup, this is what execute
%% does. Lots os possibilities to improve that.

:- pred tell_range_and_wakeups(+fd_var_t, +fd_range_t, +fd_range_t).
tell_range_and_wakeups(_X, VarRange, NewRange) :-
    VarRange == NewRange, !.
tell_range_and_wakeups(X, VarRange, NewRange) :-
    fd_var:set_range(X, NewRange),
    fd_range:min(NewRange, Min),
    fd_range:max(NewRange, Max),
    fd_var:get_propags(X, Chains),
    (
        Min = Max ->
        execute(val, Chains)
        % fd_pchains:empty(EC),
        % fd_var:set_propags(X, EC) % Save memory? Use with care
    ;
        true
    ),
    execute(dom, Chains),
    (
        fd_range:min(VarRange, Min) ->
        true
    ;
        execute(min, Chains)
    ),
    (
        fd_range:max(VarRange, Max) ->
        true
    ;
        execute(max, Chains)
    ).

%% Bounds of products and quotients, for the indexical terms mulmin/2,
%% mulmax/2, divmin/2 and divmax/2.

:- pred mul_min(+fd_term_t, +fd_term_t, -fd_range_bound_t) # "Smallest
   product of a value of the first term and one of the second.".
mul_min(A, B, Min) :-
    corner_products(A, B, Ps),
    bounds_min(Ps, Min).

:- pred mul_max(+fd_term_t, +fd_term_t, -fd_range_bound_t) # "Greatest
   product of a value of the first term and one of the second.".
mul_max(A, B, Max) :-
    corner_products(A, B, Ps),
    bounds_max(Ps, Max).

:- pred corner_products(+A, +B, -Ps) # "@var{Ps} are the products of the
   bounds of @var{A} and of @var{B}.".
corner_products(A, B, [P1, P2, P3, P4]) :-
    bounds(A, A1, A2),
    bounds(B, B1, B2),
    fd_range:bound_mul(A1, B1, P1),
    fd_range:bound_mul(A1, B2, P2),
    fd_range:bound_mul(A2, B1, P3),
    fd_range:bound_mul(A2, B2, P4).

:- pred div_min(+fd_term_t, +fd_term_t, -fd_range_bound_t) # "Lower bound
   of the integers @var{Q} such that @var{Q} times a value of the second
   term is a value of the first; @tt{inf} if the second term can be
   0.".
div_min(A, B, Min) :-
    bounds(B, B1, B2),
    ( has_zero(B1, B2) ->
        Min = inf
    ; bounds(A, A1, A2),
      div_ceil(A1, B1, Q1), div_ceil(A1, B2, Q2),
      div_ceil(A2, B1, Q3), div_ceil(A2, B2, Q4),
      bounds_min([Q1, Q2, Q3, Q4], Min)
    ).

:- pred div_max(+fd_term_t, +fd_term_t, -fd_range_bound_t) # "Upper bound
   of the integers @var{Q} such that @var{Q} times a value of the second
   term is a value of the first; @tt{sup} if the second term can be
   0.".
div_max(A, B, Max) :-
    bounds(B, B1, B2),
    ( has_zero(B1, B2) ->
        Max = sup
    ; bounds(A, A1, A2),
      div_floor(A1, B1, Q1), div_floor(A1, B2, Q2),
      div_floor(A2, B1, Q3), div_floor(A2, B2, Q4),
      bounds_max([Q1, Q2, Q3, Q4], Max)
    ).

:- pred has_zero(+Min, +Max) # "0 is between the bounds @var{Min} and
   @var{Max}.".
has_zero(Min, Max) :-
    ( Min == inf -> true ; Min =< 0 ),
    ( Max == sup -> true ; Max >= 0 ).

:- pred div_ceil(+N, +D, -Q) # "@var{Q} is a lower bound of @var{N}/@var{D}
   rounded up, for bounds @var{N} and @var{D} with @var{D} not 0:
   exact if both are integers, @tt{inf} if both are infinite.".
div_ceil(N, D, Q) :- int(N), int(D), !,
    M is -N,
    Q is -((M - M mod D) // D).
div_ceil(N, D, Q) :-
    div_inf(N, D, inf, Q).

:- pred div_floor(+N, +D, -Q) # "@var{Q} is an upper bound of
   @var{N}/@var{D} rounded down, for bounds @var{N} and @var{D} with
   @var{D} not 0: exact if both are integers, @tt{sup} if both are
   infinite.".
div_floor(N, D, Q) :- int(N), int(D), !,
    Q is (N - N mod D) // D.
div_floor(N, D, Q) :-
    div_inf(N, D, sup, Q).

:- pred div_inf(+N, +D, +Undef, -Q) # "@var{Q} is the quotient of the
   bounds @var{N} and @var{D}, one of them infinite, or @var{Undef} if
   both are.".
div_inf(N, _, _, Q) :- int(N), !,
    Q = 0.
div_inf(N, D, _, Q) :- int(D), !,
    ( N == sup, D > 0 -> Q = sup
    ; N == inf, D < 0 -> Q = sup
    ; Q = inf
    ).
div_inf(_, _, Undef, Undef).

:- pred bounds_min(+Bs, -Min) # "@var{Min} is the smallest of the bounds
   @var{Bs}.".
bounds_min([B|Bs], Min) :- bounds_min_(Bs, B, Min).

bounds_min_([], Min, Min).
bounds_min_([B|Bs], Min0, Min) :-
    ( bound_lt(B, Min0) -> bounds_min_(Bs, B, Min)
    ; bounds_min_(Bs, Min0, Min)
    ).

:- pred bounds_max(+Bs, -Max) # "@var{Max} is the greatest of the bounds
   @var{Bs}.".
bounds_max([B|Bs], Max) :- bounds_max_(Bs, B, Max).

bounds_max_([], Max, Max).
bounds_max_([B|Bs], Max0, Max) :-
    ( bound_lt(Max0, B) -> bounds_max_(Bs, B, Max)
    ; bounds_max_(Bs, Max0, Max)
    ).

:- pred bound_lt(+B1, +B2) # "The bound @var{B1} is smaller than
   @var{B2}, with @tt{inf} below and @tt{sup} above every integer.".
bound_lt(B1, B2) :- B1 == B2, !, fail.
bound_lt(inf, _) :- !.
bound_lt(_, sup) :- !.
bound_lt(sup, _) :- !, fail.
bound_lt(_, inf) :- !, fail.
bound_lt(B1, B2) :- B1 < B2.

:- pred residuals(+fd_term_t, -list) # "The residual constraints kept in
   a FD term (in its @tt{res} chain), the last kept first.".
residuals(X, Rs) :-
    fd_var:get_propags(X, Chains), !,
    fd_pchains:items(res, Chains, Rs).
residuals(_, []).

:- pred propag_count(+fd_term_t, -int) # "Number of propagators
   attached to a FD term (0 for an integer).".
propag_count(X, N) :-
    fd_var:get_propags(X, Chains), !,
    fd_pchains:count(Chains, N).
propag_count(_, 0).

add_propag(X, Type, Const) :-
    fd_var:get_propags(X, Chains), !,
    fd_pchains:add(Type, Chains, Const).
add_propag(_Type, _X, _Const) :-
    % trust(integer(_X)), !,
    true.


