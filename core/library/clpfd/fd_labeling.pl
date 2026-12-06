%% ---------------------------------------------------------------------------
%% This file is part of the CLP(FD) package for Ciao.
%% It was originally a part of SWI-Prolog.
%%
%% Copyright (C) 2007-2011 Markus Triska
%% Copyright (C) 2012-2026 CLIP Group
%%
%% Originally written by: 
%%  * Markus Triska <triska@gmx.at>
%%
%% Modified by:
%%  * Remy Haemmerle
%%  * Paula Corral (variable orders)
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
%% You should have received a copy of the GNU General Public
%% License along with this library; if not, write to the Free Software
%% Foundation, Inc., 59 Temple Place, Suite 330, Boston, MA  02111-1307  USA
%%
%% As a special exception, if you link this library with other files,
%% compiled with a Free Software compiler, to produce an executable, this
%% library does not by itself cause the resulting executable to be covered
%% by the GNU General Public License. This exception does not however
%% invalidate any other reasons why the executable file might be covered by
%% the GNU General Public License.
%% ---------------------------------------------------------------------------



:- module(fd_labeling,[labeling/3], [assertions, modes, fsyntax, hiord]).


%:- use_module(library(clpfd/fd_range), [is_singleton/1]).
:- use_module(library(clpfd/fd_term)).
:- use_module(library(clpfd/fd_utils), [clpfd_error/2]).
:- use_module(library(clpfd/fd_constraints)).

:- use_module(library(hiordlib), [maplist/3]).
:- use_module(library(lists), [append/3, length/2, member/2, nth/3, reverse/2]).
:- use_module(library(random)).
:- use_module(library(random_utils), [member_rand/2]).

:- pred labeling(?Options, +Vars, +Ctx) # "Labels the FD terms @var{Vars}
   with the options @var{Options} of @pred{clpfd_rt:labeling/2}; errors
   about @var{Vars} have context @var{Ctx}.".
labeling(Options, Vars, Ctx) :-
    options_list(Options),
    finite_domains(Vars, Ctx),
    label_(Options, Options, default(leftmost), default(up), default(step),
           default(forward), [], upto_ground, Vars).

:- pred options_list(?Options) # "@var{Options} is a list.".
options_list(Options) :- options_list_(Options, Options).

:- pred options_list_(?L, +Options) # "@var{L} is a tail of the list
   @var{Options}.".
options_list_(L, _) :-
    var(L), !,
    clpfd_error(instantiation_error, 'clpfd_rt:labeling'/2-1).
options_list_([], _) :- !.
options_list_([_|L], Options) :- !,
    options_list_(L, Options).
options_list_(_, Options) :-
    clpfd_error(type_error(list, Options), 'clpfd_rt:labeling'/2-1).

:- pred finite_domains(+Vars, +Ctx) # "Each FD term in @var{Vars} has
   finite bounds.".
finite_domains([], _).
finite_domains([X|Xs], Ctx) :-
    fd_term:bounds(X, Min, Max),
    ( ( Min == inf ; Max == sup ) ->
        clpfd_error(instantiation_error, Ctx)
    ; finite_domains(Xs, Ctx)
    ).

label_([O|Os], Options, Selection, Order, Choice, VarOrder, Optim, Consistency, Vars) :-
    (   var(O)-> clpfd_error(instantiation_error, 'clpfd_rt:labeling'/2-1)
    ;   override(selection, Selection, O, Options, S1) ->
        label_(Os, Options, S1, Order, Choice, VarOrder, Optim, Consistency, Vars)
    ;   override(order, Order, O, Options, O1) ->
        label_(Os, Options, Selection, O1, Choice, VarOrder, Optim, Consistency, Vars)
    ;   override(choice, Choice, O, Options, C1) ->
        label_(Os, Options, Selection, Order, C1, VarOrder, Optim, Consistency, Vars)
    ;   override(var_order, VarOrder, O, Options, V1) ->
        label_(Os, Options, Selection, Order, Choice, V1, Optim, Consistency, Vars)
%        ;   optimisation(O) ->
%            label_(Os, Options, Selection, Order, Choice, VarOrder, [O|Optim], Consistency, Vars)
    ;   consistency(O, O1) ->
        label_(Os, Options, Selection, Order, Choice, VarOrder, Optim, O1, Vars)
    ;   clpfd_error(domain_error(labeling_option, O), 'clpfd_rt:labeling'/2-1)
    ).
label_([], _Options, Selection, Order, Choice, VarOrder, Optim0, Consistency, Vars) :-
%        maplist(arg(1), [Selection,Order,Choice], [S,O,C]),
    maplist((''(X, Y) :- arg(1, X, Y)), [Selection,Order,Choice,VarOrder], [S,O,C,V]),
    (   Optim0 == [] ->
        order_vars(V, Vars, Vars1),
        label__(Vars1, S, O, C, Consistency)
    ;   
        % TODO: Optimization not implemented
        clpfd_error(not_implemented, 'clpfd_rt:labeling'/2-1)
    ).

label__([], _, _, _, Consistency) :- !,
    (   Consistency = upto_in(I0,I) -> I0 = I
    ;   true
    ).
label__(Vars, Selection, Order, Choice, Consistency) :-
    select_var(Selection, Vars, Var, RVars),
    % (   Consistency = upto_in(I0,I), clpfd:fd_get(Var, _, Ps), all_dead(Ps) ->
    %                     clpfd:fd_size(Var, Size),
    %                     I1 is I0*Size,
    %                     label(RVars, Selection, Order, Choice, upto_in(I1,I))
    %                 ;   Consistency = upto_in, clpfd:fd_get(Var, _, Ps), all_dead(Ps) ->
    %                     label__(RVars, Selection, Order, Choice, Consistency)
    %                 ;   choice_order_variable(Choice, Order, Var, RVars, Vars, Selection, Consistency)
    %                 )   
    choice_order_variable(Choice, Order, Var, RVars, Vars, Selection, Consistency).

choice_order_variable(step, Order, Var, Vars, Vars0, Selection, Consistency) :-
    next_value(Order, Var, Next),!,
    (   fd_constraints:'a=t'(Var, Next),
        label__(Vars, Selection, Order, step, Consistency)
    ;
        fd_constraints:'a<>t'(Var, Next),
        label__(Vars0, Selection, Order, step, Consistency)
    ).
choice_order_variable(enum, Order, Var, Vars, _, Selection, Consistency) :-!,
    enum_value(Order, Var, Val),
    fd_constraints:'a=t'(Var, Val),
    label__(Vars, Selection, Order, enum, Consistency).
choice_order_variable(bisect, Order, Var, _, Vars0, Selection, Consistency) :-
    fd_term:bounds(Var, I, S), I \= S, !,
    Mid0 is (I + S) // 2,
    (   Mid0 = S -> Mid is Mid0 - 1 ; Mid = Mid0 ),
    (   bisect_low_first(Order) ->
        ( fd_constraints:'a=<t'(Var, Mid) ; fd_constraints:'t<b'(Mid, Var) )
    ;   ( fd_constraints:'t<b'(Mid, Var) ; fd_constraints:'a=<t'(Var, Mid) )
    ),
    label__(Vars0, Selection, Order, bisect, Consistency).
choice_order_variable(Choice, Order, _, Vars, _, Selection, Consistency) :-
    label__(Vars, Selection, Order, Choice, Consistency).

:- pred next_value(+Order, +Var, -Val) # "@var{Val} is the value of
   @var{Var} to try first in value order @var{Order}. Fails if @var{Var}
   is a singleton.".
next_value(random_value(_), Var, Val) :- !,
    \+ fd_term:is_singleton(Var),
    fd_term:dom(Var, Dom),
    random_element(Dom, Val).
next_value(Order, Var, Val) :-
    fd_term:next_in_dom(Order, Var, Val).

:- pred enum_value(+Order, +Var, -Val) # "Enumerates on backtracking
   the values @var{Val} of @var{Var}, in value order @var{Order}.".
enum_value(up, Var, Val) :-
    fd_term:enum(Var, Val).
enum_value(down, Var, Val) :-
    fd_term:dom(Var, Dom),
    reverse(Dom, RDom),
    member(Val, RDom).
enum_value(random_value(_), Var, Val) :-
    fd_term:dom(Var, Dom),
    member_rand(Val, Dom).

:- pred bisect_low_first(+Order) # "Bisection with value order
   @var{Order} tries the lower half first.".
bisect_low_first(up).
bisect_low_first(random_value(_)) :- random(0, 1, R), R =:= 0.

:- pred random_element(+L, -X) # "@var{X} is an element of the
   non-empty list @var{L} chosen at random.".
random_element(L, X) :-
    length(L, N),
    random(1, N, I),
    nth(I, L, X).

:- meta_predicate(override(pred(1), +, +, +, -)).
override(What, Prev, Value, Options, Result) :-
    What(Value),
    override_(Prev, Value, Options, Result).

override_(default(_), Value, _, user(Value)).
override_(user(Prev), Value, Options, _) :-
    (   Value == Prev ->
        clpfd_error(domain_error(nonrepeating_labeling_options, Options), 'clpfd_rt:labeling'/2-1)
    ;   clpfd_error(domain_error(consistent_labeling_options, Options), 'clpfd_rt:labeling'/2-1)
    ).

selection(ff).
selection(ffc).
selection(min).
selection(max).
selection(leftmost).
selection(random_variable(Seed)) :-
    seed(Seed).

choice(step).
choice(enum).
choice(bisect).

order(up).
order(down).
% TODO: random_variable and random_value currently both set the seed,
% so exchanging the options can yield different results.
order(random_value(Seed)) :-
    seed(Seed).

:- pred seed(?Seed) # "Seeds the random generator with the integer
   @var{Seed}.".
seed(Seed) :-
    ( integer(Seed) -> random:srandom(Seed)
    ; var(Seed) -> clpfd_error(instantiation_error, 'clpfd_rt:labeling'/2-1)
    ; clpfd_error(type_error(integer, Seed), 'clpfd_rt:labeling'/2-1)
    ).

var_order(forward).
var_order(backward).
var_order(inout).

:- pred order_vars(+VarOrder, +Vars, -Vars1) # "@var{Vars1} is the list
   @var{Vars} rearranged as the variable order @var{VarOrder} says.".
order_vars(forward, Vars, Vars).
order_vars(backward, Vars, Vars1) :-
    reverse(Vars, Vars1).
order_vars(inout, Vars, Vars1) :-
    inout(Vars, Vars1).

:- pred inout(+L, -R) # "@var{R} is the list @var{L} from its middle
   out: the middle element (of a list of odd length), then the elements
   of the first half from the last, each followed by the element of
   the second half at the same distance from the middle.".
inout(L, R) :-
    length(L, N),
    H is N // 2,
    length(L1, H),
    append(L1, L2, L),
    reverse(L1, R1),
    (   N mod 2 =:= 1 ->
        L2 = [M|L3], R = [M|R0],
        interleave(R1, L3, R0)
    ;   interleave(R1, L2, R)
    ).

:- pred interleave(+L1, +L2, -R) # "@var{R} takes the elements of the
   lists @var{L1} and @var{L2}, of the same length, in turns.".
interleave([], [], []).
interleave([X|Xs], [Y|Ys], [X,Y|R]) :-
    interleave(Xs, Ys, R).

consistency(upto_in(I), upto_in(1, I)).
consistency(upto_in, upto_in).
consistency(upto_ground, upto_ground).

%optimisation(min(_)).
%optimisation(max(_)).

select_var(leftmost, [Var|Vars], Var, Vars).
select_var(min, [V|Vs], Var, RVars) :-
    find_min(Vs, V, Var),
    delete_eq([V|Vs], Var, RVars).
select_var(max, [V|Vs], Var, RVars) :-
    find_max(Vs, V, Var),
    delete_eq([V|Vs], Var, RVars).
select_var(ff, [V|Vs], Var, RVars) :-
    fd_term:size(V, S),
    find_ff(Vs, V, S, Var),
    delete_eq([V|Vs], Var, RVars).
select_var(ffc, [V|Vs], Var, RVars) :-
    fd_term:size(V, S),
    find_ffc(Vs, V, S, ~(fd_term:propag_count(V)), Var),
    delete_eq([V|Vs], Var, RVars).
select_var(random_variable(_), Vars0, Var, Vars) :-
    random_element(Vars0, Var),
    delete_eq(Vars0, Var, Vars).

find_min([], Var, Var).
find_min([V|Vs], CM, Min) :-
    (   min_lt(V, CM) ->
        find_min(Vs, V, Min)
    ;   find_min(Vs, CM, Min)
    ).

find_max([], Var, Var).
find_max([V|Vs], CM, Max) :-
    (   max_gt(V, CM) ->
        find_max(Vs, V, Max)
    ;   find_max(Vs, CM, Max)
    ).              

find_ff([], Var, _, Var) :- !.
find_ff(_, Var, 1, Var) :- !.
find_ff([V|Vs], CM, S0, FF) :-
    (  
        fd_term:size(V, S1),  S1 < S0 ->
        find_ff(Vs, V, S1, FF)
    ;
        find_ff(Vs, CM, S0, FF)
    ).

:- pred find_ffc(+Vars, +Var0, +Size0, +Count0, -FFC) # "@var{FFC} is
   the variable with the smallest domain among @var{Var0} (of domain
   size @var{Size0} and with @var{Count0} propagators) and @var{Vars},
   and, among those, the one with the most propagators.".
find_ffc([], Var, _, _, Var) :- !.
find_ffc(_, Var, 1, _, Var) :- !.
find_ffc([V|Vs], CM, S0, C0, FFC) :-
    fd_term:size(V, S1),
    (   S1 < S0 ->
        find_ffc(Vs, V, S1, ~(fd_term:propag_count(V)), FFC)
    ;   S1 =:= S0, fd_term:propag_count(V, C1), C1 > C0 ->
        find_ffc(Vs, V, S1, C1, FFC)
    ;   find_ffc(Vs, CM, S0, C0, FFC)
    ).

min_lt(X,Y) :- fd_term:min(X,LX), fd_term:min(Y, LY), LX < LY.

max_gt(X,Y) :- fd_term:max(X,UX), fd_term:max(Y, UY), UX < UY.


delete_eq([], _, []).
delete_eq([X|Xs], Y, List) :-
    (   fd_term:is_singleton(X) -> delete_eq(Xs, Y, List)
    ;   X == Y -> List = Xs
    ;   List = [X|Tail],
        delete_eq(Xs, Y, Tail)
    ).

