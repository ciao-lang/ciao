:- use_module(library(aggregates), [findall/4]).
:- use_module(library(sr/sr_copy), [sr_fix_copies/2]).

% TODO:
%  - define bf_rt as a module and add meta declaration for '$bf' and '$expand_resolvent'
%  - merge with af_rt.pl

% A state is u(Resolvent, Goal, C), C is none if it is known to have no
% variables with attributes (see sr_copy). Only goals that are not of a
% breadth-first predicate can add them.
'$sr_call'(bf, P) :- '$bf'([u([P],P,_)|L],L,P).

'$bf'(X, Y, _):- X == Y, !, fail. % No (more) solutions.
'$bf'([u([], Goal, _)|_], _, Goal).
'$bf'([u(Resolvent, U_Goal, C)|Us], Urest, Goal):-
    '$expand_resolvent'(Resolvent, U_Goal, C, Urest, NewUrest),
    '$bf'(Us, NewUrest, Goal).

'$expand_resolvent'([], _, _, X, X).
'$expand_resolvent'([A|Rest], Goal, C, Us, Us_):-
    ( nonvar(A), '$bfpred'(A) ->
        aggregates:findall(u(Body,Goal,C), '$bfcl'(A, Body, Rest), Us, Us_),
        ( C == none -> true ; sr_copy:sr_fix_copies(Us, Us_) )
    ; aggregates:findall(u(Rest,Goal,_), A, Us, Us_),
      sr_copy:sr_fix_copies(Us, Us_)
    ).
