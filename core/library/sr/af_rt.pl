:- use_module(library(aggregates), [findall/4]).
:- use_module(library(sr/sr_copy), [sr_fix_copies/2]).

% TODO:
%  - define af_rt as a module and add meta declaration for '$bf' and '$expand_resolvent'
%  - merge with bf_rt.pl

% A state is u(Resolvent, ResTail, Goal, C), C as in bf_rt.
'$sr_call'(af, P) :- '$bf'([u([P|T],T,P,_)|L],L,P).

'$bf'(X, Y, _):- X == Y, !, fail. % No (more) solutions.
'$bf'([u(Resolvent, ResTail, Goal, _)|_], _, Goal) :- ResTail == Resolvent.
'$bf'([u(Resolvent, ResTail, U_Goal, C)|Us], Urest, Goal):-
    '$expand_resolvent'(Resolvent, ResTail, U_Goal, C, Urest, NewUrest),
    '$bf'(Us, NewUrest, Goal).

'$expand_resolvent'(Rest, RestTail, _, _, X, Y) :-
    Rest == RestTail, !, X = Y.
'$expand_resolvent'([A|Rest], Rest_, Goal, C, Us, Us_):-
    ( nonvar(A), '$bfpred'(A) ->
        aggregates:findall(u(Rest,T,Goal,C), '$bfcl'(A, Rest_, T), Us, Us_),
        ( C == none -> true ; sr_copy:sr_fix_copies(Us, Us_) )
    ; aggregates:findall(u(Rest,Rest_,Goal,_), A, Us, Us_),
      sr_copy:sr_fix_copies(Us, Us_)
    ).

