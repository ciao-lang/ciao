:- module(_, [], [hiord]).

:- use_module(engine(internals), ['$setarg'/4]).

:- export('$set_cutoff'/1).
'$set_cutoff'(CutoffMark) :- '$setarg'(1, CutoffMark, 1, no). % nb setarg

:- export('$unset_cutoff'/1).
'$unset_cutoff'(CutoffMark) :- '$setarg'(1, CutoffMark, 0, no). % nb setarg

% Enumerate bounds on backtracking using NextThresholdFun:
% '$iter_bound'(+CutoffMark,+NextThresholdFun,+MaxCost,+PrevCutoff0,-PrevCutoff,+CurrCutoff,-Cutoff) :-
%  - PrevCutoff: previous cutoff limit (for avoid repeating solutions)
%  - Cutoff: cutoff limit
:- export('$iter_bound'/7).
%:- meta_predicate '$iter_bound'(+,goal,+,+,+,+,+).
'$iter_bound'(_,_,_,PrevCutoff,PrevCutoff,CurrCutoff,Cutoff) :-
    Cutoff = CurrCutoff.
'$iter_bound'(CutoffMark,NextThresholdFun,MaxCost,_,PrevCutoff,CurrCutoff,Cutoff) :-
    CutoffMark = cutoff(1), % cut-off was set, increase depth
    !,
    % TODO: custom cases or generic?
    ( NextThresholdFun = inc -> NCutoff is CurrCutoff + 1
    ; NextThresholdFun = exp ->
        ( CurrCutoff < 10 -> NCutoff is CurrCutoff + 1 % TODO: 10 is adhoc here!
        ; NCutoff is CurrCutoff * 2
        )
    ; NextThresholdFun(CurrCutoff,NCutoff) % TODO: trust metapred
    ),
    ( MaxCost = unlimited -> true
    ; NCutoff =< MaxCost
    ),
    % set prev cutoff to curr cutoff, use new cutoff
    '$iter_bound'(CutoffMark,NextThresholdFun,MaxCost,CurrCutoff,PrevCutoff,NCutoff,Cutoff).

:- export('$maxcost'/2).
'$maxcost'(L,X) :- max(L,0,X).

max([],X0,X) :- !, X=X0.
max([H|B],M,R):-
    ( H > M -> NM = H
    ; NM = M
    ),
    max(B,NM,R).

