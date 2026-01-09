:- module(_, [idclause/3,trbody/3],[assertions, datafacts]).

:- use_module(library(aggregates), [findall/4]).
:- use_module(library(lists), [append/3]).

% HERE add versions
%    without formula
%    with other costs
%    with heuristic function
%    etc.
% add iterative all
% and iterative none
% and iterative opt

:- data to_export/3. % TODO: this extends interface to annotate versions!
:- data id_pred/3. % id_pred(H,B,M)
:- data id_call/3. % id_call(F,A,M)
:- data only_first/3. % only_first(F,A,M).

:- use_module(library(compiler/c_itf)).

clean_db(M) :-
    retractall_fact(to_export(_,_,M)),
    retractall_fact(id_pred(_,_,M)),
    retractall_fact(id_call(_,_,M)),
    retractall_fact(only_first(_,_,M)).

idclause(0, 0, M) :- !, % clean up db
    clean_db(M).
idclause(end_of_file, Cls, M) :- !,
    retractall_fact(id_call(_,_,M)),
    aggregates:findall(CL,
                       (retract_fact(id_pred(H,B,M)),
                        interpr(H,B,CL,M)
                       ),
                       Cls,Exported),
    aggregates:findall((:- export(F/A)),
                       retract_fact(to_export(F,A,M)),
                       Exported,[end_of_file]),
    retractall_fact(only_first(_,_,M)).
idclause((:- iterative(Call,Init,Formul)),Cl,M) :- !,
    iterdeep_cl(Call, Init, Formul, unlimited, M, Cl).
idclause((:- iterative(Call,Init,Formul,MaxDepth)),Cl,M) :- !,
    iterdeep_cl(Call, Init, Formul, MaxDepth, M, Cl).
idclause((:- D),(:- D),_):- !.	
idclause((H :- B),Tr,M):- !,
    functor(H,F,A),
    ( id_call(F,A,M) -> Tr = []
    ; Tr = (H :- B)
    ),
    assertz_fact(id_pred(H, B, M)).
idclause((H),Tr,M):- !,
    functor(H,F,A),
    ( id_call(F,A,M) -> Tr = []
    ; Tr = (H)
    ),
    assertz_fact(id_pred(H,true,M)).

iterdeep_cl(Call, Init, Formul, MaxDepth, M, Cl) :-
    Call = F/A,
    functor(C,F,A),
    idvers_head(C, 0, Init, C, _, NC),
    asserta_fact(id_call(F,A,M)),
    Cl = (C :- '$iterdeep'(NC,Formul,MaxDepth)).

% Head for predicates executed in iterative deepening
idvers_head(H, Depth, Cut, Goal, DepthSol, NH) :-
    H =.. [Name|L],
    atom_concat('<id>.',Name,NewName),
    NH =.. [NewName,Depth,Cut,Goal,DepthSol|L]. 

% The predicate Name/A has an iterative deepening version (in this module or in an imported one)
% TODO: module qualification? see mexpand_extra.pl (JF)
pred_has_idvers(Name, A, M) :-
    atom_concat('<id>.',Name,NewName),
    NA is A + 4,
    ( defines(M,NewName,NA)
    ; imports(M,_,NewName,NA,_)
    ),
    !.

% (nondet)
interpr(H,_,CL,M):-
    functor(H,F,A),
    ( only_first(F,A,M) -> fail
    ; asserta_fact(only_first(F,A,M)),
      functor(H0, F, A),
      idvers_head(H0, Depth, Cut, Goal, _, NH),
      functor(NH, NF, NA),
      asserta_fact(to_export(NF,NA,M)),
      CL = (NH :- Depth > Cut, asserta_fact('$more_sol'(Goal)), !,fail)
    ).
interpr(H,B, (NH :- '\6\id_body'(B,Depth,Cut,Goal,DepthSol)), _) :- 
    idvers_head(H, Depth, Cut, Goal, DepthSol, NH).

trbody(clause(H,('\6\id_body'(B,Depth,Cut,Goal,DepthSol))),clause(H,Body),M):-
    interbody(B,NDepth,Cut,Goal,ListDepthSol,NB,Deeper,M),
    ( Deeper == yes  -> Body = (NDepth is Depth + 1,(NB,'$max_depthsol'(ListDepthSol,DepthSol)))
    ; Body = (NB,DepthSol = Depth) 
    ).
	
interbody((A,B),Depth,Cut,Goal,ListDepthSol,(NA,NB),Deeper,M) :- !,
    interbody(A,Depth,Cut,Goal,LA,NA,Deeper,M), 
    interbody(B,Depth,Cut,Goal,LB,NB,Deeper,M),
    append(LA,LB,ListDepthSol).
interbody(true,_,_,_,[],true,_,_):- !.
interbody(B,Depth,Cut,Goal,ListDepthSol,NB,Deeper,M) :-
    functor(B,Name,A),
    ( pred_has_idvers(Name,A,M) ->
        idvers_head(B, Depth, Cut, Goal, DepthSol, NB),
        ListDepthSol = [DepthSol], 
        Deeper = yes
    ; NB = B, ListDepthSol = []
    ). 
