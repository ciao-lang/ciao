:- module(_, [idclause/3,trbody/3],[assertions, datafacts]).

:- use_module(library(aggregates), [findall/4]).
:- use_module(library(lists), [append/3]).

:- data to_export/3.
:- data id_pred/3.
:- data id_call/3.
:- data only_first/3.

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

idclause((:- iterative(Call,Init,Formul)),
         (C :- '$iterdeep'(NC,Formul,unlimited)),M) :- 
    !,
    Call = H/A,
    functor(C,H,A),
    C =.. [Name|L],
    atom_concat('$$',Name,NewName),
    NC =.. [NewName,0,Init,C,_|L],
    asserta_fact(id_call(H,A,M)).

idclause((:- iterative(Call,Init,Formul,MaxDepth)),
         (C :- '$iterdeep'(NC,Formul,MaxDepth)),M) :- 
    !,
    Call = H/A,
    functor(C,H,A),
    C =.. [Name|L],
    atom_concat('$$',Name,NewName),
    NC =.. [NewName,0,Init,C,_|L],
    asserta_fact(id_call(H,A,M)).
idclause((:- D),(:- D),_):- !.	
idclause(0,[],_):-
    !.
idclause((H :- B),Tr,M):- !,
    functor(H,F,A),
    ( id_call(F,A,M) -> Tr = []
    ; Tr = (H :- B)
    ),
    assertz_fact(id_pred(H, B, M)).
idclause((H),Tr,M):- 
    !,
    functor(H,F,A),
    ( id_call(F,A,M) -> Tr = []
    ; Tr = (H)
    ),
    assertz_fact(id_pred(H,true,M)).

% (nondet)
interpr(H,_,CL,M):-
    functor(H,F,A),
    ( only_first(F,A,M) -> fail
    ; asserta_fact(only_first(F,A,M)),
      NA is A + 4,
      atom_concat('$$',F,NF),
      functor(NH,NF,NA),
      arg(1,NH,Depth),
      arg(2,NH,Cut),
      arg(3,NH,Goal),        
      asserta_fact(to_export(NF,NA,M)),
      CL = (NH :- Depth > Cut, asserta_fact('$more_sol'(Goal)), !,fail)
    ).
interpr(H,B, (NH :-  '$$$replacebody'(B,Depth,Cut,Goal,DepthSol)), M) :- 
    H =.. [Name|L],
    atom_concat('$$',Name,NewName),
    NH =.. [NewName,Depth,Cut,Goal,DepthSol|L]. 

trbody(clause(H,('$$$replacebody'(B,Depth,Cut,Goal,DepthSol))),clause(H,Body),M):-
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
    functor(B,_,A),
    B =.. [Name|L],
    atom_concat('$$',Name,NewName),
    NA is A + 4,
    ( ( defines(M,NewName,NA)
      ; imports(M,_,NewName,NA,_)
      ) -> 
        NB =.. [NewName,Depth,Cut,Goal,DepthSol|L],
        ListDepthSol = [DepthSol], 
        Deeper = yes
    ; NB = B, ListDepthSol = []
    ). 
