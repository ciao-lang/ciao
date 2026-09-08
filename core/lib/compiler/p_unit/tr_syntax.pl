:- module(tr_syntax, [], [assertions, basicmodes, datafacts]).

:- use_module(library(compiler/p_unit/program_keys), [clause_key/2, last_clause/1, make_atom/2]).
:- use_module(library(compiler/p_unit/native), [native_builtin/2]).
:- use_module(library(compiler/p_unit), [new_predicate/3, unexpand_control/2]).
:- use_module(library(compiler/p_unit/p_unit_db), [clause_locator/2, add_clause_locator/2]).
%
:- use_module(library(lists), [member/2, length/2, append/3]).
:- use_module(library(sets), [merge/3, ord_intersection/3, ord_subtract/3]).
:- use_module(library(terms_vars), [varset/2]).

% TODO: refactor

% (See Attic/tr_syntax.pl for old support for CGE (conditional graph expressions))

% :- doc(bug,"2. Clauses result from remove cut are no processed by
%                 remove_disjuntions.").

% ---------------------------------------------------------------------------

:- data meta/1.
:- data cut/2.

inc_meta(N1) :-
    ( retract_fact(meta(N)) ->
      N1 is N+1
    ; N1 = 1
    ),
    asserta_fact(meta(N1)).

choice_point_as_arg(Goal,Var,NGoal):-
    current_fact(cut(N0,List),Ref), !,
    functor(Goal,F,A),
    Cut=key(F/A,Term),
    ( member(Cut,List) ->
      copy_term(Term,cut(Goal,Var,NGoal))
    ; N is N0+1,
      functor(GGoal,F,A),
      cut_predicate_name(GGoal,N,GVar,NGGoal),
      Term=cut(GGoal,GVar,NGGoal),
      copy_term(Term,cut(Goal,Var,NGoal)),
      erase(Ref),
      asserta_fact(cut(N,[Cut|List]))
    ).
choice_point_as_arg(Goal,Var,NGoal):-
    functor(Goal,F,A),
    functor(GeneralGoal,F,A),
    Cut=cut(GeneralGoal,GVar,NGGoal),
    N=1,
    cut_predicate_name(GeneralGoal,N,GVar,NGGoal),
    copy_term(Cut,cut(Goal,Var,NGoal)),
    asserta_fact(cut(N,[key(F/A,Cut)])).

cut_predicate_name(Goal,N,Var,NGoal):-
    functor(Goal,F,A),
    make_atom([F,A,'$remote',N],Name0),
    A1 is A+1,
    new_predicate(Name0,A1,Name),
    Goal=..[F|Args],
    append(Args,[Var],NArgs),
    NGoal=..[Name|NArgs].

newsubg(Sg,Rest,NSg,Vars,Id,Num,Atom):-
    linking_vars(Rest, Sg, Vars0),
    % thread the cut-choicepoint variable too (like pl2wam's clause choice
    % slot): a 'CUT IDIOM'(K) lifted into this aux must keep K as an
    % argument, even though K does not occur outside the lifted goal.
    cut_vars(Sg, CVars),
    add_cut_vars(CVars, Vars0, Vars),
    make_atom([Id,Atom,Num],Fooname),
    length(Vars,A),
    new_predicate(Fooname,A,Newname),
    NSg=..[Newname|Vars].

cut_vars((P,Q), CV) :- !, cut_vars(P, C1), cut_vars(Q, C2), append(C1, C2, CV).
cut_vars('basiccontrol:,'(P,Q), CV) :- !, cut_vars(P, C1), cut_vars(Q, C2), append(C1, C2, CV).
cut_vars((P;Q), CV) :- !, cut_vars(P, C1), cut_vars(Q, C2), append(C1, C2, CV).
cut_vars('basiccontrol:;'(P,Q), CV) :- !, cut_vars(P, C1), cut_vars(Q, C2), append(C1, C2, CV).
cut_vars((P->Q), CV) :- !, cut_vars(P, C1), cut_vars(Q, C2), append(C1, C2, CV).
cut_vars('basiccontrol:->'(P,Q), CV) :- !, cut_vars(P, C1), cut_vars(Q, C2), append(C1, C2, CV).
cut_vars('basiccontrol:CUT IDIOM'(K), [K]) :- !.
cut_vars(_, []).

add_cut_vars([], Vs, Vs).
add_cut_vars([C|Cs], Vs0, Vs) :-
    ( var_in(C, Vs0) -> Vs1 = Vs0 ; Vs1 = [C|Vs0] ),
    add_cut_vars(Cs, Vs1, Vs).

% Scope the condition of a (->)/if when it contains a (transparent) cut:
% lift it into its own $cond aux predicate so that cut is local (the
% predicate boundary is the cut barrier), separate from the if-then-else
% commit. Q is the then-branch (its variables link the condition's
% bindings out). Returns CondG (the aux call, or P unchanged) plus a
% difference list AuxCls-AuxClsT with the new aux clause, if any.
lift_cond(P,_Q,_Rest,_D,_Id,In,In,P,T,T) :-
    \+ body_has_cut(P), !.
lift_cond(P,Q,Rest,D,Id,In,Out,PSg,[newcl(PSg,P,D)|T],T) :-
    Out is In+1,
    rest_add(Rest,Q,RestQ),
    newsubg(P,RestQ,PSg,_,Id,Out,'$cond').

% get new clause key and add locator
clause_key_loc(H, Id, Loc) :-
    clause_key(H, Id),
    add_clause_locator(Id, Loc).

:- export(cleanup_tr_syntax/0).
:- pred cleanup_tr_syntax # "Cleanups internal database.".
cleanup_tr_syntax :-
    retractall_fact(meta(_)),
    retractall_fact(cut(_,_)).

% ---------------------------------------------------------------------------

% NOTE: PCls is a list of pcl(Cl,K,D)

:- export(traverse_clauses/2).
:- pred traverse_clauses(+PCls,-NewCls) # "It traverses
   program clauses @var{PCls} suitably changing the format for the
   following step (analysis, annotation, etc).  In general, it will
   have to remove disjunctions, if-then-elses, remote cuts, etc.  In
   doing this, the old clauses will be transformed and new clauses
   (and thus new dictionaries) can be created.".

% This new clauses and dictionaries will be accumulated
%       in an incomplete list (NCls with tail TNCls and NDs with tail TNDs)
%       in order to include them (if possible) after the definition of the
%       predicate whose clauses have genereted them I.e. whenever the Id
%       (Functor/Arity) for the next clause would be different from the
%       previous traversed clause. Note that if a declarative appears in
%       the middle of different clauses belonging to the same predicate, or
%       the clauses do not appear together, the new clauses will not appear
%       at the end of the predicate.  Difference lists are used.

traverse_clauses(PCls, NewCls):-
    traverse(PCls, NewCls0, []),
    lower_idioms(NewCls0, NewCls).

% Resolve the 'CUT IDIOM'/'CHOICE IDIOM' markers once the program shape is
% final, keeping them as the neck-cut primitives (the analysis/back-end deal
% with them later). A 'CUT IDIOM'(K) that stayed in its own clause (K is not
% a head argument) was just a clause-level neck cut, so it becomes a plain !;
% one that was threaded into an aux (K is a head argument) is kept. A
% 'CHOICE IDIOM'(K) is kept only if its K is actually used by a threaded
% goal, else dropped.
lower_idioms([], []).
lower_idioms([Cl|Cls], [NCl|NCls]) :-
    lower_clause(Cl, NCl),
    lower_idioms(Cls, NCls).

lower_clause(pcl(clause(H,B),Id,D), pcl(clause(H,NB),Id,D)) :- !,
    varset(H, HVars),
    nonmarker_vars(B, EVars),
    lower_g(B, HVars, EVars, NB).
lower_clause(Cl, Cl).

lower_g((P,Q), HV, EV, R) :- !,
    lower_g(P, HV, EV, P1), lower_g(Q, HV, EV, Q1), conj2(P1, Q1, R).
lower_g('basiccontrol:,'(P,Q), HV, EV, R) :- !,
    lower_g(P, HV, EV, P1), lower_g(Q, HV, EV, Q1), conjq(P1, Q1, R).
lower_g('basiccontrol:CUT IDIOM'(K), HV, _, R) :- !,
    ( var_in(K, HV) -> R = 'basiccontrol:CUT IDIOM'(K) ; R = '!' ).
lower_g('basiccontrol:CHOICE IDIOM'(K), _, EV, R) :- !,
    ( var_in(K, EV) -> R = 'basiccontrol:CHOICE IDIOM'(K) ; R = 'basiccontrol:true' ).
lower_g(G, _, _, G).

% variables occurring in goals other than the CUT/CHOICE markers
nonmarker_vars((P,Q), EV) :- !,
    nonmarker_vars(P, E1), nonmarker_vars(Q, E2), append(E1, E2, EV).
nonmarker_vars('basiccontrol:,'(P,Q), EV) :- !,
    nonmarker_vars(P, E1), nonmarker_vars(Q, E2), append(E1, E2, EV).
nonmarker_vars('basiccontrol:CHOICE IDIOM'(_), []) :- !.
nonmarker_vars('basiccontrol:CUT IDIOM'(_), []) :- !.
nonmarker_vars(G, EV) :- varset(G, EV).

var_in(K, [V|_]) :- K == V, !.
var_in(K, [_|Vs]) :- var_in(K, Vs).

conj2('basiccontrol:true', Q, Q) :- !.
conj2(P, 'basiccontrol:true', P) :- !.
conj2(P, Q, (P,Q)).
conjq('basiccontrol:true', Q, Q) :- !.
conjq(P, 'basiccontrol:true', P) :- !.
conjq(P, Q, 'basiccontrol:,'(P,Q)).

% re-attach the peeled 'CHOICE IDIOM'(Ch) to the first resulting clause
readd_choice([pcl(clause(H,B),Id,D)|Rest], Ch,
             [pcl(clause(H,('basiccontrol:CHOICE IDIOM'(Ch),B)),Id,D)|Rest]) :- !.
readd_choice(Cls, _, Cls).

traverse([], NewCls, NewCls).
traverse([PCl|PCls], NewCls, NewCls0):-
    traverse_clause(PCl, NewCls, NewCls1),
    traverse(PCls, NewCls1, NewCls0).

traverse_clause(Cl,NCls,TNCls) :- 
    Cl = pcl(directive(_),_,_),
    !,
    NCls=[Cl|TNCls].
traverse_clause(Cl, NewCls, NewCls0):-
    % TODO: similar to pl2wam:compile_all/3
    parse_clause(Cl, Cl2),
    traverse_clause_(Cl2, NewCls, NewCls1, NCls, []),
    traverse(NCls, NewCls1, NewCls0).

% TODO: similar to pl2wam:compile_internals/3 -- merge with straight_auxcls_
traverse_clause_(Cl,NewCls,TNewCls,NCls,TNCls) :-
    Cl = pcl(_,Id,_),
    ( clause_locator(Id,Loc) -> true ; true ),
    mark_cuts(Cl,NCl1),
    transform_clause(NCl1, NewCls, TNewCls, NCls, TNCls, Loc).

% TODO: similar to pl2wam:parse_clause/4 (but cut treatment missing here)
parse_clause(pcl(clause(H,B),Id,D), pcl(clause(H,B1),Id,D)) :-
    parse_body(B, Id, B1).

% ===========================================================================

% TODO: partially duplicated from pl2wam.pl! refactor!
parse_body(P, _Id, P) :- var(P), !.
% (predicate abstractions)
parse_body('hiord_rt:$pa_def'(dynamic, ShVs, PACode, V), Id, G) :- !,
    parse_body('hiord_rt:$pa_def'(static, ShVs, PACode, PA), Id, G1),
    unexpand_control('basiccontrol:,'(G1,'term_basic:='(PA,V)), G).
parse_body('hiord_rt:$pa_def'(static, ShVs, PACode, PA), Id, G) :- !,
    % TODO:[oc-merge] see static_predabs in optim-comp
    parse_static_pa_def(ShVs, PACode, PA, Id, G).
% (hiord_rt:call/N and similar)
parse_body('hiord_rt:$pa_call'(P, PArgs), _Id, X) :-
    % (partial evaluate call to a PA known statically)
    nonvar(P), P = '$:'(A1),
    nonvar(A1), A1 = 'PAEnv'(ShVs, PA),
    nonvar(PA), PA = 'PA'(PASh,Head,Body),
    !,
    parse_static_pa_call(ShVs, PASh, Head, Body, PArgs, X).
parse_body('hiord_rt:$pa_call'(P0,Args), Id, G) :- !,
    % length(Args,N), G = 'basiccontrol:,'('internals:rt_module_exp'(PA0,pred(N),M,-,true,PA), CallG),
    unexpand_control('basiccontrol:,'('term_basic:='('$:'(P), P0), CallG), G), % no rt_module_exp, only PA
    parse_body('hiord_rt:call'(P,Args), Id, CallG).
parse_body('hiord_rt:call'(P,''), _Id, 'hiord_rt:call'(P)) :- !. % (optimize call/n)
%
parse_body((\+ P0), Id, (\+ P)) :- !,
    parse_body(P0, Id, P).
parse_body((P0,Q0), Id, (P,Q)) :- !,
    parse_body(P0, Id, P),
    parse_body(Q0, Id, Q).
parse_body((P0 -> Q0), Id, (P -> Q)) :- !,
    parse_body(P0, Id, P),
    parse_body(Q0, Id, Q).
parse_body((P0 ; Q0), Id, (P ; Q)) :- !,
    parse_body(P0, Id, P),
    parse_body(Q0, Id, Q).
parse_body(if(P0,Q0,R0), Id, if(P,Q,R)) :- !,
    parse_body(P0, Id, P),
    parse_body(Q0, Id, Q),
    parse_body(R0, Id, R).
parse_body(P, _Id, P).

:- include(library(compiler/pa_def)).

pa_internal_name(Id, AuxName) :-
    inc_meta(N1),
    make_atom([Id,'$pa',N1],AuxName).

% ===========================================================================
:- doc(internalsection, "Add remote cut/choice").

%-------------------------------------------------------------------------
% add remote cuts
% input:  external format - full syntax - 
%         but unravelled parallel expressions and no '=>'
% output: external format - full syntax, but no cuts within disjunctions
%-------------------------------------------------------------------------

%% transform_remote_cut((Cl,Id),D,(NCl,Id),ND):-
%%      transform_remote_cut0(Cl,D,NH,NCl,ND), !,
%% transform_remote_cut(Cl,D,Cl,D,Cls,Cls,Ds,Ds).
%% 
%% transform_remote_cut0(directive(G),D,directive(G),D):- !.
%% transform_remote_cut0(clause(H,true),D,clause(H,true),D):- !.
%% transform_remote_cut0(clause(H,!),D,clause(H,!),D):- !.
%% transform_remote_cut0(clause(H,B),D,NH,clause(NH,NB),ND):-
%%      remote_cut(B,Name,Var,NB),
%%      cut_idiom_clause(Name,Var,H,D,NH,ND).

transform_remote_cut(pcl(clause(H,B),Id,D),pcl(clause(H,NB),Id,ND),Cls,TCls,Loc):-
    remote_cut(B,Name,Var,BodyCut),
    cut_idiom_clause(Name,Var,H,D,NH,NewD), !,
    choice_idiom_clause(Var,H,BodyCut,D,NH,NB,ND,NewD,NewCl,Loc),
%       make_state_consistent,                                %jcf-20.12.2004%
    Cls=[NewCl|TCls].
transform_remote_cut(Cl,Cl,Cls,Cls,_Loc).

% Mark the global cuts of a clause: replace each cut inside a disjunction
% or (->)/if then-or-else with 'CUT IDIOM'(K) (remote_cut/4 walks the body
% and leaves condition cuts alone), and capture the choicepoint at the body
% start with 'CHOICE IDIOM'(K). No aux is created here; the markers ride
% through the normal flatten/aux and are resolved by lower_idioms/2.
mark_cuts(pcl(clause(H,B),Id,D), pcl(clause(H,NB),Id,D)) :- !,
    remote_cut(B, Switch, Var, B1),
    ( nonvar(Switch) ->
        choice_idiom(Var, Choice),
        NB = (Choice, B1)
    ; NB = B
    ).
mark_cuts(Cl, Cl).

% TODO: cut here or in caller of cut_idiom_clause/6 when nonvar(Sw)? (JF)
cut_idiom_clause(Sw,Var,H,D,NH,ND):-
    nonvar(Sw), !,
    complete_dict_(D,Var,ND),
    choice_point_as_arg(H,Var,NH).
%% cut_idiom_clause(_Name,_Var,H,D,H,D).

choice_idiom_clause(Var,H,BCut,D,NH,(Choice,NH),ND,CutD,pcl(clause(NH,BCut),NId,CutD),Loc):-
    choice_idiom(Var,Choice),
    clause_key_loc(NH,NId,Loc),
    complete_dict_(D,Var,NewD),
    prune_dict((H,NH,Var),NewD,ND).

% :- use_module(library(compiler/p_unit/p_unit_db), [assert_itf_kludge/2]).
% make_state_consistent:-
%       IM = engine(internals),
%       choice_idiom(Var,Choice),
%       assert_itf_kludge(remote,imports(Choice,IM)),
%       cut_idiom(Var,Cut),
%       assert_itf_kludge(remote,imports(Cut,IM)).

%-------------------------------------------------------------------------

% no (remote) cut within &, \& or =>, please!

% (Switch will be nonvar if we cut inside (;)/2 or similar)
remote_cut(P,_,_,P):-
    var(P), !.
remote_cut((P,Q),Switch,Var,(R,S)):- !,
    remote_cut(P,Switch,Var,R),
    remote_cut(Q,Switch,Var,S).
remote_cut((P;Q),Switch,Var,S):- !,
    put_cut_to((P;Q),Switch,Var,S).
remote_cut((P->Q;R),Switch,Var,(P->S)):- !,
    put_cut_to((Q;R),Switch,Var,S).
remote_cut((P->Q),Switch,Var,(P->S)):- !,
    put_cut_to(Q,Switch,Var,S).
remote_cut(P,_,_,P1) :- pp_assrt(P), !, P = P1.
remote_cut(P,Switch,Var,P1):-
    meta_call(P), !,
    process_meta_call(P,Bs,_,NBs,P1), % TODO: review semantics of cuts in meta args! [JF]
    remote_cut_meta_list(Bs,Switch,Var,NBs).
remote_cut(P,_,_,P).

remote_cut_meta_list([],_,_,[]).
remote_cut_meta_list([B|Bs],Switch,Var,[NB|NBs]):-
    remote_cut_meta(B,Switch,Var,NB),
    remote_cut_meta_list(Bs,Switch,Var,NBs).

remote_cut_meta(B,_,_,NB):-
    var(B), !, NB=B.
remote_cut_meta(B,Switch,Var,NB):-
    remote_cut(B,Switch,Var,NB).

put_cut_to(P,_,_,P):-
    var(P), !.
put_cut_to(!,Switch,Var,Cut):- !,
    cut_idiom(Var,Cut),                   %% Var is new variable
    Switch='Choice_point'.                %%  and this is its name
put_cut_to((P,Q),Switch,Var,(R,S)):- !,
    put_cut_to(P,Switch,Var,R),
    put_cut_to(Q,Switch,Var,S).
put_cut_to((P;Q),Switch,Var,(R;S)):- !,
    put_cut_to(P,Switch,Var,R),
    put_cut_to(Q,Switch,Var,S).
put_cut_to((P->Q;R),Switch,Var,(P->U;V)):- !,
    % Keep the (->) condition P untouched: a ! there is a *local* cut, not
    % a remote one (matches remote_cut/4 above). Only then/else escape.
    put_cut_to(Q,Switch,Var,U),
    put_cut_to(R,Switch,Var,V).
put_cut_to((P->Q),Switch,Var,(P->S)):- !,
    put_cut_to(Q,Switch,Var,S).
put_cut_to(P,_,_,P).

pp_assrt('basic_props:trust'(_)).
pp_assrt('basic_props:check'(_)).
pp_assrt('basic_props:checked'(_)).
pp_assrt('basic_props:true'(_)).
pp_assrt('basic_props:false'(_)).

pp_assrt_replace('basic_props:trust'(_), G, 'basic_props:trust'(G)).
pp_assrt_replace('basic_props:check'(_), G, 'basic_props:check'(G)).
pp_assrt_replace('basic_props:checked'(_), G, 'basic_props:checked'(G)).
pp_assrt_replace('basic_props:true'(_), G, 'basic_props:true'(G)).
pp_assrt_replace('basic_props:false'(_), G, 'basic_props:false'(G)).

% %-------------------------------------------------------------------------
% % add remote choices
% % input/output:  internal format - plain syntax
% %-------------------------------------------------------------------------
% 
% % adds needed clauses for "$choice" and renames predicate defis. affected
% 
% transform_remote_choice(Cls,Ds,NCls,NDs):-
% %     ( debugging(top) -> write(remote_entry) ; true ),
%       current_fact(cut(_,Cuts),Ref), !,
% %     ( debugging(top) -> write(remote_erase) ; true ),
%       erase(Ref),
% %     ( debugging(top) -> write(remote_2rename) ; true ),
%       choice_idiom_clauses_to_rename(Cuts,[],CutCls),
% %     ( debugging(top) -> write(remote_rename) ; true ),
%       choice_idiom_rename_clauses(Cls,Cuts,CutCls,Ds,NCls,TNCls,NDs,TNDs),
% %     ( debugging(top) -> write(remote_new) ; true ),
%       choice_idiom_new_clauses(Cuts,TNCls,[],TNDs,[]).
% transform_remote_choice(Cls,Ds,Cls,Ds).
% 
% choice_idiom_clauses_to_rename([],CutCls,CutCls).
% choice_idiom_clauses_to_rename([key(F/A,_)|Cuts],CutCls0,CutCls):-
%       functor(H,F,A),
%       clauses_keys(H,CutCls1),
%       merge(CutCls0,CutCls1,CutCls2),
%       choice_idiom_clauses_to_rename(Cuts,CutCls2,CutCls).
% 
% choice_idiom_rename_clauses([],_Cuts,_CCls,[],NCls,NCls,NDs,NDs).
% choice_idiom_rename_clauses([Cl|Cls],Cuts,CCls,[D|Ds],NCls,TCls,NDs,TDs):-
%       Cl=(clause(H,B),_),
%       functor(H,F,A),
%       member(key(F/A,Cut),Cuts), !,
%       copy_term(p(Cut,D,B),p(cut(H,Choice,NH),D,B)),
%       complete_dict_(D,Choice,ND),
%       clause_key(NH,Id),
%       NCls=[pcl(clause(NH,B),Id,ND)|Cls0],
%       NDs=[ND|Ds0],
%       choice_idiom_rename_clauses(Cls,Cuts,CCls,Ds,Cls0,TCls,Ds0,TDs).
% choice_idiom_rename_clauses([Cl|Cls],Cuts,CCls,[D|Ds],NCls,TCls,NDs,TDs):-
%       Cl=(clause(H,B),OldId),
%       ord_member(OldId,CCls), !,
%       clause_key(H,Id),
%       NCls=[pcl(clause(H,B),Id,D)|Cls0],
%       NDs=[D|Ds0],
%       choice_idiom_rename_clauses(Cls,Cuts,CCls,Ds,Cls0,TCls,Ds0,TDs).
% choice_idiom_rename_clauses([C|Cls],Cs,CCs,[D|Ds],[C|NCls],TCls,[D|NDs],TDs):-
%       choice_idiom_rename_clauses(Cls,Cs,CCs,Ds,NCls,TCls,NDs,TDs).
% 
% is_remote_pred(H):-
%       functor(H,F,_),
%       name(F,String),
%       name('/$remote/',SubString),
%       substring(SubString,String).
% 
% substring([],_):- !.
% substring([S|SS],[S|More]):-
%       append(SS,_,More),!.
% substring(SS,[_|More]):-
%       substring(SS,More).
% 
% choice_idiom_new_clauses([],NCls,NCls,NDs,NDs).
% choice_idiom_new_clauses([Cut|Cuts],[pcl(NCl,Id,D)|NCls],TCls,[D|NDs],TDs):-
%       Cut=key(_,cut(H,Var,Goal)),
%       choice_idiom(Var,Choice),
%       NCl=clause(H,(Choice,Goal)),
%       clause_key(H,Id),
%       complete_dict_(dic([],[]),NCl,D),
%       choice_idiom_new_clauses(Cuts,NCls,TCls,NDs,TDs).

%-----------------------------------------------------------------------------

% Cut/choice markers. A global cut is first replaced by 'CUT IDIOM'(Var)
% (Var the clause-choicepoint variable, captured by 'CHOICE IDIOM'(Var) at
% the body start) and let to ride through flatten/aux; lower_idioms/2 then
% lowers it to a plain ! when it never crossed an aux boundary, or to
% '$metacut'(Var) when it did (it became a head argument of an aux).
cut_idiom(Var,'basiccontrol:CUT IDIOM'(Var)).

choice_idiom(Var,'basiccontrol:CHOICE IDIOM'(Var)).

% ===========================================================================
:- doc(internalsection, "Transform clause (remove disjunctions)").

% TODO: pl2wam:transform_clause/8
%   Given a clause, break off separate predicates for special forms such as
%   disjunctions, negations, implications.

%-------------------------------------------------------------------------
% remove disjunctions, local cut (if) and var goals
% input:  external format - full syntax - 
%         but unravelled parallel expressions and no '=>' and no cut in ';'
% output: external format - plain syntax (only ',' '&' and '\&')
%-------------------------------------------------------------------------
%% Input is a single clause and Id for what should be the following clause!
%% Output is a list of clauses

%% try to keep the same predicate wherever it is possible, also
%% preserve the order in doing this (do not interleave other preds. defs.)

%% you have to be sure that on the output each dictionary has only the
%% variables of the clause it refers to, and that each clause has its
%% own unique variables

transform_clause(newcl(H,B,D),NCls,TNCls,Cls,TCls,Loc):- !,
    clause_key_loc(H,Clid,Loc),
    Cl2 = pcl(clause(H,B),Clid,D),
    cl_copy_term(Cl2,NCl2),
    transform_clause(NCl2,NCls,TNCls,Cls,TCls,Loc).
transform_clause(pcl(clause(H,B),Clid,D),NCls,TNCls,Cls,TCls,Loc):- 
    transform_clause_(H,B,Clid,D,NCls,TNCls,Cls,TCls,Loc).

transform_clause_(H,B,Clid,D,NCls,TNCls,Cls,TCls,_):-
    var(B), !,
    prune_pcl(H, call(B), Clid, D, NCl),
    NCls=[NCl|TNCls],
    TCls = Cls.
transform_clause_(H,('basiccontrol:CHOICE IDIOM'(Ch),B),Clid,D,NCls,TNCls,Cls,TCls,Loc):- !,
    % Peel the choice marker so it does not block flatten/direct-expansion;
    % process the rest, then re-attach it to the first resulting clause. The
    % cut variable Ch is threaded into auxes by newsubg/cut_vars.
    transform_clause_(H,B,Clid,D,NCls0,TNCls,Cls,TCls,Loc),
    readd_choice(NCls0,Ch,NCls).
transform_clause_(H,(B1->B2),Clid,D,NCls,TNCls,Cls,TCls,Loc):-
    \+(B1=ask(_)),
    \+ body_has_cut(B1), % a ! in the condition is local: let straight_body lift it
    last_clause(Clid), !,
    NCl = pcl(clause(H,(B1,!,B2)),Clid,D),
    transform_clause(NCl,NCls,TNCls,Cls,TCls,Loc).
transform_clause_(H,(B1->B2;B3),Clid,D,NCls,TNCls,Cls,TCls,Loc):-
    \+ body_has_cut(B1), % a ! in the condition is local: let straight_body lift it
    last_clause(Clid), !,
    prune_pcl(H, (B1,!,B2), Clid, D, NCl1),
    transform_clauses([NCl1,newcl(H,B3,D)],NCls,TNCls,Cls,TCls,Loc).
transform_clause_(H,(B1;B2),Clid,D,NCls,TNCls,Cls,TCls,Loc):- 
    % to keep local scope we need this and the change below for '->'  PBC
    \+ B1 = (_ -> _), !,
    prune_pcl(H, B1, Clid, D, NCl1),
    transform_clauses([NCl1,newcl(H,B2,D)],NCls,TNCls,Cls,TCls,Loc).
transform_clause_(H,B,Clid,D,[NCl|TNCls],TNCls,Cls,TCls,Loc):- 
    init_rest(H, Rest),
    straight_body(B,Rest,D,NB,Clid,0,_,Cls,TCls,Loc),
    prune_pcl(H, NB, Clid, D, NCl).

prune_pcl(H, B, Clid, D, Cl) :-
    Cl0 = clause(H,B),
    prune_dict_(Cl0,D,ND),
    Cl = pcl(Cl0,Clid,ND).

% True if B contains a cut that is transparent to the enclosing clause
% (i.e. would become a global cut). Used to keep the (->)-as-last-clause
% optimization from turning such a cut in the condition into a clause-level
% one: when found we fall through to straight_body, which lifts it into an
% aux with the cut properly scoped.
% A cut inside the condition of a nested (->)/if, or inside a \+, is *local*
% to that construct, so from the outside it counts as no cut: those
% positions are not inspected.
body_has_cut(!) :- !.
body_has_cut((A,B))    :- !, ( body_has_cut(A) -> true ; body_has_cut(B) ).
body_has_cut((A;B))    :- !, ( body_has_cut(A) -> true ; body_has_cut(B) ).
body_has_cut((_->B))   :- !, body_has_cut(B).
body_has_cut(if(_,B,C)):- !, ( body_has_cut(B) -> true ; body_has_cut(C) ).

transform_clauses([],NCls,NCls,Cls,Cls,_).
transform_clauses([InCl|InCls],NCls,TNCls,Cls,TCls,Loc):-
    transform_clause(InCl,NCls,TNCls1,Cls,TCls0,Loc),
    transform_clauses(InCls,TNCls1,TNCls,TCls0,TCls,Loc).

% ---------------------------------------------------------------------------

%% Added "Rest" to collect variables appearing before and after the current
%% subgoal, so that new preds created have the minimum of variables possible,
%% in newsubg/7 (PBC)
%init_rest(X, X).
init_rest(X, rest(nil,X)).

rest_vs(Rest, Rv) :-
    varset(Rest,Rv).

rest_add(Rest, G, rest(Rest,G)).

% TODO: see pl2wam:linking_vars/4
linking_vars(Rest, Sg, Vars) :-
    rest_prune(Rest, Rest2),
    rest_vs(Rest2,Rv),
    varset(Sg,Sv),
    ord_intersection(Sv,Rv,Vars).

metarest_prune(Rest0,Bs0,NGs0,Rest,Bs,NGs) :-
    rest_prune(Rest0,Rest),
    rest_gs_prune(Bs0,Bs),
    rest_gs_prune(NGs0,NGs).

rest_prune(metarest(Rest0,Bs0,NGs0), metarest(Rest,Bs,NGs))  :-
    metarest_prune(Rest0,Bs0,NGs0,Rest,Bs,NGs).
rest_prune(rest(Rest0,G0), rest(Rest,G))  :-
    rest_prune(Rest0, Rest),
    rest_g_prune(G0, G).
rest_prune(nil, nil).

rest_gs_prune([], []).
rest_gs_prune([G0|Gs0], [G|Gs]) :-
    rest_g_prune(G0, G),
    rest_gs_prune(Gs0, Gs).

rest_g_prune(P0,P) :- var(P0), !, P = P0.
rest_g_prune(\+(P0), \+(P)) :- !, rest_g_prune(P0, P).
rest_g_prune((P0;Q0), (P;Q)) :- !, rest_g_prune(P0, P), rest_g_prune(Q0, Q).
rest_g_prune((P0 -> Q0), (P -> Q)) :- !, rest_g_prune(P0, P), rest_g_prune(Q0, Q).
rest_g_prune((P0,Q0), (P,Q)) :- !, rest_g_prune(P0, P), rest_g_prune(Q0, Q).
rest_g_prune('hiord_rt:AUXPRED IDIOM'(_,_), P) :- !, P = true. % ignore for linking vars
rest_g_prune(P,P).

% ---------------------------------------------------------------------------

straight_body(P,Rest,D,NP,Id,In,Out,Cls,TCls,Loc) :-
    straight_body_(P,Rest,D,NP0,Id,In,Out,Cls,TCls,Loc),
    ( NP0 = 'basiccontrol:NOP IDIOM' -> NP = true % basiccontrol:true
    ; NP = NP0
    ).

straight_body_(P,_,_,call(P),_,In,In,Cls,Cls,_):-
    var(P), !.
straight_body_('hiord_rt:call'(P),Rest,D,NSg,Id,In,Out,Cls,TCls,Loc):-
    nonvar(P), !, % TODO: keep sync with mexpand semantics
    unexpand_control(P, P1), % TODO: make this unnecessary (JF)
    straight_body_(P1,Rest,D,NSg,Id,In,Out,Cls,TCls,Loc).
straight_body_('hiord_rt:call'(P,Args),Rest,D,NSg,Id,In,Out,Cls,TCls,Loc):-
    nonvar(P), !, % TODO: keep sync with mexpand semantics
    P =.. PredL,
    Args =.. [_| ArgsL],
    append(PredL,ArgsL,FullPL),
    FullP =.. FullPL,
    straight_body_(FullP,Rest,D,NSg,Id,In,Out,Cls,TCls,Loc).
straight_body_('hiord_rt:AUXPRED IDIOM'(AuxName,AuxCls),_Rest,D,NSg,_Id,In,Out,Cls,TCls,Loc):- !, %[loops]
    Out = In,
    straight_auxcls(AuxName,AuxCls,D,NSg,Cls,TCls,Loc).
straight_body_(\+(P),Rest,D,NSg,Id,In,Out,Cls,TCls,Loc):- !,
    straight_body_(((P -> fail);true),Rest,D,NSg,Id,In,Out,Cls,TCls,Loc).
straight_body_(G,Rest,D,NSg,Id,In,Out,Cls,TCls,Loc):- G = ((P -> Q);R), !,
    lift_cond(P,Q,Rest,D,Id,In,M,P1,AuxCls,AuxClsT),
    Out is M+1,
    newsubg(G,Rest,NSg,_,Id,Out,'$disj'),
    AuxClsT = [newcl(NSg,(P1,!,Q),D), newcl(NSg,R,D)],
    transform_clauses(AuxCls,Cls,TCls0,TCls0,TCls,Loc).
straight_body_(G,Rest,D,NSg,Id,In,Out,Cls,TCls,Loc):- G = (P;Q), !,
    Out is In+1,
    newsubg(G,Rest,NSg,_,Id,Out,'$disj'),
    transform_clauses([newcl(NSg,P,D), newcl(NSg,Q,D)],Cls,TCls0,TCls0,TCls,Loc).
% ask which is like when:
%% straight_body_(((ask(C)->G)&),Rest,D,P1,Id,In,Out,Cls,TCls,Ds,TDs):-
%%      peel_meta_call(when(C,G),B,Args),
%%      build_meta_call(when/2,NB,Args,P1),
%%      straight_meta(B,(Rest,Args),D,NB,Id,In,Out,Cls,TCls,Ds,TDs).
% ask which is not like when:
straight_body_((ask(C)->G),Rest,D,P1,Id,In,Out,Cls,TCls,Loc):-
    existentiate_constraint(C,Rest,C0),
    straight_body_((ask(C0),G),Rest,D,P1,Id,In,Out,Cls,TCls,Loc).
% concurrent goals:
%% straight_body_((G&),Rest,D,P1,Id,In,Out,Cls,TCls,Ds,TDs):-
%%      straight_body_(G,Rest,D,P1,Id,In,Out,Cls,TCls,Ds,TDs).
straight_body_(G,Rest,D,NSg,Id,In,Out,Cls,TCls,Loc):- G = (P -> Q), !,
%  the only safe possibility is to create a new subgoal GPS
%       straight_body_((P,!,Q),Rest,NSg,Id,In,Out).
    lift_cond(P,Q,Rest,D,Id,In,M,P1,AuxCls,AuxClsT),
    Out is M+1,
    newsubg(G,Rest,NSg,_,Id,Out,'$disj'),
    AuxClsT = [newcl(NSg,(P1,!,Q),D)],
    transform_clauses(AuxCls,Cls,TCls0,TCls0,TCls,Loc).
straight_body_((P,Q),Rest,D,Plainconj,Id,In,Out,Cls,TCls,Loc):- !,
    rest_add(Rest, Q, RestQ),
    rest_add(Rest, P, RestP),
    straight_body_(P,RestQ,D,P1,Id,In,O1,Cls,TCls0,Loc),
    straight_body_(Q,RestP,D,Q1,Id,O1,Out,TCls0,TCls,Loc),
    add_conj(P1,Q1,Plainconj).
%% straight_body_((P&Q),Rest,D,Plainconj,Id,In,Out,Cls,TCls,Ds,TDs):- !,
%%      straight_body_(P,(Rest,Q),D,P1,Id,In,O1,Cls,TCls0,Ds,TDs0),
%%      straight_body_(Q,(Rest,P),D,Q1,Id,O1,Out,TCls0,TCls,TDs0,TDs),
%%      add_pconj(P1,Q1,Plainconj).
%% straight_body_((P\&Q),Rest,D,Plainconj,Id,In,Out,Cls,TCls,Ds,TDs):- !,
%%      straight_body_(P,(Rest,Q),D,P1,Id,In,O1,Cls,TCls0,Ds,TDs0),
%%      straight_body_(Q,(Rest,P),D,Q1,Id,O1,Out,TCls0,TCls,TDs0,TDs),
%%      add_ppconj(P1,Q1,Plainconj).
straight_body_(P,_,_,P1,_,In,Out,Cls,TCls,_) :- pp_assrt(P), !,
    arg(1, P, G),
    unexpand_control(G, G1), % TODO: make this unnecessary? (JF)
    pp_assrt_replace(P, G1, P1),
    Out = In,
    TCls = Cls.
straight_body_(P,Rest,D,P1,Id,In,Out,Cls,TCls,Loc):-
    meta_call(P), !,
    process_meta_call(P,Bs,NoGList,NBs,P1),
    straight_meta_list(Bs,metarest(Rest,Bs,NoGList),D,NBs,Id,In,Out,Cls,TCls,Loc).
straight_body_(P,_,_,P,_,In,In,Cls,Cls,_):- !.  %true,!,etc

straight_meta_list([],_,_,[],_,In,In,Cls,Cls,_).
straight_meta_list([B|Bs],metarest(Rest,[B|Bs],NGs),D,[NB|NBs],Id,In,Out,Cls,TCls,Loc):-
    straight_meta(B,metarest(Rest,Bs,NGs),D,NB,Id,In,O1,Cls,TCls0,Loc),
    straight_meta_list(Bs,metarest(Rest,Bs,[B|NGs]),D,NBs,Id,O1,Out,TCls0,TCls,Loc).

straight_meta(X,_,_,NX,_,In,Out,Cls,TCls,_):-
    var(X), !,
    NX = X,
    Out = In,
    Cls=TCls.
straight_meta(X,Rest,D,NX,Id,In,Out,Cls,TCls,Loc):-
    functor(X,F,2),
    ( F=',' ; F='=>' ; F='&' ; F=(\&) ), !,
    %
    inc_meta(N1),
    newsubg(X,Rest,NX,_,Id,N1,'$meta'),
    %
    straight_body(X,Rest,D,NB,Id,In,Out,TCls0,TCls,Loc),
    clause_key_loc(NX,Clid,Loc),
    prune_pcl(NX, NB, Clid, D, Cl),
    cl_copy_term(Cl,NCl),
    Cls=[NCl|TCls0].
straight_meta(X,Rest,D,NX,Id,In,Out,Cls,TCls,Loc):-
    straight_body(X,Rest,D,NX,Id,In,Out,Cls,TCls,Loc).

% TODO: create a list, then switch back to conj; change ciaopp later to use lists internally for bodies
add_conj('basiccontrol:NOP IDIOM',Y,Z) :- !, Z = Y.
add_conj(X,'basiccontrol:NOP IDIOM',Z) :- !, Z = X.
add_conj((X,Xs),Y,(X,Z)) :- !,
    add_conj(Xs,Y,Z).
add_conj(X,Y,(X,Y)).

%[loops]
% TODO: similar to pl2wam:trans_auxcls
trans_auxcls([],_,_,_,[]).
trans_auxcls([(H :- B)|AuxCls],D,Newname,Loc,[Cl|Cls]) :-
    H =.. [''|As],
    AuxSg =.. [Newname|As],
    unexpand_control(B, B1), % TODO: make this unnecessary (JF)
    %
    clause_key_loc(AuxSg,Clid,Loc),
    Cl0 = pcl(clause(AuxSg,B1),Clid,D), % TODO: prune D?? (JF)
    parse_clause(Cl0, Cl),
    %
    trans_auxcls(AuxCls,D,Newname,Loc,Cls).

%[loops]
% TODO: similar to pl2wam:trans_goal
% TODO: missing treatment of dictionary
straight_auxcls(AuxName,AuxCls,D,NSg,Cls,TCls,Loc) :-
    AuxCls = [(FullHead :- _)|_], % TODO: just for arity
    functor(FullHead, _, A),
    %
    new_predicate(AuxName,A,Newname),
    NSg = 'basiccontrol:NOP IDIOM',
    trans_auxcls(AuxCls,D,Newname,Loc,AuxCls2),
    straight_auxcls_(AuxCls2,Cls,TCls).

straight_auxcls_(AuxCls2,Cls,TCls) :-
    straight_auxcls__(AuxCls2,Cls,TCls0, TCls0,TCls).

straight_auxcls__([],NCls,NCls,Cls,Cls).
straight_auxcls__([Cl0|AuxCls],NCls,TNCls,Cls,TCls):- 
    traverse_clause_(Cl0,NCls,TNCls1,Cls,TCls0),
    straight_auxcls__(AuxCls,TNCls1,TNCls,TCls0,TCls).

cl_copy_term(X,Y) :- copy_term(X,Y). % TODO: check if this copy_term is needed! (dicts seems the same but in different order) (JF)
% cl_copy_term(X,X).

%% add_pconj((X&Xs),Y,(X&Z)):- !,
%%      add_pconj(Xs,Y,Z).
%% add_pconj(X,Y,(X&Y)).
%% 
%% add_ppconj((X\&Xs),Y,(X\&Z)):- !,
%%      add_ppconj(Xs,Y,Z).
%% add_ppconj(X,Y,(X\&Y)).

% make free variables explicit by existentiation

existentiate_constraint(C,Rest,NewC):-
    rest_vs(Rest,Rv),
    existentiate_constraint0(C,Rv,NewC).
    
existentiate_constraint0((C0,C),Rv,(NewC0,NewC)):- !,
    existentiate_constraint0(C0,Rv,NewC0),
    varset(C,Cv),
    merge(Cv,Rv,Nv),
    existentiate_constraint0(C,Nv,NewC).
existentiate_constraint0(C,Rv,NewC):-
    varset(C,Cv),
    ord_subtract(Cv,Rv,Ev),
    existentiate_vars(Ev,C,NewC).

existentiate_vars([V|Vs],C,V^NewC):-
    existentiate_vars(Vs,C,NewC).
existentiate_vars([],C,C).

% ---------------------------------------------------------------------------

:- use_module(library(vndict), [complete_dict/3, prune_dict/3, sort_dict/2]).

complete_dict_(D0,Cl,ND):-
    sort_dict(D0,D),
    complete_dict(D,Cl,ND).

prune_dict_(Cl,D,ND):-
    prune_dict(Cl,D,ND0),
    sort_dict(ND0,ND).

% ---------------------------------------------------------------------------
% Handling metacalls.

:- use_module(library(compiler/p_unit/p_unit_db)).

:- pred process_meta_call(Goal,GList,NoGList,NGList,NGoal) : cgoal(Goal)
   => cgoal * list * list * list * cgoal
   # "Given a meta-predicate call @var{Goal}, returns in @var{GList} the list of
   arguments which are goals, in @var{NoGList} the arguments which are not
   goals, in @var{NGoal} a goal to a meta-predicate named @var{Goal} with but
   replacing the arguments which are goals by the elements of @var{GList}.".
process_meta_call(Goal,GList,NoGList,NGList,NGoal) :-
    meta_call_(Goal,Meta),
    Goal =.. [F|Args],
    Meta =.. [_|MetaArgs],
    peel_meta_call_args(Args,MetaArgs,GList,NoGList),
    build_meta_call_args(Args,MetaArgs,NGList,NArgs),
    NGoal =..[F|NArgs].

:- pred meta_call(Goal) : cgoal(Goal) 
   # "Succeeds if @var{Goal} is a meta-predicate call.".
meta_call(Goal):-
    meta_call_(Goal, _).

meta_call_(Goal, Meta) :-
    current_itf(meta,Goal,Meta), !.
meta_call_('hiord_rt:call'(_G,Args), Meta) :-
    % since call/N is harwired, we generate the meta information on the fly,
    % based on the number of arguments provided
    functor(Args,_,N),
    Meta = 'hiord_rt:call'(pred(N), ?). % TODO: keep SYNC with p_unit_basic.pl

meta_arg(goal).
meta_arg(pred(_N)).
meta_arg(primitive(goal)). % TODO: new, fix treatment [JF]
meta_arg(primitive(pred(_N))). % TODO: new, fix treatment [JF]

:- pred peel_meta_call_args(Args,MetaArgs,GList,NoGList)
   : (list(Args), list(MetaArgs)) => (list(GList), list(NoGList)).
peel_meta_call_args([],[],[],[]).
peel_meta_call_args([A|Args],[MetaArg|Metaargs],[A2|GList],NoGList):-
    meta_arg(MetaArg), !, 
    unexpand_control(A, A2), % TODO: make this unnecessary (JF)
    peel_meta_call_args(Args,Metaargs,GList,NoGList).
peel_meta_call_args([A|Args],[_|Metaargs],GList,[A|NoGList]):-
    peel_meta_call_args(Args,Metaargs,GList,NoGList).

:- pred build_meta_call_args(Args,MetaArgs,NGList,NArgs)
   : (list(Args), list(MetaArgs)) => (list(NGList), list(NArgs)).
build_meta_call_args([],[],[],[]).
build_meta_call_args([_|Args],[MetaArg|Metaargs],[G|NGList],[G|NArgs]):-
    meta_arg(MetaArg), !,
    build_meta_call_args(Args,Metaargs,NGList,NArgs).
build_meta_call_args([A|Args],[_|Metaargs],NGList,[A|NArgs]):-
    build_meta_call_args(Args,Metaargs,NGList,NArgs).
