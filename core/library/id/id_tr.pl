:- module(_, [sent_tr/3,body_tr/3],[assertions, datafacts]).

:- use_module(library(aggregates), [findall/4]).
:- use_module(library(lists), [append/3]).

% ---------------------------------------------------------------------------

:- data to_export/3. % TODO: this extends interface to annotate versions!
:- data id_cl/3. % id_cl(H,B,M)
:- data id_call/3. % id_call(F,A,M)
:- data only_first/3. % only_first(F,A,M)

% ---------------------------------------------------------------------------

:- data id_metric/2. % id_metric(Metric,M)
:- data pred_opt/5. % pred_opt(F,A,M,Opt,Val)

%get_id_metric(M, _, _, Metric) :- id_metric(Metric0, M), !, Metric = Metric0.
%get_id_metric(_, _, _, call_depth).
get_id_metric(M, F, A, Metric) :- get_pred_opt_def(M, F, A, metric, call_depth, Metric).

set_id_metric(M, Metric) :-
    retractall_fact(id_metric(_, M)),
    assertz_fact(id_metric(Metric, M)).

get_pred_opt(M, F, A, Opt, Val) :-
    ( pred_opt(F, A, M, Opt, Val0) -> Val = Val0
    ; pred_opt(0, 0, M, Opt, Val0) -> Val = Val0 % defaults
    ; fail % (otherwise)
    ).

get_pred_opt_def(M, F, A, Opt, DefVal, Val) :-
    ( get_pred_opt(M, F, A, Opt, Val0) -> Val = Val0
    ; Val = DefVal % default value
    ).

set_pred_opt(M, F, A, Opt, Val) :-
    retractall_fact(pred_opt(F, A, M, Opt, _)),
    assertz_fact(pred_opt(F, A, M, Opt, Val)).

set_pred_opts(M, FA, Opts) :-
    ( var(FA) -> F = 0, A = 0 % all predicates
    ; FA = F/A
    ),
    set_pred_opts_(Opts, M, F, A).

set_pred_opts_([], _, _, _).
set_pred_opts_([Opt=Val|Opts], M, F, A) :-
    set_pred_opt(M, F, A, Opt, Val),
    set_pred_opts_(Opts, M, F, A).

% ---------------------------------------------------------------------------

:- use_module(library(compiler/c_itf), [defines/3, imports/5]).

clean_db(M) :-
    retractall_fact(to_export(_,_,M)),
    retractall_fact(id_metric(_,M)),
    retractall_fact(id_cl(_,_,M)),
    retractall_fact(id_call(_,_,M)),
    retractall_fact(pred_opt(_,_,M,_,_)),
    retractall_fact(only_first(_,_,M)).

sent_tr(0, 0, M) :- !, % clean up db
    clean_db(M).
sent_tr(end_of_file, Cls, M) :- !,
    retractall_fact(id_call(_,_,M)),
    % emit idvers clauses
    aggregates:findall(CL,
                       (retract_fact(id_cl(H,B,M)),
                        interpr(H,B,CL,M)
                       ),
                       Cls,Exported),
    % emit exports of idvers and end_of_file
    aggregates:findall((:- export(F/A)),
                       retract_fact(to_export(F,A,M)),
                       Exported,[end_of_file]),
    retractall_fact(only_first(_,_,M)).
sent_tr((:- iterative_opts(Opts)),[],M) :- !, % TODO: document
    set_pred_opts(M, _, Opts). % (do not set id=yes)
sent_tr((:- iterative(FA)),[],M) :- !, % TODO: document
    set_pred_opts(M, FA, [id=yes]).
sent_tr((:- iterative(FA,Opts)),[],M) :- !, % TODO: document
    set_pred_opts(M, FA, [id=yes|Opts]).
% TODO: deprecate
% sent_tr((:- iterative(FA,InitCutoff,NextThresholdFun)),Cl,M) :- !,
%     Opts = [
%         init_cutoff=InitCutoff,
%         next_threshold_fun=NextThresholdFun,
%         max_cost=unlimited
%     ],
%     sent_tr((:- iterative(FA, Opts)),Cl,M).
% sent_tr((:- iterative(FA,InitCutoff,NextThresholdFun,MaxCost)),Cl,M) :- !,
%     Opts = [
%         init_cutoff=InitCutoff,
%         next_threshold_fun=NextThresholdFun,
%         max_cost=MaxCost
%     ],
%     sent_tr((:- iterative(FA, Opts)),Cl,M).
sent_tr((:- D),(:- D),_):- !.	
sent_tr(Cl,Tr,M):- !,
    ( Cl = (H :- B) -> true
    ; H = Cl, B = true
    ),
    functor(H,F,A),
    ( id_call(F,A,M) -> Tr = [] % (instrumentation done)
    ; get_pred_opt(M, F, A, id, yes) ->
        asserta_fact(id_call(F,A,M)),
        iterdeep_cl(M, F, A, Tr)
    ; Tr = Cl % original
    ),
    assertz_fact(id_cl(H, B, M)). % TODO: generate idvers for all predicates, is it OK?

iterdeep_cl(M, F, A, Cl) :-
    functor(H,F,A),
    get_id_metric(M, F, A, Metric),
    metric_begin_cl(Metric, M, F, A, H, NB),
    Cl = ( H :- NB ).

% TODO: extra args later, preserve indexing
% Head for predicates executed in iterative deepening
idvers_head(Metric, H, id_args(Cost, Cutoff, CutoffMark, CostSol), NH) :-
    H =.. [Name|Args],
    metric_prefix(Metric,Prefix),
    atom_concat(Prefix,Name,NewName),
    append(Args, [Cost,Cutoff,CutoffMark,CostSol], Args2),
    NH =.. [NewName|Args2]. 

% The predicate Name/A has an iterative deepening version (in this module or in an imported one)
% TODO: module qualification? see mexpand_extra.pl (JF)
pred_has_idvers(Metric, Name, A, M) :-
    metric_prefix(Metric,Prefix),
    atom_concat(Prefix,Name,NewName),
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
      get_id_metric(M, F, A, Metric), % TODO: do per predicate, not global
      metric_cutoff_cl(Metric, F, A, NH, NB),
      CL = (NH :- NB),
      functor(NH, NF, NA),
      asserta_fact(to_export(NF,NA,M)) % TODO: do not export if F/A is not exported
    ).
interpr(H,B, (NH :- NB), M) :- 
    functor(H,F,A),
    get_id_metric(M, F, A, Metric), % TODO: do per predicate, not global
    idvers_head(Metric, H, id_args(Cost, Cutoff, CutoffMark, CostSol), NH),
    NB = '\6\id_body'(Metric,B,Cost,Cutoff,CutoffMark,CostSol).

body_tr(clause(H,('\6\id_body'(Metric,B,Cost,Cutoff,CutoffMark,CostSol))),clause(H,Body),M):-
    metric_body_tr(Metric,B,Cost,Cutoff,CutoffMark,CostSol,Body,M).

% ---------------------------------------------------------------------------

:- discontiguous(metric_body_tr/8).
:- discontiguous(metric_prefix/2).

% (common)

metric_begin_cl(Metric, M, F, A, H, NB) :-
    get_pred_opt_def(M, F, A, init_cutoff, 0, InitCutoff), % TODO: init_cutoff=1 is better?
    get_pred_opt_def(M, F, A, next_threshold_fun, inc, NextThresholdFun),
    % get_pred_opt_def(M, F, A, next_threshold_fun, exp, NextThresholdFun),
    get_pred_opt_def(M, F, A, max_cost, unlimited, MaxCost),
    % meta-expand NextThresholdFun if needed
    % TODO: use xsyntax for cheap hiord
    ( atom(NextThresholdFun) -> NextThresholdFunE = NextThresholdFun, NB = NB0
    ; NB = ('$meta_exp'(pred(2),NextThresholdFun,NextThresholdFunE), NB0)
    ),
    idvers_head(Metric, H, id_args(0, Cutoff, CutoffMark, CostSol), NH),
    NB0 = (
        CutoffMark = cutoff(0),
        '$iter_bound'(CutoffMark,NextThresholdFunE,MaxCost,-1,PrevCutoff,InitCutoff,Cutoff),
        '$unset_cutoff'(CutoffMark),
        NH, % (call instrumented)
        CostSol > PrevCutoff % fail if this solution is not deeper (avoid repetitions)
    ).

metric_cutoff_cl(Metric, F, A, NH, NB) :-
    functor(H0, F, A),
    idvers_head(Metric, H0, id_args(Cost, Cutoff, CutoffMark, _), NH),
    NB = (Cost > Cutoff, !, '$set_cutoff'(CutoffMark), fail).

% ---------------------------------------------------------------------------
% Instrumentation for max-call-depth metric	

metric_prefix(call_depth, '<id-cd>.').

metric_body_tr(call_depth, B,Cost,Cutoff,CutoffMark,CostSol,Body,M) :-
    cd_body_tr(B,Cost,Cutoff,CutoffMark,CostSol,Body,M).

cd_body_tr(B,Cost,Cutoff,CutoffMark,CostSol,Body,M) :-
    cd_body_tr_(B,NCost,Cutoff,CutoffMark,ListCostSol,NB,Deeper,M),
    % TODO: update max on each literal instead
    % TODO: do depth inc in another clause, not here
    ( Deeper == yes -> Body = (NCost is Cost + 1,(NB,'$maxcost'(ListCostSol,CostSol)))
    ; Body = (NB,CostSol = Cost) 
    ).

cd_body_tr_((A,B),Cost,Cutoff,CutoffMark,ListCostSol,(NA,NB),Deeper,M) :- !,
    cd_body_tr_(A,Cost,Cutoff,CutoffMark,LA,NA,Deeper,M), 
    cd_body_tr_(B,Cost,Cutoff,CutoffMark,LB,NB,Deeper,M),
    append(LA,LB,ListCostSol).
cd_body_tr_(true,_,_,_,[],true,_,_):- !.
cd_body_tr_(B,Cost,Cutoff,CutoffMark,ListCostSol,NB,Deeper,M) :-
    functor(B,Name,A),
    ( pred_has_idvers(call_depth,Name,A,M) ->
        idvers_head(call_depth, B, id_args(Cost, Cutoff, CutoffMark, CostSol), NB),
        ListCostSol = [CostSol], 
        Deeper = yes
    ; NB = B, ListCostSol = []
    ). 

% ---------------------------------------------------------------------------
% Instrumentation for resolution steps metric

metric_prefix(steps, '<id-steps>.').

metric_body_tr(steps, B,Cost,Cutoff,CutoffMark,CostSol,Body,M) :-
    steps_body_tr(B,Cost,Cutoff,CutoffMark,CostSol,Body,M).

steps_body_tr((A,B),Cost0,Cutoff,CutoffMark,Cost,(NA,NB),M) :- !,
    steps_body_tr(A,Cost0,Cutoff,CutoffMark,Cost1,NA,M), 
    steps_body_tr(B,Cost1,Cutoff,CutoffMark,Cost,NB,M).
steps_body_tr(true,Cost,_,_,Cost,true,_):- !.
steps_body_tr(B,Cost0,Cutoff,CutoffMark,Cost,NB,M) :-
    functor(B,Name,A),
    ( pred_has_idvers(steps,Name,A,M) ->
        % TODO: add aux clase to increment depth
        NB = (Cost1 is Cost0 + 1, NB0),
        idvers_head(steps, B, id_args(Cost1, Cutoff, CutoffMark, Cost), NB0)
    ; NB = B, Cost = Cost0
    ). 
