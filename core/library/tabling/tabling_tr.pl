:- module(tabling_tr, [do_term_expansion/3], [dynamic]).

:- op(700, xfx, as).           % :- table Spec as Attr (see expand_command/2)

:- use_module(engine(internals), [module_concat/3]).
:- use_module(engine(io_basic)).
:- use_module(engine(basic_props)).
:- use_module(library(lists), [reverse/2, append/3, length/2, member/2]).
:- use_module(library(messages), [error_message/2]).
:- use_module(library(tabling/tabling_names), [producer_name/2, producer_qname/3]).
:- use_module(library(tabling/lattice_ops), [lat_closure_name/3]).

:- dynamic 'trans$tabled'/2, 'trans$default'/1.

:- dynamic 'trans$prolog'/1, 'trans$tab'/2.
:- dynamic 'trans$slavedecl'/2.
:- dynamic agg_modes/2.        % agg_modes(Name/Arity, Specs): answer subsumption
                               % without TCLP (Specs as lattice_ops takes them)
:- dynamic agg_bridge_decl/1.  % agg_bridge_decl(PA): the module declares PA
                               % (bridge_decl/3)
:- dynamic trans_conexpanding/0.

:- dynamic module/1, module_name/1.
%:- dynamic const_table_mod/1.
:- dynamic tclp_actived/0.

:- dynamic counter/1.

:- data found_hook/2.

reset(M):-
    retractall_fact(found_hook(M, _)).
add_hook(M, T):-
    current_fact(found_hook(M, T)), !.
add_hook(M, T):-
    asserta_fact(found_hook(M, T)), !.



do_term_expansion(0, _, Module) :-
    reset(_),
    assert('trans$tabled'(0, 0)), retractall('trans$tabled'(_, _)),
    retractall('trans$slavedecl'(_, _)),
    retractall(agg_modes(_, _)),
    retractall(agg_bridge_decl(_)),
    assert('trans$default'((prolog))),
    (
        Module = user(_) ->
        Mod = "user"
    ;
        atom_codes(Module, Mod)
    ),
    assert(module(Mod)),
    assert(module_name(Mod)),
    assert(counter(0)), retractall(counter(_)), assert(counter(1)).

do_term_expansion(end_of_file, Tail0, _) :- !,
    retractall('trans$default'(_)),
    assert('trans$default'((prolog))),
    retractall('trans$prolog'(_)),
    retractall('trans$tab'(_, _)),
    retractall('trans$slavedecl'(_, _)),
    retractall(agg_modes(_, _)),
    retractall(agg_bridge_decl(_)),
    retractall(module_name(_)),
    ( tclp_actived ->
        write_multifile_info(Tail0)
    ;
        Tail0 = _
    ),
    retractall(tclp_actived).

do_term_expansion(':-'(Com), Clauses, _) :- !,
    expand_command(Com, Clauses).
%%      expand_command(Com,Clauses),
%%      display(Clauses), nl.

do_term_expansion(Clause, Clauses, _) :-
    (
        Clause = (Head :- Body) ->
        true
    ;
        Head = Clause,
        Body = true
    ),
    ( calls_copying_only(Body, PI) -> refuse_copying_only(Head, PI) ; true ),
    functor(Head, P, A),
    Pred = P/A,
    (
        'trans$tab'(P, A) ->
        convert_tabled_clause(Head, Body, Clauses)
    ;
        'trans$prolog'(Pred) ->
        Clauses = Clause
    ;
        P=current_store, A=1 ->
        add_hook(_, current_store),
        fail
    ;
        P=answer_check_entail, A=5 ->
        add_hook(_, check_lattice),
        fail
    ;
        'trans$default'(Default),
        (
            Default == (prolog) ->
            Clauses = Clause
        ;
            display('BUG tabling_tr: DEFAULT ENTERED'), nl
        )
    ).
%%      ),
%%      display(Clauses), nl.

write_multifile_info(Tail0) :-
    Tail0 = [
                ( :- multifile
                'tabling_rt:call_domain_projection'/2,
                'tabling_rt:answer_domain_projection'/2,
                'tabling_rt:call_store_projection'/3,
                'tabling_rt:answer_store_projection'/3,
                'tabling_rt:call_entail'/4,
                'tabling_rt:answer_check_entail'/5,
                'tabling_rt:apply_answer'/3,
                'tabling_rt:current_store'/1,
                'tabling_rt:reinstall_store'/3
                ),
                ( 'tabling_rt:call_domain_projection'(Vars, DomA) :-
                call_domain_projection(Vars, DomA) ),
                ( 'tabling_rt:answer_domain_projection'(Vars, DomA) :-
                answer_domain_projection(Vars, DomA) ),
                ( 'tabling_rt:call_store_projection'(Vars, DomA, Project) :-
                call_store_projection(Vars, DomA, Project) ),
                ( 'tabling_rt:answer_store_projection'(Vars, DomA, Answer) :-
                answer_store_projection(Vars, DomA, Answer) ),
                ( 'tabling_rt:call_entail'(_Vars, DomA, _DomB, StoreB) :-
                call_entail(DomA, StoreB) ),
                ( 'tabling_rt:answer_check_entail'(_Vars, DomA, _DomB, StoreB, Result) :-
                answer_check_entail(DomA, StoreB, Result) ),
                ( 'tabling_rt:apply_answer'(Vars, _DomA, StoreA) :-
                apply_answer(Vars, StoreA) ) 
                % ( 'tabling_rt:call_domain_projection'(Vars, DomA) :-
                % call_domain_projection(Vars, DomA) ),
                % ( 'tabling_rt:answer_domain_projection'(Vars, DomA) :-
                % answer_domain_projection(Vars, DomA) ),
                % ( 'tabling_rt:call_store_projection'(Vars, DomA, Project) :-
                % call_store_projection(Vars, DomA, Project) ),
                % ( 'tabling_rt:answer_store_projection'(Vars, DomA, Answer) :-
                % answer_store_projection(Vars, DomA, Answer) ),
                % ( 'tabling_rt:call_entail'(Vars, DomA, DomB, StoreB) :-
                % call_entail(Vars, DomA, DomB, StoreB) ),
                % ( 'tabling_rt:answer_check_entail'(Vars, DomA, DomB, StoreB, Result, NewDom) :-
                % answer_check_entail(Vars, DomA, DomB, StoreB, Result, NewDom) ),
                % ( 'tabling_rt:apply_answer'(Vars, DomA, StoreA) :-
                % apply_answer(Vars, DomA, StoreA) ) 
            | Tail2],
    (
        retract_fact(found_hook(_, current_store)) ->
        Tail2 = [
                    ( 'tabling_rt:current_store'(Orig) :-
                    current_store(Orig) ),
                    ( 'tabling_rt:reinstall_store'(Vars, DomA, StoreA) :-
                    reinstall_store(Vars, DomA, StoreA) ),          
                    end_of_file
                ]
    ;
        Tail2 = [
                    ('tabling_rt:current_store'(_) :- 
                    true),
                    ('tabling_rt:reinstall_store'(_,_,_) :- 
                    true),
                    end_of_file
                ]
    ).


% `:- table Spec as Attr' (or a list of attributes) takes the copying
% backend's attributes (tablingcc), so that the two packages read the same
% programs: `variant' is this backend's own mode, the default; `on_demand'
% (answers on demand, without completion) has no counterpart under freezing,
% and is refused with the reason; any other attribute is unknown, as there.  A
% refused attribute is reported at compile time, and the predicate is tabled
% without it.
expand_command(table(Spec as Attrs), Clauses) :- !,
    ( Attrs == [] -> AList = [] ; Attrs = [_|_] -> AList = Attrs ; AList = [Attrs] ),
    ( member(Attr, AList), Attr \== variant,
      refuse_table_attr(Attr, Spec), fail
    ; true
    ),
    expand_command_table(Spec, Clauses, []).
expand_command(table(Preds), Clauses) :- !,
    expand_command_table(Preds, Clauses, []).

% Call subsumption is not available (the TCLP-based package it relied on is
% not built): say so, and table the predicates by variant.
expand_command(table_subsumption(Preds), Clauses) :- !,
    error_message("~w: call subsumption (`:- table_subsumption') is not available; tabled by variant", [Preds]),
    expand_command_table(Preds, Clauses, []).


    
expand_command(active_tclp, _) :-
    !,
    (
        tclp_actived ->
        display('ERROR: several tclp activations.'), nl
    ;
        assert(tclp_actived)
    ).


% A discontiguous declaration applies to the predicates it names, as tablingcc
% reads it.  A tabled predicate's slave declares its own with its first clause
% (convert_tabled_clause/3), so renaming the user's declaration to the slave
% would only take it away from the predicate named -- tabled or not.
expand_command(discontiguous(Preds), [(:- discontiguous Preds)]) :- !.

refuse_table_attr(on_demand, Spec) :- !,
    error_message("~w: `:- table ... as on_demand' needs the copying backend (core:tabled_execution=copying); tabled without it",
                  [Spec]).
refuse_table_attr(Attr, Spec) :-
    error_message("~w: unknown table attribute `~w'; tabled without it",
                  [Spec, Attr]).
    

expand_command_table((Pred/A, Preds), Clauses0, Clauses) :- !,
    expand_command_table_one(Pred/A, Clauses0, Clauses1),
    expand_command_table(Preds, Clauses1, Clauses).
expand_command_table(Pred/A, Clauses0, Clauses) :- !,
    expand_command_table_one(Pred/A, Clauses0, Clauses).
expand_command_table((Pred, Preds), Clauses0, Clauses) :-
    struct(Pred), !,
    expand_command_moded(Pred, Clauses0, Clauses1),
    expand_command_table(Preds, Clauses1, Clauses).
expand_command_table(Pred, Clauses0, Clauses) :- 
    struct(Pred), !,
    expand_command_moded(Pred, Clauses0, Clauses).

% A moded spec -- :- table p(_, max) -- is MODE-DIRECTED TABLING (Guo and
% Gupta, SPE 2008), or answer subsumption (Swift and Warren, JELIA 2010): the
% aggregate positions subsume this predicate's answers, as in tablingcc, by
% agg_decl/5 below.
%
% Not in a module with `:- active_tclp': its tables hold answers with their
% constraint stores, and which answer subsumes which is the TCLP solver's
% entailment, which knows nothing of the modes.  An aggregate over constraints
% is a solver's (tclp_aggregates declares its own, and never reaches here).
expand_command_moded(Pred, Clauses0, Clauses) :-
    Pred =.. [Name| Arg],
    length(Arg, Arity),
    (
        tclp_actived ->
        error_message("~w: a moded `:- table' is not available with `:- active_tclp' (the constraint solver decides answer subsumption); tabled without the modes",
                      [Name/Arity]),
        Clauses0 = Clauses1
    ;
        agg_specs(Arg, 1, Name/Arity, Specs),
        agg_decl(Name/Arity, Specs, Arg, Clauses0, Clauses1)
    ),
    expand_command_table_one(Name/Arity, Clauses1, Clauses).

% Without TCLP the aggregate is answer subsumption over the answer store:
% '$agg_store'/2 keeps the frontier and lets only an improvement through to
% new_answer, and the DRIVER reads the table through '$agg_call'/2, which drops
% an answer the frontier has improved on since.  Only the driver: a tabled call
% inside a producer must see an answer that was current when it was derived --
% dropping it there kills the derivations that depend on it (p(3) :- p(0) with
% max), where the relaxation to the fixpoint re-feeds what improves.
%
% A join keeps, per index, the join of the answers so far, which need not be
% any one derivation's: a lattice's join can build a new value (or(X, Y)), and
% several positions are folded independently, as the copying backend does (max
% score AND min cost per team).  The producer's head then carries fresh
% variables at those positions, and '$agg_fold'/3 binds them to the folded
% values: the answer the generator records is the folded tuple
% (convert_tabled_clause_/3).  Only joins fold that way (one min or max
% position alone is kept in C, by '$agg_store_c'/3); sum/count fold at read
% time and po keeps an antichain, each over ONE position ('$agg_store'/2).
% lattice(Join)/po(Leq) are bridged into the module, a join per position.
agg_decl(_, [], _, Clauses, Clauses) :- !.   % :- table p(_, _): plain tabling
agg_decl(FA, Specs, _, Clauses, Clauses) :-
    Specs = [_,_|_], \+ join_specs(Specs), !,
    error_message("~w: several aggregated positions need min, max or lattice(Join) at each (sum, count and po aggregate a single position); tabled without the aggregates",
                  [FA]).
agg_decl(Name/Arity, Specs, _, Clauses0, Clauses) :-
    assert(agg_modes(Name/Arity, Specs)),
    functor(H, Name, Arity), get_pred_init(H, Slave),   % 'M:p$tab'(..), as the
    functor(Slave, SName, _),                           % runtime sees it
    agg_bridges(Specs, SName/Arity, Clauses0, Clauses).

join_specs([]).
join_specs([_-Op|Specs]) :- join_op(Op), join_specs(Specs).

% One min or max position: '$agg_store_c'/3 keeps the table's live answers
% in C, and an improvement deletes the answer it supersedes, so a call reads
% the table as a plain one (Code: 0 min, 1 max).
agg_c_spec([Pos-Op], Pos, Code) :- agg_c_op(Op, Code).

agg_c_op(min, 0).
agg_c_op(max, 1).

join_op(min).
join_op(max).
join_op(lattice(_)).

agg_bridges([], _, Cs, Cs).
agg_bridges([Pos-Op|Specs], FA, Cs0, Cs) :-
    agg_bridge(FA, Pos, Op, Cs0, Cs1),
    agg_bridges(Specs, FA, Cs1, Cs).

agg_bridge(FA, Pos, lattice(J), Cs0, Cs) :- !,
    bridge_decl('tabling_rt:$agg_join'/4, Cs0,
                [('tabling_rt:$agg_join'(FA-Pos, Old, New, Res) :- JoinGoal) | Cs]),
    JoinGoal =.. [J, Old, New, Res].
agg_bridge(FA, _, po(L), Cs0, Cs) :- !,
    bridge_decl('tabling_rt:$agg_leq'/3, Cs0,
                [('tabling_rt:$agg_leq'(FA, X, Y) :- LeqGoal) | Cs]),
    LeqGoal =.. [L, X, Y].
agg_bridge(_, _, _, Cs, Cs).

% A module's bridges are clauses of one predicate, each emitted where its
% `:- table' declaration stands, with the drivers in between: declared once
% per module, multifile and discontiguous.
bridge_decl(PA, Cs0, Cs) :-
    ( agg_bridge_decl(PA) -> Cs0 = Cs
    ; assert(agg_bridge_decl(PA)),
      Cs0 = [(:- multifile PA), (:- discontiguous PA) | Cs]
    ).

% The aggregated positions of a moded spec, as lattice_ops takes them.  A
% lattice's join and a po's order are predicates of the module, written as a
% name or as a predicate indicator (lattice(or/3), po(leq/2)).  Anything else
% is refused, and the position is not aggregated.
agg_specs([], _, _, []).
agg_specs([Mode|Ms], Pos, FA, Specs) :-
    ( var(Mode) -> Specs = Specs0
    ; agg_op(Mode, Op) -> Specs = [Pos-Op|Specs0]
    ; agg_closure_arity(Mode, Ar) ->
        error_message("~w: ~w at argument ~w: the predicate must be named as Name or Name/~w; not aggregated",
                      [FA, Mode, Pos, Ar]),
        Specs = Specs0
    ; Specs = Specs0
    ),
    Pos1 is Pos + 1,
    agg_specs(Ms, Pos1, FA, Specs0).

agg_op(min, min).
agg_op(max, max).
agg_op(sum, sum).
agg_op(count, count).
agg_op(lattice(J), lattice(N)) :- lat_closure_name(J, 3, N).
agg_op(po(L), po(N)) :- lat_closure_name(L, 2, N).

agg_closure_arity(lattice(_), 3).
agg_closure_arity(po(_), 2).

expand_command_table_one(Pspec, Clauses0, Clauses) :-
    (
        Pspec = P/A -> 
        true
    ;
        P = Pspec, A = 0
    ),
    functor(H, P, A),
    (
        'trans$tab'(P, A) ->
        Clauses0 = Clauses
    ;
        assert('trans$tab'(P, A)),
        retractall('trans$tabled'(P, A)),
        assert('trans$tabled'(P, A)),
        get_pred_init(H, PredInit),
        (
            tclp_actived ->
            Clauses0 = [( H :- 
                        tabled_call_attr(PredInit, SF, AnsSpace, AttrVars, CallSpace),
                        reinstall_gen_space(SF, CallSpace),
                        consume_attr_answer(AnsSpace, AttrVars)
                        )|Clauses]
        ;
            agg_modes(P/A, Specs), \+ agg_c_spec(Specs, _, _) ->
            Clauses0 = [(H :- '$agg_call'(PredInit, Specs))|Clauses]
        ;
            Clauses0 = [(H :- tabled_call(PredInit))|Clauses]
        )
    ).

% A slave's clauses go where the tabled predicate's own are, so they are as
% discontiguous as those were -- and 'p$tab' is not a name the user wrote, so the
% warning would name a predicate they have never seen.  Declared with the
% predicate's first clause, so one with none declares nothing.
convert_tabled_clause(Head, Body, Clauses) :-
    functor(Head, P, A),
    (
        'trans$slavedecl'(P, A) ->
        Clauses = [Clause]
    ;
        assert('trans$slavedecl'(P, A)),
        new_trans_head(Head, SHead), functor(SHead, SP, _),
        Clauses = [(:- discontiguous SP/A), Clause]
    ),
    convert_tabled_clause_(Head, Body, Clause).

convert_tabled_clause_(Head, Body, (NewHead :- NBody)) :-
    new_trans_head(Head, NewHead0), %Gets new head of the tabled clause
    conj_to_list(Body, Blist), %it tranforms the body into a list
    (
        tclp_actived ->
        NewHead = NewHead0,
        convert_tabled_body_const(Blist, NBlist)
    ;
        convert_tabled_body(Blist, NBlist0),
        functor(Head, P, A),
        (
            agg_modes(P/A, Specs), agg_c_spec(Specs, Pos, Code) ->
            NewHead = NewHead0,
            get_pred_init(Head, SlaveGoal),
            append(NBlist0, ['$agg_store_c'(SlaveGoal, Pos, Code)], NBlist)
        ;
            agg_modes(P/A, Specs), join_specs(Specs) ->   % see agg_decl/5
            fold_head(Specs, NewHead0, NewHead, Vals),
            get_pred_init(Head, SlaveGoal),
            append(NBlist0, ['$agg_fold'(SlaveGoal, Specs, Vals)], NBlist)
        ;
            agg_modes(P/A, [Spec]) ->       % po, sum, count
            NewHead = NewHead0,
            get_pred_init(Head, SlaveGoal),
            append(NBlist0, ['$agg_store'(SlaveGoal, [Spec])], NBlist)
        ;
            NewHead = NewHead0,
            NBlist = NBlist0
        )
    ),
    list_to_conj(NBlist, NBody).

% The producer head with a fresh variable at each aggregated position, and
% those variables in the order of the specs.
fold_head([], Head, Head, []).
fold_head([Pos-_|Specs], Head0, Head, [V|Vs]) :-
    Head0 =.. [F|Args0],
    replace_nth_arg(Pos, Args0, V, Args1),
    Head1 =.. [F|Args1],
    fold_head(Specs, Head1, Head, Vs).

replace_nth_arg(1, [_|Xs], V, [V|Xs]) :- !.
replace_nth_arg(N, [X|Xs], V, [X|Ys]) :- N1 is N - 1, replace_nth_arg(N1, Xs, V, Ys).

% Well-founded negation -- tnot/1, and wfs/2 for the three-valued answer -- is
% the copying backend's.  The compiler reports them undefined too; this says
% why.  Called for every clause of a module using the package, tabled or not:
% the call may be anywhere.
calls_copying_only(B, _) :- var(B), !, fail.
calls_copying_only(tnot(_), tnot/1) :- !.
calls_copying_only(wfs(_, _), wfs/2) :- !.
calls_copying_only((A, B), PI) :- !, ( calls_copying_only(A, PI) -> true ; calls_copying_only(B, PI) ).
calls_copying_only((A ; B), PI) :- !, ( calls_copying_only(A, PI) -> true ; calls_copying_only(B, PI) ).
calls_copying_only((A -> B), PI) :- !, ( calls_copying_only(A, PI) -> true ; calls_copying_only(B, PI) ).
calls_copying_only(\+ A, PI) :- !, calls_copying_only(A, PI).

refuse_copying_only(Head, PI) :-
    functor(Head, F, A),
    error_message("~w: ~w (well-founded negation) needs the copying backend (core:tabled_execution=copying)", [F/A, PI]).

new_trans_head(Head, NewHead) :-
    functor(Head, P, Arity),
    producer_name(P, Npred),
    functor(NewHead, Npred, Arity),
    put_args(NewHead, Head, Arity).

put_args(_, _, 0) :- !.
put_args(R, O, 1) :- !,
    arg(1, O, Arg),
    arg(1, R, Arg).
put_args(R, O, N) :- !,
    arg(N, O, Arg),
    arg(N, R, Arg),
    N1 is N - 1,
    put_args(R, O, N1).


%convert_tabled_body_const([], [new_answer_attr]) :- !.
convert_tabled_body_const([], [
%       retractall(counter(_)), assert(counter(0)),
    new_answer_attr
%       lookup_answer(_Node, _Attrs),
%       lookup_attr_answer(Node, Attrs, Space, _LPruneAns),
%       new_attr_answer(Node, Space, _LPruneAns)
    ]) :- !.

convert_tabled_body_const([HBody|RBody], NBody) :-
    convert_tabled_term_const(HBody, NHBody),
    convert_tabled_body_const(RBody, NRBody),
    append(NHBody, NRBody, NBody).

convert_tabled_term_const(T, NT) :-
    functor(T, NameT, ArityT),
    (
        'trans$tab'(NameT, ArityT) ->
        counter(N), N1 is N + 1, retractall(counter(_)), assert(counter(N1)), 
        get_pred_init(T, PredInit),
        (
            %           const_table_mod(_M),
            % NT = [tabled_call_attr(PredInit)]
            NT = [
                     tabled_call_attr(PredInit, SF, AnsSpace, AttrVars, CallSpace),
                     reinstall_gen_space(SF, CallSpace),
                     consume_attr_answer(AnsSpace, AttrVars)
                     ]
        )
    ;
        NT = [T]
    ).

% No new_answer at the end of the clause: tabled_call/1 runs the slave under a
% frame whose continuation records the answer (eng_tabling.c,
% tabling_gen_start), as tabling over delimited control records it when the
% worker returns (Desouter et al., TPLP 2015).  The slave's own last goal is
% then a true last call.  (TCLP keeps new_answer_attr per clause: its
% generators start through tabled_call_attr/5.)
convert_tabled_body([], []) :- !.

convert_tabled_body([HBody|RBody], [NHBody|NRBody]) :-
    convert_tabled_term(HBody, NHBody),
    convert_tabled_body(RBody, NRBody).

convert_tabled_term(T, NT) :-
    functor(T, NameT, ArityT),
    (
        'trans$tab'(NameT, ArityT) ->
        get_pred_init(T, AuxT),
        ( agg_modes(NameT/ArityT, Specs), \+ agg_c_spec(Specs, _, _) ->
            NT = '$agg_inner'(AuxT, Specs)   % the folded view once complete
        ; NT = tabled_call(AuxT)
        )
    ;
        NT = T
    ).

get_pred_init(Call, ContPred) :-
    functor(Call, F, Arity),
    module_name(Module),
    atom_codes(M, Module),
    producer_qname(M, F, ContPredName),
    functor(ContPred, ContPredName, Arity),
    put_args(ContPred, Call, Arity).



conj_to_list(Term, List) :-
    conj_to_list_3(Term, List, []).
conj_to_list_3(Term, List0, List) :-
    ( Term = (T1, T2) ->
        conj_to_list_3(T1, List0, List1),
        conj_to_list_3(T2, List1, List)
    ; Term == true ->
        List0 = List
    ; List0 = [Term|List]
    ).

list_to_conj([],         true).
list_to_conj([Lit|List], G0) :-
    ( List == [] ->
        G0 = Lit
    ; G0 = (Lit, G),
        list_to_conj(List, G)
    ).
