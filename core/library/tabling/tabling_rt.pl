:- module(tabling_rt, [
    '$agg_call'/2,
    '$agg_store'/2,
    '$agg_store_c'/3,
    '$agg_fold'/3,
    '$agg_inner'/2,
    tabling_stats/0,
    abolish_all_tables/0,
    abolish_table/1,
    abolish_table_pred/1,
    abolish_module_tables/1,
    tabled_call/1,
    tabled_call_attr/1,
    new_answer/0,
    new_answer_attr/0,
    lookup_trie/3,
    execute_call/4,
    consume_answer/4,
    %% lookup_answer/2,
    %% new_attr_answer/3,
    lookup_attr_call/5, % from diff_tab
    %% lookup_attr_answer/4,
    reinstall_gen_space/2,
    consume_attr_answer/2,
    '$call_domain_projection'/2, % interface c<>pl
    '$answer_domain_projection'/2,
    '$call_store_projection'/3,
    '$answer_store_projection'/3,
    '$call_entail'/4,       
    '$answer_check_entail'/6,       
    '$apply_answer'/3,
    '$current_store'/1,
    '$reinstall_store'/3,
    set_tabling_flag/2,      % debug:    set_tabling_flag_c
    current_tabling_flag/2,  % debug:    current_tabling_flag_c
    '$forward_trail'/2       % interface c<>pl: CALLED ONLY FROM THE ENGINE
], [assertions, basicmodes, regtypes, hiord, datafacts]).

:- use_module(library(write)).
:- use_module(library(lists)).
:- use_module(engine(basic_props)).

:- use_module(engine(atomic_basic), [atom_concat/3]).
:- use_module(library(tabling/tabling_names), [producer_qname/3, user_qname/2]).

% ---------------------------------------------------------------------------

:- multifile 'tabling_rt:call_domain_projection'/2.
:- multifile 'tabling_rt:answer_domain_projection'/2.
:- multifile 'tabling_rt:current_store'/1.
:- multifile 'tabling_rt:call_store_projection'/3.
:- multifile 'tabling_rt:answer_store_projection'/3.
:- multifile 'tabling_rt:call_entail'/4.
:- multifile 'tabling_rt:answer_check_entail'/5.
:- multifile 'tabling_rt:reinstall_store'/3.
:- multifile 'tabling_rt:apply_answer'/3.

% Answer subsumption's user lattice, bridged from the module that declares it
% (tabling_tr's agg_bridge/4), as the TCLP hooks above are.
:- multifile 'tabling_rt:$agg_join'/4.
:- multifile 'tabling_rt:$agg_leq'/3.

'$call_domain_projection'(Vars, Dom) :- 
    'tabling_rt:call_domain_projection'(Vars, Dom).

'$call_store_projection'(Vars, DomA, ProjA) :-
    'tabling_rt:call_store_projection'(Vars, DomA, ProjA).

'$call_entail'(Vars, DomA, DomB, ProjB) :- 
    'tabling_rt:call_entail'(Vars, DomA, DomB, ProjB).

'$answer_domain_projection'(Vars, Dom) :- 
    'tabling_rt:answer_domain_projection'(Vars, Dom).

'$answer_store_projection'(Vars, DomA, ProjA) :- 
    'tabling_rt:answer_store_projection'(Vars, DomA, ProjA).

'$answer_check_entail'(Vars, DomA, DomB, ProjB, IntResult, NewDom) :- 
    'tabling_rt:answer_check_entail'(Vars, DomA, DomB, ProjB, Result),
    ( Result = agg(NewDom) ->
        IntResult = 2
    ; IntResult = Result
    ).

'$apply_answer'(Vars, DomA, ProjA) :- 
    'tabling_rt:apply_answer'(Vars, DomA, ProjA).

'$current_store'(Orig) :-
    'tabling_rt:current_store'(Orig).

'$reinstall_store'(Vars, DomOrig, Orig) :- 
    'tabling_rt:reinstall_store'(Vars, DomOrig, Orig).

% TODO: improve?

% abolish_table(+Goal): user-facing per-table abolish. The tabling package renames a
%   tabled predicate p/n to the module-qualified worker '<Module>:p$tab'/n and that is the
%   functor stored in the native call trie (matching how tabled_call/1 stores it). So we
%   must apply the SAME name transform to Goal before handing it to the C primitive,
%   qualified with the caller's module (addmodule).
:- meta_predicate abolish_table(addmodule).
abolish_table(Goal, Module) :-
    functor(Goal, Name, Ar),
    producer_qname(Module, Name, QName),   % '<Module>:Name$tab'
    functor(MGoal, QName, Ar),
    abolish_copy_args(Ar, Goal, MGoal),
    agg_forget_all,
    '$abolish_table'(MGoal).

abolish_copy_args(0, _, _) :- !.
abolish_copy_args(N, From, To) :-
    arg(N, From, A), arg(N, To, A),
    N1 is N - 1,
    abolish_copy_args(N1, From, To).

:- trust pred '$abolish_table'(+Goal)
   # "Reclaims the memory of the single completed table for @var{Goal}
   (its answer trie, answer list, subgoal frame and generator). No-op
   if no such table. A completed table still being backtracked over is
   abolished safely by deferral (detached from the call index (new
   calls recompute) but kept alive for the in-flight consumer, then
   reclaimed once its choicepoint is gone). Fails (@tt{false}) for a
   table still being evaluated, or an attributed/TCLP table (neither
   is reclaimed).".

% abolish_table_pred(+Name/Arity): abolish all variant tables of one tabled predicate
:- meta_predicate abolish_table_pred(addmodule).
abolish_table_pred(Name/Arity, Module) :-
    producer_qname(Module, Name, QName),   % '<Module>:Name$tab'
    functor(Template, QName, Arity),
    agg_forget_all,
    '$abolish_table_pred'(Template).

% TODO: not nice, use module system
:- trust pred '$abolish_table_pred'(+Template)
   # "Abolish every completed table whose call functor is
   @var{Template}'s (all variant tables of one predicate). Completed
   tables only; in-use ones are deferred, incomplete/ attributed ones
   skipped.".

% abolish_module_tables(+Module): abolish all tables of a module
abolish_module_tables(Module) :-
    atom_concat(Module, ':', Prefix),
    agg_forget_all,
    '$abolish_module_tables'(Prefix).

:- trust pred '$abolish_module_tables'(+Prefix)
   # "Abolish every completed table whose call-functor name starts
   with the atom @var{Prefix} (@tt{'<Module>:'}, which every worker of
   the module's tabled predicates has).".

:- trust pred abolish_all_tables
   # "Removes all tables currently in the system and frees all the
   memory held by Ciao for these structures. Predicates that have been
   declared as tabled remain so, but any information in their tables
   is deleted. @pred{abolish_all_tables/0} works directly on the
   memory structures allocated for table space. This makes it very
   fast for abolishing a large volume of tables.".

:- trust pred tabled_call(+Call) :: cgoal
   # "@pred{tabled_call/1} instruments calls to the tabled predicate
   @var{Call}. It checks if the call is a generator or a consumer
   using a trie structure.".

:- trust pred new_answer
   # "@pred{new\_answer/0} adds an answer to the current generator and
   then fails.".

%% with attributes
tabled_call_attr(PredInit) :-
    lookup_trie(PredInit, Root, SF),
    lookup_attr_call(Root, SF, PGen, CallSpace, LPrune),
    execute_call(PredInit, SF, PGen, LPrune),
    consume_answer(SF, PGen, AnsSpace, AttrVars),
    reinstall_gen_space(SF, CallSpace),
    consume_attr_answer(AnsSpace, AttrVars).

:- trust pred lookup_trie(+Call, -SF, -Root) :: cgoal * int * int
   # "@pred{lookup_trie/3} instruments calls to the tabled predicate
   @var{Call}. It checks if the call is a generator or a consumer
   using a trie structure. @var{SF} is unified with the substitution
   factor of @var{Call} and @var{Root} is unified with the trie node
   of @var{Call}.".

:- trust pred execute_call(+Call, +SF, +Node, -LNodePrune)
   :: cgoal * int * int * list
   # "@pred{execute_call/4} executes a tabled call and prunes
   @var{LNodePrune} generators.  @var{SF} is the substitution factor
   of @var{Call} and @var{Root} is the trie node of @var{Call}.".

:- trust pred consume_answer(+SF, +Node, -Space, -AttrVars)
   :: int * int * int * int
   # "@pred{consume\_answer/4} consumes answers from the
   table. @var{SF} is the substitution factor of the tabled call,
   @var{Node} is the tabled call frame. @var{Space} is a pointer to
   the answer constraint store and @var{AttrVars} are the attributed
   variables of the tabled goal.".

:- trust pred new_answer_attr
   # "@pred{new\_answer\_attr/0} looks for a previous answer which is
   identical up to variable renaming. ".

% :- trust pred lookup_answer(-Root, -Attrs) :: int * int
% # "@pred{lookup\_answer/2} looks for a
% previous answer which is identical up to variable renaming. @var{Root}
% is unified with the trie node corresponding with this answer and
% @var{Attrs} is unified with its attributed variables.".

% :- trust pred new_attr_answer(+Ans, +Space, +LPruneAns) :: int * int * list
% # "@pred{new\_attr\_answer/3}
% adds the answer @var{Ans} and its constraint store @var{Space} to the
% current generator and then fails. It also prunes the consumption of
% answers in @var{LPrune}.".

/* Not dead code: RUN_TRAIL_GOAL (eng_tabling.h) runs both natively during
   tabling trail replay, and '$forward_trail'/2 on untrail (it is C too), but
   a goal outside that closed set still reaches them as predicates. */
:- trust pred '$pop_ptcp'
   # "@pred{'$pop\_ptcp'/0} pops an element from ptcp stack.".

:- trust pred '$push_ptcp'(+PTCP) :: int
   # "@pred{'$push_ptcp'/1} push a generator pointer on the ptcp stack.".

/* Not dead code: the engine inserts the calls.  MAKE_UNDO_PUSH_PTCP
   (eng_tabling.h) pushes a forward-trail entry holding

       'tabling_rt:$forward_trail'('tabling_rt:$push_ptcp'(Gen),
                                   'tabling_rt:$pop_ptcp')

   so Forw and Back are the two directions of the same ptcp move.  The three
   names are flat module-qualified functors, not (:)/2 terms, interned in
   ensure_tabling_init (eng_tabling.c), and the engine's untrail runs the
   entry as a goal when backtracking passes it.  Renaming any of these
   predicates or moving one to another module without changing the matching
   atom in eng_tabling.c breaks untrailing silently: nothing links them at
   compile time. */
:- doc('$forward_trail'/2, "Runs the BACKWARD half of a tabling
   forward-trail entry: @var{Forw} is replayed by the engine itself, and
   this is what the engine's untrail calls for @var{Back}.  In C: the ptcp
   moves run directly, any other goal (a TCLP solver's) is called.").
:- impl_defined('$forward_trail'/2).

:- trust pred lookup_attr_call(+Root, +SF, -Node, -CallSpace, -LNodePrune)
   :: int * int * int * int *int
   # "Looks up a constrain tabled call.".

% :- trust pred lookup_attr_answer(+Root, +Attrs, -Space, -LPruneAns) ::
%       int * int * int * int
% # "Looks up a constrain answer.".

:- trust pred reinstall_gen_space(+SF, +CallSpace) :: int * int
   # "Looks up a constrain tabled call.".

:- trust pred consume_attr_answer(+AnsSpace, +AttrsVars) :: int * int
   # "Looks up a constrain tabled call.".

:- trust pred set_tabling_flag(-Flag,-Mode) :: atm * atm.
:- trust pred current_tabling_flag(-Flag,+Mode) :: atm * atm.

%% The tabling engine's build-time switches (ANS_COUNTER, DEBUG_ALL,
%% DEBUG_EXEC, TRACE_REG, TABLING_SUBSUMPTIVE) are #defines in
%% eng_tabling.c.  ANS_COUNTER's counters are read by print_counters_c, which
%% needs an impl_defined declaration and an export here to be callable.

% The implementations are engine builtins (core/engine/tab_freeze/
% eng_tabling.c, under USE_ENG_TABLING).  In a build without tabled execution they are
% not registered and a call to one raises an existence error.
:- impl_defined('$abolish_table'/1).
:- impl_defined('$abolish_table_pred'/1).
:- impl_defined('$abolish_module_tables'/1).
:- impl_defined('$table_complete'/1).
:- impl_defined('$abolish_all_tables'/0).

% The frontier of an aggregated predicate goes with its tables (see
% '$agg_store'/2 below), or the next call would read answers from abolished
% tables.
abolish_all_tables :- agg_forget_all, '$abolish_all_tables'.
:- impl_defined(tabled_call/1).

% An attributed call that reached tabled_call/1: its module was compiled
% without `:- active_tclp', so the call trie would map every constraint store
% over one skeleton to the same table, and the engine does not handle one
% there.  tabled_call_c (eng_tabling.c) hands the call here instead of
% starting a generator.  The error names the predicate the user wrote: the
% call is its slave, 'M:p$tab'(..), and the user's name is 'M:p'.
'$attr_call_refuse'(Goal) :-
    functor(Goal, QF, A),
    user_qname(QF, F),
    throw(error(tabling(attributed_call_unsupported(F/A)), tabled_call/1)).

:- impl_defined(new_answer/0).
:- impl_defined('$gen_table'/1).
:- impl_defined('$agg_store_c'/3).
:- impl_defined(lookup_trie/3).
:- impl_defined(execute_call/4).
:- impl_defined(consume_answer/4).
:- impl_defined(new_answer_attr/0).
:- impl_defined('$pop_ptcp'/0).
:- impl_defined('$push_ptcp'/1).
:- impl_defined(lookup_attr_call/5).
:- impl_defined(reinstall_gen_space/2).
:- impl_defined(consume_attr_answer/2).
:- impl_defined(set_tabling_flag/2).
:- impl_defined(current_tabling_flag/2).
:- impl_defined(tabling_stats/0).

% ---------------------------------------------------------------------------
% Answer subsumption (mode-directed tabling), without TCLP
% `:- table p(_, max)' aggregates a predicate's answers.  With TCLP the
% aggregate is the module's entailment (tclp_aggregates); without it it is
% answer subsumption over the answer store, here:
%
%   - every derivation ends in '$agg_store'/2, which keeps the FRONTIER of the
%     table it is producing into -- the best answer per index, or the maximal
%     antichain for po -- and SUCCEEDS only for an improvement.  So new_answer
%     records nothing else, and a re-derivation of something worse ends the
%     derivation: that is what makes a cyclic program with min terminate.
%   - the DRIVER reads the table through '$agg_call'/2, which folds the
%     answers it holds.  The store cannot remove a superseded answer, so the
%     fold is what a call sees; it also gives sum and count, which are not
%     lattice operations and must be folded at read time anyway.
%
% Both work on a trie map from an answer's index (lat_index_key/3) to what the
% index keeps, so an answer costs one lookup however many indexes the table
% has, and a call one pass over its answers.  Two answers share an index when
% their keys are variants, the test a table applies to whole answers.
%
% A tabled call INSIDE a producer is a plain tabled_call/1: it must see an
% answer that was current when it was derived (p(3) :- p(0) with max), and the
% relaxation re-feeds whatever improves.
%
% The algebra is library(tabling/lattice_ops), shared with the copying backend.
% Several aggregated positions (joins only) fold independently per index, so
% the kept tuple may be no derivation's: '$agg_fold'/3 hands the folded values
% to the producer's head, and the generator records that tuple.
:- use_module(library(tabling/lattice_ops),
    [lat_join/5, lat_fold_init/2, lat_fold_step/4, lat_fold_op/1,
     lat_index_key/3, lat_replace_arg/4, lat_positions/2]).
:- use_module(library(tries),
    [trie_new/1, trie_destroy/1, trie_insert/3, trie_lookup/3, trie_gen/3]).
:- use_module(library(lists), [member/2]).
:- use_module(library(aggregates), [findall/3]).

:- data agg_idx/2.      % agg_idx(Table, Frontier): one table's frontier

% The frontier is the TABLE's ('$gen_table'/1: its call-trie leaf, which lives
% as long as the table): a predicate's tables are per call variant, and one
% shared frontier would reject the answers of a call with bound arguments
% (p(1), when another table's best is 2), leaving that table empty.  It maps
% each index to its best answer, or for po to its antichain, a list.
agg_frontier(Fr) :-
    '$gen_table'(Id),
    ( agg_idx(Id, Fr0) -> Fr = Fr0
    ; trie_new(Fr), assertz_fact(agg_idx(Id, Fr)) ).

:- pred '$agg_store'(Goal, Specs) # "Fold @var{Goal} into the frontier of the
   table being produced; succeed iff it is an improvement, so that the
   new_answer after it records only those.".
% sum and count are NOT lattice operations -- there is no idempotent join, so
% subsuming at storage time would lose contributions (and re-deriving one would
% double-count it).  Their answers are stored raw and folded at read time.
'$agg_store'(_, [_-Op]) :- lat_fold_op(Op), !.
'$agg_store'(Goal, [Pos-Op]) :-
    agg_frontier(Fr),
    functor(Goal, F, A),
    lat_index_key([Pos], Goal, K),
    ( Op = po(_) -> agg_store_po(Fr, K, F/A, Goal, Pos)
    ; agg_store_join(Fr, K, F/A, Goal, Pos, Op) ).

% min/max/lattice: one best answer per index.  A tightening replaces it, and
% the new_answer that follows re-feeds the consumers of the old one.
agg_store_join(Fr, K, FA, New, Pos, Op) :-
    ( trie_lookup(Fr, K, Old) ->
        arg(Pos, Old, OldV), arg(Pos, New, NewV),
        agg_join(Op, FA-Pos, OldV, NewV, Joined),
        Joined == NewV, NewV \== OldV             % an improvement, not a repeat
    ; true
    ),
    trie_insert(Fr, K, New).

% A lattice's join is bridged per predicate AND position (tabling_tr): two
% lattice positions may use different joins.
agg_join(lattice(_), Key, A, B, C) :- !, 'tabling_rt:$agg_join'(Key, A, B, C).
agg_join(Op, _, A, B, C) :- lat_join(Op, _, A, B, C).

% po(Leq): the maximal antichain per index -- several answers, none below
% another.
agg_store_po(Fr, K, FA, New, Pos) :-
    ( trie_lookup(Fr, K, Olds) -> true ; Olds = [] ),
    agg_po_add(Olds, FA, Pos, New, Kept),
    trie_insert(Fr, K, Kept).

% The antichain Olds with New in it, without the answers New dominates; fails
% if an answer of Olds is at least as large as New.
agg_po_add(Olds, FA, Pos, New, [New|Kept]) :-
    arg(Pos, New, NewV),
    \+ ( member(Old, Olds), arg(Pos, Old, OldV),
         'tabling_rt:$agg_leq'(FA, NewV, OldV) ),
    agg_po_undominated(Olds, FA, Pos, NewV, Kept).

agg_po_undominated([], _, _, _, []).
agg_po_undominated([Old|Olds], FA, Pos, NewV, Kept) :-
    arg(Pos, Old, OldV),
    ( 'tabling_rt:$agg_leq'(FA, OldV, NewV) -> Kept = Kept1
    ; Kept = [Old|Kept1] ),
    agg_po_undominated(Olds, FA, Pos, NewV, Kept1).

:- pred '$agg_call'(Goal, Specs) # "A call to an aggregated predicate: its
   table's answers, folded.".
'$agg_call'(Goal, Specs) :-
    findall(Goal, tabled_call(Goal), As),
    functor(Goal, F, A),
    agg_read(Specs, F/A, As, Folded),
    member(Goal, Folded).

% One pass: each answer goes into its index's entry of a trie map, then the
% entries are read out, in the order their indexes first came.  The map is
% the call's own, and goes once it is read (or when a join throws).
agg_read(Specs, FA, As, Folded) :-
    agg_read_mode(Specs, Mode),
    lat_positions(Specs, Ps),
    trie_new(T),
    catch(( agg_read_all(As, Mode, Ps, Specs, FA, T),
            findall(X, agg_read_out(Mode, T, X), Folded) ),
          E, (trie_destroy(T), throw(E))),
    trie_destroy(T).

% po keeps every maximal answer, sum and count a total per index, and the
% joins one answer per index, folded position by position.
agg_read_mode([Pos-Op], fold(Op, Pos)) :- lat_fold_op(Op), !.
agg_read_mode([Pos-po(_)], po(Pos)) :- !.
agg_read_mode(_, join).

agg_read_all([], _, _, _, _, _).
agg_read_all([X|Xs], Mode, Ps, Specs, FA, T) :-
    lat_index_key(Ps, X, K),
    agg_read_one(Mode, Specs, FA, T, K, X),
    agg_read_all(Xs, Mode, Ps, Specs, FA, T).

agg_read_one(join, Specs, FA, T, K, X) :-
    ( trie_lookup(T, K, Acc0) ->
        agg_fold_all(Specs, FA, Acc0, X, Vals, no, Changed),
        ( Changed == yes ->
            agg_set_vals(Specs, Vals, Acc0, Acc),
            trie_insert(T, K, Acc)
        ; true )
    ; trie_insert(T, K, X) ).
agg_read_one(po(Pos), _, FA, T, K, X) :-
    ( trie_lookup(T, K, Olds) -> true ; Olds = [] ),
    ( agg_po_add(Olds, FA, Pos, X, Kept) -> trie_insert(T, K, Kept) ; true ).
agg_read_one(fold(Op, Pos), _, _, T, K, X) :-
    arg(Pos, X, V),
    ( trie_lookup(T, K, Acc0) -> true ; lat_fold_init(Op, Acc0) ),
    lat_fold_step(Op, Acc0, V, Acc),
    trie_insert(T, K, Acc).

agg_read_out(join, T, X) :- trie_gen(T, _, X).
agg_read_out(po(_), T, X) :- trie_gen(T, _, Xs), member(X, Xs).
agg_read_out(fold(_, Pos), T, X) :-
    trie_gen(T, K, Acc), lat_replace_arg(K, Pos, Acc, X).

% A call to an aggregated predicate from inside a producer.  The table keeps
% every answer it recorded -- superseded folds, and sum/count's raw
% contributions -- so once it is complete the call reads the folded view, as
% the driver does (as the copying backend's completed tables hold only that).
% While it is still being evaluated, in the caller's own SCC, the call takes
% the answers as they arrive: that is what the relaxation to the fixpoint
% feeds.  A call that runs a new table to completion switches to the folded
% view on its first answer.
:- pred '$agg_inner'(Goal, Specs) # "A call to an aggregated predicate
   from a tabled clause body.".
'$agg_inner'(G, Specs) :-
    '$table_complete'(G), !,
    '$agg_call'(G, Specs).
'$agg_inner'(G, Specs) :-
    copy_term(G, G1),
    tabled_call(G1),
    ( '$table_complete'(G) ->
        !, '$agg_call'(G, Specs)
    ; G = G1
    ).

% ---- several aggregated positions (min/max/lattice only) ----

:- pred '$agg_fold'(Goal, Specs, Vals) # "Fold @var{Goal}'s aggregated
   values into the frontier of the table being produced, position by
   position; fail if none improved, else @var{Vals} are the folded values,
   which the producer's head carries into the answer the table records.".
'$agg_fold'(New, Specs, Vals) :-
    agg_frontier(Fr),
    functor(New, F, A),
    lat_positions(Specs, Ps),
    lat_index_key(Ps, New, K),
    ( trie_lookup(Fr, K, Old) ->
        agg_fold_all(Specs, F/A, Old, New, Vals, no, Changed),
        Changed == yes,                          % an improvement, not a repeat
        agg_set_vals(Specs, Vals, New, Folded),
        trie_insert(Fr, K, Folded)
    ; agg_vals(Specs, New, Vals),
      trie_insert(Fr, K, New)
    ).

% Vals: each position of Specs joined, Old's value with New's.
agg_fold_all([], _, _, _, [], Ch, Ch).
agg_fold_all([Pos-Op|Specs], FA, Old, New, [V|Vs], Ch0, Ch) :-
    arg(Pos, Old, OldV), arg(Pos, New, NewV),
    agg_join(Op, FA-Pos, OldV, NewV, V),
    ( V == OldV -> Ch1 = Ch0 ; Ch1 = yes ),
    agg_fold_all(Specs, FA, Old, New, Vs, Ch1, Ch).

agg_vals([], _, []).
agg_vals([Pos-_|Specs], T, [V|Vs]) :- arg(Pos, T, V), agg_vals(Specs, T, Vs).

agg_set_vals([], [], T, T).
agg_set_vals([Pos-_|Specs], [V|Vs], T0, T) :-
    lat_replace_arg(T0, Pos, V, T1),
    agg_set_vals(Specs, Vs, T1, T).

% An abolished table's frontier goes with it: a later generator can be given
% the same identifier.
agg_forget_all :-
    ( retract_fact(agg_idx(_, Fr)), trie_destroy(Fr), fail ; true ).
