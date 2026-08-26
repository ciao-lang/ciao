:- module(tabling_rt, [
    print_counters/0,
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
    % library(tries) low-level foreign primitives (public wrapper: library(tries))
    '$trie_new'/1, '$trie_is'/1, '$trie_destroy'/1,
    '$trie_add'/3, '$trie_put'/4, '$trie_lookup'/3, '$trie_contains'/2,
    '$trie_count'/2, '$trie_nth'/4
], [assertions, hiord, regtypes, foreign_interface]).

:- use_module(library(write)).
:- use_module(library(lists)).
:- use_module(engine(basic_props)).

:- use_module(engine(hiord_rt), ['$meta_call'/1]).
:- use_module(engine(internals), [module_concat/3]).
:- use_module(engine(atomic_basic), [atom_concat/3]).

:- use_module(library(tabling/forward_trail)).

% ---------------------------------------------------------------------------
%% Experimental tabled-call mechanisms (see tabling_flags.pl; the same file is
%% included by tabling_tr.pl so the translation and the runtime stay in sync).
:- include(tabling_flags).

:- if(defined(tabling_ptcp_fastpath)).
:- extra_compiler_opts(['-DTABLING_PTCP_FASTPATH']).
:- endif.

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
%   tabled predicate p/n to the module-qualified worker '<Module>:$p'/n and that is the
%   functor stored in the native call trie (matching how tabled_call/1 stores it). So we
%   must apply the SAME name transform to Goal before handing it to the C primitive:
%   '$'-prefix the functor and module-qualify it with the caller's module (addmodule).
:- meta_predicate abolish_table(addmodule).
abolish_table(Goal, Module) :-
    functor(Goal, Name, Ar),
    atom_concat('$', Name, DName),
    functor(DGoal, DName, Ar),
    abolish_copy_args(Ar, Goal, DGoal),
    module_concat(Module, DGoal, MGoal), % '<Module>:$Name'(Args) flat-atom functor
    '$abolish_table'(MGoal).

abolish_copy_args(0, _, _) :- !.
abolish_copy_args(N, From, To) :-
    arg(N, From, A), arg(N, To, A),
    N1 is N - 1,
    abolish_copy_args(N1, From, To).

:- trust pred '$abolish_table'(+Goal) + foreign_low(abolish_table_c)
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
    atom_concat('$', Name, DName),
    module_concat(Module, DName, QName),   % '<Module>:$Name'
    functor(Template, QName, Arity),
    '$abolish_table_pred'(Template).

% TODO: not nice, use module system
:- trust pred '$abolish_table_pred'(+Template) + foreign_low(abolish_table_pred_c)
   # "Abolish every completed table whose call functor is
   @var{Template}'s (all variant tables of one predicate). Completed
   tables only; in-use ones are deferred, incomplete/ attributed ones
   skipped.".

% abolish_module_tables(+Module): abolish all tables of a module
abolish_module_tables(Module) :-
    atom_concat(Module, ':$', Prefix),
    '$abolish_module_tables'(Prefix).

:- trust pred '$abolish_module_tables'(+Prefix) + foreign_low(abolish_module_tables_c)
   # "Abolish every completed table whose call-functor name starts
   with the atom @var{Prefix} (the '<Module>:$' worker prefix).".

:- trust pred abolish_all_tables + foreign_low(abolish_all_tables_c)
   # "Removes all tables currently in the system and frees all the
   memory held by Ciao for these structures. Predicates that have been
   declared as tabled remain so, but any information in their tables
   is deleted. @pred{abolish_all_tables/0} works directly on the
   memory structures allocated for table space. This makes it very
   fast for abolishing a large volume of tables.".

% LOW-LEVEL foreign primitives behind library(tries) (the documented public
% wrapper -- use that). A trie handle is a '$trie'(Addr,Label) structure,
% validated like a stream (functor + label), and is process-local. Keys and
% values are variant-keyed.
:- trust pred '$trie_new'(-Trie) + foreign_low(tcc_trie_new_c)
   # "Create a fresh empty trie; Trie is its handle.".
:- trust pred '$trie_is'(+Trie) + foreign_low(tcc_trie_is_c)
   # "Semidet: succeed iff Trie is a valid (undestroyed) trie handle.".
:- trust pred '$trie_destroy'(+Trie) + foreign_low(tcc_trie_destroy_c)
   # "Free Trie's tries and invalidate the handle.".
:- trust pred '$trie_add'(+Trie, +Key, -IsNew) + foreign_low(tcc_trie_add_c)
   # "Set-insert Key (value `true') if absent, without clobbering an existing
      value; IsNew=1 if newly added else 0.".
:- trust pred '$trie_put'(+Trie, +Key, +Value, -IsNew) + foreign_low(tcc_trie_put_c)
   # "Map Key to Value (overwriting any previous value); IsNew=1 if Key was absent else 0.".
:- trust pred '$trie_lookup'(+Trie, +Key, -Value) + foreign_low(tcc_trie_lookup_c)
   # "Semidet: reconstruct the Value mapped from Key, or fail if Key is absent.".
:- trust pred '$trie_contains'(+Trie, +Key) + foreign_low(tcc_trie_contains_c)
   # "Semidet: succeed iff Key is present in Trie.".
:- trust pred '$trie_count'(+Trie, -N) + foreign_low(tcc_trie_count_c)
   # "N is the number of distinct keys in Trie.".
:- trust pred '$trie_nth'(+Trie, +I, -Key, -Value) + foreign_low(tcc_trie_nth_c)
   # "Semidet: the I-th key (0-based, insertion order) and its Value; fail if I out of range.".

%% tabled_call/1 and new_answer/0 standard predicate (without attributes)
:- trust pred tabled_call(+Call) :: cgoal + foreign_low(tabled_call_c)
   # "@pred{tabled_call/1} instruments calls to the tabled predicate
   @var{Call}. It checks if the call is a generator or a consumer
   using a trie structure.".

:- trust pred new_answer + foreign_low(new_answer_c)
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

:- trust pred lookup_trie(+Call, -SF, -Root) :: cgoal * int * int + foreign_low(lookup_trie_c)
   # "@pred{lookup_trie/3} instruments calls to the tabled predicate
   @var{Call}. It checks if the call is a generator or a consumer
   using a trie structure. @var{SF} is unified with the substitution
   factor of @var{Call} and @var{Root} is unified with the trie node
   of @var{Call}.".

:- trust pred execute_call(+Call, +SF, +Node, -LNodePrune)
   :: cgoal * int * int * list + foreign_low(execute_call_c)
   # "@pred{execute_call/4} executes a tabled call and prunes
   @var{LNodePrune} generators.  @var{SF} is the substitution factor
   of @var{Call} and @var{Root} is the trie node of @var{Call}.".

:- trust pred consume_answer(+SF, +Node, -Space, -AttrVars)
   :: int * int * int * int + foreign_low(consume_answer_c)
   # "@pred{consume\_answer/4} consumes answers from the
   table. @var{SF} is the substitution factor of the tabled call,
   @var{Node} is the tabled call frame. @var{Space} is a pointer to
   the answer constraint store and @var{AttrVars} are the attributed
   variables of the tabled goal.".

:- trust pred new_answer_attr + foreign_low(new_answer_attr_c)
   # "@pred{new\_answer\_attr/0} looks for a previous answer which is
   identical up to variable renaming. ".

% :- trust pred lookup_answer(-Root, -Attrs) :: int * int +
%       foreign_low(lookup_answer_c) # "@pred{lookup\_answer/2} looks for a 
% previous answer which is identical up to variable renaming. @var{Root}
% is unified with the trie node corresponding with this answer and
% @var{Attrs} is unified with its attributed variables.".

% :- trust pred new_attr_answer(+Ans, +Space, +LPruneAns) :: int * int *
%       list + foreign_low(new_attr_answer_c) # "@pred{new\_attr\_answer/3}
% adds the answer @var{Ans} and its constraint store @var{Space} to the
% current generator and then fails. It also prunes the consumption of
% answers in @var{LPrune}.".

:- doc(initial_tabling/0, "Initializes the tabling module at the
   beginning.").
:- trust pred initial_tabling + foreign_low(initial_tabling_c).

:- trust pred '$gen_tree_backtracking' + foreign_low(gen_tree_backtracking_c)
   # "@pred{'$gen\_tree\_backtracking'/0} is executed before
   backtracking over a generator tree.".

/* TODO: still reached as predicates on backtracking, so neither is dead code.
   RUN_TRAIL_GOAL (chat_tabling.h) executes both natively during tabling trail
   replay, but the engine's own untrail runs a forward-trail entry as a GOAL,
   which goes '$forward_trail'/2 -> '$meta_call'/1 -> here. Measured over the
   test_tabling_bench suite: 7879 such calls, all of them '$pop_ptcp' (that path
   runs the entry's second argument, and for a push entry that is '$pop_ptcp').
   Same optimization shape as RUN_TRAIL_GOAL -- dispatch on the closed set
   instead of meta-calling -- but ~10% of the volume, so worth 1-2 ms per suite
   run rather than the ~15 ms the replay path was worth. */
:- trust pred '$pop_ptcp' + foreign_low(pop_ptcp_c)
   # "@pred{'$pop\_ptcp'/0} pops an element from ptcp stack.".

:- trust pred '$push_ptcp'(+PTCP) :: int + foreign_low(push_ptcp_c)
   # "@pred{'$push_ptcp'/1} push a generator pointer on the ptcp stack.".

:- trust pred lookup_attr_call(+Root, +SF, -Node, -CallSpace, -LNodePrune)
   :: int * int * int * int *int + foreign_low(lookup_attr_call_c)
   # "Looks up a constrain tabled call.".

% :- trust pred lookup_attr_answer(+Root, +Attrs, -Space, -LPruneAns) ::
%       int * int * int * int + foreign_low(lookup_attr_answer_c)
% # "Looks up a constrain answer.".

:- trust pred reinstall_gen_space(+SF, +CallSpace) :: int * int + foreign_low(reinstall_gen_space_c)
   # "Looks up a constrain tabled call.".

:- trust pred consume_attr_answer(+AnsSpace, +AttrsVars) :: int * int + foreign_low(consume_attr_answer_c)
   # "Looks up a constrain tabled call.".

:- trust pred set_tabling_flag(-Flag,-Mode) :: atm * atm + foreign_low(set_tabling_flag_c).
:- trust pred current_tabling_flag(-Flag,+Mode) :: atm * atm + foreign_low(current_tabling_flag_c).

%% control statistics tabling
:- trust pred tabling_stats + foreign_low(tabling_stats_c).

%% control the answer strategy benchmark counters
%% :- extra_compiler_opts(['-DANS_COUNTER']).
%%:- trust pred print_counters + foreign_low(print_counters_c).
print_counters.

:- initialization(initial_tabling).

:- extra_compiler_opts(['-DTABLING_FLAT_LOAD']). % S8: one-pass direct-bind loader for flat plain-tuple answers (per-answer l_ans->flat_len); active + completed path
%% :- extra_compiler_opts(['-DTABLING_SUBSUMPTIVE']). % (unfinished, see check_term in tries.c)
%% :- extra_compiler_opts(['-DSWAPPING']).
%% :- extra_compiler_opts(['-DDEBUG_ALL -DSWAPPING']).
%% :- extra_compiler_opts(['-DDEBUG_ALL']). % (enable debug trace)
%% :- extra_compiler_opts(['-DDEBUG_EXEC']).
%% :- extra_compiler_opts(['-DTRACE_REG']).

% :- extra_compiler_opts(['-g']). % (include debugging information)

:- use_foreign_source(['chat_tabling.c', 'debug.c']).
