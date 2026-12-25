:- use_package([]).

:- use_module(library(toplevel)).

:- if(defined(optim_comp)).
% TODO: enable the rest when possible
:- use_module(compiler(dynload), [unload/1]).
:- else.
:- use_module(library(compiler), 
    [make_po/1, unload/1,
     set_debug_mode/1, set_nodebug_mode/1]).
:- endif.

:- if(defined(optim_comp)).
:- use_module(engine(rt_exp), [multifile/1]).
:- else.
:- use_module(library(compiler/c_itf), [multifile/1]).
:- endif.

:- use_module(library(dynamic/dynamic_rt), [assertz/1]). % needed by use_package

:- use_module(library(debugger), 
    [trace/0, notrace/0, debug/0, nodebug/0, spy/1, nospy/1,
    nospyall/0, debugging/0, leash/1, maxdepth/1, 
    breakpt/6,nobreakpt/6,nobreakall/0,list_breakpt/0, 
    call_in_module/2]).
:- use_module(library(operators), [op/3]).

:- use_module(engine(hiord_rt), [call/1, this_module/1]).
:- if(defined(optim_comp)).
:- use_module(engine(rt_exp), [rt_pgcall/2, rt_modexp/4, rt_exp/6]). % TODO: put a $ in the name
:- endif.

'$shell_module'(ThisModule) :- this_module(ThisModule).

% phrase/2,3 call the translated body of a grammar rule with this hook
% in the caller's module; the dcg_phrase package defines it for each
% module that uses it, which is not the case of the toplevel queries
% (they run in this module)
:- multifile('\6\call_in_module'/2).
'\6\call_in_module'(M, G) :- '$shell_module'(M), !, call(G).

% (for convenience: the goals at the start of a query that change the
% data of the module expansion run first, see "Shell interaction" in
% toplevel_doc.pl)
'$shell_call'(Q0) :-
    '$shell_query_trans'(Q0, Q, QCont), !,
    call(Q), !, % (once, as a directive)
    '$shell_call'(QCont).
'$shell_call'(Q) :-
    '$shell_call_'(Q).

:- multifile '$changes_mexpand_data'/1.

% Q0 is Q followed by the query QCont (the toplevel calls queries
% wrapped in srcdbg_spy/7 for the source debugger)
'$shell_query_trans'(srcdbg_spy(G, Pred, Src, L0, L1, D, Number), Q, QCont) :- !,
    nonvar(G), G = (Q, G2), nonvar(Q), '$changes_mexpand_data'(Q),
    QCont = srcdbg_spy(G2, Pred, Src, L0, L1, D, Number).
'$shell_query_trans'(G, Q, QCont) :-
    nonvar(G), G = (Q, QCont), nonvar(Q), '$changes_mexpand_data'(Q).

:- if(defined(optim_comp)).
:- use_module(engine(debugger_support), ['$start_trace'/0, '$stop_trace'/0]).
% TODO: merge xsyntax support (see "support for 'after_mexp' toplevel clause translations")
:- '$pragma'(allow_runtime_expansions).
'$shell_call_'(X) :- '$start_trace', call(X), '$stop_trace'.
:- else.
:- if(defined(no_toplevel_clause_translation)).
'$shell_call_'(X) :- call(X).
:- else.
% support for 'after_mexp' toplevel clause translations
:- use_module(engine(hiord_rt), ['$meta_exp'/3]).
% TODO: allow more advanced query compilation; relate with wellformed body check
% TODO: should 'goal' expansion do '\6\query' too?
'$shell_call_'(srcdbg_spy(Goal, Pred, Src, L0, L1, D, Number)) :- !,
    '$meta_exp'('\6\query', Goal, Goal2),
    call(srcdbg_spy(Goal2, Pred, Src, L0, L1, D, Number)).
'$shell_call_'(Goal) :-
    '$meta_exp'('\6\query', Goal, Goal2),
    call(Goal2).

:- endif.
:- endif.

aborting :- '$shell_abort'.
