:- package(tabling).

:- new_declaration(table/1).

% :- new_declaration(const_table_module/1).

:- new_declaration(active_tclp/0).
:- new_declaration(table_aggregate/1).
:- new_declaration(table_subsumption/0).

:- op(1150, fx, [ table, table_aggregate, table_subsumption ]).
:- op(700, xfx, as).    % :- table p/n as Attr, read as tablingcc reads it
 %% :- op(1150, fx, [ const_table_module ]).

% The engine is built with at most one tabling approach, core:tabled_execution,
% and this package is that approach's: freezing (this library, the default) or
% copying (library(tablingcc), in bndls/evalcc).  The build writes the choice as
% a compilation fact, as it does for the engine's own declarations
% (ciaoengine_common.pl); a distribution has no copying engine and cannot select
% it, so there the second branch is never taken.
:- include(engine(ciaoengine_config_auto)).

:- if(defined(has_copying_tabling)).
:- use_package(tablingcc).

:- if(defined('SHELL')).
:- else.
:- reexport(library(tablingcc/tablingcc_rt),
        [
            tabling_stats/0,         % these four fail with the reason:
            set_tabling_flag/2,      % they are the freezing engine's
            current_tabling_flag/2,
            abolish_all_tables/0,
            abolish_table/1,
            abolish_table_pred/1,
            abolish_module_tables/1
        ]).
:- endif.

:- else.
:- if(defined('SHELL')).
:- else.
:- load_compilation_module(library(tabling/tabling_tr)).
:- add_sentence_trans(tabling_tr:do_term_expansion/3, 750). % TODO: Probably not right priority
:- endif.

:- use_module(library(tabling/tabling_rt)).

:- if(defined('SHELL')).
:- else.
:- reexport(library(tabling/tabling_rt),
        [
            tabling_stats/0,
            set_tabling_flag/2,      % debug:    set_tabling_flag_c
            current_tabling_flag/2,  % debug:    current_tabling_flag_c
            abolish_all_tables/0,
            abolish_table/1,         % per-table abolish
            abolish_table_pred/1,
            abolish_module_tables/1
        ]).
:- endif.
:- endif.


