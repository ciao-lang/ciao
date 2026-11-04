:- package(bundlehooks).

% Package for the definition of bundle hooks
:- use_package(fsyntax).
:- use_package(hiord).
:- use_package(assertions).
:- use_package(regtypes).
:- use_package(isomodes).

:- load_compilation_module(ciaobld(bundlehooks/bundlehooks_tr)).
% Infix dot for item paths (e.g., engine.build_bin),
% as in Manifest.pl
:- op(40, yfx, [(.)]).
:- set_prolog_flag(read_infix_dot, on).
% Blocks of clauses (e.g., nested(engine) { ... })
:- set_prolog_flag(read_curly_blocks, on).
:- set_prolog_flag(read_postfix_blocks, on).
:- op(50, yf, ({})).
:- add_sentence_trans(bundlehooks_tr:defdep/3, 320).
% Calls on members (e.g., (ciao_gsl as bundledef).foreign_config_tool(gsl,
% Tool) in a body), as library(traits)
:- op(800, xfx, [(as)]).
:- add_goal_trans(bundlehooks_tr:defgoal/3, 8110).

% Hooks for bundle description
:- include(ciaobld(bundlehooks/bundlehooks_defs)).

:- use_module(ciaobld(bundlehooks/bundlehooks_rt)).
% (the target of calls on members)
:- use_module(library(objtraits/objtraits_rt), [obj_invoke/3]).

% Manifest.pl of the bundle, included here (before the hooks; see
% bundlehooks_tr)
:- '$bundle_manifest'.
