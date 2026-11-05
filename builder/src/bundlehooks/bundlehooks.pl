:- package(bundlehooks).

% Package for the definition of bundle hooks: a syntax layer over
% library(objtraits) (see bundlehooks_tr); the module implements the
% bundle for the traits of bundledef (defined in bundledef_traits)
:- use_package(fsyntax).
:- use_package(hiord).
:- use_package(assertions).
:- use_package(regtypes).
:- use_package(isomodes).
:- use_package(library(objtraits)).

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
% (the clauses of a hook are often written next to their helpers)
:- set_prolog_flag(discontiguous_warnings, off).

% The traits of bundle definitions
:- use_module(ciaobld(bundlehooks/bundledef_traits)).
:- use_module(ciaobld(bundlehooks/bundlehooks_rt)).

% Manifest.pl of the bundle, included here (before the hooks; see
% bundlehooks_tr)
:- '$bundle_manifest'.
