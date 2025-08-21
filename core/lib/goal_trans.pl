:- module(goal_trans, [], [datafacts]).

% TODO:[oc-merge] move to engine/, this is not a user library

:- use_module(engine(internals), [
    goal_trans/3,
    clause_translations/3,
    term_to_meta/2]).

:- export(add_goal_trans/3).
:- export(del_goal_trans/1). % (currently unused)
:- export(add_clause_trans/3).
:- export(del_clause_trans/1). % (currently unused)
:- include(library(compiler/add_goal_trans)).
