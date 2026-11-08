:- module(foreign_dep_flags, [foreign_dep_flag_clauses/2], [assertions, fsyntax]).

:- doc(title, "Configuration flags of foreign dependencies").

:- doc(module, "The template behind each block @tt{foreign_dep(L) @{
   ... @}} in bundle hooks (see @tt{bundlehooks_tr}): the flag
   @tt{L.origin} of the bundle, how @tt{L} is obtained
   (@tt{system_then_own}, the system's copy if found, else our own
   build from the block; @tt{only_system}; or @tt{only_own}; by default
   the flag @tt{builder:foreign_origin}), as the member clauses of an
   element of its map @tt{flag}.  See
   @tt{foreign_config:foreign_dep_choice/2}.  Only a block with both a
   detection of the system's copy and a source has the flag (see
   @tt{bundlehooks_tr}); the others have a fixed choice (see
   @tt{foreign_config:foreign_dep_mode/3}).").

% TODO: the flag of an item (--B.L:origin) when foreign dependencies
%   are items of the bundle; L.origin is a flag of the bundle whose
%   name has a dot (no user-written flag can have it, see
%   bundlehooks_tr:valid_bundle_flag_name/1)

:- use_module(library(lists), [member/2]).
:- use_module(library(aggregates), [findall/3]).

:- export(origin_flag/2).
% F: the flag of the foreign dependency L of a bundle (L.origin)
origin_flag(L, F) :- atom_concat(L, '.origin', F).

% The clauses of the flag L.origin
foreign_dep_flag_clauses(L, Clauses) :-
    origin_flag(L, K),
    findall(C, flag_clause(K, ~flag_members(L), C), Clauses).

flag_clause(K, _, '$elem'(flag, K)).
flag_clause(K, Ms, ('\6\dot'('$elem'(flag, K), H) :- B)) :-
    member(M, Ms),
    ( M = (H :- B) -> true ; H = M, B = true ).

% Ms: the members of the flag of L
flag_members(L) := [
    comment("How to get "||LCs),
    details(
      "system_then_own: the system's copy if found, else our own\n"||
      "build (from the source that the bundle names); only_system:\n"||
      "the system's copy, or the bundle is disabled; only_own: our\n"||
      "own build, or the bundle is disabled."),
    valid_values([system_then_own, only_system, only_own]),
    (rule_default(V) :- flag(builder:foreign_origin(V))),
    interactive([advanced])
] :-
    atom_codes(L, LCs).
