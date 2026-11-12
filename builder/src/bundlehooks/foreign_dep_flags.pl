:- module(foreign_dep_flags, [foreign_dep_flag_clauses/4], [assertions, fsyntax]).

:- doc(title, "Configuration flags of foreign dependencies").

:- doc(module, "The templates behind each block @tt{foreign_dep(L) @{
   ... @}} in bundle hooks (see @tt{bundlehooks_tr}), as the member
   clauses of an element of the map @tt{flag} of the bundle:

   @begin{itemize}
   @item @tt{L.origin}: how @tt{L} is obtained (@tt{system_then_own},
     the system's copy if found, else our own build from the block;
     @tt{only_system}; or @tt{only_own}; by default the flag
     @tt{builder:foreign_origin}).  See
     @tt{foreign_config:foreign_dep_choice/2}.  Only a block with both
     a detection of the system's copy and a source has it; the others
     have a fixed choice (see @tt{foreign_config:foreign_dep_mode/3}).
   @item @tt{L.path}: the system's tool of a block with
     @tt{config_tool(Tool)} or @tt{cmd(Tool)} (by default @tt{Tool}
     found by @pred{find_executable/2}, else @tt{''}, not found).  See
     @tt{foreign_config:foreign_dep_path/2}.
   @end{itemize}").

% TODO: the flag of an item (--B.L:origin) when foreign dependencies
%   are items of the bundle; L.origin is a flag of the bundle whose
%   name has a dot (no user-written flag can have it, see
%   bundlehooks_tr:valid_bundle_flag_name/1)

:- use_module(library(lists), [member/2]).
:- use_module(library(aggregates), [findall/3]).

:- export(dep_flag/3).
% F: the flag Kind (origin or path) of the foreign dependency L of a
% bundle (L.origin or L.path)
dep_flag(Kind, L, F) :- atom_concat(L, '.', L0), atom_concat(L0, Kind, F).

% The clauses of the flag Kind (origin or path) of L
foreign_dep_flag_clauses(Kind, Bundle, L, Clauses) :-
    dep_flag(Kind, L, K),
    findall(C, flag_clause(K, ~flag_members(Kind, Bundle, L), C), Clauses).

flag_clause(K, _, '$elem'(flag, K)).
flag_clause(K, Ms, ('\6\dot'('$elem'(flag, K), H) :- B)) :-
    member(M, Ms),
    ( M = (H :- B) -> true ; H = M, B = true ).

% Ms: the members of the flag Kind of Bundle:L
flag_members(origin, _, L) := [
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
flag_members(path, Bundle, L) := [
    comment("The system's tool of "||LCs),
    details(
      "The path of the system's tool of this foreign dependency (by\n"||
      "default, the one that the bundle names, found in the PATH),\n"||
      "or a name looked up in the PATH; empty if not found."),
    (rule_default(V) :- foreign_dep_search(Bundle:L, V)),
    interactive([advanced])
] :-
    atom_codes(L, LCs).
