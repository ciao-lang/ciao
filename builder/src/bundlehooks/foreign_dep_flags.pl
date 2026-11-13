:- module(foreign_dep_flags, [dep_flag/3, fdep_flag_datum/3], [assertions, ciaobld(bundledef_calls)]).

:- doc(title, "Configuration flags of foreign dependencies").

:- doc(module, "The flags derived from each block @tt{foreign_dep(L) @{
   ... @}} of a bundle (see @tt{bundle_configure:bundle_flag_datum/3}),
   flags of the bundle whose datum is @tt{fdep_flag(Kind, Bundle, L)},
   implemented here for @tt{bundle_flag}:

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
   @end{itemize}

   The name has a dot, so no flag of the hooks can have it (see
   @tt{bundle_check}).").

% TODO: the flag of an item (--B.L:origin) when foreign dependencies
%   are items of the bundle

:- use_module(library(lists), [member/2, append/3]).
:- use_module(library(objtraits/objtraits_rt), [obj_defines/3]).
:- use_module(ciaobld(bundlehooks/bundlehooks_rt), [flag/1]).
:- use_module(ciaobld(foreign_config), [foreign_dep_search/2]).

:- pred dep_flag(Kind, L, F) # "@var{F}: the name of the flag @var{Kind}
   (@tt{origin} or @tt{path}) of the foreign dependency @var{L}
   (@tt{L.origin} or @tt{L.path}).".

dep_flag(Kind, L, F) :-
    atom_concat(L, '.', L0),
    atom_concat(L0, Kind, F).

:- pred fdep_flag_datum(Bundle, Name, Datum) # "@var{Datum}: the flag
   @var{Name} of @var{Bundle} derived from one of its blocks
   @tt{foreign_dep(L)} (in the order of the blocks, origin before
   path).".

fdep_flag_datum(Bundle, Name, fdep_flag(Kind, Bundle, L)) :-
    (Bundle as bundledef_config).foreign_dep(L, D),
    dep_flag_kind(Kind, D),
    dep_flag(Kind, L, Name).

% The flags of a block D (by the members it defines, not their
% values): origin if it has a choice (a detection and a source; else
% fixed, see foreign_config:foreign_dep_mode/3), and path if it names a
% tool of the system (config_tool/1 or cmd/1)
dep_flag_kind(origin, D) :-
    defines_one(D, [config_tool(_), pkg_config(_), cmd(_)]),
    defines_one(D, [source_url(_), source_url(_, _), package(_)]).
dep_flag_kind(path, D) :-
    defines_one(D, [config_tool(_), cmd(_)]).

defines_one(D, Ms) :-
    member(M, Ms), obj_defines(D, foreign_dep, M), !.

% ---------------------------------------------------------------------------
% The flags, as objects

:- impl(bundle_flag, fdep_flag/3).

(fdep_flag(origin, _, L) as bundle_flag).comment(C) :-
    atom_codes(L, LCs), append("How to get ", LCs, C).
(fdep_flag(origin, _, _) as bundle_flag).details(
      "system_then_own: the system's copy if found, else our own\n"||
      "build (from the source that the bundle names); only_system:\n"||
      "the system's copy, or the bundle is disabled; only_own: our\n"||
      "own build, or the bundle is disabled.").
(fdep_flag(origin, _, _) as bundle_flag).valid_values([system_then_own, only_system, only_own]).
(fdep_flag(origin, _, _) as bundle_flag).rule_default(V) :-
    flag(builder:foreign_origin(V)).
(fdep_flag(path, _, L) as bundle_flag).comment(C) :-
    atom_codes(L, LCs), append("The system's tool of ", LCs, C).
(fdep_flag(path, _, _) as bundle_flag).details(
      "The path of the system's tool of this foreign dependency (by\n"||
      "default, the one that the bundle names, found in the PATH),\n"||
      "or a name looked up in the PATH; empty if not found.").
(fdep_flag(path, B, L) as bundle_flag).rule_default(V) :-
    foreign_dep_search(B:L, V).
(fdep_flag(_, _, _) as bundle_flag).interactive([advanced]).
