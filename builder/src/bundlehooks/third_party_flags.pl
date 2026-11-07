:- module(third_party_flags, [third_party_flags_clauses/3], [assertions, fsyntax]).

:- doc(title, "Configuration flags of foreign dependencies").

:- doc(module, "The template behind @tt{:- foreign_dep_flags(Opts)} in
   bundle hooks (see @tt{bundlehooks_tr}): the flag @tt{foreign_mode}
   of the bundle (how its foreign dependencies are obtained:
   @tt{system_then_fallback}, the system's copy if found, else our own
   build from the blocks @tt{foreign_dep(L) @{ ... @}};
   @tt{only_system}; or @tt{only_fallback}), as the member clauses of
   an element of its map @tt{flag}, and its hook @tt{can_enable/1}
   (the bundle can be enabled if the mode can be satisfied here; see
   @tt{third_party_config:foreign_dep_choice/2} and
   @tt{bundle_switch}).  @tt{Opts} may have @tt{name(Str)} (for the
   comment of the flag and the reasons).").

:- use_module(library(lists), [member/2, append/3]).
:- use_module(library(aggregates), [findall/3]).

% The clauses of the flag foreign_mode of Bundle for Opts, and of its
% hook can_enable/1
third_party_flags_clauses(Bundle, Opts, Clauses) :-
    findall(C, (flag_members(Opts, K, Ms), flag_clause(K, Ms, C)), Clauses0),
    append(Clauses0, [~can_enable_clause(Bundle, Opts)], Clauses).

% (hook) the bundle can be enabled if its mode can be satisfied
can_enable_clause(Bundle, Opts) :=
    (can_enable(R) :- foreign_dep_can_enable(Bundle, Name3rd, R)) :-
    name_3rd(Opts, Name3rd).

flag_clause(K, _, '$elem'(flag, K)).
flag_clause(K, Ms, ('\6\dot'('$elem'(flag, K), H) :- B)) :-
    member(M, Ms),
    ( M = (H :- B) -> true ; H = M, B = true ).

% Ms: the members of the flag K
flag_members(Opts, foreign_mode, [
    comment("How to get "||Name3rd),
    details(
      "system_then_fallback: the system's copy if found, else our own\n"||
      "build (from the blocks foreign_dep(L) { ... }); only_system: the\n"||
      "system's copy, or the bundle is disabled; only_fallback: our own\n"||
      "build, or the bundle is disabled."),
    valid_values([system_then_fallback, only_system, only_fallback]),
    rule_default(system_then_fallback),
    interactive([advanced])
]) :-
    name_3rd(Opts, Name3rd).

name_3rd(Opts, Name) :-
    ( member(name(Name), Opts) -> true ; Name = "the foreign dependencies" ).
