:- module(third_party_flags, [third_party_flags_clauses/3], [assertions, fsyntax]).

:- doc(title, "Configuration flags of a third-party library").

:- doc(module, "The template behind @tt{:- third_party_flags(Opts)} in
   bundle hooks (see @tt{bundlehooks_tr}): the flags @tt{preinstalled}
   (use the library installed in the system) and @tt{auto_install}
   (download and build the library) of the bundle, as the member
   clauses of the elements of its map @tt{flag}, and its hook
   @tt{can_enable/1} (the bundle can be enabled if the library is
   preinstalled and used, or built; see @tt{bundle_switch}).
   @tt{Opts} may have @tt{name(Str)} (for the comments of the flags)
   and @tt{allow_auto_install}. The rules call the predicates of
   @tt{bundlehooks_rt}.").

:- use_module(library(lists), [member/2, append/3]).
:- use_module(library(aggregates), [findall/3]).

% The clauses of the two flags of Bundle for Opts, and of its hook
% can_enable/1
third_party_flags_clauses(Bundle, Opts, Clauses) :-
    findall(C, (flag_members(Bundle, Opts, K, Ms), flag_clause(K, Ms, C)), Clauses0),
    append(Clauses0, [~can_enable_clause(Bundle, Opts)], Clauses).

% (hook) the bundle can be enabled if the library is preinstalled (and
% used), or built (auto_install)
can_enable_clause(Bundle, Opts) :=
    (can_enable(R) :- third_party_can_enable(Bundle, IsPreinstalled, Why, R)) :-
    preinstalled_call(Bundle, IsPreinstalled),
    name_3rd(Opts, Name3rd),
    ( member(allow_auto_install, Opts) ->
        atom_codes(Bundle, BundleCs),
        Hint = " (or --"||(~append(BundleCs, ":preinstalled=no to auto-install it)"))
    ; Hint = ""
    ),
    Why = ~append(Name3rd, ~append(" not found in the system", Hint)).

flag_clause(K, _, '$elem'(flag, K)).
flag_clause(K, Ms, ('\6\dot'('$elem'(flag, K), H) :- B)) :-
    member(M, Ms),
    ( M = (H :- B) -> true ; H = M, B = true ).

% Ms: the members of the flag K
flag_members(Bundle, Opts, preinstalled, [
    comment("Use system-preinstalled "||Name3rd),
    valid_values([yes, no]),
    (rule_default(V) :- default_preinstalled(IsPreinstalled, AllowAutoInstall, V)),
    interactive([advanced])
]) :-
    preinstalled_call(Bundle, IsPreinstalled),
    name_3rd(Opts, Name3rd),
    yes_if(allow_auto_install, Opts, AllowAutoInstall).
% (not configurable)
flag_members(_Bundle, Opts, auto_install, [
    comment("Auto-install "||Name3rd),
    valid_values(ValidValues)|Ms
]) :-
    name_3rd(Opts, Name3rd),
    Rule = (rule_default(V) :-
        flag(preinstalled(UsePreinstalled)),
        need_auto_install(yes, UsePreinstalled, V)),
    ( member(allow_auto_install, Opts) ->
        ValidValues = [yes, no],
        Ms = [Rule]
    ; ValidValues = [no],
      Ms = [default_value_comment(yes, "Auto-installation is not available for "||Name3rd), Rule]
    ).

name_3rd(Opts, Name) :-
    ( member(name(Name), Opts) -> true ; Name = "third-party code" ).

yes_if(Opt, Opts, YesNo) :-
    ( member(Opt, Opts) -> YesNo = yes ; YesNo = no ).

% The call (Bundle as bundledef_config).third_party_preinstalled, for the
% rules of the flags (a direct call, by the call translation of objtraits)
preinstalled_call(Bundle, '\6\dot'(as(Bundle, bundledef_config), third_party_preinstalled)).
