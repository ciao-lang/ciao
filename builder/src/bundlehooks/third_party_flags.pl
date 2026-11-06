:- module(third_party_flags, [third_party_flags_clauses/3], [assertions]).

:- doc(title, "Configuration flags of a third-party library").

:- doc(module, "The template behind @tt{:- third_party_flags(Opts)} in
   bundle hooks (see @tt{bundlehooks_tr}): the flags @tt{preinstalled}
   (use the library installed in the system), @tt{enabled} (the
   bindings) and @tt{auto_install} (download and build the library) of
   the bundle, as the member clauses of the elements of its map
   @tt{flag}. @tt{Opts} may have @tt{name(Str)} and
   @tt{bindings_name(Str)} (for the comments of the flags),
   @tt{allow_auto_install} and @tt{allow_dummy} (bindings that work
   without the library). The rules call the predicates of
   @tt{bundlehooks_rt}.").

:- use_module(library(lists), [member/2]).
:- use_module(library(aggregates), [findall/3]).

% The clauses of the three flags of Bundle for Opts
third_party_flags_clauses(Bundle, Opts, Clauses) :-
    findall(C, (flag_members(Bundle, Opts, K, Ms), flag_clause(K, Ms, C)), Clauses).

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
% (NOTE: setting it to yes overrides all checks)
flag_members(Bundle, Opts, enabled, [
    comment("Enable "||NameBindings),
    valid_values(ValidValues),
    default_value_comment(no, DetailsNo),
    (rule_default(V) :-
        flag(preinstalled(UsePreinstalled)),
        default_enabled(IsPreinstalled, UsePreinstalled, V)),
    interactive([advanced])
]) :-
    preinstalled_call(Bundle, IsPreinstalled),
    bindings_name(Opts, NameBindings),
    ( member(allow_dummy, Opts) ->
        ValidValues = [yes, no],
        DetailsNo = "Using dummy version for "||NameBindings
    ; ValidValues = [yes],
      DetailsNo = "Third-party code is missing for "||NameBindings
    ).
% (not configurable)
flag_members(_Bundle, Opts, auto_install, [
    comment("Auto-install "||Name3rd),
    valid_values(ValidValues)|Ms
]) :-
    name_3rd(Opts, Name3rd),
    Rule = (rule_default(V) :-
        flag(enabled(Enabled)),
        flag(preinstalled(UsePreinstalled)),
        need_auto_install(Enabled, UsePreinstalled, V)),
    ( member(allow_auto_install, Opts) ->
        ValidValues = [yes, no],
        Ms = [Rule]
    ; ValidValues = [no],
      Ms = [default_value_comment(yes, "Auto-installation is not available for "||Name3rd), Rule]
    ).

name_3rd(Opts, Name) :-
    ( member(name(Name), Opts) -> true ; Name = "third-party code" ).

bindings_name(Opts, Name) :-
    ( member(bindings_name(Name), Opts) -> true ; Name = "bindings" ).

yes_if(Opt, Opts, YesNo) :-
    ( member(Opt, Opts) -> YesNo = yes ; YesNo = no ).

% The call (Bundle as bundledef_config).third_party_preinstalled, for the
% rules of the flags (a direct call, by the call translation of objtraits)
preinstalled_call(Bundle, '\6\dot'(as(Bundle, bundledef_config), third_party_preinstalled)).
