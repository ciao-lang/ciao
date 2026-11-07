:- module(_, [], [fsyntax]).

:- use_module(library(lists), [append/3]).
:- use_module(ciaobld(third_party_config), [foreign_dep_choice/2]).

:- use_module(ciaobld(bundle_configure), [config_flag_lit/1]).

:- export(flag/1).
% flag(F(V)) in the rules of a bundle flag: the flag F (of the same
% bundle, unless qualified as B:F(V)) has value V, configured first if
% needed (see bundle_configure:config_flag_lit/1)
flag(Flag) :-
    config_flag_lit(Flag).

:- export(foreign_dep_can_enable/3).
% R: whether Bundle (with :- foreign_dep_flags) can be enabled: its
% flag foreign_mode can be satisfied here (see
% third_party_config:foreign_dep_choice/2), else no(Why), with Name its
% foreign dependencies (for the reason)
foreign_dep_can_enable(Bundle, Name, R) :-
    foreign_dep_choice(Bundle, Choice),
    ( Choice = none(Why0) -> R = no(~append(Name, ~append(": ", Why0)))
    ; R = yes
    ).
