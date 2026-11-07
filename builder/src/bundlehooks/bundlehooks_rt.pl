:- module(_, [], [fsyntax]).

:- use_module(ciaobld(bundle_configure), [config_flag_lit/1]).

:- export(flag/1).
% flag(F(V)) in the rules of a bundle flag: the flag F (of the same
% bundle, unless qualified as B:F(V)) has value V, configured first if
% needed (see bundle_configure:config_flag_lit/1)
flag(Flag) :-
    config_flag_lit(Flag).
