:- module(_, [], [ciaobld(bundlehooks)]).
:- bundle_flag(f, [
    comment("F")
]).
:- def_third_party(libx, [
    version('1.0')
]).
