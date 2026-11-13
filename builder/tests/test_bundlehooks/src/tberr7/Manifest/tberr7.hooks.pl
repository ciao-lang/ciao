:- module(_, [], [ciaobld(bundlehooks)]).
a {
    flag(x) { comment("X"). }.
    b {
        foreign_dep(y) { cmd(y). }.
    }.
}.
