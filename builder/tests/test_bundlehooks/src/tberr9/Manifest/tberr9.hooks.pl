:- module(_, [], [ciaobld(bundlehooks)]).
flag(dup) { comment("A flag"). valid_values([yes, no]). }.
dup { optional. comment("An item with the name of a flag"). }.
nocomment { optional. }.
twice { optional. optional('twice'). comment("Twice"). }.
bad__name { optional. comment("X"). }.
plain {}.
plain.item_dep(dup).
c1 {}.
c1.item_dep(c2).
c2 {}.
c2.item_dep(c1, []).
'Opt' { optional. comment("X"). }.
