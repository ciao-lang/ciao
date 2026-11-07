:- module(_, [], [ciaobld(bundlehooks)]).
foreign_dep(a) { depends([nope]). }.
foreign_dep(b) { depends([c]). }.
foreign_dep(c) { depends([b]). }.
foreign_dep(d) { indirect. }.
