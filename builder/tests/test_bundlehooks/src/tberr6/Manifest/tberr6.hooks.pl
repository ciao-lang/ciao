:- module(_, [], [ciaobld(bundlehooks)]).
foreign_dep(a) { depends([nope]). }.
foreign_dep(b) { depends([c]). }.
foreign_dep(c) { depends([b]). }.
foreign_dep(d) { indirect. }.
foreign_dep(e) { package(x). }.
foreign_dep(f) { build_system(npm). }.
foreign_dep(g).package(x).
