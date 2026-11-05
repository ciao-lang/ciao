:- module(bundledef_traits, [], [assertions, objtraits]).

:- doc(title, "The traits of bundle definitions").

:- doc(module, "The home of the traits of bundle definitions (see
   @tt{bundlehooks_defs.pl}): their dispatch predicates and the tables
   for @lib{objtraits_rt} are compiled here, once.").

:- trait_tables.
:- include(ciaobld(bundlehooks/bundlehooks_defs)).
