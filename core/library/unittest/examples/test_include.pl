:- module(test_include, [a/1], [assertions, nativeprops]).
:- include(.(test_include_)).
:- test a(X) => (X = 1) # "At the same lines as the test of b/1.".
a(1).

:- doc(title, "Tests at the same lines of an included file").

:- doc(module, "The test of @pred{a/1} and that of @pred{b/1}, in the
   included file, are at the same lines (used by
   @tt{unittest_runner.test.pl}).").
