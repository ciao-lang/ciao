:- module(test_xfail, [missing/1, done/1, plain/1], [assertions, nativeprops]).

:- doc(title, "Tests expected to fail").

:- doc(module, "Tests marked @tt{xfail}, one that fails as expected
   and one that passes, and an unmarked one (used by
   @tt{unittest_runner.test.pl}).").

:- test missing(X) => (X = 1) + (not_fails, xfail)
   # "Fails, as expected.".
missing(_) :- fail.

:- test done(X) => (X = 1) + xfail
   # "Passes: the mark is out of date.".
done(1).

:- test plain(X) => (X = 1).
plain(1).
