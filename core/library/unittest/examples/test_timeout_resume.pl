:- module(test_timeout_resume, [first/1, stubborn/0, after/1, twice/1], [assertions, nativeprops]).

:- doc(title, "Tests stopped by the driver").

:- doc(module, "Tests that overrun their timeout in a way that the
   runner cannot stop by itself, so that the unittest driver has to stop
   it and resume the run after them (used by
   @tt{unittest_runner.test.pl}).").

:- use_module(engine(runtime_control), [statistics/2]).

:- test first(X) => (X = 1).
first(1).

:- test stubborn + timeout(500) # "Should time out.".
stubborn :- catch(loop, _, true), stubborn. % (ignores the runner's own timeout)

loop :- loop.

:- test after(X) => (X = 1) # "Runs after the test that timed out.".
after(1).

:- test twice(X) + (try_sols(2), timeout(1000))
   # "Should time out on the second solution: the timeout covers all of them.".
twice(1) :- busy(600).
twice(2) :- busy(600).

busy(MSecs) :-
    statistics(walltime, [T0, _]),
    T is T0 + MSecs,
    busy_until(T).

busy_until(T) :-
    statistics(walltime, [Now, _]),
    ( Now >= T -> true ; busy_until(T) ).
