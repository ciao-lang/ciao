:- module(_, [], [assertions, nativeprops]).

:- doc(title, "Tests for unittest_runner.pl").

:- doc(module, "The driver runs the tests in a runner apart (a
   separate process, a child engine in WebAssembly), stops it when a
   test overruns its timeout, and resumes the run after that test.").

:- use_module(library(unittest), [run_tests_in_module/3]).
:- use_module(library(lists), [member/2]).
:- use_module(library(aggregates), [findall/3]).

:- export(timeout_results/1).
:- test timeout_results(Rs)
   => (Rs = [first-[true], stubborn-[timeout], after-[true], twice-[true, timeout]])
   # "Timeouts that only the driver can enforce, of a whole test and
     of its second solution.".

timeout_results(Rs) :-
    run_tests_in_module(library(unittest/examples/test_timeout_resume), [], Summaries),
    findall(F-Results,
            ( member(test_in(_, F, _, _, _, _, _, _)-TRes, Summaries),
              findall(R, member(t_res(_, _, _, R, _, _), TRes), Results)
            ),
            Rs).
