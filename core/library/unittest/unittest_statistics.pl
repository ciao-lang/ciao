:- module(unittest_statistics,
        [
            get_statistical_summary/2,
            print_statistical_summary/1,
            statistical_summary/1,
            test_in_xfail/1,
            test_outcome/3
        ],
        [assertions]).

:- use_module(engine(messages_basic), [display_list/1]).
:- use_module(engine(messages_basic), [message/2]).
:- use_module(library(lists),  [length/2]).
:- use_module(library(llists), [flatten/2]).
:- use_module(library(format), [sformat/3]).

:- doc(title,  "Testing statistics").
:- doc(author, "Alvaro Sevilla San Mateo").
:- doc(author, "Jos@'{e} Luis Bueno").

:- doc(stability,beta).

:- doc(module, "This module implements predicates for generating
       statistical summaries for the testing processes.").

:- pred statistical_summary(IdxTestSummaries) : list
# "Makes the statistic summary with the results of the
   tests. @var{IdxTestSummaries} contains a list of terms with the
   results of the tests.".
% (see unittest_summaries for documentation)

statistical_summary(IdxTestSummaries0) :-
    flatten(IdxTestSummaries0, IdxTestSummaries),
    get_statistical_summary(IdxTestSummaries, Stats),
    Stats = stats(NTotal,_,_,_,_,_,_,_,_),
    NTotal > 0, !,
    print_statistical_summary(Stats).
statistical_summary(_). % reached if NTotal=0. Print something?

% ---------------------------------------------------------------------------

:- pred get_statistical_summary(IdxTestSummaries, Stats)
%% Stats = stats(NTotal, NSuccess, NFail, NFailPre, NAborted, NTimeout, NRTCErrors, NXFail, NXPass)

# "Narrow the information of the tests and generate the statistical
   information structure needed to perform the statistical summary.
   @var{IdxTestSummaries} contains a list of terms with the results of
   tests. A test marked @tt{xfail} counts in @var{NXFail} or in
   @var{NXPass} instead (see @pred{xfail/1}).".

% TODO: define type stats/9, all ints

get_statistical_summary(IdxTestSummaries0, Stats) :-
    flatten(IdxTestSummaries0, IdxTestSummaries),
    statistical_filter(IdxTestSummaries, stats(0,0,0,0,0,0,0,0,0), Stats).

statistical_filter([], Stats0, Stats) :-
    update_total(Stats0, Stats).
statistical_filter([TestIn-TestSummary|TSs], Stats0, Stats) :-
    inc_stat(total,Stats0,Stats1),
    test_outcome(TestIn, TestSummary, Outcome),
    update_outcome(Outcome, Stats1, Stats2),
    statistical_filter(TSs, Stats2, Stats).

update_total(stats(_NTotal, NSuccess,NFail,NFailPre,NAborted,NTimeout,NRTCErrors,NXFail,NXPass),
             stats(NTotal, NSuccess,NFail,NFailPre,NAborted,NTimeout,NRTCErrors,NXFail,NXPass)) :-
    NTotal is NSuccess+NFail+NFailPre+NAborted+NTimeout+NXFail+NXPass.

:- pred test_outcome(TestIn, TestResults, Outcome) # "@var{Outcome}
   is how a test with the results @var{TestResults} counts in the
   summary: @tt{success}, @tt{failed(N)} (with @var{N} runtime-check
   errors), @tt{fail_pre}, @tt{aborted}, @tt{timeout}, or, for a test
   marked @tt{xfail}, @tt{xfailed} or @tt{xpassed}.".

test_outcome(TestIn, TestResults, Outcome) :-
    summary_outcome(TestResults, Outcome0),
    ( test_in_xfail(TestIn) -> xfail_outcome(Outcome0, Outcome)
    ; Outcome = Outcome0
    ).

:- pred test_in_xfail(TestIn) # "The test @var{TestIn} is marked
   @tt{xfail} (see @pred{xfail/1}).".

test_in_xfail(TestIn) :-
    TestIn = test_in(_Module, _F, _A, _Dict, _Comment, _Source, _LB, _LE, Options),
    member(xfail(_), Options), !.

% NOTE: The order here is important. Statistics aggregate information
%   for each test, not for each test result.
summary_outcome(Summ, aborted) :- contains_status(aborted, Summ), !.
summary_outcome(Summ, fail_pre) :- contains_status(fail(precondition), Summ), !.
summary_outcome(Summ, aborted) :- contains_status(exception(precondition,_), Summ), !. % or fail_pre?
summary_outcome(Summ, aborted) :- contains_status(exception(postcondition,_), Summ), !.
summary_outcome(Summ, timeout) :- contains_status(timeout, Summ), !.
% At least one runtime-check error occurred during testing
summary_outcome(Summ, failed(N)) :- count_rtc_errors(Summ,N), N > 0, !.
% setup/cleanup
summary_outcome(Summ, aborted) :- contains_status(exception(setup,_), Summ), !.
summary_outcome(Summ, aborted) :- contains_status(fail(setup), Summ), !.
summary_outcome(Summ, aborted) :- contains_status(exception(cleanup,_), Summ), !.
summary_outcome(Summ, aborted) :- contains_status(fail(cleanup), Summ), !.
% Anything else is a success
summary_outcome(_, success).

% (a test marked xfail: its runtime-check errors are expected, so they
% are not counted; a test with no case to run keeps its outcome)
xfail_outcome(success, xpassed) :- !.
xfail_outcome(fail_pre, fail_pre) :- !.
xfail_outcome(_, xfailed).

update_outcome(failed(N), Stats0, Stats) :- !,
    inc_stat(failed,Stats0,Stats1),
    inc_stat_n(rtchecks,Stats1,N,Stats).
update_outcome(Outcome, Stats0, Stats) :-
    inc_stat(Outcome,Stats0,Stats).

contains_status(Status, Summ) :-
    member(t_res(_, _, _, Status,_,_), Summ), !.

count_rtc_errors(Summ,N) :-
    count_rtc_errors_(Summ,0,N).

count_rtc_errors_([],N,N).
count_rtc_errors_([t_res(_, RTCErrors, _, _, _, _)|Summ],Acc0,N) :-
    length(RTCErrors,K),
    Acc is Acc0 + K,
    count_rtc_errors_(Summ,Acc,N).

inc_stat(Stat, Stats0, NewStats) :-
    inc_stat_n(Stat, Stats0, 1, NewStats).


inc_stat_n(Stat, Stats0, N, Stats) :-
    stat_arg(Stat, I),
    Stats0 =.. [stats|Ns0],
    inc_nth(I, Ns0, N, Ns),
    Stats =.. [stats|Ns].

stat_arg(total, 1).
stat_arg(success, 2).
stat_arg(failed, 3).
stat_arg(fail_pre, 4).
stat_arg(aborted, 5).
stat_arg(timeout, 6).
stat_arg(rtchecks, 7).
stat_arg(xfailed, 8).
stat_arg(xpassed, 9).

inc_nth(1, [X0|Xs], N, [X|Xs]) :- !, X is X0+N.
inc_nth(I, [X|Xs0], N, [X|Xs]) :- I1 is I-1, inc_nth(I1, Xs0, N, Xs).

% ----------------------------------------------------------------------------------------

:- pred print_statistical_summary(Stats) # "Prints the statistical
summary of the test, previously computed and given as input
@var{Stats}. ".

print_statistical_summary(Stats) :-
    Stats = stats(NTotal, NSuccess,NFail,NFailPre,NAborted,NTimeout,NRTCErrors,NXFail,NXPass),
    ( NXFail+NXPass =:= 0 -> SX = ""
    ; sformat(SX, "XFailed: ~w (~2f\%) XPassed: ~w (~2f\%) ",
          [NXFail, 100*NXFail/NTotal, NXPass, 100*NXPass/NTotal])
    ),
    sformat(S, "Passed: ~w (~2f\%) Failed: ~w (~2f\%) " ||
        "Precond Failed: ~w (~2f\%) Aborted: ~w (~2f\%) " ||
        "Timeouts: ~w (~2f\%) ~s" ||
        "Total: ~w Run-Time Errors: ~w~n}",
        [
            NSuccess, 100*NSuccess/NTotal,
            NFail, 100*NFail/NTotal,
            NFailPre, 100*NFailPre/NTotal,
            NAborted, 100*NAborted/NTotal,
            NTimeout, 100*NTimeout/NTotal,
            SX,
            NTotal,
            NRTCErrors
        ]),
    message(note, ['{Total:\n',$$(S)]).
print_statistical_summary(_). % reached if NTotal=0. Print something?

% -------------------------------------------------------------------------

% TODO: IC: I have kept the original stats, but we should redesign
% which ones to output (e.g., precondition_failed probably is not that
% relevant, and should not even occur, better to just warn when it
% happens).
%
% MH: Actually, it indeed is something that the user does
% not intend but if we do not detect it and report it it is hard to
% spot these errors: they show up as tests that succeed even if they
% have not even run.
