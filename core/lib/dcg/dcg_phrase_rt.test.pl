:- module(_, [], [assertions, nativeprops, dcg, 'dcg/dcg_phrase']).

:- doc(title, "Tests for dcg_phrase_rt.pl").

:- doc(module, "The toplevel cases run the query in @tt{ciaosh} as a
   separate process.").

:- use_module(library(process), [process_call/3]).
:- use_module(library(lists), [append/3, select/3]).
:- use_module(ciaobld(config_common), [cmd_path/4]).

:- export(nonterminal/0).
:- test nonterminal + not_fails # "phrase/3 of a nonterminal".
nonterminal :-
    phrase(mystring, Xs, []),
    Xs = "Hello".

mystring --> "Hello".

:- export(called/0).
:- test called + not_fails # "phrase/3 called through call/1".
called :-
    X = phrase(mystring, Xs, []),
    call(X),
    Xs = "Hello".

:- export(nonterminal_arg/0).
:- test nonterminal_arg + not_fails
   # "phrase/3 of a nonterminal whose body is its argument".
nonterminal_arg :-
    phrase(myphrase(mystring), Xs, []),
    Xs = "Hello".

% (there is no meta_predicate declaration for DCG bodies)
myphrase(X) --> X.

:- export(with_select/0).
:- test with_select + not_fails
   # "phrase/3 of a body with select/3 as a nonterminal and a cut".
with_select :-
    repeated2([1,2,3,4,4,5]),
    \+ repeated2([1,2,3,4,5]).

% Xs has two equal elements
repeated2(Xs) :-
    phrase((select(X),select(X),!), Xs, _).

% (GitHub #111)
:- export(noncallable/0).
:- test noncallable
   + exception(error(type_error(callable, 1), _))
   # "phrase/2 of a non-callable body".
noncallable :- X = 1, phrase(X, []).

% (Ulrich's phrase page, #2, #47 and #13: the culprit is the number)
:- export(noncallable_alone/0).
:- test noncallable_alone
   + exception(error(type_error(callable, 1), _))
   # "phrase/2 of a number".
noncallable_alone :- X = 1, phrase(X, _).

:- export(noncallable_last/0).
:- test noncallable_last
   + exception(error(type_error(callable, 1), _))
   # "phrase/2 of a body that ends with a number".
noncallable_last :- X = ({2}, 1), phrase(X, []).

:- export(noncallable_after_fail/0).
:- test noncallable_after_fail
   + exception(error(type_error(callable, 1), _))
   # "phrase/2 of a body with a number after {fail} raises the error
      (the body is translated before it runs)".
noncallable_after_fail :- X = ({fail}, 1), phrase(X, _).

% (Ulrich's phrase page, #10: the body written in the goal is translated
% at compile time; as phrase/2 calls the translated body with call/1,
% the error is for the whole body, before running any of it)
:- export(noncallable_goal_in_goal/0).
:- test noncallable_goal_in_goal
   + exception(error(type_error(callable, (_,_)), _))
   # "phrase/2 of a body written in the goal with {1} after a terminal
      that does not match".
noncallable_goal_in_goal :- phrase(([a],{1}), []).

:- export(noncallable_goal_first/0).
:- test noncallable_goal_first
   + exception(error(type_error(callable, (_,_)), _))
   # "phrase/2 of a body written in the goal that starts with {2} (it
      crashed the engine)".
noncallable_goal_first :- phrase(({2},[a]), [a]).

:- export(noncallable_goal_var/0).
:- test noncallable_goal_var
   + exception(error(type_error(callable, (_,_)), _))
   # "the same body through a variable".
noncallable_goal_var :- X = ({2},[a]), phrase(X, [a]).

% (GitHub #111: the query is not translated, so that the error is
% raised inside the catch/3)
:- export(toplevel_noncallable/0).
:- test toplevel_noncallable + (not_fails, no_exception)
   # "phrase/2 of a non-callable body in a toplevel query, caught".
toplevel_noncallable :-
    toplevel("catch(phrase((1,{2}),[]),E,true), display(caught(E)), nl.\n",
        Out),
    has(Out, "caught(error(type_error(callable,").

% (GitHub #104: the query fails; in a module it succeeds)
:- export(toplevel_bound_later/0).
:- test toplevel_bound_later + (not_fails, no_exception, xfail)
   # "phrase/2 in a toplevel query of a body bound by an earlier goal".
toplevel_bound_later :-
    toplevel("K = [], phrase(K, L), display(ok(L)), nl.\n", Out),
    has(Out, "ok([])").

toplevel(Query, Out) :-
    cmd_path(core, plexe, 'ciaosh', Ciaosh),
    process_call(Ciaosh, ['-i'],
        [stdin(string(Query)), stdout(string(O)), stderr(string(E)),
         status(_)]),
    append(O, E, Out).

has(Out, Sub) :- append(_, Rest, Out), append(Sub, _, Rest), !.
