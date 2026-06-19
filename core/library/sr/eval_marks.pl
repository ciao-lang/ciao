:- module(eval_marks, [], [assertions, datafacts]).

:- doc(title, "Per-predicate evaluation marks (compile-time registry)").

:- doc(author, "Jose F. Morales").

:- doc(module, "A shared compile-time registry recording, per predicate, its
   evaluation strategy -- search, tabling, sampling, ... -- and detecting when
   one predicate is given two distinct strategies.

   A predicate has a single evaluation strategy, not several. It is imposed from
   a sentence translation, and separate translations cannot see one another's
   marks, so a predicate marked twice is a silent, order-dependent error. This
   registry is the shared blackboard that makes the clash visible and reports it
   cleanly, via @pred{module_error} (aborting compilation without an uncaught
   throw).").

:- use_module(library(messages), [error_message/2]).
:- use_module(library(compiler/c_itf), [module_error/0]).

:- export(pred_eval/4).
:- data pred_eval/4.   % pred_eval(F, A, M, Eval)
:- data reported/1.    % reported(M): a clash has already been reported

:- export(decl_eval/4).
:- pred decl_eval(F, A, M, Eval) # "Record that predicate @var{F}/@var{A} in
   module @var{M} is evaluated by @var{Eval}. Idempotent.".
decl_eval(F, A, M, Eval) :-
    ( pred_eval(F, A, M, Eval) -> true ; assertz_fact(pred_eval(F, A, M, Eval)) ).

:- export(clean_evals/1).
:- pred clean_evals(M) # "Drop @var{M}'s evaluation marks (call at module init).".
clean_evals(M) :-
    retractall_fact(pred_eval(_, _, M, _)),
    retractall_fact(reported(M)).

:- export(check_evals/1).
:- pred check_evals(M) # "Succeeds iff no predicate in @var{M} is marked under
   two distinct evaluations. On a clash it reports the error once, sets
   @pred{module_error} (aborts compilation cleanly), and FAILS so the caller
   skips emitting the now-broken drivers.".
check_evals(M) :-
    ( pred_eval(F, A, M, E1), pred_eval(F, A, M, E2), E1 @< E2 ->
        ( reported(M) -> true
        ; error_message("predicate ~w is given two conflicting evaluations (~w and ~w); a predicate may have only one", [F/A, E1, E2]),
          assertz_fact(reported(M))
        ),
        set_fact(module_error),
        fail
    ; true
    ).
