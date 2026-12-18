:- module(_, [], [assertions, nativeprops, dcg, 'dcg/dcg_phrase']).

:- doc(title, "Tests for dcg_phrase_rt.pl").

:- doc(module, "The toplevel cases run the query in @tt{ciaosh} as a
   separate process.").

:- use_module(library(process), [process_call/3]).
:- use_module(library(lists), [append/3]).
:- use_module(ciaobld(config_common), [cmd_path/4]).

% (GitHub #111: the error comes from functor/3, type_error(atom, 1))
:- export(noncallable/0).
:- test noncallable
   + (exception(error(type_error(callable, _), _)), xfail)
   # "phrase/2 of a non-callable body".
noncallable :- X = 1, phrase(X, []).

% (GitHub #111: the expansion of the query raises the error, outside the
% catch/3, and the query is aborted)
:- export(toplevel_noncallable/0).
:- test toplevel_noncallable + (not_fails, no_exception, xfail)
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
