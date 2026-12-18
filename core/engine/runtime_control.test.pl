:- module(_, [], [assertions, nativeprops, datafacts]).

:- doc(title, "Tests for runtime_control.pl").

:- use_module(engine(runtime_control), [predicate_property/2]).
:- use_module(library(aggregates), [findall/3]).
:- use_module(library(lists), [append/3]).

% ---------------------------------------------------------------------------
% predicate_property/2: the properties that the definition steps of the .po
% carry as bits (see DEFBIT_* in ciao/eng.h)

% (Props in the order of the bits, after compiled or interpreted)
props(G, Props) :- findall(P, plain_property(G, P), Props).

plain_property(G, P) :-
    predicate_property(G, P),
    \+ P = imported_from(_),
    \+ P = meta_predicate(_).

:- export(p_static/1).
p_static(1).

p_private(1).

:- export(p_dynamic/1).
:- dynamic(p_dynamic/1).
p_dynamic(1).

:- export(p_concurrent/1).
:- concurrent(p_concurrent/1).
p_concurrent(1).

:- export(p_multifile/1).
:- multifile(p_multifile/1).
p_multifile(1).

:- export(p_multifile_dynamic/1).
:- multifile(p_multifile_dynamic/1).
:- dynamic(p_multifile_dynamic/1).
p_multifile_dynamic(1).

:- multifile(p_shared/1).
p_shared(1).

:- export(exported/0).
:- test exported + not_fails
   # "Exported predicates of each kind, and one written in C".
exported :-
    props(p_static(_), [compiled, exported]),
    props(p_dynamic(_), [interpreted, dynamic, exported]),
    props(p_concurrent(_), [interpreted, concurrent, dynamic, exported]),
    props(p_multifile(_), [compiled, multifile, exported]),
    props(p_multifile_dynamic(_), [interpreted, dynamic, multifile, exported]),
    props(append(_, _, _), [compiled, exported]),
    props(functor(_, _, _), [compiled, exported]).

:- export(not_exported/0).
:- test not_exported + not_fails
   # "A private predicate, and a multifile one that is not exported".
not_exported :-
    props(p_private(_), [compiled]),
    props(p_shared(_), [compiled, multifile]).
