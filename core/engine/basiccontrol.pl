:- module(basiccontrol, [
    ','/2, ';'/2, '->'/2, !/0,
    % '^'/2, %% Moved to aggregates M.H.
    (\+)/1, if/3,
    true/0, % This cannot change
    fail/0, repeat/0,
    false/0, otherwise/0,
    '$metachoice'/1, '$metacut'/1,
    'CHOICE IDIOM'/1, 'CUT IDIOM'/1,
    interpret_goal/2,
    interpret_compiled_goal/2,
    undefined_goal/1,
    debug_goal/1
    ],
    [assertions, nortchecks, isomodes, nativeprops]).

:- doc(title,"Control constructs/predicates").

:- doc(author,"Daniel Cabeza").
:- doc(author,"Manuel Hermenegildo").

:- doc(module,"This module contains the set of basic control
   predicates, except the predicates dealing with exceptions, which are
   in @ref{Exception and signal handling}.").

:- doc(usage, "@include{InPrelude.lpdoc}").

% TODO: In fact, some predicates and constructs are hardwired in parts
%   of the system and most of them cannot be redefined.

:- use_module(engine(internals), ['$unknown'/2, '$current_instance'/5, '$unlock_predicate'/1,
    '$predicate_property'/3, term_to_meta/2, module_concat/3]).
:- use_module(engine(hiord_rt), ['$meta_call'/1, '$nodebug_call'/1]).
:- use_module(engine(messages_basic), [message/2]).
:- use_module(engine(runtime_control), [module_split/3]).
% (not loaded: the debugger is loaded by whoever turns debug mode on)
:- import(debugger, [debug_trace/1]).

% Compiled inline -- these are hooks for the interpreter.

:- doc(','(P,Q), "Conjunction (@var{P} @em{and} @var{Q}).").

:- trust pred ','(+cgoal,+cgoal) + iso.

:- meta_predicate ','(primitive(goal), primitive(goal)).
(X, Y) :- undefined_goal((X, Y)).
%(X, Y) :- '$meta_call'(X), '$meta_call'(Y).

:- doc(';'(P,Q), "Disjunction (@var{P} @em{or} @var{Q}).  Note that
   in Ciao @pred{|/2} is not equivalent to @tt{;/2}.").


:- trust pred ';'(+cgoal,+cgoal) + iso.

:- meta_predicate ';'(primitive(goal), primitive(goal)).
(X;Y) :- undefined_goal((X;Y)).
%(X;_) :- '$meta_call'(X).
%(_;Y) :- '$meta_call'(Y).

:- doc('->'(P,Q), "If @var{P} then @var{Q} else fail, using first
   solution of @var{P} only.  Also, @tt{(}@var{P} @tt{->} @var{Q}
   @tt{;} @var{R}@tt{)}, if @var{P} then @var{Q} else @var{R}, using
   first solution of @var{P} only.  No cuts are allowed in @var{P}.").


:- trust pred '->'(+cgoal,+cgoal) + iso.

:- meta_predicate '->'(primitive(goal), primitive(goal)).
(X->Y) :- undefined_goal((X->Y)).

:- trust pred '!'/0 + ( iso, is_det, not_fails, relations(1) )
   # "Commit to any choices taken in the current predicate.". 

!.                                              % simple enough

%% Moved to aggregates. MH
%% (X^Y) :- undefined_goal((X^Y)).

:- doc(\+(P), "Goal @var{P} is not provable (negation by failure).
   Fails if @var{P} has a solution, and succeeds otherwise.  No cuts are
   allowed in @var{P}.").


:- trust pred \+(+cgoal) + ( iso, native(not(X)), is_det ).

:- meta_predicate \+(primitive(goal)).
\+X :- undefined_goal(\+X).

:- doc(if(P,Q,R), "If @var{P} then @var{Q} else @var{R}, exploring
   all solutions of @var{P}.  No cuts are allowed in @var{P}."). 


:- trust pred if(+A,+B,+C) 
    : (cgoal(A), cgoal(B), cgoal(C))
    => (cgoal(A), cgoal(B), cgoal(C)).

:- meta_predicate if(primitive(goal), primitive(goal), primitive(goal)).
if(P, Q, R) :- undefined_goal(if(P,Q,R)).

:- trust pred true/0 + ( iso, native, sideff(free),
    is_det, not_fails, relations(1) ) # "Succeed (noop).".
:- trust comp true/0 + eval.
:- impl_defined(true/0).

:- trust pred otherwise/0.
:- trust comp otherwise/0 + ( sideff(free), eval ).
:- impl_defined(otherwise/0).

:- trust pred fail/0 + ( iso, native, sideff(free),
    is_det, fails, relations(0) ) # "Fail, backtrack immediately.".
:- trust comp fail/0 + eval.
:- trust comp fail/0 + equiv(fail).
:- impl_defined(fail/0).

:- trust pred false/0.
:- trust comp false/0 + ( sideff(free), eval ).
:- impl_defined(false/0).

:- trust pred repeat/0 + ( iso, native, sideff(free) ) # "Generates an infinite sequence of
   backtracking choices.".
:- impl_defined(repeat/0).


:- trust pred '$metachoice'(X) => int(X)  +  native
   # "@var{X} is unified with an identifier for the current choicepoint.
      This identifier can later be passed to @pred{'$metacut'/1} to
      discard the choicepoints created after it. This predicate is
      intended for internal control constructs and low-level runtime
      support.".
:- impl_defined('$metachoice'/1).
:- doc(hide,'$metachoice'/1).


:- trust pred '$metacut'(X): int(X) => int(X) + native
   # "Perform a cut using the choicepoint identifier previously obtained
      from @pred{'$metachoice'/1}. All newer choicepoints are discarded.
      This predicate is intended for internal control constructs and
      low-level runtime support.".
:- impl_defined('$metacut'/1).
:- doc(hide,'$metacut'/1).

%------ interpreter ------%
:- doc(hide,interpret_goal/2).
:- doc(hide,interpret_compiled_goal/2).
:- doc(hide,undefined_goal/1).
:- doc(hide,debug_goal/1).

% called from within the emulator

interpret_goal(Head, Root) :-
    'CHOICE IDIOM'(Cut),
    '$current_instance'(Head, Body, Root, _, no_block),
    '$unlock_predicate'(Root),
    metacall(Body, Cut, interpret).

interpret_compiled_goal(Head, _) :- debug_trace_(Head).

undefined_goal(X) :- 'CHOICE IDIOM'(Cut), metacall(X, Cut, undefined).

debug_goal(X) :- 'CHOICE IDIOM'(Cut), metacall(X, Cut, debug).

metacall(X, _, _) :-
    var(X), !,
    throw(error(instantiation_error, call/1-1)).
metacall('true', _, _) :- !.
metacall('basiccontrol:true', _, _) :- !.
metacall('basiccontrol:otherwise', _, _) :- !.
metacall('basiccontrol:false', _, _) :- !, fail.
metacall('fail', _, _) :- !, fail.
metacall('basiccontrol:!', ?, _) :- !,
    message(warning, '! illegal in \\+ or if-parts of ->, if; ignored').
metacall('basiccontrol:!', Cut, _) :- !,
    'CUT IDIOM'(Cut).
metacall('!', ?, _) :- !,
    message(warning, '! illegal in \\+ or if-parts of ->, if; ignored').
metacall('!', Cut, _) :- !,
    'CUT IDIOM'(Cut).
metacall('basiccontrol:CHOICE IDIOM'(X), Cut, _) :- !,
    X = Cut.
% Use '$metacut'/1 (not 'CUT IDIOM'/1): it is safer here because it DEREFs
% its argument, while the 'CUT IDIOM' WAM instruction does not.
metacall('basiccontrol:CUT IDIOM'(X), _, _) :- !,
    '$metacut'(X).
% Can be removed??? - the problem is the cut...
metacall('basiccontrol:,'(X, Y), Cut, _) :- !,
    metacall(X, Cut, interpret),
    metacall(Y, Cut, interpret).
metacall(','(X, Y), Cut, _) :- !,
    metacall(X, Cut, interpret),
    metacall(Y, Cut, interpret).
metacall('basiccontrol:;'('basiccontrol:->'(X,Y),Z), Cut, _) :- !,
    (   metacall_cond(X) ->
        metacall(Y, Cut, interpret)
    ;   metacall(Z, Cut, interpret)
    ).
metacall(';'('basiccontrol:->'(X,Y),Z), Cut, _) :- !,
    (   metacall_cond(X) ->
        metacall(Y, Cut, interpret)
    ;   metacall(Z, Cut, interpret)
    ).
metacall('basiccontrol:;'('->'(X,Y),Z), Cut, _) :- !,
    (   metacall_cond(X) ->
        metacall(Y, Cut, interpret)
    ;   metacall(Z, Cut, interpret)
    ).
metacall(';'('->'(X,Y),Z), Cut, _) :- !,
    (   metacall_cond(X) ->
        metacall(Y, Cut, interpret)
    ;   metacall(Z, Cut, interpret)
    ).
metacall('basiccontrol:->'(X,Y), Cut, _) :- !,
    (   metacall_cond(X) ->
        metacall(Y, Cut, interpret)
    ).
metacall('->'(X,Y), Cut, _) :- !,
    (   metacall_cond(X) ->
        metacall(Y, Cut, interpret)
    ).
metacall('basiccontrol:;'(X,Y), Cut, _) :- !,
    (   metacall(X, Cut, interpret)
    ;   metacall(Y, Cut, interpret)
    ).
metacall(';'(X,Y), Cut, _) :- !,
    (   metacall(X, Cut, interpret)
    ;   metacall(Y, Cut, interpret)
    ).
metacall('basiccontrol:\\+'(X), _, _) :- !,
    \+ metacall_cond(X).
metacall('\\+'(X), _, _) :- !,
    \+ metacall_cond(X).
metacall('basiccontrol:if'(P,Q,R), Cut, _) :- !,
    if(metacall_cond(P),
       metacall(Q, Cut, interpret),
       metacall(R, Cut, interpret)).
metacall('if'(P,Q,R), Cut, _) :- !,
    if(metacall_cond(P),
       metacall(Q, Cut, interpret),
       metacall(R, Cut, interpret)).
% Commented out to solve Jesus's bug (Jesus reported it ;) ) bug... remove these lines if you feel that everything works fine (Dec 10 2003) 
%metacall('aggregates:^'(_,G), Cut, _) :- !,
%       metacall(G, Cut, interpret).
%metacall('^'(_,G), Cut, _) :- !,
%       metacall(G, Cut, interpret).
metacall(X, _, _) :-
    number(X), !,
    throw(error(type_error(callable,X), 'in metacall')).
metacall(X, _, Mode) :-
    metacall2(Mode, X).

% Metacall the condition of (->)/if or the argument of \+: a ! there is
% a *local* cut, so it cuts only the choicepoints created while solving
% the condition (the cut position captured here by 'CHOICE IDIOM').
metacall_cond(X) :-
    'CHOICE IDIOM'(Cut),
    metacall(X, Cut, interpret).

metacall2(interpret, X) :- '$meta_call'(X).
metacall2(undefined, X) :- user_multifile(X, Y), !, '$meta_call'(Y).
metacall2(undefined, X) :- '$unknown'(F, F), do_undefined(F, X).
metacall2(debug, X) :- debug_trace_(X).

% User code (files with no module declaration, and the toplevel) sees the
% multifile predicates that it does not declare: Y is the goal X of the
% module user for the multifile predicate of that name, if there is one.
% It is found when called, since the files can be loaded in any order.
user_multifile(X, Y) :-
    functor(X, MF, _),
    module_split(MF, user, F),
    X =.. [_|Args],
    Y0 =.. [F|Args],
    module_concat(multifile, Y0, Y),
    '$predicate_property'(Y, _, _), !.

% (only in debug mode, see '$debugger_mode'/0; without the debugger the
% goal is called without tracing)
debug_trace_(X) :-
    ( '$predicate_property'('debugger:debug_trace'(_), _, _) ->
        debug_trace(X)
    ; term_to_meta(X, G),
      '$nodebug_call'(G)
    ).

% The culprit is the predicate indicator as ISO has it, without the
% module of the internal name ('m:f'); the context keeps it
do_undefined(error, X) :-
    functor(X, MF, A),
    ( module_split(MF, _, F) -> true ; F = MF ),
    throw(error(existence_error(procedure, F/A), MF/A)).
do_undefined(warning, X) :-
    message(warning, ['The predicate ', X, ' is undefined']),
    fail.
% do_undefined(fail, X) :- fail.


% 'CHOICE IDIOM' captures the *neck* choicepoint (a choicepoint id), unlike
% '$metachoice' which captures the current one. For analysis it behaves like
% '$metachoice' value-wise (X => int) but is a distinct native primitive.
:- trust pred 'CHOICE IDIOM'(X) => int(X) + native.
:- impl_defined('CHOICE IDIOM'/1).


% 'CUT IDIOM' is a neck cut to choicepoint X (same operation as '$metacut').
:- trust pred 'CUT IDIOM'(X) : int(X) => int(X) + native.
:- impl_defined('CUT IDIOM'/1).
