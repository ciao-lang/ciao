:- package(foomodes).
:- use_module(engine(hiord_rt)).

%% The ISO standard is unfortunately not very clear/formal in the
%% description of modes, but these interpretations seem the most
%% sensible. 

:- op(200, fy, [(?),(@)]).

:- push_prolog_flag(read_hiord,on).
%% Basic ISO-modes
:- modedef '+'(A) : nonvar(A).
:- modedef '::'(T,'+'(A)) : nonvar(A), T(A).
:- modedef revmode('::'(T,'+'(A))) : nonvar(A), T(A).
:- modedef '-'(A) : var(A). 
:- modedef '::'(T,'-'(A)) : var(A) => T(A). 
:- modedef revmode('::'(T,'-'(A))) : var(A) => T(A). 
%% The standard says that this should be:
% :- modedef '-'(A) : var(A) => nonvar(A).
%% but then it says that the only error possible is for not 
%% meeting the : var... what to do?
:- modedef '?'(_).
:- modedef '@'(A) + not_further_inst(A).
%% Only in older versions of standard? It is obsolete now.
%% :- modedef '*'(_).

%% Parametric versions of above
:- modedef +(X,A) :  X(A).
:- modedef -(X,A) :  var(A) => X(A).
:- modedef revmode(+(X,A)) :  X(A).
:- modedef revmode(-(X,A)) :  var(A) => X(A).
%% Version in standard supports this simple interpretation:
% :- modedef ?(X,A) :: X(A).
% :- modedef revmode(?(X,A)) :: X(A).
%% but all builtins conform to:
:- modedef ?(X,A) :: X(A) => X(A).
:- modedef revmode(?(X,A)) :: X(A) => X(A).
%% ..what to do??
:- modedef @(X,A) :  X(A) => X(A) + not_further_inst(A).
:- modedef revmode(@(X,A)) :  X(A) => X(A) + not_further_inst(A).
%% Only in older versions of standard? It is obsolete now.
%% :- modedef *(X,A) :: X(A).
%% :- modedef revmode(*(X,A)) :: X(A).

:- pop_prolog_flag(read_hiord).
