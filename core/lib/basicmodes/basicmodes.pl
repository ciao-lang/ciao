:- package(basicmodes).
:- use_module(engine(hiord_rt)).

:- op(500,  fx,(?)).
:- op(500,  fx,(@)).

%% "ISO-like" modes
:- modedef '+'(A) : nonvar(A).
:- modedef '-'(A) : var(A).
:- modedef '?'(_).
:- modedef '@'(A) + not_further_inst(A).

%% Useful input-output modes
:- modedef in(A)  : ground(A) => ground(A).
:- modedef out(A) : var(A)    => ground(A).
:- modedef go(A)              => ground(A).

:- push_prolog_flag(read_hiord,on).

%% Parametric versions of above
:- modedef '+'(X,A) :: X(A) : nonvar(A).
:- modedef '-'(X,A) :: X(A) : var(A).
:- modedef '?'(X,A) :: X(A).
:- modedef '@'(X,A) :: X(A) + not_further_inst(A).
:- modedef in(X,A)  :: X(A) : ground(A) => ground(A).
:- modedef out(X,A) :: X(A) : var(A)    => ground(A).
:- modedef go(X,A)  :: X(A)             => ground(A).
:- modedef revmode('+'(X,A)) :: X(A) : nonvar(A).
:- modedef revmode('-'(X,A)) :: X(A) : var(A).
:- modedef revmode('?'(X,A)) :: X(A).
:- modedef revmode('@'(X,A)) :: X(A) + not_further_inst(A).
:- modedef revmode(in(X,A))  :: X(A) : ground(A) => ground(A).
:- modedef revmode(out(X,A)) :: X(A) : var(A)    => ground(A).
:- modedef revmode(go(X,A))  :: X(A)             => ground(A).

:- pop_prolog_flag(read_hiord).
