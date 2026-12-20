:- module(_, [], [assertions, nativeprops, hiord]).

:- doc(title, "Tests for iso_misc.pl").

% (the solutions and errors of sub_atom/5 in ISO are tested in the
% iso_tests bundle)

:- use_module(library(iso_misc), [sub_atom/5, call_det/2]).
:- use_module(library(aggregates), [findall/3]).
:- use_module(library(between), [between/3]).
:- use_module(library(lists), [member/2, length/2]).
:- use_module(engine(runtime_control), [statistics/2]).

% Solutions of sub_atom/5, with true for those without choicepoints
subs(A, B, L, R, S, Xs) :-
    findall(s(B,L,R,S)-D, call_det(sub_atom(A,B,L,R,S), D), Xs).

% (GitHub #37)
:- export(sub_atom_det/0).
:- test sub_atom_det + not_fails
   # "No choicepoint when Before, Length and After can be computed".
sub_atom_det :-
    subs('a/b/', _, _, 0, '/', [s(3,1,0,'/')-true]),
    subs(abcab, 1, _, 3, _, [s(1,1,3,b)-true]),
    subs(abcab, _, 1, 3, _, [s(1,1,3,b)-true]),
    subs(abcab, 1, 3, _, _, [s(1,3,1,bca)-true]),
    subs(abcab, _, 2, 0, _, [s(3,2,0,ab)-true]),
    subs(abcab, 0, _, _, ab, [s(0,2,3,ab)-true]),
    subs(abcab, 1, _, _, ab, []),
    subs(abcab, 6, _, _, _, []),
    subs(abcab, 3, 3, _, _, []),
    subs(abcab, 3, _, 3, _, []).

:- export(sub_atom_last/0).
:- test sub_atom_last + not_fails
   # "No choicepoint is left for the last position".
sub_atom_last :-
    subs(abc, 1, _, _, _, [s(1,0,2,'')-false, s(1,1,1,b)-false, s(1,2,0,bc)-true]),
    subs(abc, _, 2, _, _, [s(0,2,1,ab)-false, s(1,2,0,bc)-true]),
    subs(abc, _, _, 1, _, [s(0,2,1,ab)-false, s(1,1,1,b)-false, s(2,0,1,'')-true]),
    subs(abcab, _, _, _, ab, [s(0,2,3,ab)-false, s(3,2,0,ab)-true]),
    subs(a, _, _, _, _, [s(0,0,1,'')-false, s(0,1,0,a)-false, s(1,0,0,'')-true]).

:- export(sub_atom_shared/0).
:- test sub_atom_shared + not_fails
   # "The same variable in several arguments".
sub_atom_shared :-
    findall(X-R-S, sub_atom(abcd, X, X, R, S), [0-4-'', 1-2-b, 2-0-cd]),
    findall(X-S, sub_atom(abc, X, X, X, S), [1-b]),
    \+ sub_atom(abc, X, _, _, X).

:- export(sub_atom_no_atoms/0).
:- test sub_atom_no_atoms + not_fails
   # "Searching an atom does not create other atoms".
sub_atom_no_atoms :-
    findall(C, (between(1,100,I), C is 0'0+(I*I) mod 43), Cs),
    atom_codes(A, Cs),
    statistics(symbols, [N|_]),
    \+ sub_atom(A, _, _, _, 'not there'),
    statistics(symbols, [N|_]).
