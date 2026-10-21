:- module(regtypes_tr, [expand_regtypes/2],
        [assertions, nortchecks, isomodes]).

:- doc(title, "Regular type definition support").

%% ------------------------------------------------------------------------

expand_regtypes((:- regtype(B)),    (:- prop(NB)))    :- add_regtype(B, NB).
expand_regtypes((:- regtype(S, B)), (:- prop(S, NB))) :- add_regtype(B, NB).

% Adds regtype to the global properties of assertion body B. The + and
% # fields bind tighter than the others, so they are part of the last
% field: the one after ::, and then after => or else after :.
add_regtype((PD :: B), (PD :: NB)) :- !, add_regtype_fields(B, NB).
add_regtype(B, NB) :- add_regtype_fields(B, NB).

add_regtype_fields((L => B), (L => NB)) :- !, add_regtype_last(B, NB).
add_regtype_fields((L : B),  (L : NB))  :- !, add_regtype_last(B, NB).
add_regtype_fields(B, NB) :- add_regtype_last(B, NB).

add_regtype_last((B # C), (NB # C)) :- !, add_regtype_global(B, NB).
add_regtype_last(B, NB) :- add_regtype_global(B, NB).

add_regtype_global((B + G), (B + (G, regtype))) :- !.
add_regtype_global(B, (B + regtype)).
