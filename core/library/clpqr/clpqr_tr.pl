list_to_conjunct([], true).
list_to_conjunct([G|Gs], Goal) :-
    list_to_conjunct_(Gs, G, Goal).

list_to_conjunct_(Gs, G, Goal) :- var(Gs), !,
    Goal = (G,Gs).
list_to_conjunct_([], G, Goal) :- !,
    Goal = G.
list_to_conjunct_([G|Gs], G1, Goal) :- !,
    Goal = (G1,Gs1),
    list_to_conjunct_(Gs, G, Gs1).

% (qualified constraints, with code for the modules of this solver: the
% package of the other one may also be used. {...} is not compiled)
translate_clpqr(M:C, Code) :- !,
    constr_module(M0), M == M0, nonvar(C),
    constr(C, Type, Diff),
    compile_constr(Type, Diff, L, []),
    qualify_goals(L, QL),
    list_to_conjunct(QL, Code0),
    varsbag(Diff, Vs, []),
    guard_code(Vs, M, C, Code0, Code).
translate_clpqr(C, Code) :-
    constr(C, Type, Diff),
    compile_constr(Type, Diff, L, []),
    list_to_conjunct(L, Code).

constr(A.=.B,  .=.,  A-B).
constr(A.<>.B, .<>., A-B).
constr(A.<.B,  .<.,  A-B).
constr(A.=<.B, .=<., A-B).
constr(A.>.B,  .<.,  B-A).
constr(A.>=.B, .=<., B-A).

% The compiled code is only for variables that are free or numbers. If
% some is not (e.g., it is bound to an expression), the constraint is
% interpreted.
guard_code([], _, _, Code, Code) :- !.
guard_code(Vs, M, C, Code, (Test -> Code ; M:Interp)) :-
    guard_tests(Vs, Tests),
    list_to_conjunct(Tests, Test),
    interp_constr(C, Interp).

guard_tests([], []).
guard_tests([V|Vs], [G|Gs]) :-
    qualify_goal(free_or_number(V), G),
    guard_tests(Vs, Gs).

qualify_goals([], []).
qualify_goals([G|Gs], [QG|QGs]) :-
    qualify_goal(G, QG),
    qualify_goals(Gs, QGs).

qualify_goal(G, QG) :-
    functor(G, F, A),
    ( goal_module(F/A, M) -> QG = M:G ; QG = G ).

rt_goal(free_or_number).
rt_goal(nonzero).
rt_goal(clpr_freeze).
rt_goal(solve_generic_0).
rt_goal(solve_generic_1).
rt_goal(solve_generic_2).
rt_goal(solve_generic_3).
rt_goal(solve_generic_4).
rt_goal(solve_generic_5).
rt_goal(solve_generic_n).

solver_goal(solve_abs).
solver_goal(solve_sign).
solver_goal(solve_mix).
solver_goal(solve_mult).
solver_goal(solve_pow).
solver_goal(solve_trig).

% translate_hash(#(p), 3.141592653589793).
% translate_hash(#(e), 2.718281828459045).
% translate_hash(#(zero), Eps) :- arith_eps(Eps).
