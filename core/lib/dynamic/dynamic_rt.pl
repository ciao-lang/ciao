:- module(dynamic_rt, [
    asserta/1, asserta/2, assertz/1, assertz/2, assert/1, assert/2,
    retract/1, retractall/1, abolish/1,
    clause/2, clause/3, '$clause'/2, '$clause'/3,
    %current_predicate/1, current_predicate/2, dynamic/1, data/1, %(see below)
    wellformed_body/3
], [noprelude,assertions,isomodes,regtypes,datafacts]).

:- doc(title,"Dynamic predicates (not source preserving) (runtime)").
:- doc(author, "The Ciao Development Team").

:- doc(usage, "Do not use this module directly (use the @lib{dynamic}
   package instead).").

:- doc(module,"This module implements the assert/retract family of
   predicates to manipulate dynamic predicates. This module does not
   preserve the original source definition of dynamic predicates.").

:- use_module(engine(basiccontrol)).
:- use_module(engine(term_basic)).
:- use_module(engine(term_typing)).
:- use_module(engine(term_compare)).
:- use_module(engine(exceptions)).
:- use_module(engine(arithmetic)).
:- use_module(engine(atomic_basic)).
:- use_module(engine(system_info)).
:- use_module(engine(internals)).
:- use_module(engine(runtime_control), [current_prolog_flag/2, module_split/3]).

% ---------------------------------------------------------------------------

:- if(defined(optim_comp)).
% TODO: optim_comp does not support documenting a predicate defined in other modules
:- else.
:- doc(doinclude, dynamic/1).
:- decl dynamic(Predicates) : sequence_or_list(predname) + iso
   # "Defines each predicate in @var{Predicates} as a @concept{dynamic
   predicate}.  If a predicate is defined dynamic in a file, it must
   be defined dynamic in every file containing clauses for that
   predicate. The directive should precede all clauses of the affected
   predicates.  This directive is defined as a prefix operator in the
   compiler.".
:- endif.

% ---------------------------------------------------------------------------

:- regtype cl/1. % clause -> in fact reduces to cgoal
cl(X) :- 
    cgoal(X).
cl((H :- B)) :- 
    cgoal(H),
    body(B).

:- regtype body/1.
body(X) :- 
    cgoal(X).
body((X,Xs)) :-
    cgoal(X),
    body(Xs).

% ---------------------------------------------------------------------------

:- if(defined(optim_comp)).
:- meta_predicate asserta(primitive(clause)).
:- else.
:- meta_predicate asserta(clause).
:- endif.
:- pred asserta(Clause) : cl + (iso, native)
   # "The current instance of @var{Clause} is interpreted as a clause
   and is added to the current program.  The predicate concerned must
   be dynamic.  The new clause becomes the @em{first} clause for the
   predicate concerned.  Any uninstantiated variables in @var{Clause}
   will be replaced by new private variables.".
% %% along with copies of any subgoals blocked on these variables.

:- if(defined(optim_comp)).
asserta(Clause) :-
    dynamic_clauses(Clause, Head, Body, asserta/1),
    '$asserta'(Head, Body).
:- else.
asserta(Clause) :-
    dynamic_clauses(Clause, Root, Ptr0, asserta/1),
    '$inserta'(Root, Ptr0).
:- endif.

:- if(defined(optim_comp)).
:- meta_predicate asserta(primitive(clause), ?).
:- else.
:- meta_predicate asserta(clause, ?).
:- endif.
:- pred asserta(+Clause,-Ref) : cl(Clause) + native
   # "Like @tt{asserta/1}. @var{Ref} is a unique identifier of the
   asserted clause.".

:- if(defined(optim_comp)).
asserta(Clause, Ref) :-
    dynamic_clauses(Clause, Head, Body, asserta/2),
    '$asserta_ref'(Head, Body, Ref).
:- else.
asserta(Clause, Ref) :-
    dynamic_clauses(Clause, Root, Ptr0, asserta/2),
    '$inserta'(Root, Ptr0),
    '$ptr_ref'(Ptr0, Ref).
:- endif.

:- if(defined(optim_comp)).
:- meta_predicate assertz(primitive(clause)).
:- else.
:- meta_predicate assertz(clause).
:- endif.
:- pred assertz(+Clause) : cl + (iso, native)
   # "Like @tt{asserta/1}, except that the new clause becomes the
   @em{last} clause for the predicate concerned.".

:- if(defined(optim_comp)).
assertz(Clause) :-
    dynamic_clauses(Clause, Head, Body, assertz/1),
    '$assertz'(Head, Body).
:- else.
assertz(Clause) :-
    dynamic_clauses(Clause, Root, Ptr0, assertz/1),
    '$insertz'(Root, Ptr0).
:- endif.

:- if(defined(optim_comp)).
:- meta_predicate assertz(primitive(clause), ?).
:- else.
:- meta_predicate assertz(clause, ?).
:- endif.
:- pred assertz(+Clause,-Ref) : cl(Clause) + native
   # "Like @tt{assertz/1}. @var{Ref} is a unique identifier of the
   asserted clause.".

:- if(defined(optim_comp)).
assertz(Clause, Ref) :-
    dynamic_clauses(Clause, Head, Body, assertz/2),
    '$assertz_ref'(Head, Body, Ref).
:- else.
assertz(Clause, Ref) :-
    dynamic_clauses(Clause, Root, Ptr0, assertz/2),
    '$insertz'(Root, Ptr0),
    '$ptr_ref'(Ptr0, Ref).
:- endif.

:- if(defined(optim_comp)).
:- meta_predicate assert(primitive(clause)).
:- else.
:- meta_predicate assert(clause).
:- endif.
:- pred assert(+Clause) : cl + native
   # "Identical to @tt{assertz/1}. Included for compatibility.".

:- if(defined(optim_comp)).
assert(Clause) :-
    dynamic_clauses(Clause, Head, Body, assert/1),
    '$assertz'(Head, Body).
:- else.
assert(Clause) :-
    dynamic_clauses(Clause, Root, Ptr0, assert/1),
    '$insertz'(Root, Ptr0).
:- endif.

:- if(defined(optim_comp)).
:- meta_predicate assert(primitive(clause), ?).
:- else.
:- meta_predicate assert(clause, ?).
:- endif.
:- pred assert(+Clause,-Ref) : cl(Clause) + native
   # "Identical to @tt{assertz/2}. Included for compatibility.".

:- if(defined(optim_comp)).
assert(Clause, Ref) :-
    dynamic_clauses(Clause, Head, Body, assert/2),
    '$assertz_ref'(Head, Body, Ref).
:- else.
assert(Clause, Ref) :-
    dynamic_clauses(Clause, Root, Ptr0, assert/2),
    '$insertz'(Root, Ptr0),
    '$ptr_ref'(Ptr0, Ref).
:- endif.

:- if(defined(optim_comp)).
dynamic_clauses(CL, Head, Body, Goal) :-
    ( canonical_clause(CL, Head, Body) ->
        dynamic_head_new(Head, Goal)
    ; CL = '\6\clause_error'(H, X), callable(H) ->
        % (a body goal X not callable, see 'peval metacast<clause>')
        dynamic_head(H, modify, Goal),
        throw(error(type_error(callable, X), Goal-1))
    ; throw(error(type_error(clause, CL), Goal-1))
    ).
:- else.
dynamic_clauses(Clause, Root, Ptr0, Goal) :-
    check_var_head(Clause, Goal),
    term_to_meta(CL, Clause),
    ( canonical_clause(CL, Head, Body) ->
        dynamic1(Head, Goal),
        '$compile_term'([Head|Body], Ptr0), 
        '$current_clauses'(Head, Root)
    ; clause_error(CL, Goal)
    ).

% (ISO errors: the clause as the meta-expansion gives it: a variable,
% or a clause with a variable head, arrives as it is; another term
% that is not callable, wrapped as '$:'(T); a clause whose body has a
% goal X that is not callable, as '\6\clause_error'(H, X), see
% expand_clause/5 in mexpand.pl)

% Clause is a variable or has a variable head
check_var_head(Clause, Goal) :-
    ( var(Clause) -> throw(error(instantiation_error, Goal-1))
    ; Clause = (H :- _), var(H) -> throw(error(instantiation_error, Goal-1))
    ; true
    ).

% The error of clause CL (expanded) that is not well formed: its head
% not callable, else its predicate static, else a goal of its body not
% callable, else type_error(clause, CL)
clause_error(CL, Goal) :-
    ( CL = '\6\clause_error'(H, X) -> true
    ; CL = (H :- _) -> true
    ; H = CL
    ),
    ( \+ callable(H) -> throw(error(type_error(callable, H), Goal-1))
    ; nonvar(X) ->
        ( '$predicate_property'(H, _, _) -> dynamic1(H, Goal) ; true ),
        throw(error(type_error(callable, X), Goal-1))
    ; throw(error(type_error(clause, CL), Goal-1))
    ).
:- endif.

canonical_clause(CL, _, _) :- nonvar(CL), CL = '\6\clause_error'(_, _), !, fail.
canonical_clause((H :- B), H, B) :- !,
    functor(H, F, _),
    atom(F).
canonical_clause(H, H, 'basiccontrol:true') :-
    functor(H, F, _),
    atom(F).

:- doc(wellformed_body(BodyIn,Env,BodyOut), "@var{BodyIn} is a
   well-formed clause body. @var{BodyOut} is its counterpart with no
   single-variable meta-goals (i.e., with @tt{call(X)} for
   @tt{X}). @tt{Env} denotes if global cuts are admissible in
   @tt{BodyIn} (@tt{+} if they are, @tt{-} if they are not).").

wellformed_body(B, _, call(B)) :- var(B), !.
wellformed_body(!, Env, !) :- !, Env = + .
wellformed_body((A,B), Env, (A1,B1)) :- !,
    wellformed_body(A, Env, A1),
    wellformed_body(B, Env, B1).
wellformed_body((A->B), Env, (A1->B1)) :- !,
    wellformed_body(A, +, A1), % ! in a (->) condition is a (local) cut
    wellformed_body(B, Env, B1).
wellformed_body((A;B), Env, (A1;B1)) :- !,
    wellformed_body(A, Env, A1),
    wellformed_body(B, Env, B1).
wellformed_body((\+ A), _, (\+ A1)) :- !,
    wellformed_body(A, +, A1). % ! in a \+ argument is a (local) cut
wellformed_body(if(A,B,C), Env, if(A1,B1,C1)) :- !,
    wellformed_body(A, +, A1), % ! in an if/3 condition is a (local) cut
    wellformed_body(B, Env, B1),
    wellformed_body(C, Env, C1).
wellformed_body(L^A, Env, L^A1) :- !,
    wellformed_body(A, Env, A1).
wellformed_body(Goal, _, Goal) :-
    functor(Goal, F, _),
    atom(F).

:- if(defined(optim_comp)).
:- meta_predicate retract(primitive(clause)).
:- else.
:- meta_predicate retract(clause).
:- endif.
:- pred retract(+Clause) : cl + (iso, native)
   # "The first clause in the program that matches @var{Clause} is
   erased. The predicate concerned must be dynamic.

   The predicate @tt{retract/1}
   may be used in a non-determinate fashion, i.e., it will successively
   retract clauses matching the argument through backtracking. If reactivated
   by backtracking, invocations of the predicate whose clauses are being
   retracted will proceed unaffected by the retracts. This is also true
   for invocations of @tt{clause} for the same predicate. The space occupied
   by a retracted clause will be recovered when instances of the clause are
   no longer in use.

   The body of @var{Clause} is matched against the clause body in
   source form, as returned by @pred{clause/2}.".

:- if(defined(optim_comp)).
retract(CL) :-
    canonical_clause(CL, Head, Body), 
    dynamic_head(Head, modify, retract/1),
    retract_body(Head, Body).

% (a body with no variable goal is in the form of the stored bodies:
% they are unified directly; otherwise the source forms are matched, as
% in retract_rule/2)
retract_body(Head, Body) :-
    expanded_body(Body), !,
    '$erase_nb'(Head, Body).
retract_body(Head, Body) :-
    requalify_body(Body, Head, pattern, SrcBody),
    '$current_nb_ref'(Head, RawBody, Ref),
    requalify_body(RawBody, Head, clause, SrcBody0),
    SrcBody0 = SrcBody,
    '$erase_ref'(Ref).
:- else.
% (often called once for each clause to retract: the expanded clause,
% '$:'(CL) as in term_to_meta/2, and facts are recognised by indexing,
% and the predicate is looked up once for its properties)
retract(Clause) :- var(Clause), !,
    check_var_head(Clause, retract/1).
retract('$:'(CL)) :- !,
    retract_(CL).
retract(Clause) :- % (a variable head, not expanded)
    check_var_head(Clause, retract/1),
    fail.

retract_((Head :- Body)) :- !,
    functor(Head, F, _),
    ( atom(F) -> true ; clause_error((Head :- Body), retract/1) ),
    retract_dynamic(Head),
    ( Body == 'basiccontrol:true' -> retract_compiled_fact(Head)
    ; retract_rule(Head, Body)
    ).
retract_('\6\clause_error'(Head, X)) :- !,
    ( callable(Head) ->
        % (no clause has a goal that is not callable)
        retract_dynamic(Head),
        fail
    ; clause_error('\6\clause_error'(Head, X), retract/1)
    ).
retract_(Head) :-
    functor(Head, F, _),
    ( atom(F) -> true ; clause_error(Head, retract/1) ),
    retract_dynamic(Head),
    retract_compiled_fact(Head).

% (a fact: match the compiled body)
retract_compiled_fact(Head) :-
    '$current_clauses'(Head, Root),
    '$current_instance'(Head, 'basiccontrol:true', Root, Ptr, no_block),
    '$erase'(Ptr),
    '$unlock_predicate'(Root).

% (a body with no variable goal is in the form of the stored bodies, as
% both are module-expanded: they are unified directly, as for facts)
retract_rule(Head, Body) :-
    expanded_body(Body), !,
    '$current_clauses'(Head, Root),
    '$current_instance'(Head, Body, Root, Ptr, no_block),
    '$erase'(Ptr),
    '$unlock_predicate'(Root).
retract_rule(Head, Body) :-
    '$current_clauses'(Head, Root),
    requalify_body(Body, Head, pattern, SrcBody),
    '$current_instance'(Head, RawBody, Root, Ptr, no_block),
    requalify_body(RawBody, Head, clause, SrcBody0),
    ( SrcBody0 = SrcBody ->
        '$erase'(Ptr), '$unlock_predicate'(Root)
    ; '$unlock_predicate'(Root), fail
    ).
:- endif.

:- if(defined(optim_comp)).
:- meta_predicate retractall(primitive(fact)).
:- else.
:- meta_predicate retractall(fact).
:- endif.
:- pred retractall(+Head) : cgoal + native
   # "Erase all clauses whose head matches @var{Head}, where
   @var{Head} must be instantiated to an atom or a compound term.  The
   predicate concerned must be dynamic.  The predicate definition is
   retained.".

:- if(defined(optim_comp)).
retractall(H) :-
    nonvar(H), % TODO: is that possible with meta_predicate decl?
    retractall_(H).

retractall_(Head) :-
    dynamic_head(Head, modify, retractall/1),
    '$erase_nb'(Head, _Body),
    fail.
retractall_(_).
:- else.
retractall(Head) :-
    term_to_meta(H, Head),
    nonvar(H),
    retractall_(H).

retractall_(Head) :-
    dynamic1(Head, retractall/1),
    '$current_clauses'(Head, Root), 
    '$current_instance'(Head, _, Root, Ptr, no_block),
    '$erase'(Ptr),
    '$unlock_predicate'(Root),
    fail.
retractall_(_).
:- endif.

:- if(defined(optim_comp)).
:- meta_predicate abolish(primitive(spec)).
:- else.
:- meta_predicate abolish(spec).
:- endif.
:- pred abolish(+Spec) : predname + (iso, native)
   # "Erase all clauses of the predicate specified by the predicate
   spec @var{Spec}. The predicate definition itself is also erased
   (the predicate is deemed undefined after execution of the
   abolish). The predicate must be dynamic (a static one, compiled,
   consulted or built-in, is a permission error); if it does not
   exist, nothing is done.".

:- if(defined(optim_comp)).
abolish(F/A) :-
    functor(Head, F, A), !,
    ( dynamic_head(Head, modify, abolish/1) -> true ; true ), % (static: an error; undefined: nothing to do)
    abolish_data_of(Head),
    '$abolish'(Head).
:- else.
abolish(Spec) :-
    term_to_meta(F/A, Spec),
    !,
    abolish_check_arity(A),
    functor(Head, F, A),
    abolish_check_dynamic(Head, F, A),
    abolish_data_of(Head),
    '$abolish'(Head).
abolish(Spec) :-
    % term_to_meta/2 failed: Spec is a raw (malformed or incomplete)
    % predicate indicator; raise the ISO error (ISOcore#8.9.1.3).
    abolish_bad_spec(Spec).

% A static procedure (compiled, consulted or built-in) is not
% abolished: permission_error(modify, static_procedure, F/A), F not
% qualified (ISOcore#8.9.4); one that does not exist is fine (abolish/1
% succeeds)
abolish_check_dynamic(Head, QF, A) :-
    '$predicate_property'(Head, _, Prop), !,
    ( Prop/\2 =:= 2 -> true % dynamic, xref rt_exp.c
    ; ( module_split(QF, _, F) -> true ; F = QF ),
      throw(error(permission_error(modify, static_procedure, F/A), abolish/1))
    ).
abolish_check_dynamic(_, _, _).

abolish_bad_spec(Spec) :-
    ( var(Spec) -> throw(error(instantiation_error, abolish/1-1))
    ; Spec = N/A -> abolish_bad_indicator(N, A)
    ; throw(error(type_error(predicate_indicator, Spec), abolish/1-1))
    ).

abolish_bad_indicator(N, A) :-
    ( var(N) -> throw(error(instantiation_error, abolish/1-1))
    ; var(A) -> throw(error(instantiation_error, abolish/1-1))
    ; \+ atom(N) -> throw(error(type_error(atom, N), abolish/1-1))
    ; \+ integer(A) -> throw(error(type_error(integer, A), abolish/1-1))
    ; A < 0 -> throw(error(domain_error(not_less_than_zero, A), abolish/1-1))
    ; abolish_check_arity(A)
    ).

% Predicate arity is bounded by the max_procedure_arity flag (not ISO)
abolish_check_arity(A) :-
    current_prolog_flag(max_procedure_arity, Max),
    ( A > Max -> throw(error(representation_error(max_procedure_arity), abolish/1-1))
    ; true
    ).
:- endif.

:- pred do_on_abolish(G) : cgoal(G).
:- multifile do_on_abolish/1.

:- doc(do_on_abolish(Head),"A hook predicate which will be called when
   the definition of the predicate of @var{Head} is abolished.").

abolish_data_of(Head) :-
    do_on_abolish(Head),
    fail.
abolish_data_of(_).

:- if(defined(optim_comp)).
:- meta_predicate clause(primitive(fact),?).
:- else.
:- meta_predicate clause(fact,?).
:- endif.
:- pred clause(+Head,?Body) : cgoal(Head) => body(Body) + (iso, native)
   # "The clause '@var{Head} @tt{:-} @var{Body}' exists in the current
   program. The predicate concerned must be dynamic.

   @var{Body} is the source form of the stored body, relative to the
   module of the predicate: goals of that module and control
   constructs are unqualified, a goal of another module @var{M} is
   @tt{@var{M}:@var{G}}, and a variable goal is @tt{call(@var{G})}.".

:- if(defined(optim_comp)).
clause(Head, Body) :-
    nonvar(Head),
    ( nonvar(Body), \+ callable(Body) -> throw(error(type_error(callable, Body), clause/2-2)) ; true ),
    dynamic_head(Head, access, clause/2),
    '$current_nb'(Head, RawBody),
    requalify_body(RawBody, Head, clause, Body).
:- else.
clause(HEAD, Body) :-
    ( var(HEAD) -> throw(error(instantiation_error, clause/2-1)) ; true ),
    term_to_meta(Head, HEAD),
    ( callable(Head) -> true ; throw(error(type_error(callable, Head), clause/2-1)) ),
    ( nonvar(Body), \+ callable(Body) -> throw(error(type_error(callable, Body), clause/2-2)) ; true ),
    clause_dynamic(Head),
    '$current_clauses'(Head, Root),
    '$current_instance'(Head, RawBody, Root, _, no_block),
    '$unlock_predicate'(Root),
    requalify_body(RawBody, Head, clause, Body).

:- endif.

% requalify_body(RawBody, Head, K, Body): Body is the source form of the
% compiled body RawBody of a predicate (the one of Head) of module M.
% Compilation qualifies each goal at the functor level ('M:p'), prefixes
% control constructs with 'basiccontrol:', and compiles a variable goal V
% either to 'internals:rt_module_exp'(V, goal, M, _, _, X),
% 'hiord_rt:call'(X), or (inside a control construct) to a preceding
% 'internals:rt_module_exp'(V, inside, M, _, _, X) and X in its place.
% V becomes call(V) in a stored body (K = clause) and stays V in a
% retract/1 pattern (K = pattern); X is a fresh variable of the copy,
% so it is bound to that form. A goal of module M loses its prefix; a
% goal of another module GM is written GM:G.
% (called for each goal of each clause read: the control constructs are
% recognised by indexing, by their qualified names)
% TODO: drop GM: when G alone resolves to the same predicate in M (as
%   written in the source); needs the module system's import and
%   export declarations at run time.
% (optim_comp compiles a variable goal V, or call(V), to
% 'rt_exp:rt_pgcall'(V, M), and a body known only at run time B to
% 'rt_exp:rt_pgcall'(B, M): V becomes call(V) in a stored body and stays
% V in a pattern, and B stays B)
requalify_body('basiccontrol:true', _H, _K, Out) :- !, Out = true. % (a fact)
requalify_body(RawBody, H, K, Out) :-
    ( '$unqualify_body'(RawBody, H, Out0) -> Out = Out0 % (no variable goal)
    ; requalify_body_(RawBody, H, K, Out)
    ).

requalify_body_(V, _H, _K, Out) :- var(V), !, Out = V.
requalify_body_('basiccontrol:,'(A, B), H, K, Out) :- !,
    requalify_conj(A, B, H, K, Out).
requalify_body_('basiccontrol:;'(A, B), H, K, (A1 ; B1)) :- !,
    requalify_body_(A, H, K, A1), requalify_body_(B, H, K, B1).
requalify_body_('basiccontrol:->'(A, B), H, K, (A1 -> B1)) :- !,
    requalify_body_(A, H, K, A1), requalify_body_(B, H, K, B1).
requalify_body_('basiccontrol:\\+'(A), H, K, (\+ A1)) :- !,
    requalify_body_(A, H, K, A1).
requalify_body_('hiord_rt:call'(A), H, K, call(A1)) :- !,
    requalify_body_(A, H, K, A1).
:- if(defined(optim_comp)).
requalify_body_('rt_exp:rt_pgcall'(V, _), _H, K, Out) :- !,
    ( var(V) -> metavar_form(K, V, Out) ; Out = V ).
:- endif.
requalify_body_(G, H, _K, Out) :-
    '$unqualify_goal'(G, H, Out).

requalify_conj(A, B, H, K, Out) :-
    nonvar(A), A = 'internals:rt_module_exp'(V, Mode, _, _, _, X), !,
    ( Mode == goal, nonvar(B), B = 'hiord_rt:call'(Y), X == Y ->
        metavar_form(K, V, Out)
    ; Mode == inside, var(X) ->
        metavar_form(K, V, X), requalify_body_(B, H, K, Out)
    ; requalify_body_(A, H, K, A1), requalify_body_(B, H, K, B1), Out = (A1, B1)
    ).
requalify_conj(A, B, H, K, Out) :-
    requalify_body_(A, H, K, A1), requalify_body_(B, H, K, B1), Out = (A1, B1).

metavar_form(clause, V, call(V)).
metavar_form(pattern, V, V).

% The expanded body B has no goal that is a variable (in the expanded
% form, an 'internals:rt_module_exp'/6 goal, or B itself a variable)
expanded_body(B) :- var(B), !, fail.
expanded_body('basiccontrol:,'(A, B)) :- !, expanded_body(A), expanded_body(B).
expanded_body('basiccontrol:;'(A, B)) :- !, expanded_body(A), expanded_body(B).
expanded_body('basiccontrol:->'(A, B)) :- !, expanded_body(A), expanded_body(B).
expanded_body('basiccontrol:\\+'(A)) :- !, expanded_body(A).
expanded_body('hiord_rt:call'(A)) :- !, expanded_body(A).
expanded_body('internals:rt_module_exp'(_, _, _, _, _, _)) :- !, fail.
expanded_body('rt_exp:rt_pgcall'(_, _)) :- !, fail. % (optim_comp)
expanded_body(_).

:- if(defined(optim_comp)).
:- meta_predicate clause(primitive(fact),?,?).
:- else.
:- meta_predicate clause(fact,?,?).
:- endif.
:- doc(clause(Head,Body,Ref),"Like @tt{clause(Head,Body)}, plus the
   clause is uniquely identified by @var{Ref}.").
:- pred clause(+Head,?Body,?Ref) : cgoal(Head) => (body(Body), nonvar(Ref))
   # "@var{Head} must be instantiated to an atom or a compound term.".
:- pred clause(?Head,?Body,+Ref) => (cgoal(Head), body(Body))
   # "@var{Ref} must be instantiated to a valid identifier.".

:- if(defined(optim_comp)).
clause(Head, Body, Ref) :-
    % TODO: fix! head cannot be a variable because of the meta expansion... should meta expansions be moded?
    dynamic_head(Head, access, clause/3),
    '$current_nb_ref'(Head, Body, Ref).
:- else.
clause(HEAD, Body, Ref) :-
    '$ptr_ref'(Ptr, Ref), !, 
    '$instance'(Head, Body, Ptr), 
    Head\==0,
    term_to_meta(Head, HEAD).
clause(HEAD, Body, Ref) :-
    term_to_meta(Head, HEAD),
    nonvar(Head), 
    dynamic1(Head, clause/3),
    '$current_clauses'(Head, Root), 
    '$current_instance'(Head, Body, Root, Ptr, no_block),
    '$unlock_predicate'(Root),
    '$ptr_ref'(Ptr, Ref).
:- endif.

% ---------------------------------------------------------------------------

% $clause/2 does not require the predicate to be dynamic
:- if(defined(optim_comp)).
:- meta_predicate '$clause'(primitive(fact),?).
:- else.
:- meta_predicate '$clause'(fact,?).
:- endif.

:- if(defined(optim_comp)).
'$clause'(Head, Body) :-
    nonvar(Head),
    % '$check_dynamic'(Head, clause/2),
    '$current_nb'(Head, Body).
:- else.
'$clause'(HEAD, Body) :-
    term_to_meta(Head, HEAD),
    nonvar(Head),
    % dynamic1(Head, clause/2),
    '$current_clauses'(Head, Root),
    '$current_instance'(Head, Body, Root, _, no_block),
    '$unlock_predicate'(Root).
:- endif.

% $clause/3 does not require the predicate to be dynamic
:- if(defined(optim_comp)).
:- meta_predicate '$clause'(primitive(fact),?,?).
:- else.
:- meta_predicate '$clause'(fact,?,?).
:- endif.

:- if(defined(optim_comp)).
'$clause'(Head, Body, Ref) :-
    % TODO: fix! head cannot be a variable because of the meta expansion... should meta expansions be moded?
    % '$check_dynamic'(Head, clause/3),
    '$current_nb_ref'(Head, Body, Ref).
:- else.
'$clause'(HEAD, Body, Ref) :-
    '$ptr_ref'(Ptr, Ref), !, 
    '$instance'(Head, Body, Ptr), 
    Head\==0,
    term_to_meta(Head, HEAD).
'$clause'(HEAD, Body, Ref) :-
    term_to_meta(Head, HEAD),
    nonvar(Head), 
    % dynamic1(Head, clause/3),
    '$current_clauses'(Head, Root), 
    '$current_instance'(Head, Body, Root, Ptr, no_block),
    '$unlock_predicate'(Root),
    '$ptr_ref'(Ptr, Ref).
:- endif.

% ---------------------------------------------------------------------------

:- if(defined(optim_comp)).
%
:- use_module(engine(rt_exp), ['$check_dynamic'/2, '$predicate_property'/3,
    '$define_predicate'/2]).

% The predicate of Head is dynamic; if it is static, the ISO
% permission error of Action (modify or access); fails if it is not
% defined
dynamic_head(Head, _Action, Goal) :-
    '$check_dynamic'(Head, Goal), !.
dynamic_head(Head, Action, Goal) :-
    functor(Head, MF, A),
    '$predicate_property'(MF/A, _, _),
    ( module_split(MF, _, F) -> true ; F = MF ),
    ( Action = access ->
        throw(error(permission_error(access, private_procedure, F/A), Goal))
    ; throw(error(permission_error(modify, static_procedure, F/A), Goal))
    ).

% As dynamic_head/3 for modify, but a procedure that does not exist is
% created, dynamic (to assert its first clause)
dynamic_head_new(Head, Goal) :-
    dynamic_head(Head, modify, Goal), !.
dynamic_head_new(Head, _) :-
    functor(Head, MF, A),
    '$define_predicate'(MF/A, 2'01). % (dynamic, see ensure_pred_props/6 in rt_exp.pl)
:- reexport(engine(rt_exp), [
    current_predicate/1,
    current_predicate/2,
    data/1,
    dynamic/1]).
%
:- else.
%
:- use_module(engine(runtime_control), [current_module/1, new_atom/1]).

:- export(current_predicate/1).
:- export(current_predicate/2).
:- meta_predicate current_predicate(addmodule).
:- pred current_predicate(?Spec) => predname + (iso, native)
   # "A predicate in the current module is named @var{Spec}.".

:- pred current_predicate(?Spec,?Module)
   => predname * internal_module_id + native
   # "A predicate in @var{Module} is named @var{Spec}. @var{Module}
   never is an engine module.".

current_predicate(Spec, M) :-
    current_predicate_check(Spec),
    Spec = F/A,
    current_module(M),
    module_concat(M,'',MPref),
    '$predicate_property'(P, _, _),
    functor(P, MF, A),
    atom_concat(MPref,F,MF).

% The argument must be a (possibly partial) predicate indicator: a
% variable, or Name/Arity with Name a var-or-atom and Arity a
% var-or-integer; anything else is type_error(predicate_indicator,_)
% (ISOcore#8.8.2.3). A valid-but-nonexistent indicator (e.g. an arity
% beyond max_procedure_arity) is not an error, it just fails.
current_predicate_check(Spec) :-
    ( var(Spec) -> true
    ; Spec = N/A, (var(N) ; atom(N)), (var(A) ; integer(A)) -> true
    ; throw(error(type_error(predicate_indicator, Spec), current_predicate/1-1))
    ).

:- export(dynamic/1).
:- meta_predicate dynamic(addmodule).
:- pred dynamic(+Spec) : predname.
:- doc(dynamic(Spec), "@var{Spec} is of the form @var{F}/@var{A}.  The
   predicate named @var{F} with arity @var{A} is made
   @concept{dynamic} in the current module at runtime (useful for
   predicate names generated on-the-fly).  If the predicate functor
   name @var{F} is uninstatiated, a new, unique, predicate name is
   generated at runtime.").

:- if(defined(optim_comp)).
rtexp_changed(_).
:- else.
% (see internals:'$rtexp_cache_empty'/1)
rtexp_changed(Mod) :- '$rtexp_cache_empty'(Mod).
:- endif.

dynamic(F/A, Mod) :-
    atom(F), !,
    module_concat(Mod, F, MF),
    functor(Head, MF, A), !,
    asserta_fact('$imports'(Mod, Mod, F, A, Mod)), % defines/3 in not dynamic
    rtexp_changed(Mod),
    dynamic1(Head, dynamic/2).
dynamic(F/A, Mod) :-
    var(F), !,
    new_atom(F),
    dynamic(F/A, Mod).

:- doc(doinclude, data/1). % TODO: needed?
:- export(data/1).
:- meta_predicate data(addmodule).
:- pred data(+Spec) : predname.
:- doc(data(Spec), "@var{Spec} is of the form @var{F}/@var{A}.  The
   predicate named @var{F} with arity @var{A} is made @concept{data}
   in the current module at runtime (useful for predicate names
   generated on-the-fly).  If the predicate functor name @var{F} is
   uninstatiated, a new, unique, predicate name is generated at
   runtime. ").

% By now identical to dynamic
data(F/A, Mod) :-
    atom(F), !,
    module_concat(Mod, F, MF),
    functor(Head, MF, A), !,
    asserta_fact('$imports'(Mod, Mod, F, A, Mod)), % defines/3 in not dynamic
    rtexp_changed(Mod),
    dynamic1(Head, data/2).
data(F/A, Mod) :-
    var(F), !,
    new_atom(F),
    data(F/A, Mod).

% (for clause/2: the procedure of Head is dynamic; it fails if there is
% no such procedure (which is not defined, unlike in dynamic1/2);
% reading the clauses of a static procedure is
% permission_error(access, private_procedure, F/A), F not qualified)
clause_dynamic(Head) :-
    '$predicate_property'(Head, _, Prop), !,
    ( Prop/\2 =:= 2 -> true % dynamic, xref rt_exp.c
    ; functor(Head, QF, A),
      ( module_split(QF, _, F) -> true ; F = QF ),
      throw(error(permission_error(access, private_procedure, F/A), clause/2))
    ).

% (for retract/1: as dynamic1/2, but it fails if there is no such
% procedure, which is not defined)
retract_dynamic(Head) :-
    '$predicate_property'(Head, _, Prop),
    check_dynamic(Prop, Head, retract/1).

dynamic1(F, Goal) :-
    '$predicate_property'(F, _, Prop), !,
    check_dynamic(Prop, F, Goal).
dynamic1(F, _) :-
    functor(F, Name, Ar),
    '$define_predicate'(Name/Ar, consult),
    '$set_property'(F, (dynamic)).          % xref internals.c

% The procedure of F, whose properties are Prop, is dynamic (else, the
% permission error of Goal)
check_dynamic(Prop, _, _) :- Prop/\2 =:= 2, !. % dynamic, xref rt_exp.c
check_dynamic(_, F, Goal) :-
    functor(F, QN, A),
    ( module_split(QN, _, N) -> true ; N = QN ),
    throw(error(permission_error(modify, static_procedure, N/A), Goal)).
%
:- endif.

%% Now in library(concurrency)
%% :- pred concurrent(+Spec).
%% 
%% :- doc(concurrent(F/A), "The predicate named @var{F} with arity
%% @var{A} is made @concept{concurrent} in the current module at runtime
%% (useful for predicate names generated on-the-fly).  If the predicate
%% functor name @var{F} is uninstatiated, a new, unique, predicate name
%% is generated at runtime. ").
%% 
%% 
%% concurrent(F/A, Mod) :-
%%         atom(F), !,
%%         module_concat(Mod, F, MF),
%%         functor(Head, MF, A), !,
%%         asserta_fact(imports(Mod, Mod, F, A, Mod)), % defines/3 in not dynamic
%%     concurrent1(Head, data/2).
%% concurrent(F/A, Mod) :-
%%         var(F), !,
%%         new_atom(F),
%%         concurrent(F/A, Mod).
%% 
%% 
%% concurrent1(F, Goal) :-
%%     '$predicate_property'(F, _, Prop), !,
%%     (   Prop/\2 =:= 2 -> true               % dynamic, xref rt_exp.c
%%         ;   functor(F, N, A),
%%             throw(error(permission_error(modify, static_procedure, N/A), Goal))
%%     ).
%% concurrent1(F, _) :-
%%     functor(F, Name, Ar),
%%     '$define_predicate'(Name/Ar, consult),
%%     '$set_property'(F, (concurrent)).               % xref internals.c

