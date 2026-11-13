:- module(objtraits_tr, [
    elem_block_sent/3, trait_sent/3, trait_goal/3, impl_sent/3, impl_clause/3
], [assertions, datafacts]).

:- doc(title, "Translation for objtraits").

:- doc(module, "Traits are compiled as @lib{traits} does: the member
   @tt{M/A} of the trait @tt{T} is the multifile predicate
   @tt{'T.M'/(A+1)}, whose first argument is the datum, and its clauses
   for a datum @tt{D} call the local predicate @tt{'<D as T>.M'/A}.  A
   datum is an atom, or a term of a functor @tt{F/N}
   (@tt{:- impl(T, F/N)}): a head @tt{(f(X1, ..., XN) as T).m(...)}
   defines the member for those terms (any arguments), its
   implementation @tt{'<F/N as T>.m'} gets the term as its first
   argument, and the self of a head can also be a variable bound by the
   first goal of the body (@tt{(S as T).m(...) :- S = f(...), Body}).
   Unlike @lib{traits}, a dispatch clause exists
   only for the members that @tt{D} defines, the multifile
   @tt{'T$defined'(D, M, A)} says which ones, and the multifile
   @tt{'T$impl'(D)} says that @tt{D} implements @tt{T} (also when it
   defines no member).

   A trait is defined in a module, which exports those predicates and
   puts the trait in its @tt{.itf} (@tt{'itf$trait'(T, Members)},
   @tt{'itf$trait_alias'/2}, @tt{'itf$trait_decl'/2}); the
   modules that implement or call it import it, and read the traits of
   their imports in pass 2 (@pred{load_imported_traits/1}): pass 1 does
   not see them, so an implementation, @tt{:- impl(T, D)} or a head
   @tt{(D as T).m(...) :- Body}, gives an entry in pass 1
   (@pred{impl_sent/3}, after the translations of other packages, so
   that e.g. fsyntax heads have their final arity), which pass 2 makes
   the clauses of the hooks of the defining module, or an error
   (@pred{impl_clause/3}).  The members that a datum must define are
   checked at the end of the module.

   A member of a trait can have a default definition, used by the
   datums that do not define it: in the defining module, the clauses
   @tt{(S as T).m(...) :- Body} with a variable self @tt{S} that the
   first goal of @tt{Body} does not bind (otherwise, an implementation
   for a datum with arguments, see above), @tt{S} the datum; the module
   defines and exports it as @tt{'T$default.M'/(A+1)} (the datum
   first), the @tt{.itf} has the member as @tt{default(M/A)} (emitted
   at the end of the module), and each implementing module adds, at its
   end, the dispatch clauses to it for its datums.

   A member @tt{map(M, ET)} of a trait is the member @tt{M/2}, a map from
   keys to objects that implement @tt{ET} (the defining module derives
   @tt{'ET$impl'/1} from it).  @tt{map(M, ET, Opts)} takes the options
   @tt{key_path} (the object of the key @tt{K} of the map of @tt{D} is
   @tt{D.K}, not @tt{D.M.K}) and @tt{inherit_impl} (each element also
   implements the other traits of the object that holds it, at any
   level, whether they are declared before or after the element).  For packages that compile a module as the
   implementation of an object (e.g., bundle hooks),
   @tt{:- '$impl_module'(T, D)} says that the module implements @tt{D}
   for @tt{T}: each predicate it defines is a candidate member, made a
   member of @tt{D} in pass 2 or dropped (a helper), and
   @tt{'$elem'(M, K)} names the element @tt{K} of the map @tt{M} of
   @tt{D} (the datum @tt{D.M.K}): as a fact it declares the element, as
   a receiver (@tt{'$elem'(M, K).m(...) :- Body}, also nested) it
   defines its members.  A path is a sequence of steps
   @tt{M(K)}, for @tt{'$elem'(M, K)}, and, after @tt{:- '$path_map'(M)}
   (for a map @tt{M} with the option @tt{key_path}), bare steps @tt{K},
   for @tt{'$elem'(M, K)} (e.g., @tt{a.flag(x).m(...) :- Body}).  A
   block @tt{P @{ S1. ... Sn. @}} on a path @tt{P} (with the reader
   flags @tt{read_curly_blocks} and @tt{read_postfix_blocks}) writes
   both: the element at @tt{P} and the clauses @tt{P.Si} of its members
   (@tt{P @{@}} only declares it); a sentence of a block that is a block
   @tt{Q @{ ... @}} is the block @tt{P.Q @{ ... @}}
   (@pred{elem_block_sent/3}).  A clause of an element must follow its
   declaration, and any other dotted head is an error.

   The defining module emits two indirection tables, so that no
   predicate name is built at run time (exported multifile predicates
   of @lib{objtraits_rt}, so that several modules add the entries of
   their traits): for each member @tt{M/A},

@begin{verbatim}
'$trait_call'(M(X1,...,XA), T, D) :- 'T.M'(D, X1,...,XA).
'$trait_defined'(M(_,...,_), T, D) :- 'T$defined'(D, M, A).
@end{verbatim}

   (the head first, for indexing on the member), and for the trait

@begin{verbatim}
'$trait_impl'(T, D) :- 'T$impl'(D).
@end{verbatim}

   @tt{:- trait_alias(A, [T1, ..., Tn])} names a group of traits,
   without an identity of its own: a datum
   implements A if it implements each @tt{Ti}, and a member of A is
   the member of the unique @tt{Ti} that has it (no member is in two
   of them).  An alias is compile-time only; at run time it is only
   the fact @tt{'$trait_alias'(A, [T1, ..., Tn])}, for
   calls whose trait is known only at run time.

   A member is required (every datum that implements the trait in a
   module defines it, checked at the end of the module) unless declared
   @tt{:- allow_undefined(Spec)}, per member (@tt{T.F/N}) or per
   trait (@tt{T}): a datum may leave the member undefined, and calls
   fail.

   @tt{:- meta_predicate T.F(S1, ..., SN)} (in the defining module, for
   a member @tt{F/N} declared before; other specs of the same
   declaration are those of other predicates) gives the member the
   meta-argument specs @tt{Si} (those that keep the arity: no
   @tt{addmodule}): they are the specs of its predicates (@tt{'T.F'}
   and @tt{'T$default.F'} after the datum, @tt{?}, and the local
   predicates that implement it), so that c_itf expands the
   meta-arguments of a call in the module of the caller, and those of
   the heads of the implementations and defaults in their module.  A
   call whose trait or member is known only at run time
   (@pred{obj_invoke/3}) expands them in the defining module, as
   @pred{call/N} does for the arguments that it adds.

   The spec @tt{'$elem'(M)}, for a map @tt{M} of the trait, is
   expanded by this translation, not by c_itf (which gets @tt{?}): an
   argument @tt{K1. ... .Kn} (atoms) names the element of the map
   @tt{M} at that path from the object of the module (see
   @tt{'$impl_module'}), and is its datum, in the heads of the
   implementations and in calls, as c_itf expands the specs relative
   to the module (a variable left; as written in a module with no
   object).  E.g., the items of a bundle, @tt{item_dep(engine)} for
   @tt{'core.engine'}.  (Temporary, until c_itf has the kinds relative
   to an object.)").

:- use_module(library(terms), [atom_concat/2]).
:- use_module(library(lists), [member/2, append/3, length/2]).
:- use_module(library(aggregates), [findall/3]).
:- use_module(engine(messages_basic), [message/2]).
:- use_module(library(compiler/c_itf), [module_error/0, translation_error/1,
    defines_module/2, uses/2, base_name/2, decl/2, defines_pred/3,
    meta_args/2]).

% (sentence translation, before the translations of other packages, so
% that the clauses of a block go through them) Blocks and heads on paths
% (see recv_path/3): the block P { S1. ... Sn. } is the declaration of
% the element at P and the clauses P.Si (a sentence that is a block Q {
% ... } is the block P.Q { ... }), and a head P.H with a step M(K) is
% written with '$elem'(M, K) (K is checked with the other forms of
% elements, see elem_sent/4)
elem_block_sent(Sent, Clauses, _Mod) :-
    nonvar(Sent), Sent = '\6\postfix_block'(Recv, Block), !,
    block_sents(Recv, Block, Clauses).
elem_block_sent(Sent, Clauses, _Mod) :-
    nonvar(Sent),
    ( Sent = (H :- B) -> true ; H = Sent, B = true ),
    nonvar(H), H = '\6\dot'(Recv, Hook),
    recv_path(Recv, NRecv, _), NRecv \== Recv, !,
    Clauses = [('\6\dot'(NRecv, Hook) :- B)].

% The clauses of the block Recv { ... }
block_sents(Recv, Block, Clauses) :-
    ( recv_path(Recv, NRecv, Decl) ->
        block_clauses(Block, Recv, NRecv, Clauses0),
        Clauses = [Decl|Clauses0]
    ; path_shown(Recv, Shown),
      append(['Invalid block '|Shown], [' { ... } (expected P { ... }, P a path of steps K or M(K), M an atom)'], Msg),
      tr_error(Msg),
      Clauses = []
    ).

% A path Recv of steps K (an atom, an element of the map of
% :- '$path_map'(M), see elem_path/3) or M(K) (M an atom, or
% '$elem'(M, K)): NRecv, with each step M(K) as '$elem'(M, K), and Decl,
% the declaration of its last step (NRecv0.'$elem'(M, K), or
% NRecv0.'$elem'(K) for a step K, resolved by elem_sent/4)
recv_path(R, _, _) :- var(R), !, fail.
recv_path('\6\dot'(R0, S), '\6\dot'(NR0, NS), Decl) :- !,
    recv_path(R0, NR0, _),
    recv_step(S, NS, D),
    Decl = '\6\dot'(NR0, D).
recv_path(S, NS, D) :-
    recv_step(S, NS, D).

recv_step(S, _, _) :- var(S), !, fail.
recv_step(K, K, '$elem'(K)) :- atom(K), !.
recv_step(S, S, S) :- S = '$elem'(M, _), !, atom(M).
recv_step(S, E, E) :- S =.. [M, K], atom(M), M \== as, E = '$elem'(M, K).

% Shown: how messages name the path Recv
path_shown('\6\dot'(R, S), Shown) :- nonvar(R), !,
    path_shown(R, Shown0),
    append(Shown0, ['.', ~~(S)], Shown).
path_shown(S, [~~(S)]).

% Clauses: the sentences of the block Recv { ... } (Recv as NRecv),
% without the invalid ones (an error each)
block_clauses(Block, Recv, NRecv, Clauses) :-
    ( Block == '{}' -> Items = []
    ; nonvar(Block), Block = '\6\curly_block'(Items) -> true
    ; path_shown(Recv, Shown),
      append(['Invalid block '|Shown], [' (expected a block of clauses)'], Msg),
      tr_error(Msg),
      Items = []
    ),
    block_items(Items, Recv, NRecv, Clauses).

block_items([], _, _, []).
block_items([sentence(S, _, _, _, _)|Items], Recv, NRecv, Clauses) :-
    ( nonvar(S), S = '\6\postfix_block'(Recv1, Block1) ->
        % a nested block
        path_append(Recv, Recv1, Recv2),
        block_sents(Recv2, Block1, Cls)
    ; var(S) -> Err = 'a variable'
    ; S = (:- _) -> Err = 'a declaration'
    ; ( S = (H :- B) -> true ; H = S, B = true ),
      ( var(H) -> Err = 'a variable head'
      ; H = '\6\dot'(_, _) -> Err = 'a dotted head'
      ; Cls = [('\6\dot'(NRecv, H) :- B)]
      )
    ),
    ( var(Err) -> append(Cls, Clauses0, Clauses)
    ; path_shown(Recv, Shown),
      append(['Invalid sentence in block '|Shown], [' (', Err, ')'], Msg),
      tr_error(Msg),
      Clauses = Clauses0
    ),
    block_items(Items, Recv, NRecv, Clauses0).

% The path P.Q (Q a path)
path_append(P, Q, '\6\dot'(P, Q)) :- var(Q), !. % (an error in recv_path/3)
path_append(P, '\6\dot'(Q0, S), '\6\dot'(PQ0, S)) :- !,
    path_append(P, Q0, PQ0).
path_append(P, S, '\6\dot'(P, S)).

% (sentence translation; the traits of Mod are kept for its goals, see
% trait_goal/3)
trait_sent(0, _, Mod) :- !,
    clean_traits(Mod),
    fail.
trait_sent(end_of_file, Clauses, Mod) :- !,
    % (the defaults are known at the end, see default_sent/6) the traits
    % in the .itf and the meta_predicate declarations of the defaults
    ( current_fact(defining_here(Mod)) ->
        findall((:- 'itf$trait'(T, Ms)), local_trait_itf(T, Ms, Mod), Itfs),
        findall((:- meta_predicate(DS)), default_meta_spec(DS, Mod), Metas),
        module_tables(Mod, Tables),
        map_impl_entries(Mod, Entries),
        append(Entries, [end_of_file], Clauses0),
        append(Tables, Clauses0, Clauses1),
        append(Metas, Clauses1, Clauses2),
        append(Itfs, Clauses2, Clauses)
    ; Clauses = [end_of_file]
    ).
trait_sent((:- trait(Trait, Members0)), Clauses, Mod) :- !,
    % Mod defines Trait: its hooks exported (the trait in the .itf at
    % the end)
    ( atom(Trait), source_members(Members0, Members1) ->
        dedup(Members1, Members)
    ; tr_error(['Invalid :- trait(', ~~(Trait), ', ', ~~(Members0), ') (an atom and a list of members F/N, map(M, T) or map(M, T, Opts))']),
      Members = []
    ),
    record_trait(Members, Trait, Mod),
    assertz_fact(local_trait(Trait, Members, Mod)),
    trait_decls(Trait, Members, Decls),
    set_once(trait_owner(Trait, local, Mod)),
    set_once(defining_here(Mod)),
    trait_exports(Trait, Members, Exports),
    append(Decls, Exports, Clauses).
trait_sent((:- trait_alias(Alias, Traits)), Clauses, Mod) :- !,
    record_alias(Alias, Traits, Mod),
    Clauses = [(:- 'itf$trait_alias'(Alias, Traits))].
trait_sent((:- Decl), Clauses, Mod) :-
    % a declaration about members (see member_decl/2): for each spec,
    % its .itf entry and the declarations of the predicates of the
    % members; the other specs (not of members) are kept
    nonvar(Decl), Decl =.. [Name, Specs], member_decl(Name, Own),
    comma_list(Specs, Ss),
    findall(S, (member(S, Ss), own_spec(Own, S)), OSs),
    OSs \== [], !,
    findall(S, (member(S, Ss), \+ own_spec(Own, S)), RSs),
    member_decl_sents(OSs, Name, Clauses0, Mod),
    ( RSs = [] -> Clauses = Clauses0
    ; list_comma(RSs, Rest), RDecl =.. [Name, Rest],
      Clauses = [(:- RDecl)|Clauses0]
    ).

% (goal translation) A call (X as T).H on the member H of T (a trait or
% an alias: its trait with H) for the datum X: the direct call of its
% dispatch predicate, as library(traits), or obj_invoke/3 if T or H is
% known only at run time; the traits of Mod are forgotten after its
% last goal
trait_goal(end_of_file, _, Mod) :- !,
    clean_traits(Mod),
    fail.
trait_goal(Goal, Goal2, Mod) :-
    nonvar(Goal), Goal = '\6\dot'(Recv, H),
    nonvar(Recv), Recv = as(X, T), !,
    load_imported_traits(Mod),
    ( atom(T), nonvar(H) ->
        ( resolve_member(T, H, T1, Mod) ->
            member_call(T1, X, H, Goal2, Mod)
        ; ( callable(H) -> functor(H, F, A), Shown = [F, '/', A] ; Shown = [~~(H)] ),
          append(['Unknown member '|Shown], [' of trait ', T, ' in a call'], Msg),
          translation_error(Msg),
          Goal2 = fail
        )
    ; Goal2 = obj_invoke(X, T, H)
    ).

% Goal: the call of the member H of the trait Trait for the datum X (its
% '$elem' arguments expanded, see elem_args/5)
member_call(Trait, X, H, Goal, Mod) :-
    H =.. [F|Args],
    mangle_member(Trait, F, NF),
    Goal0 =.. [NF, X|Args],
    functor(H, _, A),
    ( member_meta_spec(Trait, F, A, Goal0, Spec, Mod), has_elem_kind(Spec) ->
        elem_args(Goal0, Spec, Trait, Goal, Mod)
    ; Goal = Goal0
    ).


% The entries of the tables of objtraits_rt for the traits and aliases
% recorded in Mod (its exported multifile predicates: several modules
% add the entries of their traits), the clauses of each table together
module_tables(Mod, Clauses) :-
    findall(C, table_clause(call, Mod, C), Cs1),
    findall(C, table_clause(defined, Mod, C), Cs2),
    findall(C, table_clause(impl, Mod, C), Cs3),
    findall(C, table_clause(alias, Mod, C), Cs4),
    append(Cs1, Cs2, Cs12),
    append(Cs3, Cs4, Cs34),
    append(Cs12, Cs34, Clauses).

table_clause(call, Mod, (objtraits_rt:'$trait_call'(Head, Trait, D) :- Dispatch)) :-
    trait_def(Trait, Mod),
    trait_member(Trait, F, A, Mod),
    functor(Head, F, A),
    Head =.. [_|Xs],
    mangle_member(Trait, F, NF),
    Dispatch =.. [NF, D|Xs].
table_clause(defined, Mod, (objtraits_rt:'$trait_defined'(Head, Trait, D) :- Defined)) :-
    trait_def(Trait, Mod),
    trait_member(Trait, F, A, Mod),
    functor(Head, F, A),
    defined_pred(Trait, DP),
    Defined =.. [DP, D, F, A].
table_clause(impl, Mod, (objtraits_rt:'$trait_impl'(Trait, D) :- Impl)) :-
    trait_def(Trait, Mod),
    impl_pred(Trait, IP),
    Impl =.. [IP, D].
table_clause(alias, Mod, objtraits_rt:'$trait_alias'(Alias, Traits)) :-
    trait_alias(Alias, Traits, Mod).

% For each map member M of the traits defined in Mod, an entry for
% "the objects of the map implement its trait" (see impl_clause/3)
map_impl_entries(Mod, Entries) :-
    ( current_fact(defining_here(Mod)) ->
        findall('$map_impl'(ET, T, M), (trait_def(T, Mod), trait_map(T, M, ET, _, Mod)), Entries)
    ; Entries = []
    ).

% Decls for the dispatch predicates of the trait Trait, whose members
% are Members (F/A)
trait_decls(Trait, Members, Decls) :-
    defined_pred(Trait, DP),
    impl_pred(Trait, IP),
    Decls = [(:- multifile(DP/3)), (:- discontiguous(DP/3)),
             (:- multifile(IP/1)), (:- discontiguous(IP/1))|Decls0],
    member_decls(Members, Trait, Decls0).

% Exports of the dispatch predicates of the trait Trait (Members: F/A)
trait_exports(Trait, Members, Exports) :-
    defined_pred(Trait, DP),
    impl_pred(Trait, IP),
    Exports = [(:- export(DP/3)), (:- export(IP/1))|Exports0],
    member_exports(Members, Trait, Exports0).

member_exports([], _, []).
member_exports([M|Ms], Trait, Exports) :-
    ( member_spec(M, F, A) ->
        A1 is A + 1,
        mangle_member(Trait, F, NF),
        Exports = [(:- export(NF/A1))|Exports0]
    ; Exports = Exports0
    ),
    member_exports(Ms, Trait, Exports0).

member_decls([], _, []).
member_decls([M|Ms], Trait, Decls) :-
    ( member_spec(M, F, A) ->
        A1 is A + 1,
        mangle_member(Trait, F, NF),
        Decls = [(:- multifile(NF/A1)), (:- discontiguous(NF/A1))|Decls0]
    ; Decls = Decls0
    ),
    member_decls(Ms, Trait, Decls0).

% Ms: the members of :- trait(T, Ms) (F/N or a map; a default is a
% clause, see default_sent/6)
source_members(Ms, _) :- var(Ms), !, fail.
source_members([], []).
source_members([M|Ms0], [M|Ms]) :-
    member_spec(M, _, _), \+ M = default(_),
    source_members(Ms0, Ms).

dedup([], []).
dedup([X|Xs], Ys) :- member(X0, Xs), X0 == X, !, dedup(Xs, Ys).
dedup([X|Xs], [X|Ys]) :- dedup(Xs, Ys).

% local_trait(Trait, Members, Mod): Trait is declared in Mod with Members
:- data local_trait/3.

% The members Ms of the trait T declared in Mod, for its .itf entry: a
% member F/A with a default definition is default(F/A)
local_trait_itf(T, Ms, Mod) :-
    local_trait(T, Ms0, Mod),
    findall(M, ( member(M0, Ms0),
                 ( M0 = F/A, trait_default(T, F, A, Mod) -> M = default(F/A) ; M = M0 ) ), Ms).

% DS: the meta-argument spec of 'T$default.F' (the datum first), for
% each member F/A of a trait of Mod with a default and declared
% meta_predicate
default_meta_spec(DS, Mod) :-
    trait_default(T, F, A, Mod),
    trait_decl(meta_predicate, T, F, A, Args, Mod),
    mangle_default(T, F, DF),
    DS0 =.. [DF, ?|Args],
    c_itf_spec(DS0, DS).

% (in the module that defines Trait, a head (S as Trait).H :- B with a
% variable self S not bound by the first goal of B, see self_term/4)
% The default definition of the member H: the clause
% 'Trait$default.F'(S, X1, ..., XA) :- B, exported, and the member is
% default(F/A) in the .itf
default_sent(Self, Trait, H, B, Clauses, Mod) :-
    functor(H, F, A),
    ( trait_member(Trait, F, A, Mod) ->
        H =.. [_|Xs],
        mangle_default(Trait, F, DF),
        DH =.. [DF, Self|Xs],
        ( trait_default(Trait, F, A, Mod) ->
            Clauses = [(DH :- B)]
        ; assertz_fact(trait_default(Trait, F, A, Mod)),
          A1 is A + 1,
          Clauses = [(:- export(DF/A1)), (:- discontiguous(DF/A1)), (DH :- B)]
        )
    ; tr_error(['Unknown member ', F, '/', A, ' of trait ', Trait, ' in a default definition']),
      Clauses = []
    ).

member_spec(M, F, A) :- nonvar(M), M = F/A, atom(F), integer(A), !.
member_spec(M, F, A) :- nonvar(M), M = default(F/A), atom(F), integer(A), !.
member_spec(M, F, 2) :- nonvar(M), M = map(F, ET), atom(F), atom(ET), !.
member_spec(M, F, 2) :- nonvar(M), M = map(F, ET, Opts), atom(F), atom(ET), map_opts(Opts).

% Options of a map member: key_path (the datum of the element K of the
% map M of D is D.K, not D.M.K), inherit_impl (the element implements
% the traits of D beyond ET, see inherit_impl/4)
map_opts(Opts) :- nonvar(Opts), Opts = [], !.
map_opts([O|Os]) :- nonvar(O), map_opt(O), map_opts(Os).

map_opt(key_path).
map_opt(inherit_impl).

% The dispatch predicate of the member F of Trait
mangle_member(Trait, F, NF) :-
    atom_concat([Trait, '.', F], NF).

% The default definition of the member F of Trait
mangle_default(Trait, F, NF) :-
    atom_concat([Trait, '$default.', F], NF).

% The implementation of the member F of Trait by the datum Self
mangle_impl(Self, Trait, F, NF) :-
    atom_concat(['<', Self, ' as ', Trait, '>', '.', F], NF).

% The predicate of the members defined for each datum of Trait
defined_pred(Trait, DP) :-
    atom_concat(Trait, '$defined', DP).

% The predicate of the datums that implement Trait
impl_pred(Trait, IP) :-
    atom_concat(Trait, '$impl', IP).

% ---------------------------------------------------------------------------
% Traits declared in a module, and definitions of their members

% trait_def(Trait, Mod), trait_member(Trait, F, A, Mod): the trait
% declarations seen in Mod
:- data trait_def/2.
:- data trait_member/4.
% trait_alias(Alias, Traits, Mod): the alias declared in Mod
:- data trait_alias/3.

% Record the members of the trait Trait declared in Mod
record_trait(Ms, Trait, Mod) :-
    ( trait_def(Trait, Mod) -> true
    ; assertz_fact(trait_def(Trait, Mod))
    ),
    record_members(Ms, Trait, Mod).

record_members([], _, _).
record_members([M|Ms], Trait, Mod) :-
    ( member_spec(M, F, A) ->
        assertz_fact(trait_member(Trait, F, A, Mod)),
        ( M = map(_, ET) -> assertz_fact(trait_map(Trait, F, ET, [], Mod))
        ; M = map(_, ET, Opts) -> assertz_fact(trait_map(Trait, F, ET, Opts, Mod))
        ; M = default(_) -> assertz_fact(trait_default(Trait, F, A, Mod))
        ; true
        )
    ; tr_error(['Invalid member ', M, ' of trait ', Trait])
    ),
    record_members(Ms, Trait, Mod).

% trait_default(Trait, F, A, Mod): the member F/A of Trait has a default
% definition (default(F/A) in its members)
:- data trait_default/4.

% trait_map(Trait, M, ET, Opts, Mod): the member M/2 of Trait is a map
% from keys to objects that implement ET, a trait or an alias (map(M,
% ET, Opts) in its declaration, see map_opts/1)
:- data trait_map/5.

% ---------------------------------------------------------------------------
% Declarations about members

% member_decl(Name, Own): :- Name(S1, ..., Sn) is a declaration about
% members, in the module that defines their trait, if its specs are
% Own (all: each spec; dotted: those of the form T.X, the others are
% the declaration of other predicates); each spec names members of a
% trait declared before, in the forms of decl_form/2:
%  - allow_undefined: the members are optional (see required_member/4);
%  - meta_predicate: the meta-argument specs of the member (the same as
%    for its predicates, see member_meta_spec/6)
member_decl(allow_undefined, all).
member_decl(meta_predicate, dotted).

decl_form(allow_undefined, trait). % T: each member
decl_form(allow_undefined, pred).  % T.F/N
decl_form(meta_predicate, head).   % T.F(S1, ..., SN)

own_spec(all, _).
own_spec(dotted, S) :- nonvar(S), S = '\6\dot'(_, _).

% Cs: the elements of the conjunction C1, ..., Cn
comma_list(C, [C]) :- var(C), !.
comma_list((C, Cs0), [C|Cs]) :- !, comma_list(Cs0, Cs).
comma_list(C, [C]).

% The conjunction of the elements Cs (a list, not empty)
list_comma([C], C) :- !.
list_comma([C|Cs], (C, Cs1)) :- list_comma(Cs, Cs1).

% The clauses of the specs Ss of :- Name(...) declared in Mod: the .itf
% entry of each and the declarations of the predicates of its members
% (decl_member_sents/7); none for an invalid spec (an error)
member_decl_sents([], _, [], _).
member_decl_sents([S|Ss], Name, Clauses, Mod) :-
    ( record_member_decl(Name, S, Trait, Ms, Mod) ->
        findall(C, ( member(m(F, A, Arg), Ms),
                     decl_member_sents(Name, Trait, F, A, Arg, Cs, Mod),
                     member(C, Cs) ), Cs0),
        Clauses = [(:- 'itf$trait_decl'(Name, S))|Clauses1],
        append(Cs0, Clauses0, Clauses1)
    ; Clauses = Clauses0
    ),
    member_decl_sents(Ss, Name, Clauses0, Mod).

% trait_decl(Name, Trait, F, A, Arg, Mod): the member F/A of Trait is
% declared Name in Mod (Arg: the arguments of its spec T.F(...), or none)
:- data trait_decl/6.

% Record the spec Spec of :- Name(...) in Mod (its members Ms, of
% Trait, see spec_members/5); fails after an error
record_member_decl(Name, Spec, Trait, Ms, Mod) :-
    ( spec_members(Name, Spec, Trait, Ms, Mod) -> true
    ; ( nonvar(Spec), Spec = '\6\dot'(T, F)/A -> Shown = [T, '.', F, '/', A]
      ; nonvar(Spec), Spec = '\6\dot'(T, H) -> Shown = [T, '.', ~~(H)]
      ; Shown = [~~(Spec)]
      ),
      decl_expected(Name, Exp),
      append(['Invalid :- ', Name, '('|Shown], [') (', Exp, ')'], Msg),
      tr_error(Msg),
      fail
    ),
    ( member(m(F1, A1, Arg), Ms),
        set_once(trait_decl(Name, Trait, F1, A1, Arg, Mod)),
      fail
    ; true
    ).

decl_expected(allow_undefined, 'a trait or a member T.F/N declared before').
decl_expected(meta_predicate, 'a member T.F(S1, ..., SN) declared before, each Si a meta-argument spec that keeps the arity, or \'$elem\'(M) for a map M of T').

set_once(Fact) :-
    ( current_fact(Fact) -> true ; assertz_fact(Fact) ).

% Ms: the members m(F, A, Arg) of the trait Trait named by Spec in Mod,
% in a form of decl_form/2 for Name: T (each member, Arg none), T.F/N
% (Arg none), T.F(S1, ..., SN) (Arg [S1, ..., SN], valid for Name, see
% decl_arg/2)
spec_members(Name, Spec, Trait, Ms, Mod) :-
    nonvar(Spec),
    ( atom(Spec) -> Form = trait, Trait = Spec
    ; Spec = '\6\dot'(Trait, F)/A -> Form = pred
    ; Spec = '\6\dot'(Trait, H), callable(H) -> Form = head
    ),
    decl_form(Name, Form),
    atom(Trait), trait_def(Trait, Mod),
    ( Form = trait ->
        findall(m(F1, A1, none), trait_member(Trait, F1, A1, Mod), Ms)
    ; Form = pred ->
        atom(F), integer(A), trait_member(Trait, F, A, Mod),
        Ms = [m(F, A, none)]
    ; functor(H, F, A), trait_member(Trait, F, A, Mod),
      H =.. [_|Args], decl_arg(Name, Trait, Args, Mod),
      Ms = [m(F, A, Args)]
    ).

% (the predicates of a member keep its arguments after the datum: no
% addmodule; '$elem'(M) for a map M of the trait; the other specs are
% checked by c_itf)
decl_arg(meta_predicate, Trait, Args, Mod) :-
    \+ ( member(S, Args),
         ( var(S) ; S = addmodule(_) ; S = addterm(_)
         ; S = '$elem'(M), \+ ( atom(M), trait_map(Trait, M, _, _, Mod) )
         ) ).

% Cs: the declarations, in the defining module, of the predicates of the
% member F/A of Trait declared Name (Arg, see trait_decl/6)
decl_member_sents(meta_predicate, Trait, F, _A, Args, Cs, _Mod) :- !,
    % (the defaults, at the end: default_meta_spec/2)
    mangle_member(Trait, F, NF),
    MS0 =.. [NF, ?|Args],
    ( c_itf_spec(MS0, MS) -> Cs = [(:- meta_predicate(MS))] ; Cs = [] ).
decl_member_sents(_, _, _, _, _, [], _).

% Spec: the meta-argument spec of G, a goal of a predicate of the member
% F/A of Trait (its last A arguments are those of the member, after the
% datum or none), if F/A is declared meta_predicate in Mod
member_meta_spec(Trait, F, A, G, Spec, Mod) :-
    trait_decl(meta_predicate, Trait, F, A, Args, Mod),
    functor(G, P, N),
    K is N - A, K >= 0,
    length(Qs, K), qs(Qs),
    append(Qs, Args, Ss),
    Spec =.. [P|Ss].

qs([]).
qs([?|Qs]) :- qs(Qs).

% (pass 2, before the clauses of G, a local predicate that implements
% the member F/A of Trait in Mod) Its meta-argument spec, for the head
% expansion of its clauses by c_itf: this module knows it only from the
% .itf of the defining module, read in pass 2, after c_itf collects the
% meta_predicate declarations of Mod (end of pass 1), so it adds the
% spec to that table (c_itf:meta_args/2) itself
local_meta_spec(Trait, F, A, G, Mod) :-
    ( member_meta_spec(Trait, F, A, G, Spec, Mod) ->
        ( c_itf_spec(Spec, CSpec), \+ c_itf:meta_args(Mod, CSpec) ->
            assertz_fact(c_itf:meta_args(Mod, CSpec))
        ; true
        ),
        ( has_elem_kind(Spec) -> set_once(local_elem_spec(Spec, Trait, Mod))
        ; true
        )
    ; true
    ).

% CSpec: the spec Spec for c_itf, with the kinds that objtraits expands
% ('$elem'(M)) as ?; fails if it has no other kind
c_itf_spec(Spec, CSpec) :-
    Spec =.. [P|Ks],
    c_itf_kinds(Ks, CKs),
    member(K, CKs), K \== (?), !,
    CSpec =.. [P|CKs].

c_itf_kinds([], []).
c_itf_kinds([K|Ks], [CK|CKs]) :-
    ( elem_kind(K, _) -> CK = (?) ; CK = K ),
    c_itf_kinds(Ks, CKs).

has_elem_kind(Spec) :-
    Spec =.. [_|Ks], member(K, Ks), elem_kind(K, _), !.

% ---------------------------------------------------------------------------
% The kind '$elem'(M) (temporary: object expansion, to move into c_itf
% with the meta-argument kinds; '$' as for '$elem'(M, K))

% K is the kind '$elem'(M): a path K1. ... .Kn (atoms) of elements of
% the map M (of the trait of the member), from the object of the module
% (see module_object/2), expanded (as c_itf expands the kinds relative
% to the module: in heads and calls, a variable left) to the datum of
% that element (see elem_datum/5; each Ki an element of the map M of the
% element before); in a module with no object, left as written
elem_kind(K, M) :- nonvar(K), K = '$elem'(M).

% local_elem_spec(Spec, Trait, Mod): the local predicate of Spec (with
% '$elem' kinds) implements a member of Trait in Mod (see
% local_meta_spec/5): its heads are expanded in pass 2
:- data local_elem_spec/3.

% G with its arguments of the kind '$elem'(M) in Spec (G a goal or a
% head of a predicate of a member of Trait) expanded
elem_args(G, Spec, Trait, NG, Mod) :-
    G =.. [P|Xs], Spec =.. [_|Ks],
    elem_args_(Xs, Ks, Trait, NXs, Mod),
    NG =.. [P|NXs].

elem_args_([], [], _, [], _).
elem_args_([X|Xs], [K|Ks], Trait, [NX|NXs], Mod) :-
    ( elem_kind(K, M), nonvar(X) -> elem_arg(M, Trait, X, NX, Mod)
    ; NX = X
    ),
    elem_args_(Xs, Ks, Trait, NXs, Mod).

% NX: the datum of the element at the path X of the map M of Trait, from
% the object of Mod (X in a module with no object); an error for X not
% a path of elements
elem_arg(M, Trait, X, NX, Mod) :-
    ( \+ module_object(_, Mod) -> NX = X
    ; arg_path(X, Ks), module_object(D, Mod),
      path_elem_datum(Ks, Trait, M, D, NX0, Mod) -> NX = NX0
    ; translation_error(['Invalid element ', ~~(X), ' of the map ', M, ' of ', Trait, ' (a path K1. ... .Kn, atoms, of elements of ', M, ')']),
      NX = X
    ).

% Ks: the steps of a path K1. ... .Kn (atoms)
arg_path(K, [K]) :- atom(K), !.
arg_path(P, Ks) :-
    nonvar(P), P = '\6\dot'(P0, K), atom(K),
    arg_path(P0, Ks0),
    append(Ks0, [K], Ks).

% Datum: the element at the steps Ks of the map M of T, from D (each
% next step in the map M of a trait of the element)
path_elem_datum([], _, _, D, D, _).
path_elem_datum([K|Ks], T, M, D, Datum, Mod) :-
    trait_map(T, M, ET, Opts, Mod),
    elem_datum(Opts, D, M, K, D1),
    ( Ks = [] -> Datum = D1
    ; known_traits(ET, ETs, Mod), member(T1, ETs), trait_map(T1, M, _, _, Mod) ->
        path_elem_datum(Ks, T1, M, D1, Datum, Mod)
    ).

% F/A of Trait is required in Mod (no default, not allowed undefined)
required_member(Trait, F, A, Mod) :-
    trait_member(Trait, F, A, Mod),
    \+ trait_default(Trait, F, A, Mod),
    \+ trait_decl(allow_undefined, Trait, F, A, _, Mod).

% Record the alias Alias of the traits Traits (declared before, with
% no member in two of them) declared in Mod
record_alias(Alias, Traits, Mod) :-
    ( member(T, Traits), \+ trait_def(T, Mod) ->
        tr_error(['Unknown trait ', T, ' in the alias ', Alias])
    ; member(T1, Traits), member(T2, Traits), T1 @< T2,
      trait_member(T1, F, A, Mod), trait_member(T2, F, A, Mod) ->
        tr_error(['Member ', F, '/', A, ' in the traits ', T1, ' and ', T2, ' of the alias ', Alias])
    ; assertz_fact(trait_alias(Alias, Traits, Mod))
    ).

% The traits of TA, an alias or a trait, in Mod
alias_traits(TA, Traits, Mod) :-
    ( trait_alias(TA, Traits0, Mod) -> Traits = Traits0
    ; Traits = [TA]
    ).

% Trait is the trait of TA (an alias or a trait) that has the member
% Head in Mod (unique, see record_alias/3)
resolve_member(TA, Head, Trait, Mod) :-
    alias_traits(TA, Traits, Mod),
    member(Trait, Traits),
    trait_has_member(Trait, Head, Mod),
    !.

% Head is (the head of) a member of Trait in Mod
trait_has_member(Trait, Head, Mod) :-
    callable(Head),
    functor(Head, F, A),
    trait_member(Trait, F, A, Mod).

% Forget the traits and definitions of Mod (at its end)
clean_traits(Mod) :-
    retractall_fact(trait_def(_, Mod)),
    retractall_fact(trait_member(_, _, _, Mod)),
    retractall_fact(trait_decl(_, _, _, _, _, Mod)),
    retractall_fact(trait_alias(_, _, Mod)),
    retractall_fact(defining_here(Mod)),
    retractall_fact(trait_owner(_, _, Mod)),
    retractall_fact(imported_loaded(Mod)),
    retractall_fact(entry_impl(_, _, Mod)),
    retractall_fact(entry_member(_, _, _, _, Mod)),
    retractall_fact(elem_holder(_, _, Mod)),
    retractall_fact(trait_map(_, _, _, _, Mod)),
    retractall_fact(trait_default(_, _, _, Mod)),
    retractall_fact(local_trait(_, _, Mod)),
    clean_impl(Mod).

% ---------------------------------------------------------------------------
% Traits defined in a module, imported by the modules that implement or
% call them

% defining_here(Mod): Mod defines traits (their tables are emitted here)
:- data defining_here/1.
% trait_owner(Trait, Owner, Mod): Trait is defined in the module Owner
% (local: in Mod) and known in Mod
:- data trait_owner/3.
% imported_loaded(Mod): the traits that Mod imports are recorded
:- data imported_loaded/1.

% Record the traits, aliases and declarations about members in the
% .itf of the modules that Mod imports (once, in pass 2); a trait
% defined in two of them (or in Mod and one of them) is an error
load_imported_traits(Mod) :-
    current_fact(imported_loaded(Mod)), !.
load_imported_traits(Mod) :-
    assertz_fact(imported_loaded(Mod)),
    ( defines_module(Base, Mod) ->
        findall(OM-D, imported_decl(Base, OM, D), Ds),
        ( member(OM-'itf$trait'(T, Ms), Ds),
            load_trait(T, Ms, OM, Mod),
          fail
        ; true
        ),
        ( member(_-'itf$trait_alias'(A, Ts), Ds),
            set_once(trait_alias(A, Ts, Mod)),
          fail
        ; true
        ),
        ( member(_-'itf$trait_decl'(Name, Spec), Ds),
            ( record_member_decl(Name, Spec, _, _, Mod) -> true ; true ),
          fail
        ; true
        )
    ; true
    ).

% D, a declaration of the traits of OM, the module of an import of Base
imported_decl(Base, OM, D) :-
    uses(Base, File),
    base_name(File, IBase),
    defines_module(IBase, OM),
    decl(IBase, D),
    itf_trait_decl(D).

itf_trait_decl('itf$trait'(_, _)).
itf_trait_decl('itf$trait_alias'(_, _)).
itf_trait_decl('itf$trait_decl'(_, _)).

load_trait(T, Ms, OM, Mod) :-
    ( trait_owner(T, O, Mod) ->
        ( O == OM -> true
        ; O == local ->
            translation_error(['The trait ', T, ' is defined in this module and in the imported module ', OM])
        ; translation_error(['The trait ', T, ' is defined in two imported modules, ', O, ' and ', OM])
        )
    ; assertz_fact(trait_owner(T, OM, Mod)),
      record_trait(Ms, T, Mod)
    ).

% QH: the head H of a predicate of the trait Trait, qualified by its
% defining module (none if it is Mod)
owner_head(Trait, H, QH, Mod) :-
    ( trait_owner(Trait, O, Mod), O \== local -> QH = O:H
    ; QH = H
    ).

% ---------------------------------------------------------------------------
% Implementations: :- impl(T, D) and (D as T).m(...) :- Body

% (sentence translation, after the translations of other packages) Pass 1
% does not see the imported traits: each implementation gives an entry,
% which pass 2 makes clauses of the hooks of the trait (impl_clause/3):
%  - :- impl(T, D): the entry '$impl_entry'(T, D);
%  - (D as T).m(X1, ..., Xn) :- Body: the clause '<D as T>.m'(X1, ..., Xn)
%    :- Body, and (the first time for the member) the entry
%    '$member_entry'(D, T, m(X1, ..., Xn)) :- '<D as T>.m'(X1, ..., Xn);
%  - at the end, '$impl_end', for the checks of the required members.

% impl_here(Mod): Mod has implementations
:- data impl_here/1.
% member_seen(D, T, F, A, Mod): the entry of the member F/A of T for D
% was emitted
:- data member_seen/5.

impl_sent(0, _, Mod) :- !,
    clean_impl(Mod),
    fail.
impl_sent(end_of_file, Clauses, Mod) :- !,
    ( current_fact(impl_here(Mod)) ->
        cand_entries(Mod, Cands),
        append(Cands, ['$impl_end', end_of_file], Clauses)
    ; Clauses = [end_of_file]
    ).
impl_sent((:- '$impl_module'(T, D)), Clauses, Mod) :- !,
    % the module implements D for T: its bare heads are candidates, the
    % receiver of '$elem'(M, K) is D
    % (several, for several traits of the same D)
    ( atom(T), atom(D), impl_module(T, D, Mod) -> % (again: no effect)
        Clauses = []
    ; atom(T), atom(D), \+ ( impl_module(_, D0, Mod), D0 \== D ) ->
        assertz_fact(impl_module(T, D, Mod)),
        impl_decls(Mod, Decls),
        append(Decls, ['$impl_entry'(T, D)], Clauses)
    ; tr_error(['Invalid :- \'$impl_module\'(', ~~(T), ', ', ~~(D), ') (a trait and a datum, atoms; the same datum each time)']),
      Clauses = []
    ).
impl_sent((:- '$path_map'(M)), Clauses, Mod) :- !,
    % bare paths K1. ... .Kn are elements of the map M (checked in pass 2)
    ( atom(M), \+ ( path_map(M0, Mod), M0 \== M ) ->
        ( path_map(M, Mod) -> Clauses = []
        ; assertz_fact(path_map(M, Mod)),
          Clauses = ['$path_map_entry'(M)]
        )
    ; tr_error(['Invalid :- \'$path_map\'(', ~~(M), ') (a map member, an atom; the same each time)']),
      Clauses = []
    ).
impl_sent((:- impl(T, Spec)), Clauses, Mod) :- !,
    ( atom(T), datum_spec(Spec, D) ->
        impl_decls(Mod, Decls),
        append(Decls, ['$impl_entry'(T, D)], Clauses)
    ; tr_error(['Invalid :- impl(', ~~(T), ', ', ~~(Spec), ') (a trait, and a datum: an atom or F/N)']),
      Clauses = []
    ).
impl_sent(Sent, Clauses, Mod) :-
    % elements of maps: '$elem'(M, K), Path.'$elem'(M, K) (facts), and
    % Path.m(...) :- Body (clauses), Path a sequence of '$elem'(M, K)
    nonvar(Sent),
    ( Sent = (H :- B) -> true ; H = Sent, B = true ),
    elem_sent(H, B, Clauses, Mod),
    !.
impl_sent(Sent, Clauses, Mod) :-
    nonvar(Sent),
    ( Sent = (H :- B) -> true ; H = Sent, B = true ),
    nonvar(H), H = '\6\dot'(Recv, M),
    nonvar(Recv), Recv = as(Self0, T),
    !,
    ( atom(T), callable(M), self_term(Self0, B, Self, B1) ->
        % (the datum: the atom Self, or the most general term of Self,
        % which the implementation gets as its first argument)
        functor(Self, SF, SA), functor(D, SF, SA),
        datum_shown(D, DS),
        M =.. [F|Args],
        functor(M, F, A),
        mangle_impl(DS, T, F, NF),
        ( atom(Self) -> IArgs = Args ; IArgs = [Self|Args] ),
        Impl =.. [NF|IArgs],
        Cl = (Impl :- B1),
        ( current_fact(member_seen(D, T, F, A, Mod)) ->
            Clauses = [Cl]
        ; assertz_fact(member_seen(D, T, F, A, Mod)),
          impl_decls(Mod, Decls),
          functor(M0, F, A),
          M0 =.. [_|Xs],
          ( atom(D) -> IXs = Xs ; IXs = [D|Xs] ),
          Impl0 =.. [NF|IXs],
          functor(Impl0, _, IA), % (A+1 for a term datum, its first argument)
          % (members of the same name, e.g., cmd/1 and cmd/2, give
          % predicates of the same name)
          append(Decls,
                 [(:- push_prolog_flag(multi_arity_warnings, off)),
                  (:- discontiguous(NF/IA)),
                  ('$member_entry'(D, T, M0) :- Impl0),
                  Cl,
                  (:- pop_prolog_flag(multi_arity_warnings))],
                 Clauses)
        )
    ; var(Self0), atom(T), callable(M), trait_owner(T, local, Mod) ->
        % (not bound by the first goal) a default definition
        default_sent(Self0, T, M, B, Clauses, Mod)
    ; tr_error(['Invalid head (', ~~(Self0), ' as ', ~~(T), ').', ~~(M), ' (expected (D as T).m(...), T an atom, D an atom, a term, or a variable bound by the first goal of the body, D = f(...); a variable not bound by it only for a default, in the module that defines T)']),
      Clauses = []
    ).

impl_sent(Sent, Clauses, _Mod) :-
    % any other dotted head (it would be a plain local predicate)
    nonvar(Sent),
    ( Sent = (H :- _) -> true ; H = Sent ),
    nonvar(H), H = '\6\dot'(Recv, Hook),
    !,
    tr_error(['Invalid head ', ~~(Recv), '.', ~~(Hook), ' (expected (D as T).m(...), or M(K).m(...) for an element of a map)']),
    Clauses = [].

% D, the datum of Spec in :- impl(T, Spec): an atom (F or F/0), or the
% most general term of F/N
datum_spec(Spec, D) :- atom(Spec), !, D = Spec.
datum_spec(Spec, D) :-
    nonvar(Spec), Spec = F/N, atom(F), integer(N), N >= 0,
    functor(D, F, N).

% Shown: how names and messages show the datum D (F/N for a term)
datum_shown(D, D) :- atom(D), !.
datum_shown(D, Shown) :-
    functor(D, F, N), atom_number(NA, N),
    atom_concat([F, '/', NA], Shown).

% The self Self of a head (Self0 as T).m(...) :- B, and the body B1: Self0
% (an atom or a term), or the term of a variable Self0 bound by the first
% goal of B, Self0 = f(...) (or f(...) = Self0), not in B1
self_term(Self0, B, Self, B1) :- nonvar(Self0), !,
    datum_term(Self0),
    Self = Self0, B1 = B.
self_term(Self0, B, Self, B1) :-
    nonvar(B),
    ( B = (G, B1) -> true ; G = B, B1 = true ),
    nonvar(G), ( G = (X = Y) -> true ; fail ),
    ( X == Self0, nonvar(Y) -> Self = Y
    ; Y == Self0, nonvar(X) -> Self = X
    ),
    datum_term(Self),
    Self0 = Self.

% T is an atom or a compound term
datum_term(T) :- atom(T), !.
datum_term(T) :- nonvar(T), \+ atomic(T).

% The declarations of the entries (the first time in Mod)
impl_decls(Mod, Decls) :-
    ( current_fact(impl_here(Mod)) -> Decls = []
    ; assertz_fact(impl_here(Mod)),
      Decls = [(:- discontiguous('$impl_entry'/2)),
               (:- discontiguous('$member_entry'/3)),
               (:- discontiguous('$elem_entry'/4)),
               (:- discontiguous('$elem_member_entry'/3))]
    ).

clean_impl(Mod) :-
    retractall_fact(impl_here(Mod)),
    retractall_fact(local_elem_spec(_, _, Mod)),
    retractall_fact(member_seen(_, _, _, _, Mod)),
    retractall_fact(elem_member_seen(_, _, _, Mod)),
    retractall_fact(elem_decl(_, Mod)),
    retractall_fact(path_map(_, Mod)),
    retractall_fact(impl_module(_, _, Mod)).

% impl_module(T, D, Mod): Mod implements D for T (:- '$impl_module'(T, D))
:- data impl_module/3.

% D, the object of Mod (the same for each :- '$impl_module'(T, D))
module_object(D, Mod) :-
    impl_module(_, D, Mod), !.
% elem_member_seen(Datum, F, A, Mod): the entry of the member F/A of the
% element Datum was emitted
:- data elem_member_seen/4.
% elem_decl(Path, Mod): the element at Path (see elem_sent/4) is
% declared in Mod
:- data elem_decl/2.
% path_map(M, Mod): the bare paths of Mod are elements of the map M
% (:- '$path_map'(M))
:- data path_map/2.

% Bare heads (a module that implements its object): at the end, for each
% predicate that Mod defines (as recorded by c_itf, after every sentence
% translation, e.g., fsyntax heads), a candidate entry, which pass 2
% makes a member of the object or drops
cand_entries(Mod, Cands) :-
    ( impl_module(_, _, Mod), defines_module(Base, Mod) ->
        findall(('$cand'(D, T, H) :- H), (impl_module(T, D, Mod), cand_pred(Base, H)), Cands)
    ; Cands = []
    ).

cand_pred(Base, H) :-
    defines_pred(Base, F, A),
    \+ internal_name(F),
    functor(H, F, A).

internal_name(F) :- atom_concat('$', _, F).
internal_name(F) :- atom_concat('<', _, F).

% Elements of maps (receivers relative to the module's object D, see
% impl_module/3): Path, the keys from D, [M1-K1, ..., Mn-Kn], gives the
% datum D.M1.K1....Mn.Kn
%  - a fact Path.'$elem'(M, K) declares the element K of the map M of
%    the object at Path (declared before, if Path is not empty): the
%    entry '$elem_entry'(D, Path, M, K);
%  - Path.m(...) :- Body (Path not empty, declared before): the clause
%    '<Datum>.m'(...) :- Body and (once) the entry
%    '$elem_member_entry'(D, Path, m(...)) :- '<Datum>.m'(...)
elem_sent(H, B, Clauses, Mod) :-
    nonvar(H),
    ( H = '$elem'(M, K) -> Path = [], Decl0 = M-K
    ; H = '$elem'(K) -> Path = [], Decl0 = path(K)
    ; H = '\6\dot'(Recv, Last), elem_path(Recv, Path, Mod),
      ( nonvar(Last), Last = '$elem'(M, K) -> Decl0 = M-K
      ; nonvar(Last), Last = '$elem'(K) -> Decl0 = path(K)
      ; true
      )
    ),
    !,
    % ('$elem'(K), from a block K { ... }: the element K of the map of
    % :- '$path_map'(M))
    ( nonvar(Decl0), Decl0 = path(K0) ->
        ( path_map(M0, Mod) -> Decl = M0-K0 ; true )
    ; Decl = Decl0
    ),
    ( nonvar(Decl0), var(Decl) ->
        tr_error(['A block ', ~~(K0), ' { ... } for an element with no :- \'$path_map\'(M) before']),
        Clauses = []
    ; \+ impl_module(_, _, Mod) ->
        tr_error(['An element ', ~~(H), ' with no object (:- \'$impl_module\'(T, D) before)']),
        Clauses = []
    ; module_object(D, Mod),
      ( nonvar(Decl) ->
          ( B == true, Decl = M-K, atom(M), atom(K) ->
              ( Path \== [], \+ elem_decl(Path, Mod) ->
                  elem_shown(Path, PS, Mod),
                  elem_shown([M-K], ES, Mod),
                  tr_error(['Element ', ES, ' of ', PS, ', which is not declared before']),
                  Clauses = []
              ; append(Path, [M-K], Path1),
                elem_decl(Path1, Mod) -> % (declared again: no effect)
                  Clauses = []
              ; append(Path, [M-K], Path1),
                assertz_fact(elem_decl(Path1, Mod)),
                impl_decls(Mod, Decls),
                append(Decls, ['$elem_entry'(D, Path, M, K)], Clauses)
              )
          ; tr_error(['Invalid element ', ~~(H), ' (a fact, with atoms)']),
            Clauses = []
          )
      ; callable(Last), Path \== [], \+ elem_decl(Path, Mod) ->
          elem_shown(Path, PS, Mod),
          tr_error(['Clause for ', PS, ' with no element ', PS, ' declared before (a block ', PS, ' { ... })']),
          Clauses = []
      ; callable(Last), Path \== [] ->
          path_datum(Path, D, Datum),
          Last =.. [F|Args],
          functor(Last, F, A),
          atom_concat(['<', Datum, '>.', F], NF),
          Impl =.. [NF|Args],
          Cl = (Impl :- B),
          ( current_fact(elem_member_seen(Datum, F, A, Mod)) ->
              Clauses = [Cl]
          ; assertz_fact(elem_member_seen(Datum, F, A, Mod)),
            impl_decls(Mod, Decls),
            functor(M0, F, A),
            M0 =.. [_|Xs],
            Impl0 =.. [NF|Xs],
            append(Decls,
                   [(:- push_prolog_flag(multi_arity_warnings, off)),
                    (:- discontiguous(NF/A)),
                    ('$elem_member_entry'(D, Path, M0) :- Impl0),
                    Cl,
                    (:- pop_prolog_flag(multi_arity_warnings))],
                   Clauses)
          )
      ; tr_error(['Invalid element head ', ~~(H)]),
        Clauses = []
      )
    ).

% Path: the keys of a receiver '$elem'(M1, K1). ... .'$elem'(Mn, Kn),
% where a bare K is '$elem'(M, K) for the map M of :- '$path_map'(M)
elem_path(R, _, _) :- var(R), !, fail.
elem_path('$elem'(M, K), [M-K], _) :- !, atom(M), atom(K).
elem_path(K, [M-K], Mod) :- atom(K), !, path_map(M, Mod).
elem_path('\6\dot'(R, E), Path, Mod) :-
    nonvar(E),
    ( E = '$elem'(M, K) -> atom(M), atom(K)
    ; atom(E), path_map(M, Mod), K = E
    ),
    elem_path(R, Path0, Mod),
    append(Path0, [M-K], Path).

% Shown: how messages name the element at Path, M1(K1). ... .Mn(Kn), K
% for the map of :- '$path_map'(M)
elem_shown(Path, Shown, Mod) :-
    findall(S, ( member(M-K, Path),
                 ( path_map(M, Mod) -> S = K ; atom_concat([M, '(', K, ')'], S) ) ), Ss),
    elem_shown_(Ss, Shown).

elem_shown_([S], S) :- !.
elem_shown_([S|Ss], Shown) :-
    elem_shown_(Ss, Shown0),
    atom_concat([S, '.', Shown0], Shown).

% The datum at Path from D
path_datum([], D, D).
path_datum([M-K|Path], D, Datum) :-
    atom_concat([D, '.', M, '.', K], D1),
    path_datum(Path, D1, Datum).

% entry_impl(Trait, D, Mod), entry_member(Trait, F, A, D, Mod): the
% entries of Mod made in pass 2 (for the required members)
:- data entry_impl/3.
:- data entry_member/5.
% elem_holder(E, D, Mod): (pass 2) E is an element of D by a map with
% the option inherit_impl
:- data elem_holder/3.

% (clause translation, pass 2) The clauses of the hooks for an entry
% (of the trait's defining module if imported, see owner_head/4), or an
% error; at the start (clause(0, 0), before any clause), the
% meta-argument specs of the bare heads that are members (their entries
% follow their clauses, see cand_entries/2; the other local predicates
% of members get them at their entry, see member_clauses/6)
impl_clause(clause(0, 0), _, Mod) :- !,
    ( impl_module(T, _, Mod) ->
        load_imported_traits(Mod),
        ( defines_module(Base, Mod),
          cand_pred(Base, H),
          resolve_member(T, H, T1, Mod),
          functor(H, F, A),
            local_meta_spec(T1, F, A, H, Mod),
          fail
        ; true
        )
    ; true
    ),
    fail.
impl_clause(clause('$impl_entry'(TA, D), _), clauses(Cls), Mod) :- !,
    load_imported_traits(Mod),
    ( known_traits(TA, Traits, Mod) ->
        impl_clauses(Traits, D, Cls0, Mod),
        % (to the elements declared before, see inherit_impl/4)
        findall(E, elem_holder(E, D, Mod), Es),
        inherit_impl_elems(Es, Traits, Cls1, Mod),
        append(Cls0, Cls1, Cls)
    ; translation_error(['Unknown trait ', TA, ' in :- impl(', TA, ', ', D, ')']),
      Cls = []
    ).
impl_clause(clause('$member_entry'(D, TA, M), B), clauses(Cls), Mod) :- !,
    load_imported_traits(Mod),
    functor(M, F, A),
    ( \+ resolve_member(TA, M, _, Mod) ->
        translation_error(['Unknown member ', F, '/', A, ' of trait ', TA]),
        Cls = []
    ; \+ entry_impl(_, D, Mod) ->
        % (the entries are in the order of the source)
        datum_shown(D, DS),
        translation_error(['A head for ', DS, ' before its :- impl(T, ', DS, ')']),
        Cls = []
    ; resolve_member(TA, M, T, Mod), \+ entry_impl(T, D, Mod) ->
        datum_shown(D, DS),
        translation_error([DS, ' does not implement ', T]),
        Cls = []
    ; resolve_member(TA, M, T, Mod),
        member_clauses(T, D, M, B, Cls, Mod)
    ).
impl_clause(clause('$cand'(D, TA, H), B), clauses(Cls), Mod) :- !,
    % a member of D, or dropped (a helper)
    load_imported_traits(Mod),
    ( resolve_member(TA, H, T, Mod) ->
        member_clauses(T, D, H, B, Cls, Mod)
    ; Cls = []
    ).
impl_clause(clause('$elem_entry'(D, Path, M, K), _), clauses(Cls), Mod) :- !,
    load_imported_traits(Mod),
    ( path_traits(Path, D, Datum, Ts, Shown, Mod),
      map_trait(M, Ts, Shown, PT, ET, Opts, Mod) ->
        elem_datum(Opts, Datum, M, K, EDatum),
        functor(H, M, 2), arg(1, H, K), arg(2, H, EDatum),
        member_clauses(PT, Datum, H, true, Cls0, Mod),
        % (the element implements the trait of the map: its impl facts are
        % derived by the defining module, see map_impl_entries/2)
        ( known_traits(ET, ETs, Mod) -> true ; ETs = [] ),
        ( member(T, ETs), set_once(entry_impl(T, EDatum, Mod)), fail ; true ),
        ( member(inherit_impl, Opts) ->
            set_once(elem_holder(EDatum, Datum, Mod)),
            findall(T, entry_impl(T, Datum, Mod), HTs),
            inherit_impl(HTs, EDatum, Cls1, Mod)
        ; Cls1 = []
        ),
        append(Cls0, Cls1, Cls)
    ; Cls = []
    ).
impl_clause(clause('$elem_member_entry'(D, Path, H), B), clauses(Cls), Mod) :- !,
    load_imported_traits(Mod),
    functor(H, F, A),
    ( path_traits(Path, D, Datum, Ts, Shown, Mod) ->
        ( member(TA, Ts), resolve_member(TA, H, T, Mod) ->
            member_clauses(T, Datum, H, B, Cls, Mod)
        ; translation_error(['Unknown member ', F, '/', A, ' of trait ', Shown]),
          Cls = []
        )
    ; Cls = []
    ).
impl_clause(clause('$map_impl'(ET, T, M), _), clauses(Cls), Mod) :- !,
    % the objects of the map M of T implement ET (each trait of an alias)
    load_imported_traits(Mod),
    ( known_traits(ET, ETs, Mod) -> true ; ETs = [] ),
    findall(clause(QH, Body), map_impl_clause(ETs, T, M, QH, Body, Mod), Cls).
impl_clause(clause('$path_map_entry'(M), _), clauses([]), Mod) :- !,
    % the map of the bare paths is a key_path map of the object
    load_imported_traits(Mod),
    ( module_object(D, Mod),
      path_traits([], D, _, Ts, Shown, Mod),
      map_trait(M, Ts, Shown, _, _, Opts, Mod) ->
        ( member(key_path, Opts) -> true
        ; translation_error(['The map ', M, ' of :- \'$path_map\'(', M, ') has no option key_path'])
        )
    ; true
    ).
impl_clause(clause('$impl_end', _), clauses(Cls), Mod) :- !,
    default_clauses(Mod, Cls),
    check_entry_required(Mod).
impl_clause(clause(H, B), clauses([clause(NH, B)]), Mod) :-
    % a clause of a local predicate that implements a member with
    % '$elem' arguments (see local_meta_spec/5)
    callable(H),
    functor(H, P, N), functor(Spec, P, N),
    local_elem_spec(Spec, Trait, Mod), !,
    elem_args(H, Spec, Trait, NH, Mod).

map_impl_clause(ETs, T, M, QH, Body, Mod) :-
    member(ET, ETs),
    impl_pred(ET, IP),
    H =.. [IP, X],
    owner_head(ET, H, QH, Mod),
    mangle_member(T, M, NM),
    Body =.. [NM, _, _, X].

% The clauses of the member H (of Trait) for D: its dispatch clause with
% body B, the call of the local predicate that implements it (which
% gets its meta-argument spec here, before its clauses, see
% local_meta_spec/5), and (once for D and the member) its defined fact
member_clauses(T, D, H, B, Cls, Mod) :-
    functor(H, F, A),
    local_meta_spec(T, F, A, B, Mod),
    H =.. [_|Xs],
    mangle_member(T, F, NM),
    Dispatch =.. [NM, D|Xs],
    owner_head(T, Dispatch, H1, Mod),
    ( entry_member(T, F, A, D, Mod) ->
        Cls = [clause(H1, B)]
    ; assertz_fact(entry_member(T, F, A, D, Mod)),
      defined_pred(T, DP),
      Defined =.. [DP, D, F, A],
      owner_head(T, Defined, H2, Mod),
      Cls = [clause(H1, B), clause(H2, true)]
    ).

% Datum, the object at Path from D, its traits Ts (those of the map
% that has it, and those it implements by entries, e.g., :- impl(T,
% Datum)), and Shown, how messages name them (the trait or alias as
% declared); an error for a member that is not a map
path_traits([], D, D, Ts, Shown, Mod) :-
    findall(T, entry_impl(T, D, Mod), Ts),
    ( impl_module(Shown0, D, Mod) -> Shown = Shown0
    ; Ts = [Shown|_] -> true
    ; Shown = '?'
    ).
path_traits(Path, D, Datum, Ts, ET, Mod) :-
    append(Path0, [M-K], Path), !,
    path_traits(Path0, D, Datum0, Ts0, Shown0, Mod),
    map_trait(M, Ts0, Shown0, _, ET, Opts, Mod),
    elem_datum(Opts, Datum0, M, K, Datum),
    ( known_traits(ET, ETs, Mod) -> true ; ETs = [] ),
    findall(T, (entry_impl(T, Datum, Mod), \+ member(T, ETs)), Extra),
    append(ETs, Extra, Ts).

% The datum of the element K of the map M of D (see map_opts/1)
elem_datum(Opts, D, M, K, Datum) :-
    ( member(key_path, Opts) -> atom_concat([D, '.', K], Datum)
    ; atom_concat([D, '.', M, '.', K], Datum)
    ).

% PT, the trait among Ts with the map member M, of elements of ET (a
% trait or an alias), with the options Opts; an error otherwise (Shown:
% how the message names the traits)
map_trait(M, Ts, Shown, PT, ET, Opts, Mod) :-
    ( member(PT, Ts), trait_map(PT, M, ET, Opts, Mod) -> true
    ; translation_error(['Unknown map member ', M, ' of ', Shown]),
      fail
    ).

% Traits: the traits of TA, an alias or a trait, known in Mod
known_traits(TA, Traits, Mod) :-
    atom(TA),
    ( trait_alias(TA, Traits0, Mod) -> Traits = Traits0
    ; trait_def(TA, Mod) -> Traits = [TA]
    ).

impl_clauses([], _, [], _).
impl_clauses([T|Ts], D, [clause(QH, true)|Cls], Mod) :-
    impl_pred(T, IP),
    H =.. [IP, D],
    owner_head(T, H, QH, Mod),
    set_once(entry_impl(T, D, Mod)),
    impl_clauses(Ts, D, Cls, Mod).

% The impl facts of E for the traits Ts that it does not implement yet,
% and the same for its elements by maps with inherit_impl (E is an
% element of a map with inherit_impl of an object that implements Ts)
inherit_impl([], _, [], _).
inherit_impl([T|Ts], E, Cls, Mod) :-
    ( entry_impl(T, E, Mod) -> Cls0 = []
    ; impl_clauses([T], E, Cls1, Mod),
      findall(E1, elem_holder(E1, E, Mod), Es),
      inherit_impl_elems(Es, [T], Cls2, Mod),
      append(Cls1, Cls2, Cls0)
    ),
    inherit_impl(Ts, E, Cls3, Mod),
    append(Cls0, Cls3, Cls).

inherit_impl_elems([], _, [], _).
inherit_impl_elems([E|Es], Ts, Cls, Mod) :-
    inherit_impl(Ts, E, Cls0, Mod),
    inherit_impl_elems(Es, Ts, Cls1, Mod),
    append(Cls0, Cls1, Cls).

% For each datum D of an entry of Mod and member F/A of its trait T with
% a default that D does not define, 'T.F'(D, X1, ..., XA) :-
% 'T$default.F'(D, X1, ..., XA) and 'T$defined'(D, F, A)
default_clauses(Mod, Cls) :-
    findall(T-D, entry_impl(T, D, Mod), TDs),
    default_clauses_(TDs, Cls, Mod).

default_clauses_([], [], _).
default_clauses_([T-D|TDs], Cls, Mod) :-
    findall(F/A, ( trait_default(T, F, A, Mod), \+ entry_member(T, F, A, D, Mod) ), FAs),
    default_member_clauses(FAs, T, D, Cls0, Mod),
    default_clauses_(TDs, Cls1, Mod),
    append(Cls0, Cls1, Cls).

default_member_clauses([], _, _, [], _).
default_member_clauses([F/A|FAs], T, D, [clause(H1, QB), clause(H2, true)|Cls], Mod) :-
    functor(M, F, A), M =.. [_|Xs],
    mangle_member(T, F, NM), Dispatch =.. [NM, D|Xs],
    mangle_default(T, F, DF), Def =.. [DF, D|Xs],
    owner_head(T, Dispatch, H1, Mod),
    owner_head(T, Def, QB, Mod),
    defined_pred(T, DP), Defined =.. [DP, D, F, A],
    owner_head(T, Defined, H2, Mod),
    assertz_fact(entry_member(T, F, A, D, Mod)),
    default_member_clauses(FAs, T, D, Cls, Mod).

% Errors for the required members not defined by the datums that
% implement their traits by entries of Mod
check_entry_required(Mod) :-
    ( entry_impl(Trait, Datum, Mod),
      required_member(Trait, F, A, Mod),
      \+ entry_member(Trait, F, A, Datum, Mod),
      datum_shown(Datum, DS),
      translation_error([DS, ' implements ', Trait, ' but does not define the required member ', F, '/', A]),
      fail
    ; true
    ).

% An error in the module (it stops its compilation), from a sentence
% translation (from goal translations: translation_error/1)
tr_error(Msg) :-
    message(error, Msg),
    set_fact(module_error).
