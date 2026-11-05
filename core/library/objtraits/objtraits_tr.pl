:- module(objtraits_tr, [
    trait_sent/3, trait_goal/3, trait_decls/3, member_call/4,
    record_trait/3, trait_has_member/3, trait_member_spec/4,
    record_member_decl/2, check_required/1,
    record_alias/3, resolve_member/4, record_module_impl/2, module_impl/2,
    datum_clauses/6, datum_impl_clauses/4, tas_impl_clauses/4,
    datum_implements/3, clean_traits/1,
    tr_error/1,
    impl_sent/3, impl_clause/3
], [assertions, datafacts]).

:- doc(title, "Translation for objtraits").

:- doc(module, "Traits are compiled as @lib{traits} does: the member
   @tt{M/A} of the trait @tt{T} is the multifile predicate
   @tt{'T.M'/(A+1)}, whose first argument is the datum (an atom), and
   its clauses for a datum @tt{D} call the local predicate
   @tt{'<D as T>.M'/A}.  Unlike @lib{traits}, a dispatch clause exists
   only for the members that @tt{D} defines, the multifile
   @tt{'T$defined'(D, M, A)} says which ones, and the multifile
   @tt{'T$impl'(D)} says that @tt{D} implements @tt{T} (also when it
   defines no member).

   A trait is defined in a module, which exports those predicates and
   puts the trait in its @tt{.itf} (@tt{'itf$trait'(T, Members)},
   @tt{'itf$trait_alias'/2}, @tt{'itf$allow_undefined'/1}); the
   modules that implement or call it import it, and read the traits of
   their imports in pass 2 (@pred{load_imported_traits/1}): pass 1 does
   not see them, so an implementation, @tt{:- impl(T, D)} or a head
   @tt{(D as T).m(...) :- Body}, gives an entry in pass 1
   (@pred{impl_sent/3}, after the translations of other packages, so
   that e.g. fsyntax heads have their final arity), which pass 2 makes
   the clauses of the hooks of the defining module, or an error
   (@pred{impl_clause/3}).  The members that a datum must define are
   checked at the end of the module.

   A member @tt{map(M, ET)} of a trait is the member @tt{M/2}, a map from
   keys to objects that implement @tt{ET} (the defining module derives
   @tt{'ET$impl'/1} from it).  For packages that compile a module as the
   implementation of an object (e.g., bundle hooks),
   @tt{:- '$impl_module'(T, D)} says that the module implements @tt{D}
   for @tt{T}: each predicate it defines is a candidate member, made a
   member of @tt{D} in pass 2 or dropped (a helper), and
   @tt{'$elem'(M, K)} names the element @tt{K} of the map @tt{M} of
   @tt{D} (the datum @tt{D.M.K}): as a fact it declares the element, as
   a receiver (@tt{'$elem'(M, K).m(...) :- Body}, also nested) it
   defines its members.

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
   without an identity of its own (as a trait alias in Rust): a datum
   implements A if it implements each @tt{Ti}, and a member of A is
   the member of the unique @tt{Ti} that has it (no member is in two
   of them).  An alias is compile-time only; at run time it is only
   the fact @tt{'$trait_alias'(A, [T1, ..., Tn])}, for
   calls whose trait is known only at run time.

   A member is required (every datum that implements the trait in a
   module defines it, see @pred{check_required/1}) unless declared
   @tt{:- allow_undefined(Spec)}, per member (@tt{T.F/N}) or per
   trait (@tt{T}): a datum may leave the member undefined, and calls
   fail.

   For the modules that implement the traits, it keeps the traits and
   aliases declared in the module (@pred{record_trait/3},
   @pred{record_alias/3}), the traits of the module's object
   (@tt{:- impl(T)}, @pred{record_module_impl/2}), and gives the
   clauses for the definition of a member by a datum
   (@pred{datum_clauses/6}) and for a datum implementing a trait
   (@pred{datum_impl_clauses/4}).").

:- use_module(library(terms), [atom_concat/2]).
:- use_module(library(lists), [member/2, append/3]).
:- use_module(library(aggregates), [findall/3]).
:- use_module(engine(messages_basic), [message/2]).
:- use_module(library(compiler/c_itf), [module_error/0, translation_error/1,
    defines_module/2, uses/2, base_name/2, decl/2, defines_pred/3]).

% (sentence translation; the traits of Mod are kept for its goals, see
% trait_goal/3)
trait_sent(0, _, Mod) :- !,
    clean_traits(Mod),
    fail.
trait_sent(end_of_file, Clauses, Mod) :- !,
    check_required(Mod),
    ( ( current_fact(tables_here(Mod)) ; current_fact(defining_here(Mod)) ) ->
        module_tables(Mod, Tables),
        map_impl_entries(Mod, Entries),
        append(Entries, [end_of_file], Clauses0),
        append(Tables, Clauses0, Clauses)
    ; Clauses = [end_of_file]
    ).
trait_sent((:- trait_tables), Clauses, Mod) :- !,
    % the tables of the traits of Mod for objtraits_rt, from this
    % module (once; other modules that include the traits only call)
    Clauses = [],
    set_once(tables_here(Mod)),
    set_once(include_model(Mod)).
trait_sent((:- trait_calls_only), Clauses, Mod) :- !,
    % the traits included only to call them (no tables)
    Clauses = [],
    set_once(include_model(Mod)).
trait_sent((:- trait(Trait, Members)), Clauses, Mod) :- !,
    record_trait(Members, Trait, Mod),
    trait_decls(Trait, Members, Decls),
    ( current_fact(include_model(Mod)) ->
        Clauses = Decls
    ; % Mod defines Trait: its hooks exported, the trait in the .itf
      set_once(trait_owner(Trait, local, Mod)),
      set_once(defining_here(Mod)),
      trait_exports(Trait, Members, Exports),
      append(Decls, [(:- 'itf$trait'(Trait, Members))|Exports], Clauses)
    ).
trait_sent((:- trait_alias(Alias, Traits)), Clauses, Mod) :- !,
    record_alias(Alias, Traits, Mod),
    ( current_fact(include_model(Mod)) -> Clauses = []
    ; Clauses = [(:- 'itf$trait_alias'(Alias, Traits))]
    ).
trait_sent((:- Decl), Clauses, Mod) :-
    member_decl(Decl), !,
    ( record_member_decl(Decl, Mod) -> true ; true ),
    ( current_fact(include_model(Mod)) -> Clauses = []
    ; Decl = allow_undefined(Spec) -> Clauses = [(:- 'itf$allow_undefined'(Spec))]
    ; Clauses = []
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
            member_call(T1, X, H, Goal2)
        ; ( callable(H) -> functor(H, F, A), Shown = [F, '/', A] ; Shown = [~~(H)] ),
          append(['Unknown member '|Shown], [' of trait ', T, ' in a call'], Msg),
          translation_error(Msg),
          Goal2 = fail
        )
    ; Goal2 = obj_invoke(X, T, H)
    ).

% Goal: the call of the member H of the trait Trait for the datum X
member_call(Trait, X, H, Goal) :-
    H =.. [F|Args],
    mangle_member(Trait, F, NF),
    Goal =.. [NF, X|Args].

% tables_here(Mod): Mod emits the tables of its traits (:- trait_tables)
:- data tables_here/1.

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
        findall('$map_impl'(ET, T, M), (trait_def(T, Mod), trait_map(T, M, ET, Mod)), Entries)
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

member_spec(M, F, A) :- nonvar(M), M = F/A, atom(F), integer(A), !.
member_spec(M, F, 2) :- nonvar(M), M = map(F, ET), atom(F), atom(ET).

% The dispatch predicate of the member F of Trait
mangle_member(Trait, F, NF) :-
    atom_concat([Trait, '.', F], NF).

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
% trait_undef(Trait, F, A, Mod): the member F/A of Trait is allowed
% undefined (per member); undef_all(Trait, Mod): the same per trait
:- data trait_undef/4.
:- data undef_all/2.
% datum_member(Trait, F, A, Datum, Mod): Datum defines the member F/A
% of Trait in Mod (its dispatch clause and defined fact are emitted)
:- data datum_member/5.
% datum_impl(Trait, Datum, Mod): Datum implements Trait in Mod (its
% impl fact is emitted)
:- data datum_impl/3.
% trait_alias(Alias, Traits, Mod): the alias declared in Mod
:- data trait_alias/3.
% module_impl(Trait, Mod): the module's object implements Trait
% (:- impl(Trait) in Mod)
:- data module_impl/2.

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
        ( M = map(_, ET) -> assertz_fact(trait_map(Trait, F, ET, Mod)) ; true )
    ; tr_error(['Invalid member ', M, ' of trait ', Trait])
    ),
    record_members(Ms, Trait, Mod).

% trait_map(Trait, M, ET, Mod): the member M/2 of Trait is a map from
% keys to objects that implement ET (map(M, ET) in its declaration)
:- data trait_map/4.

% Declarations about members (:- Decl)
member_decl(allow_undefined(_)).

% Record :- allow_undefined(Spec) in Mod (Spec: T or T.F/N; T declared
% before); fails after an error
record_member_decl(Decl, Mod) :-
    Decl =.. [D, Spec],
    ( spec_members(Spec, Trait, FAs, Mod) -> true
    ; ( nonvar(Spec), Spec = '\6\dot'(T, F)/A -> Shown = [T, '.', F, '/', A]
      ; Shown = [~~(Spec)]
      ),
      append(['Invalid :- ', D, '('|Shown], [') (a trait or a member T.F/N declared before)'], Msg),
      tr_error(Msg),
      fail
    ),
    record_member_decl_(D, Spec, Trait, FAs, Mod).

record_member_decl_(allow_undefined, Spec, Trait, FAs, Mod) :-
    ( atom(Spec) ->
        set_once(undef_all(Trait, Mod))
    ; FAs = [F/A],
      set_once(trait_undef(Trait, F, A, Mod))
    ).

set_once(Fact) :-
    ( current_fact(Fact) -> true ; assertz_fact(Fact) ).

% The members FAs of the trait Trait named by Spec (T: all; T.F/N: F/N)
spec_members(Spec, Trait, FAs, Mod) :-
    ( atom(Spec) ->
        Trait = Spec,
        trait_def(Trait, Mod),
        findall(F/A, trait_member(Trait, F, A, Mod), FAs)
    ; nonvar(Spec), Spec = '\6\dot'(Trait, F)/A,
      atom(Trait), atom(F), integer(A),
      trait_member(Trait, F, A, Mod),
      FAs = [F/A]
    ).

% F/A of Trait is required in Mod
required_member(Trait, F, A, Mod) :-
    trait_member(Trait, F, A, Mod),
    \+ trait_undef(Trait, F, A, Mod),
    \+ undef_all(Trait, Mod).

% Errors for the required members not defined by the datums that
% implement their traits in Mod (at its end)
check_required(Mod) :-
    ( datum_impl(Trait, Datum, Mod),
      required_member(Trait, F, A, Mod),
      \+ datum_member(Trait, F, A, Datum, Mod),
      tr_error([Datum, ' implements ', Trait, ' but does not define the required member ', F, '/', A]),
      fail
    ; true
    ).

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

% :- impl(Trait) in Mod: the module's object implements Trait (Trait
% declared before); fails after an error
record_module_impl(Trait, Mod) :-
    ( \+ atom(Trait) ; \+ trait_def(Trait, Mod) ),
    !,
    tr_error(['Unknown trait ', Trait, ' in :- impl(', Trait, ')']),
    fail.
record_module_impl(Trait, Mod) :-
    ( module_impl(Trait, Mod) -> true
    ; assertz_fact(module_impl(Trait, Mod))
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

% F/A is a member of Trait in Mod
trait_member_spec(Trait, F, A, Mod) :-
    trait_member(Trait, F, A, Mod).

% Datum implements Trait in Mod (its impl fact was emitted)
datum_implements(Trait, Datum, Mod) :-
    datum_impl(Trait, Datum, Mod).

% Clauses for the definition Head :- Body of a member of Trait by
% Datum, as library(traits) compiles them: its implementation clause,
% and, the first time for the member and Datum, the dispatch clause and
% the defined fact
datum_clauses(Trait, Head, Datum, Body, Clauses, Mod) :-
    functor(Head, F, A),
    Head =.. [_|Args],
    mangle_impl(Datum, Trait, F, NF),
    Impl =.. [NF|Args],
    Clauses0 = [(Impl :- Body)],
    ( datum_member(Trait, F, A, Datum, Mod) ->
        Clauses = Clauses0
    ; assertz_fact(datum_member(Trait, F, A, Datum, Mod)),
      functor(Impl0, NF, A),
      Impl0 =.. [_|Xs],
      mangle_member(Trait, F, NM),
      Dispatch =.. [NM, Datum|Xs],
      defined_pred(Trait, DP),
      Defined =.. [DP, Datum, F, A],
      % (members of the same name, e.g., cmd/1 and cmd/2, give
      % predicates of the same name)
      Clauses = [(:- push_prolog_flag(multi_arity_warnings, off)),
                 (:- discontiguous(NF/A)), Defined, (Dispatch :- Impl0)|Clauses1],
      append(Clauses0, [(:- pop_prolog_flag(multi_arity_warnings))], Clauses1)
    ).

% Clauses for "Datum implements TA" (an alias: each of its traits;
% once for each trait and Datum)
datum_impl_clauses(TA, Datum, Clauses, Mod) :-
    alias_traits(TA, Traits, Mod),
    traits_impl_clauses(Traits, Datum, Clauses, Mod).

% (TAs: traits or aliases)
tas_impl_clauses([], _, [], _).
tas_impl_clauses([TA|TAs], Datum, Clauses, Mod) :-
    datum_impl_clauses(TA, Datum, Clauses0, Mod),
    tas_impl_clauses(TAs, Datum, Clauses1, Mod),
    append(Clauses0, Clauses1, Clauses).

traits_impl_clauses([], _, [], _).
traits_impl_clauses([T|Ts], Datum, Clauses, Mod) :-
    trait_impl_clauses(T, Datum, Clauses0, Mod),
    traits_impl_clauses(Ts, Datum, Clauses1, Mod),
    append(Clauses0, Clauses1, Clauses).

trait_impl_clauses(Trait, Datum, Clauses, Mod) :-
    ( datum_impl(Trait, Datum, Mod) ->
        Clauses = []
    ; assertz_fact(datum_impl(Trait, Datum, Mod)),
      impl_pred(Trait, IP),
      Impl =.. [IP, Datum],
      Clauses = [Impl]
    ).

% Forget the traits and definitions of Mod (at its end)
clean_traits(Mod) :-
    retractall_fact(trait_def(_, Mod)),
    retractall_fact(trait_member(_, _, _, Mod)),
    retractall_fact(trait_undef(_, _, _, Mod)),
    retractall_fact(undef_all(_, Mod)),
    retractall_fact(datum_member(_, _, _, _, Mod)),
    retractall_fact(datum_impl(_, _, Mod)),
    retractall_fact(trait_alias(_, _, Mod)),
    retractall_fact(module_impl(_, Mod)),
    retractall_fact(tables_here(Mod)),
    retractall_fact(include_model(Mod)),
    retractall_fact(defining_here(Mod)),
    retractall_fact(trait_owner(_, _, Mod)),
    retractall_fact(imported_loaded(Mod)),
    retractall_fact(entry_impl(_, _, Mod)),
    retractall_fact(entry_member(_, _, _, _, Mod)),
    retractall_fact(trait_map(_, _, _, Mod)),
    clean_impl(Mod).

% ---------------------------------------------------------------------------
% Traits defined in a module, imported by the modules that implement or
% call them

% include_model(Mod): Mod includes the declarations of the traits
% (:- trait_tables: and has their tables; :- trait_calls_only: only
% to call them), it defines none
:- data include_model/1.
% defining_here(Mod): Mod defines traits (their tables are emitted here)
:- data defining_here/1.
% trait_owner(Trait, Owner, Mod): Trait is defined in the module Owner
% (local: in Mod) and known in Mod
:- data trait_owner/3.
% imported_loaded(Mod): the traits that Mod imports are recorded
:- data imported_loaded/1.

% Record the traits, aliases and allow_undefined declarations in the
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
        ( member(_-'itf$allow_undefined'(Spec), Ds),
            ( record_member_decl(allow_undefined(Spec), Mod) -> true ; true ),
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
itf_trait_decl('itf$allow_undefined'(_)).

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
    ( atom(T), atom(D), \+ impl_module(_, _, Mod) ->
        assertz_fact(impl_module(T, D, Mod)),
        impl_decls(Mod, Decls),
        append(Decls, ['$impl_entry'(T, D)], Clauses)
    ; tr_error(['Invalid :- \'$impl_module\'(', ~~(T), ', ', ~~(D), ') (a trait and a datum, atoms; once)']),
      Clauses = []
    ).
impl_sent((:- impl(T, D)), Clauses, Mod) :- !,
    ( atom(T), atom(D) ->
        impl_decls(Mod, Decls),
        append(Decls, ['$impl_entry'(T, D)], Clauses)
    ; tr_error(['Invalid :- impl(', ~~(T), ', ', ~~(D), ') (a trait and a datum, atoms)']),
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
    nonvar(Recv), Recv = as(D, T),
    !,
    ( atom(D), atom(T), callable(M) ->
        M =.. [F|Args],
        functor(M, F, A),
        mangle_impl(D, T, F, NF),
        Impl =.. [NF|Args],
        Cl = (Impl :- B),
        ( current_fact(member_seen(D, T, F, A, Mod)) ->
            Clauses = [Cl]
        ; assertz_fact(member_seen(D, T, F, A, Mod)),
          impl_decls(Mod, Decls),
          functor(M0, F, A),
          M0 =.. [_|Xs],
          Impl0 =.. [NF|Xs],
          % (members of the same name, e.g., cmd/1 and cmd/2, give
          % predicates of the same name)
          append(Decls,
                 [(:- push_prolog_flag(multi_arity_warnings, off)),
                  (:- discontiguous(NF/A)),
                  ('$member_entry'(D, T, M0) :- Impl0),
                  Cl,
                  (:- pop_prolog_flag(multi_arity_warnings))],
                 Clauses)
        )
    ; tr_error(['Invalid head ', ~~(H), ' (expected (D as T).m(...), D and T atoms)']),
      Clauses = []
    ).

% The declarations of the entries (the first time in Mod)
impl_decls(Mod, Decls) :-
    ( current_fact(impl_here(Mod)) -> Decls = []
    ; assertz_fact(impl_here(Mod)),
      Decls = [(:- discontiguous('$impl_entry'/2)),
               (:- discontiguous('$member_entry'/3))]
    ).

clean_impl(Mod) :-
    retractall_fact(impl_here(Mod)),
    retractall_fact(member_seen(_, _, _, _, Mod)),
    retractall_fact(elem_member_seen(_, _, _, Mod)),
    retractall_fact(impl_module(_, _, Mod)).

% impl_module(T, D, Mod): Mod implements D for T (:- '$impl_module'(T, D))
:- data impl_module/3.
% elem_member_seen(Datum, F, A, Mod): the entry of the member F/A of the
% element Datum was emitted
:- data elem_member_seen/4.

% Bare heads (a module that implements its object): at the end, for each
% predicate that Mod defines (as recorded by c_itf, after every sentence
% translation, e.g., fsyntax heads), a candidate entry, which pass 2
% makes a member of the object or drops
cand_entries(Mod, Cands) :-
    ( impl_module(T, D, Mod), defines_module(Base, Mod) ->
        findall(('$cand'(D, T, H) :- H), cand_pred(Base, H), Cands)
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
%    the object at Path: the entry '$elem_entry'(D, Path, M, K);
%  - Path.m(...) :- Body (Path not empty): the clause '<Datum>.m'(...) :-
%    Body and (once) the entry '$elem_member_entry'(D, Path, m(...)) :-
%    '<Datum>.m'(...)
elem_sent(H, B, Clauses, Mod) :-
    nonvar(H),
    ( H = '$elem'(M, K) -> Path = [], Decl = M-K
    ; H = '\6\dot'(Recv, Last), elem_path(Recv, Path),
      ( nonvar(Last), Last = '$elem'(M, K) -> Decl = M-K ; true )
    ),
    !,
    ( \+ impl_module(_, _, Mod) ->
        tr_error(['An element ', ~~(H), ' with no object (:- \'$impl_module\'(T, D) before)']),
        Clauses = []
    ; impl_module(_, D, Mod),
      ( nonvar(Decl) ->
          ( B == true, Decl = M-K, atom(M), atom(K) ->
              impl_decls(Mod, Decls),
              append(Decls, ['$elem_entry'(D, Path, M, K)], Clauses)
          ; tr_error(['Invalid element ', ~~(H), ' (a fact, with atoms)']),
            Clauses = []
          )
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

% Path: the keys of a receiver '$elem'(M1, K1). ... .'$elem'(Mn, Kn)
elem_path(R, _) :- var(R), !, fail.
elem_path('$elem'(M, K), [M-K]) :- atom(M), atom(K).
elem_path('\6\dot'(R, '$elem'(M, K)), Path) :-
    atom(M), atom(K),
    elem_path(R, Path0),
    append(Path0, [M-K], Path).

% The datum at Path from D
path_datum([], D, D).
path_datum([M-K|Path], D, Datum) :-
    atom_concat([D, '.', M, '.', K], D1),
    path_datum(Path, D1, Datum).

% entry_impl(Trait, D, Mod), entry_member(Trait, F, A, D, Mod): the
% entries of Mod made in pass 2 (for the required members)
:- data entry_impl/3.
:- data entry_member/5.

% (clause translation, pass 2) The clauses of the hooks for an entry
% (of the trait's defining module if imported, see owner_head/4), or an
% error
impl_clause(clause('$impl_entry'(TA, D), _), clauses(Cls), Mod) :- !,
    load_imported_traits(Mod),
    ( known_traits(TA, Traits, Mod) ->
        impl_clauses(Traits, D, Cls, Mod)
    ; translation_error(['Unknown trait ', TA, ' in :- impl(', TA, ', ', D, ')']),
      Cls = []
    ).
impl_clause(clause('$member_entry'(D, TA, M), B), clauses(Cls), Mod) :- !,
    load_imported_traits(Mod),
    functor(M, F, A),
    ( resolve_member(TA, M, T, Mod) ->
        M =.. [_|Xs],
        mangle_member(T, F, NM),
        Dispatch =.. [NM, D|Xs],
        defined_pred(T, DP),
        Defined =.. [DP, D, F, A],
        owner_head(T, Dispatch, H1, Mod),
        owner_head(T, Defined, H2, Mod),
        set_once(entry_member(T, F, A, D, Mod)),
        Cls = [clause(H1, B), clause(H2, true)]
    ; translation_error(['Unknown member ', F, '/', A, ' of trait ', TA]),
      Cls = []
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
    ( path_traits(Path, D, Datum, Ts, Mod),
      map_trait(M, Ts, PT, _ET, Mod) ->
        path_datum([M-K], Datum, EDatum),
        functor(H, M, 2), arg(1, H, K), arg(2, H, EDatum),
        member_clauses(PT, Datum, H, true, Cls0, Mod),
        % (the element implements the trait of the map: its impl fact is
        % derived by the defining module, see map_impl_entries/2)
        map_trait(M, Ts, _, ET, Mod),
        set_once(entry_impl(ET, EDatum, Mod)),
        Cls = Cls0
    ; Cls = []
    ).
impl_clause(clause('$elem_member_entry'(D, Path, H), B), clauses(Cls), Mod) :- !,
    load_imported_traits(Mod),
    functor(H, F, A),
    ( path_traits(Path, D, Datum, [ET], Mod) ->
        ( resolve_member(ET, H, T, Mod) ->
            member_clauses(T, Datum, H, B, Cls, Mod)
        ; translation_error(['Unknown member ', F, '/', A, ' of trait ', ET]),
          Cls = []
        )
    ; Cls = []
    ).
impl_clause(clause('$map_impl'(ET, T, M), _), clauses([clause(QH, Body)]), Mod) :- !,
    % the objects of the map M of T implement ET
    load_imported_traits(Mod),
    impl_pred(ET, IP),
    H =.. [IP, X],
    owner_head(ET, H, QH, Mod),
    mangle_member(T, M, NM),
    Body =.. [NM, _, _, X].
impl_clause(clause('$impl_end', _), clauses([]), Mod) :- !,
    check_entry_required(Mod).

% The clauses of the member H (of Trait) for D: its dispatch clause with
% body B and (once for D and the member) its defined fact
member_clauses(T, D, H, B, Cls, Mod) :-
    functor(H, F, A),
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

% Datum and its traits Ts at Path from D (the traits of the module's
% object for []); an error for a member that is not a map
path_traits([], D, D, Ts, Mod) :-
    impl_entry_traits(D, Ts, Mod).
path_traits(Path, D, Datum, Ts, Mod) :-
    append(Path0, [M-K], Path), !,
    path_traits(Path0, D, Datum0, Ts0, Mod),
    map_trait(M, Ts0, _, ET, Mod),
    path_datum([M-K], Datum0, Datum),
    Ts = [ET].

% The traits of the module's object D (recorded by its '$impl_entry',
% see entry_impl/3)
impl_entry_traits(D, Ts, Mod) :-
    findall(T, entry_impl(T, D, Mod), Ts).

% PT, the trait among Ts with the map member M, of elements of ET; an
% error otherwise
map_trait(M, Ts, PT, ET, Mod) :-
    ( member(PT, Ts), trait_map(PT, M, ET, Mod) -> true
    ; ( Ts = [T0|_] -> true ; T0 = '?' ),
      translation_error(['Unknown map member ', M, ' of ', T0]),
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

% Errors for the required members not defined by the datums that
% implement their traits by entries of Mod
check_entry_required(Mod) :-
    ( entry_impl(Trait, Datum, Mod),
      required_member(Trait, F, A, Mod),
      \+ entry_member(Trait, F, A, Datum, Mod),
      translation_error([Datum, ' implements ', Trait, ' but does not define the required member ', F, '/', A]),
      fail
    ; true
    ).

% An error in the module (it stops its compilation), from a sentence
% translation (from goal translations: translation_error/1)
tr_error(Msg) :-
    message(error, Msg),
    set_fact(module_error).
