:- module(bundletraits_tr, [
    trait_sent/3, trait_decls/3,
    record_trait/3, trait_has_member/3, trait_has_children/3,
    record_alias/3, resolve_member/4, record_module_impl/3, module_impl/2,
    datum_clauses/6, datum_impl_clauses/4, clean_traits/1,
    record_kind/4, is_kind/2, kind_has_decl/2,
    declare_nested/6, is_nested/2, block_sentences/7,
    kind_has_member/2, nested_sentences/3, element_clauses/6,
    nested_member_traits/4,
    path_name/2, datum_path/3,
    tr_error/1
], [assertions, datafacts]).

:- doc(title, "Dispatch predicates of the traits of bundles").

:- doc(module, "The traits of bundle definitions (see
   @tt{bundlehooks_defs.pl}) are compiled as @lib{traits} does: the
   member @tt{M/A} of the trait @tt{T} is the multifile predicate
   @tt{'T.M'/(A+1)}, whose first argument is the datum (the full
   target of a bundle or item, e.g., @tt{'core.engine'}), and its
   clauses for a datum @tt{D} call the local predicate
   @tt{'<D as T>.M'/A}.  Unlike @lib{traits}, a dispatch clause exists
   only for the members that @tt{D} defines, the multifile
   @tt{'T$defined'(D, M, A)} says which ones, and the multifile
   @tt{'T$impl'(D)} says that @tt{D} implements @tt{T} (also when it
   defines no member).

   @pred{trait_sent/3} translates @tt{:- trait(T, Members)} into the
   declarations of those predicates, for modules that call them (e.g.,
   @tt{manifest_compiler}), and into two indirection tables, so that
   no predicate name is built at run time (multifile, so that modules
   that extend the builder contribute the entries of their traits):
   for each member @tt{M/A},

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
   the fact @tt{'$trait_alias'(A, [T1, ..., Tn])}, for readers of data
   (e.g., @tt{manifest_compiler}).

   For the modules that implement the traits (the hooks modules, see
   @tt{bundlehooks_tr}), it keeps the traits and aliases declared in
   the module (@pred{record_trait/3}, @pred{record_alias/3}) and gives
   the clauses for the definition of a member by a datum
   (@pred{datum_clauses/6}).

   It also keeps the namespace of the module's object: the kinds of
   nested objects (@tt{:- nested_decl(D, T, Opts)}: @tt{D(K)} declares
   the nested object @tt{K}, which implements @tt{T}), the nested
   objects declared (@pred{declare_nested/5}), and the sentences of a
   block @tt{D(K) @{ ... @}} (@pred{block_sentences/7}).").

:- use_module(library(terms), [atom_concat/2]).
:- use_module(library(lists), [member/2, append/3]).
:- use_module(library(aggregates), [findall/3]).
:- use_module(engine(messages_basic), [message/2]).
:- use_module(library(compiler/c_itf), [module_error/0]).

% (sentence translation)
trait_sent((:- nested_decl(_, _)), [], _Mod).
trait_sent((:- nested_decl(_, _, _)), [], _Mod).
trait_sent((:- trait(Trait, Members)), Clauses, _Mod) :-
    trait_decls(Trait, Members, Decls),
    impl_pred(Trait, IP),
    Impl =.. [IP, D],
    % (multifile: modules that extend the builder, e.g., a grade,
    % contribute the entries of their traits)
    Tables = [(:- multifile('$trait_call'/3)), (:- discontiguous('$trait_call'/3)),
              (:- multifile('$trait_defined'/3)), (:- discontiguous('$trait_defined'/3)),
              (:- multifile('$trait_impl'/2)), (:- discontiguous('$trait_impl'/2)),
              ('$trait_impl'(Trait, D) :- Impl)|Tables0],
    member_tables(Members, Trait, Tables0),
    append(Decls, Tables, Clauses).
trait_sent((:- trait_alias(Alias, Traits)), Clauses, _Mod) :-
    Clauses = [(:- discontiguous('$trait_alias'/2)),
               '$trait_alias'(Alias, Traits)].

% Clauses of '$trait_call'/3 and '$trait_defined'/3 for Members
member_tables([], _, []).
member_tables([M|Ms], Trait, Clauses) :-
    ( member_spec(M, F, A) ->
        functor(Head, F, A),
        Head =.. [_|Xs],
        mangle_member(Trait, F, NF),
        Dispatch =.. [NF, D|Xs],
        defined_pred(Trait, DP),
        Defined =.. [DP, D, F, A],
        functor(Head0, F, A),
        Clauses = [('$trait_call'(Head, Trait, D) :- Dispatch),
                   ('$trait_defined'(Head0, Trait, D) :- Defined)|Clauses0]
    ; Clauses = Clauses0
    ),
    member_tables(Ms, Trait, Clauses0).

% Decls for the dispatch predicates of the trait Trait, whose members
% are Members (F/A, or '$children'(T) for the member '$children'/2)
trait_decls(Trait, Members, Decls) :-
    defined_pred(Trait, DP),
    impl_pred(Trait, IP),
    Decls = [(:- multifile(DP/3)), (:- discontiguous(DP/3)),
             (:- multifile(IP/1)), (:- discontiguous(IP/1))|Decls0],
    member_decls(Members, Trait, Decls0).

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
member_spec(M, '$children', 2) :- nonvar(M), M = '$children'(_).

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

% trait_member(Trait, F, A, Mod), trait_children(Trait, ChildTrait,
% Mod): the trait declarations seen in Mod (see bundlehooks_defs.pl)
:- data trait_member/4.
:- data trait_children/3.
% datum_member(Trait, F, A, Datum, Mod): Datum defines the member F/A
% of Trait in Mod (its dispatch clause and defined fact are emitted)
:- data datum_member/5.
% datum_impl(Trait, Datum, Mod): Datum implements Trait in Mod (its
% impl fact is emitted)
:- data datum_impl/3.
% trait_alias(Alias, Traits, Mod): the alias declared in Mod
:- data trait_alias/3.
% module_impl(Trait, Mod): the module's object and its nested objects
% implement Trait (:- impl(Trait) in Mod)
:- data module_impl/2.

% Record the members of the trait Trait declared in Mod
record_trait([], _, _).
record_trait([M|Ms], Trait, Mod) :-
    ( nonvar(M), M = '$children'(ChildTrait) ->
        assertz_fact(trait_children(Trait, ChildTrait, Mod))
    ; member_spec(M, F, A) ->
        assertz_fact(trait_member(Trait, F, A, Mod))
    ; tr_error(['Invalid member ', M, ' of trait ', Trait])
    ),
    record_trait(Ms, Trait, Mod).

% Record the alias Alias of the traits Traits (declared before, with
% no member in two of them) declared in Mod
record_alias(Alias, Traits, Mod) :-
    ( member(T, Traits), \+ trait_member(T, _, _, Mod), \+ trait_children(T, _, Mod) ->
        tr_error(['Unknown trait ', T, ' in the alias ', Alias])
    ; member(T1, Traits), member(T2, Traits), T1 @< T2,
      trait_member(T1, F, A, Mod), trait_member(T2, F, A, Mod) ->
        tr_error(['Member ', F, '/', A, ' in the traits ', T1, ' and ', T2, ' of the alias ', Alias])
    ; assertz_fact(trait_alias(Alias, Traits, Mod))
    ).

% :- impl(Trait) in Mod: the module's object and its nested objects
% implement Trait (Trait declared before); Clauses, the impl facts of
% the nested objects declared before (those of the module's object
% and of later nested objects are emitted with them)
record_module_impl(Trait, Clauses, Mod) :-
    ( \+ atom(Trait) ; \+ trait_member(Trait, _, _, Mod), \+ trait_children(Trait, _, Mod) ),
    !,
    tr_error(['Unknown trait ', Trait, ' in :- impl(', Trait, ')']),
    Clauses = [].
record_module_impl(Trait, Clauses, Mod) :-
    ( module_impl(Trait, Mod) -> true
    ; assertz_fact(module_impl(Trait, Mod))
    ),
    findall(Item, nested_seen(Item, Mod), Items),
    items_impl_clauses(Items, Trait, Clauses, Mod).

items_impl_clauses([], _, [], _).
items_impl_clauses([Item|Items], Trait, Clauses, Mod) :-
    datum_impl_clauses(Trait, Item, Clauses0, Mod),
    items_impl_clauses(Items, Trait, Clauses1, Mod),
    append(Clauses0, Clauses1, Clauses).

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

% The member '$children' of Trait in Mod is a collection of ChildTrait
trait_has_children(Trait, ChildTrait, Mod) :-
    trait_children(Trait, ChildTrait, Mod).

% Clauses for the definition Head :- Body of a member of Trait by
% Datum (a full target), as library(traits) compiles them: its
% implementation clause, and, the first time for the member and
% Datum, the dispatch clause and the defined fact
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

% Forget the traits, definitions and nested objects of Mod (at its end)
clean_traits(Mod) :-
    retractall_fact(trait_member(_, _, _, Mod)),
    retractall_fact(trait_children(_, _, Mod)),
    retractall_fact(datum_member(_, _, _, _, Mod)),
    retractall_fact(datum_impl(_, _, Mod)),
    retractall_fact(trait_alias(_, _, Mod)),
    retractall_fact(module_impl(_, Mod)),
    retractall_fact(nested_kind(_, _, _, Mod)),
    retractall_fact(nested_seen(_, Mod)),
    retractall_fact(element_seen(_, Mod)).

% ---------------------------------------------------------------------------
% Nested objects (the namespace of the module's object)

% nested_kind(D, T, Opts, Mod): D(K) declares the object K, which
% implements T (:- nested_decl(D, T, Opts) in Mod); Opts: decl (also
% :- D(K), without a block), member(M) (K is the element K of the
% member M of the module's object, not a nested object)
:- data nested_kind/4.
% nested_seen(Datum, Mod): Datum (e.g., 'core.engine') is declared as a
% nested object in Mod
:- data nested_seen/2.
% element_seen(Datum, Mod): Datum (e.g., 'core.flag.color') is declared
% as the element of a member in Mod
:- data element_seen/2.

record_kind(D, T, Opts, Mod) :-
    assertz_fact(nested_kind(D, T, Opts, Mod)).

% D is a kind of nested objects in Mod
is_kind(D, Mod) :-
    atom(D),
    nested_kind(D, _, _, Mod), !.

% The kind D has a declaration without a block
kind_has_decl(D, Mod) :-
    nested_kind(D, _, Opts, Mod),
    member(decl, Opts), !.

% The kind D declares elements of a member
kind_has_member(D, Mod) :-
    nested_kind(D, _, Opts, Mod),
    member(member(_), Opts), !.

% Clauses for the declaration D(Path) in the object Self, and the
% Datum it declares: the nested object at Path, a child of the object
% at Path without its last name (Self or a nested object declared
% before); for a kind with member(M), the element Path (a plain key)
% of the member M of Self; fails after an error
declare_nested(Self, D, Path, Datum, Clauses, Mod) :-
    nested_kind(D, T, Opts, Mod),
    ( member(member(M), Opts) ->
        declare_element(Self, D, Path, M, T, Datum, Clauses, Mod)
    ; \+ trait_children(_, _, Mod) ->
        tr_error(['Invalid declaration ', D, '(...) at \'', Self, '\' (no trait has children)']),
        fail
    ; path_name(Path, Name) ->
        declare_nested_(Self, D, Name, T, Datum, Clauses, Mod)
    ; tr_error(['Invalid declaration ', D, '(', Path, ') at \'', Self, '\' (the path of an item, e.g., a.b)']),
      fail
    ).

declare_nested_(Self, D, Name, T, Item, Clauses, Mod) :-
    datum_path(Self, Name, Item),
    parent_datum(Item, Parent, _),
    ( \+ ( Parent = Self ; nested_seen(Parent, Mod) ) ->
        tr_error(['Invalid declaration ', D, '(', Name, ') at \'', Self, '\' (its parent is not declared before)']),
        fail
    ; gen_nested(Item, T, Self, Clauses, Mod)
    ).

% Clauses for the element Key (of kind D, implementing T) of the member
% M of Self: the fact M(Key, Self.M.Key) in Self (a member of the trait
% that has M/2) and Self.M.Key implementing T; only the latter if
% declared before
declare_element(Self, D, Key, M, T, Datum, Clauses, Mod) :-
    ( \+ atom(Key) ->
        ( path_name(Key, Name) -> true ; Name = '...' ),
        tr_error(['Invalid declaration ', D, '(', Name, ') at \'', Self, '\' (a plain name)']),
        fail
    ; \+ trait_member(_, M, 2, Mod) ->
        tr_error(['Invalid declaration ', D, '(', Key, ') at \'', Self, '\' (no trait has the member ', M, '/2)']),
        fail
    ; datum_path(Self, M, Datum0),
      datum_path(Datum0, Key, Datum),
      ( element_seen(Datum, Mod) ->
          datum_impl_clauses(T, Datum, Clauses, Mod)
      ; assertz_fact(element_seen(Datum, Mod)),
        ( trait_member(PT, M, 2, Mod) -> true ; fail ),
        Head =.. [M, Key, Datum],
        datum_clauses(PT, Head, Self, true, Clauses0, Mod),
        datum_impl_clauses(T, Datum, Clauses1, Mod),
        append(Clauses0, Clauses1, Clauses)
      )
    ).

% Clauses for the sentences (H :- B) of a block of kind D, as
% definitions by the element Datum (H a member of the trait of D)
element_clauses([], _, _, _, [], _).
element_clauses([(H :- B)|Sents], D, Datum, Self, Clauses, Mod) :-
    nested_kind(D, TA, _, Mod),
    ( resolve_member(TA, H, T, Mod) ->
        datum_clauses(T, H, Datum, B, Clauses0, Mod)
    ; functor(H, F, A),
      tr_error(['Unknown member ', F, '/', A, ' of ', TA, ' in ', Datum, ' at \'', Self, '\'']),
      Clauses0 = []
    ),
    element_clauses(Sents, D, Datum, Self, Clauses1, Mod),
    append(Clauses0, Clauses1, Clauses).

% The sentences (H :- B) of a block as definitions by the nested
% object at Path (Path.H :- B)
nested_sentences(_, [], []).
nested_sentences(Path, [(H :- B)|Sents], [('\6\dot'(Path, H) :- B)|Sents1]) :-
    nested_sentences(Path, Sents, Sents1).

% Clauses for '$children'(Key, Item) in its parent (the member of the
% trait that has children) and for Item implementing T; only the
% latter if Item was declared before (e.g., with another kind)
gen_nested(Item, _T, Self, Clauses, _Mod) :- Item == Self, !,
    Clauses = [].
gen_nested(Item, T, _Self, Clauses, Mod) :- nested_seen(Item, Mod), !,
    datum_impl_clauses(T, Item, Clauses, Mod).
gen_nested(Item, T, _Self, Clauses, Mod) :-
    parent_datum(Item, Parent, Key),
    assertz_fact(nested_seen(Item, Mod)),
    ( trait_children(PT, _, Mod) -> true ; fail ),
    datum_clauses(PT, '$children'(Key, Item), Parent, true, Clauses0, Mod),
    findall(MT, module_impl(MT, Mod), MTs),
    tas_impl_clauses([T|MTs], Item, Clauses1, Mod),
    append(Clauses0, Clauses1, Clauses).

% Datum is a nested object declared in Mod
is_nested(Datum, Mod) :-
    nested_seen(Datum, Mod), !.

% Ts: the traits that the nested object Datum implements with the
% member Head
nested_member_traits(Datum, Head, Ts, Mod) :-
    findall(T, (datum_impl(T, Datum, Mod), trait_has_member(T, Head, Mod)), Ts).

% Sentences for the block D(K) { S1. ... Sn. } (or D(K) {}) in the
% object Self: the kind D, the path K, and S1, ..., Sn as H :- B;
% fails after an error
block_sentences(Recv, Block, Self, D, Path, Sents, Mod) :-
    ( nonvar(Recv), Recv =.. [D, Path], is_kind(D, Mod) -> true
    ; tr_error(['Invalid block at \'', Self, '\' (expected D(K) { ... }, with D a kind of nested object)']),
      fail
    ),
    ( Block == '{}' -> Items = []
    ; nonvar(Block), Block = '\6\curly_block'(Items) -> true
    ; tr_error(['Invalid block ', D, '(...) at \'', Self, '\' (expected a block of clauses)']),
      fail
    ),
    block_items(Items, D, Path, Self, Sents).

block_items([], _, _, _, []).
block_items([sentence(S, _, _, _, _)|Items], D, Path, Self, Sents) :-
    ( var(S) -> Err = 'a variable'
    ; S = (:- _) -> Err = 'a declaration'
    ; ( S = (H :- B) -> true ; H = S, B = true ),
      ( var(H) -> Err = 'a variable head'
      ; H = '\6\dot'(_, _) -> Err = 'a dotted head'
      ; Sent = (H :- B)
      )
    ),
    ( var(Err) -> Sents = [Sent|Sents0]
    ; ( path_name(Path, Name) -> true ; Name = '...' ),
      tr_error(['Invalid sentence in block ', D, '(', Name, ') at \'', Self, '\' (', Err, ')']),
      Sents = Sents0
    ),
    block_items(Items, D, Path, Self, Sents0).

% Datum for a name relative to Self (e.g., '' -> 'core', engine ->
% 'core.engine'; as module_concat/3, with '.')
datum_path(Self, '', Datum) :- !, Datum = Self.
datum_path(Self, Name, Datum) :-
    atom_concat(Self, '.', Datum0),
    atom_concat(Datum0, Name, Datum).

% Name for a path (e.g., foo.bar -> 'foo.bar')
path_name(Name, Name) :- atom(Name), !.
path_name('\6\dot'(Path, Name), PathName) :- atom(Name),
    path_name(Path, PathName0),
    datum_path(PathName0, Name, PathName).

% (E.g., 'core.foo.bar' -> 'core.foo', bar; as module_split/3, with
% '.' and at the last one)
parent_datum(Item, Parent, Key) :-
    atom_codes(Item, Codes),
    append(ParentCodes, "."||Name, Codes),
    \+ member(0'., Name),
    !,
    atom_codes(Parent, ParentCodes),
    atom_codes(Key, Name).

% An error in the module (it stops its compilation)
tr_error(Msg) :-
    message(error, Msg),
    set_fact(module_error).
