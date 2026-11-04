:- module(bundlenested_tr, [
    record_children/3, trait_has_children/3,
    module_impl_items/3, clean_nested/1,
    record_kind/4, is_kind/2, kind_has_decl/2,
    declare_nested/6, is_nested/2, block_sentences/7,
    kind_has_member/2, nested_sentences/3, element_clauses/6,
    nested_member_traits/4,
    path_name/2, datum_path/3
], [assertions, datafacts]).

:- doc(title, "Nested objects of bundles").

:- doc(module, "The namespace of the object of a hooks module (see
   @tt{bundlehooks_tr}), on the traits of @lib{objtraits} (see
   @tt{objtraits_tr}): the children of a trait (@tt{:-
   trait_children(T, CT)}: the member @tt{'$children'(Key, Item)} of
   @tt{T} is a collection of nested objects that implement @tt{CT}),
   the kinds of nested objects (@tt{:- nested_decl(D, T, Opts)}:
   @tt{D(K)} declares the nested object @tt{K}, which implements
   @tt{T}), the nested objects declared (@pred{declare_nested/6}), and
   the sentences of a block @tt{D(K) @{ ... @}}
   (@pred{block_sentences/7}).").

:- use_module(library(lists), [member/2, append/3]).
:- use_module(library(aggregates), [findall/3]).
:- use_module(library(objtraits/objtraits_tr), [
    trait_has_member/3, trait_member_spec/4, resolve_member/4,
    module_impl/2, datum_clauses/6, datum_impl_clauses/4,
    tas_impl_clauses/4, datum_implements/3, tr_error/1]).

% ---------------------------------------------------------------------------
% Children of a trait

% trait_children(Trait, ChildTrait, Mod): the member '$children'/2 of
% Trait is a collection of ChildTrait (:- trait_children(Trait,
% ChildTrait) in Mod)
:- data trait_children/3.

% Record :- trait_children(Trait, ChildTrait) in Mod (Trait declared
% before, with the member '$children'/2)
record_children(Trait, ChildTrait, Mod) :-
    ( trait_member_spec(Trait, '$children', 2, Mod) ->
        assertz_fact(trait_children(Trait, ChildTrait, Mod))
    ; tr_error(['Invalid :- trait_children(', Trait, ', ', ChildTrait, ') (no trait ', Trait, ' with the member \'$children\'/2 before)'])
    ).

% The member '$children' of Trait in Mod is a collection of ChildTrait
trait_has_children(Trait, ChildTrait, Mod) :-
    trait_children(Trait, ChildTrait, Mod).

% Clauses for :- impl(Trait) in Mod (recorded, see record_module_impl/2):
% the impl facts of the nested objects declared before (those of the
% module's object and of later nested objects are emitted with them)
module_impl_items(Trait, Clauses, Mod) :-
    findall(Item, nested_seen(Item, Mod), Items),
    items_impl_clauses(Items, Trait, Clauses, Mod).

items_impl_clauses([], _, [], _).
items_impl_clauses([Item|Items], Trait, Clauses, Mod) :-
    datum_impl_clauses(Trait, Item, Clauses0, Mod),
    items_impl_clauses(Items, Trait, Clauses1, Mod),
    append(Clauses0, Clauses1, Clauses).

% Forget the children and nested objects of Mod (at its end)
clean_nested(Mod) :-
    retractall_fact(trait_children(_, _, Mod)),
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
    ; \+ trait_member_spec(_, M, 2, Mod) ->
        tr_error(['Invalid declaration ', D, '(', Key, ') at \'', Self, '\' (no trait has the member ', M, '/2)']),
        fail
    ; datum_path(Self, M, Datum0),
      datum_path(Datum0, Key, Datum),
      ( element_seen(Datum, Mod) ->
          datum_impl_clauses(T, Datum, Clauses, Mod)
      ; assertz_fact(element_seen(Datum, Mod)),
        ( trait_member_spec(PT, M, 2, Mod) -> true ; fail ),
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
    findall(T, (datum_implements(T, Datum, Mod), trait_has_member(T, Head, Mod)), Ts).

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
