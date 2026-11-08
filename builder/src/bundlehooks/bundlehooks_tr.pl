:- module(bundlehooks_tr, [defdep/3], [assertions, datafacts]).

:- doc(title, "Translation for bundle hooks").

:- doc(module, "A syntax layer over @lib{objtraits}: the hooks module of
   a bundle (and its @tt{Manifest.pl}, included) implements the bundle
   for the traits of the alias @tt{bundledef} (defined in
   @tt{bundledef_traits}); this sentence translation only rewrites the
   notations of hooks into the forms of @lib{objtraits}, which resolves
   them against the imported traits:

   @begin{itemize}
   @item the module: @tt{:- '$impl_module'(bundledef, Bundle)}, so that
     bare heads (@tt{lib(...)}) are members of the bundle, or helpers;
   @item items: @tt{:- nested(a.b)} and @tt{nested(a.b) @{ ... @}}
     declare the elements of the map @tt{'$children'}
     (@tt{'$elem'('$children', a).'$elem'('$children', b)}), whose
     members are defined by path heads @tt{a.b.H :- B};
   @item flags and foreign dependencies: @tt{flag(K) @{ ... @}} and
     @tt{foreign_dep(K) @{ ... @}} declare the elements of the maps
     @tt{flag} and @tt{foreign_dep} (@tt{'$elem'(flag, K)}) and their
     members, and each @tt{foreign_dep(K)} also the flag
     @tt{K.origin} (see @tt{foreign_dep_flags}); any block @tt{M(K) @{
     ... @}} is an element of the map @tt{M};
   @item @tt{:- impl(T)}: the bundle and its items also implement
     @tt{T} (e.g., the trait of a grade defined outside the builder);
   @item @tt{Manifest.pl}: its sentences, the facts of the bundle
     (@tt{(Bundle as bundledef).H}) and of its items, by the policy of
     @tt{manifest_sents}.
   @end{itemize}

   Item names in @tt{item_dep/1} and @tt{item_alias/1} are made full
   targets (relative to the bundle).").

:- use_module(library(lists), [member/2, append/3]).
:- use_module(library(aggregates), [findall/3]).
:- use_module(engine(internals), ['$bundle_srcdir'/2]).
:- use_module(engine(messages_basic), [message/2]).
:- use_module(library(compiler/c_itf), [location/1, module_error/0]).
:- use_module(ciaobld(bundlehooks/foreign_dep_flags), [foreign_dep_flag_clauses/2]).
:- use_module(ciaobld(bundlehooks/manifest_sents), [
    locate_manifest_file/2, manifest_def/2, manifest_item_def/2,
    normalize_depprop/3]).

% item_seen(Item, Mod): the item Item (e.g., 'core.engine') is declared
% in Mod
:- data item_seen/2.
% impl_trait(T, Mod): the bundle and its items implement T (:- impl(T))
:- data impl_trait/2.
% elem_seen(D, K, Mod): the element K of the map D is declared in Mod
% (a block D(K) { ... }), so that clauses D(K).H can follow
:- data elem_seen/3.
% fdep_head(K, H, Mod): a clause of the element K of the map
% foreign_dep, with head H (in its block, or as foreign_dep(K).H)
:- data fdep_head/3.
% fdep_block(K, Ds, Ind, Mod): (at the end of Mod) the element K of
% foreign_dep, with depends(Ds) ([] if none) and Ind = yes if indirect
:- data fdep_block/4.

defdep(0, _, Mod) :- !,
    clean_hooks(Mod),
    fail.
defdep(end_of_file, Clauses, Mod) :- !,
    % (the foreign_dep elements and their flags, now that all their
    % clauses are seen)
    foreign_dep_elems(Mod, Clauses0),
    check_foreign_deps(Mod),
    append(Clauses0, [end_of_file], Clauses). % (allow other translations)
defdep((:- '$bundle_manifest'), Clauses, Mod) :- !,
    % (the last sentence of the package) the module implements the
    % bundle; the Manifest.pl of the bundle, included here: before the
    % hooks
    get_bundle_name(Mod, Bundle),
    ( '$bundle_srcdir'(Bundle, Dir),
      locate_manifest_file(Dir, File) ->
        assertz_fact(manifest_file(Mod, File)),
        Clauses = [(:- '$impl_module'(bundledef, Bundle)), (:- include(File))]
    ; tr_error(['No Manifest.pl found for bundle \'', Bundle, '\' (is it registered?)']),
      Clauses = []
    ).
defdep(Sent, Clauses, Mod) :-
    in_manifest(Mod), !,
    manifest_sentence(Sent, Clauses, Mod).
defdep(Sent, Clauses, Mod) :-
    ( Sent = ('$builder_hook'(H) :- _) ; Sent = '$builder_hook'(H) ),
    !,
    get_bundle_name(Mod, Bundle),
    ( nonvar(H), H = '\6\dot'(P, H0), path_name(P, Name) -> Shown = [Name, '.', ~~(H0)]
    ; Shown = [~~(H)]
    ),
    append(['Old form \'$builder_hook\'('|Shown], [') at \'', Bundle, '\' (write H, or Path.H with :- nested(Path))'], Msg),
    tr_error(Msg),
    Clauses = [].
defdep((:- impl(T)), Clauses, Mod) :- !,
    % the bundle and its items implement T, besides bundledef
    get_bundle_name(Mod, Bundle),
    ( atom(T) ->
        ( impl_trait(T, Mod) -> Clauses = []
        ; assertz_fact(impl_trait(T, Mod)),
          findall((:- impl(T, Item)), item_seen(Item, Mod), Impls),
          Clauses = [(:- '$impl_module'(T, Bundle))|Impls]
        )
    ; tr_error(['Invalid :- impl(', ~~(T), ') at \'', Bundle, '\' (a trait)']),
      Clauses = []
    ).
defdep((:- nested(Path)), Clauses, Mod) :- !,
    declare_item(Path, Clauses, Mod).
defdep(Sent, Clauses, Mod) :-
    nonvar(Sent), Sent = '\6\postfix_block'(Recv, Block), !,
    % a block D(K) { S1. ... Sn. }: the item K (nested), or the element K
    % of the map D, and its definitions S1, ..., Sn
    get_bundle_name(Mod, Bundle),
    ( nonvar(Recv), Recv =.. [D, K], atom(D) ->
        block_clauses(Block, D, K, Bundle, Sents),
        block_sentences(D, K, Sents, Clauses, Mod)
    ; tr_error(['Invalid block at \'', Bundle, '\' (expected D(K) { ... })']),
      Clauses = []
    ).
defdep(Sent, Clauses, Mod) :-
    % a definition by an item at Path (Path.H :- B)
    ( Sent = (Head :- Body) -> true ; Head = Sent, Body = true ),
    nonvar(Head), Head = '\6\dot'(Path, Hook),
    path_name(Path, _),
    !,
    item_clause(Path, Hook, Body, Clauses, Mod).
defdep(Sent, Clauses, Mod) :-
    % a definition of an element of a map, D(K).H :- B (as in a block
    % D(K) { ... }, which must come before)
    ( Sent = (Head :- Body) -> true ; Head = Sent, Body = true ),
    nonvar(Head), Head = '\6\dot'(Recv, Hook),
    nonvar(Recv), Recv =.. [D, K], atom(D), D \== '$elem', D \== as,
    !,
    get_bundle_name(Mod, Bundle),
    ( atom(K), elem_seen(D, K, Mod) ->
        ( D == foreign_dep -> assertz_fact(fdep_head(K, Hook, Mod)) ; true ),
        Clauses = [('\6\dot'('$elem'(D, K), Hook) :- Body)]
    ; tr_error(['Clause for ', D, '(', ~~(K), ') at \'', Bundle, '\' with no block ', D, '(', ~~(K), ') { ... } before']),
      Clauses = []
    ).
defdep(Sent, Clauses, Mod) :-
    % any other head X.H (not an item path, an element D(K), or the forms
    % of objtraits): an error (it would be a plain local predicate)
    ( Sent = (Head :- _) -> true ; Head = Sent ),
    nonvar(Head), Head = '\6\dot'(Recv, Hook),
    \+ ( nonvar(Recv), ( Recv = '$elem'(_, _) ; Recv = as(_, _) ; Recv = '\6\dot'(_, '$elem'(_, _)) ) ),
    !,
    get_bundle_name(Mod, Bundle),
    tr_error(['Invalid head ', ~~(Recv), '.', ~~(Hook), ' at \'', Bundle, '\' (expected Item.H, or D(K).H after a block D(K) { ... })']),
    Clauses = [].
defdep(Sent, Clauses, Mod) :-
    % a definition by the bundle of item_dep/1 or item_alias/1 (full names)
    ( Sent = (Head :- Body) -> true ; Head = Sent, Body = true ),
    nonvar(Head), full_item_names(Head, Mod, Head2), Head2 \== Head,
    !,
    Clauses = [(Head2 :- Body)].

clean_hooks(Mod) :-
    retractall_fact(manifest_file(Mod, _)),
    retractall_fact(item_seen(_, Mod)),
    retractall_fact(impl_trait(_, Mod)),
    retractall_fact(elem_seen(_, _, Mod)),
    retractall_fact(fdep_head(_, _, Mod)),
    retractall_fact(fdep_block(_, _, _, Mod)).

% ---------------------------------------------------------------------------
% Items

% Clauses for :- nested(Path): the item at Path, a child of the item at
% Path without its last name (the bundle or an item declared before)
declare_item(Path, Clauses, Mod) :-
    get_bundle_name(Mod, Bundle),
    ( path_name(Path, Name) ->
        datum_path(Bundle, Name, Item),
        ( item_seen(Item, Mod) -> Clauses = []
        ; parent_path(Path, Parent),
          \+ ( Parent \== '', path_name(Parent, PName), datum_path(Bundle, PName, PItem),
               \+ item_seen(PItem, Mod) ) ->
            assertz_fact(item_seen(Item, Mod)),
            elem_receiver(Path, Recv),
            findall((:- impl(T, Item)), impl_trait(T, Mod), Impls),
            Clauses = [Recv|Impls]
        ; tr_error(['Invalid declaration nested(', Name, ') at \'', Bundle, '\' (its parent is not declared before)']),
          Clauses = []
        )
    ; tr_error(['Invalid declaration nested(', ~~(Path), ') at \'', Bundle, '\' (the path of an item, e.g., a.b)']),
      Clauses = []
    ).

parent_path(Name, '') :- atom(Name), !.
parent_path('\6\dot'(Parent, _), Parent).

% The receiver of the item at Path ('$elem'('$children', a).'$elem'('$children', b))
elem_receiver(Name, '$elem'('$children', Name)) :- atom(Name), !.
elem_receiver('\6\dot'(Parent, Name), '\6\dot'(R, '$elem'('$children', Name))) :-
    elem_receiver(Parent, R).

% Clauses for Path.Hook :- Body (an item declared before)
item_clause(Path, Hook, Body, Clauses, Mod) :-
    get_bundle_name(Mod, Bundle),
    path_name(Path, Name),
    datum_path(Bundle, Name, Item),
    ( item_seen(Item, Mod) ->
        elem_receiver(Path, Recv),
        full_item_names(Hook, Mod, Hook2),
        Clauses = [('\6\dot'(Recv, Hook2) :- Body)]
    ; tr_error(['Item ', Name, ' at \'', Bundle, '\' not declared (use :- nested(', Name, '))']),
      Clauses = []
    ).

% Full targets for item names in item_dep/1 and item_alias/1 (relative
% to the bundle)
full_item_names(item_dep(X), Mod, item_dep(Y)) :- path_name(X, N), !,
    get_bundle_name(Mod, Bundle),
    datum_path(Bundle, N, Y).
full_item_names(item_alias(X), Mod, item_alias(Y)) :- path_name(X, N), !,
    get_bundle_name(Mod, Bundle),
    datum_path(Bundle, N, Y).
full_item_names(Hook, _, Hook).

% ---------------------------------------------------------------------------
% Blocks and elements of maps

% Clauses for the block D(K) { Sents }
block_sentences(nested, K, Sents, Clauses, Mod) :- !,
    % (an item, and its sentences as K.H :- B)
    declare_item(K, Clauses0, Mod),
    findall(C, (member((H :- B), Sents), item_clause(K, H, B, Cs, Mod), member(C, Cs)), Clauses1),
    append(Clauses0, Clauses1, Clauses).
block_sentences(D, K, Sents, Clauses, Mod) :-
    get_bundle_name(Mod, Bundle),
    ( \+ atom(K) ->
        tr_error(['Invalid block ', D, '(', ~~(K), ') at \'', Bundle, '\' (a plain name)']),
        Clauses = []
    ; D == flag, \+ check_bundle_flag_name(K, Bundle) ->
        Clauses = []
    ; findall(('\6\dot'('$elem'(D, K), H) :- B), member((H :- B), Sents), Clauses0),
      assertz_fact(elem_seen(D, K, Mod)),
      ( D == foreign_dep -> % (checked at the end, see foreign_dep_elems/2)
          ( member((H :- _), Sents), assertz_fact(fdep_head(K, H, Mod)), fail ; true )
      ; true
      ),
      Clauses = ['$elem'(D, K)|Clauses0]
    ).

% (at the end of Mod) for each element K of foreign_dep, from all its
% clauses: its packages checked, its flag (Clauses) if it has a choice
% (a detection and a source; else fixed, see
% foreign_config:foreign_dep_mode/3), and fdep_block/4
foreign_dep_elems(Mod, Clauses) :-
    get_bundle_name(Mod, Bundle),
    findall(C, ( elem_seen(foreign_dep, K, Mod),
                 foreign_dep_elem(K, Bundle, Cs, Mod),
                 member(C, Cs) ), Clauses).

foreign_dep_elem(K, Bundle, Cs, Mod) :-
    findall(H, fdep_head(K, H, Mod), Hs),
    check_packages(K, Hs, Bundle),
    ( has_prop(Hs, [config_tool(_), pkg_config(_), cmd(_)]),
      has_prop(Hs, [source_url(_), source_url(_, _), package(_)]) ->
        foreign_dep_flag_clauses(K, Cs)
    ; Cs = []
    ),
    ( member(depends(Ds0), Hs), nonvar(Ds0) -> Ds = Ds0 ; Ds = [] ),
    ( member(indirect, Hs) -> Ind = yes ; Ind = no ),
    assertz_fact(fdep_block(K, Ds, Ind, Mod)).

% The blocks foreign_dep(K) { ... } of Mod: each depends(Ds) names
% other blocks of the bundle, with no cycles, and each indirect block
% is named by some depends(Ds)
check_foreign_deps(Mod) :-
    get_bundle_name(Mod, Bundle),
    ( % (failure-driven loop)
      fdep_block(K, Ds, _, Mod),
        ( \+ is_list_of_atoms(Ds) ->
            tr_error(['Invalid depends(', ~~(Ds), ') in foreign_dep(', K, ') at \'', Bundle, '\' (a list of names of its blocks)'])
        ; member(D, Ds), \+ fdep_block(D, _, _, Mod) ->
            tr_error(['foreign_dep(', K, ') depends on \'', D, '\', which is not a block foreign_dep(', D, ') at \'', Bundle, '\''])
        ; fdep_reaches(K, K, [], Mod) ->
            tr_error(['foreign_dep(', K, ') depends on itself (a cycle of depends/1) at \'', Bundle, '\''])
        ; fdep_block(K, _, yes, Mod),
          \+ ( fdep_block(_, Ds2, _, Mod), member(K, Ds2) ) ->
            tr_error(['foreign_dep(', K, ') is indirect but no block depends on it at \'', Bundle, '\''])
        ; true
        ),
        fail
    ; true
    ).

% Some head of Hs is one of Ps
has_prop(Hs, Ps) :-
    member(P, Ps), member(P, Hs), !.

% package(Name) clauses need build_system(M) of a package manager M,
% and such M needs package(Name) clauses
check_packages(K, Hs, Bundle) :-
    ( member(build_system(M0), Hs), atom(M0) -> M = M0 ; M = none ),
    ( has_prop(Hs, [package(_)]) ->
        ( member(M, [none, gnu_build_system, prebuilt, custom]) ->
            tr_error(['foreign_dep(', K, ') has package/1 clauses but no build_system(M) of a package manager (e.g., npm) at \'', Bundle, '\''])
        ; true
        )
    ; \+ member(M, [none, gnu_build_system, prebuilt, custom]) ->
        tr_error(['foreign_dep(', K, ') has build_system(', M, ') but no package/1 clauses at \'', Bundle, '\''])
    ; true
    ).

% K depends on L (directly or not); Seen avoids looping on other cycles
fdep_reaches(K, L, Seen, Mod) :-
    fdep_block(K, Ds, _, Mod), is_list_of_atoms(Ds),
    member(D, Ds), \+ member(D, Seen),
    ( D == L -> true ; fdep_reaches(D, L, [D|Seen], Mod) ).

is_list_of_atoms(Xs) :- nonvar(Xs), Xs = [], !.
is_list_of_atoms(Xs) :- nonvar(Xs), Xs = [X|Xs1], atom(X), is_list_of_atoms(Xs1).

check_bundle_flag_name(Name, _M) :-
    atom(Name), valid_bundle_flag_name(Name), !.
check_bundle_flag_name(Name, M) :-
    tr_error(['Invalid bundle flag name \'', ~~(Name), '\' at \'', M, '\' (it must match [a-z][0-9a-z_]*)']),
    fail.

% matches [a-z][0-9a-z_]* (so that the name can be exported to other tools)
% TODO: an alternative is to ask for a specific name in such cases
valid_bundle_flag_name(Name) :-
    atom_codes(Name, NameC),
    valid_codes(NameC).

valid_codes([X|Xs]) :- alpha(X), valid_codes_(Xs).

valid_codes_([]).
valid_codes_([X|Xs]) :- ualphanum(X), valid_codes_(Xs).

alpha(X) :- X >= 0'a, X =< 0'z.

ualphanum(0'_) :- !.
ualphanum(X) :- X >= 0'a, X =< 0'z.
ualphanum(X) :- X >= 0'0, X =< 0'9.

% ---------------------------------------------------------------------------
% The sentences of Manifest.pl (data), included in the hooks module of
% the bundle: each a fact of the bundle ((Bundle as bundledef).H, an
% unknown member is an error) or of an item (Path.H, its items declared
% if new), except that depends/1 gives one dep/2 per dependency; only
% the sentences of manifest_sents are allowed

% manifest_file(Mod, File): File, the Manifest.pl included in Mod
:- data manifest_file/2.

% The current sentence of Mod is one of its Manifest.pl
in_manifest(Mod) :-
    current_fact(manifest_file(Mod, File)),
    location(Loc), nonvar(Loc),
    Loc = loc(Src, _, _),
    Src == File.

manifest_sentence(Sent, Clauses, Mod) :- var(Sent), !,
    manifest_error(['A variable is not a valid sentence'], Mod),
    Clauses = [].
manifest_sentence((:- bundle(B)), Clauses, Mod) :- !,
    get_bundle_name(Mod, Bundle),
    ( B == Bundle -> true
    ; manifest_error(['Mismatch in bundle name ', ~~(B), ' (expected ', Bundle, ')'], Mod)
    ),
    Clauses = [].
manifest_sentence(depends(Deps), Clauses, Mod) :- !,
    ( nonvar(Deps), dep_clauses(Deps, Clauses, Mod) -> true
    ; manifest_error(['Invalid depends/1 (a list of D or D-Props)'], Mod),
      Clauses = []
    ).
manifest_sentence(Sent, Clauses, Mod) :- Sent = '\6\dot'(Path, Def), !,
    ( nonvar(Def), path_prefixes(Path, Prefixes) ->
        ( manifest_item_sent(Def) ->
            declare_items(Prefixes, Clauses0, Mod),
            item_clause(Path, Def, true, Clauses1, Mod),
            append(Clauses0, Clauses1, Clauses)
        ; manifest_error(['Unknown sentence ', ~~(Def), ' for an item'], Mod),
          Clauses = []
        )
    ; manifest_error(['Invalid item path'], Mod),
      Clauses = []
    ).
manifest_sentence(Sent, Clauses, Mod) :- manifest_def(Sent, _), !,
    bundle_fact(Sent, Clauses, Mod).
manifest_sentence(Sent, Clauses, Mod) :-
    manifest_error(['Unknown sentence ', ~~(Sent)], Mod),
    Clauses = [].

manifest_item_sent(Def) :- manifest_item_def(Def, _), !.
manifest_item_sent(item_dep(_)).
manifest_item_sent(item_alias(_)).

% A fact of the bundle, as a member of bundledef
bundle_fact(Sent, ['\6\dot'(as(Bundle, bundledef), Sent2)], Mod) :-
    get_bundle_name(Mod, Bundle),
    full_item_names(Sent, Mod, Sent2).

dep_clauses([], [], _).
dep_clauses([DepProps|Deps], Clauses, Mod) :-
    nonvar(DepProps),
    normalize_depprop(DepProps, Dep, Props),
    bundle_fact(dep(Dep, Props), Clauses0, Mod),
    dep_clauses(Deps, Clauses1, Mod),
    append(Clauses0, Clauses1, Clauses).

% Declare each item of the path (declaring one again has no effect)
declare_items([], [], _).
declare_items([Path|Paths], Clauses, Mod) :-
    declare_item(Path, Clauses0, Mod),
    declare_items(Paths, Clauses1, Mod),
    append(Clauses0, Clauses1, Clauses).

manifest_error(Msg, Mod) :-
    get_bundle_name(Mod, Bundle),
    ( current_fact(manifest_file(Mod, File)) -> true ; File = 'Manifest.pl' ),
    ( location(Loc), nonvar(Loc), Loc = loc(_, Ln0, Ln1) ->
        Where = [' (lines ', Ln0, '-', Ln1, ')']
    ; Where = []
    ),
    append(Msg, [' at ', File|Where], Msg1),
    append(Msg1, [' for \'', Bundle, '\''], Msg2),
    tr_error(Msg2).

% ---------------------------------------------------------------------------
% Paths and blocks

% Clauses: the sentences S1, ..., Sn of the block D(K) { S1. ... Sn. }
% (or D(K) {}) as H :- B, without the invalid ones (an error each; Self:
% the bundle, for messages)
block_clauses(Block, D, K, Self, Clauses) :-
    ( Block == '{}' -> Items = []
    ; nonvar(Block), Block = '\6\curly_block'(Items) -> true
    ; tr_error(['Invalid block ', D, '(...) at \'', Self, '\' (expected a block of clauses)']),
      Items = []
    ),
    block_items(Items, D, K, Self, Clauses).

block_items([], _, _, _, []).
block_items([sentence(S, _, _, _, _)|Items], D, K, Self, Clauses) :-
    ( var(S) -> Err = 'a variable'
    ; S = (:- _) -> Err = 'a declaration'
    ; ( S = (H :- B) -> true ; H = S, B = true ),
      ( var(H) -> Err = 'a variable head'
      ; H = '\6\dot'(_, _) -> Err = 'a dotted head'
      ; Cl = (H :- B)
      )
    ),
    ( var(Err) -> Clauses = [Cl|Clauses0]
    ; ( path_name(K, Name) -> true ; Name = '...' ),
      tr_error(['Invalid sentence in block ', D, '(', Name, ') at \'', Self, '\' (', Err, ')']),
      Clauses = Clauses0
    ),
    block_items(Items, D, K, Self, Clauses0).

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

% Prefixes of an item path, shortest first (e.g., a.b.c -> [a, a.b, a.b.c])
path_prefixes(Name, [Name]) :- atom(Name), !.
path_prefixes(Path, Prefixes) :-
    nonvar(Path), Path = '\6\dot'(Parent, Name), atom(Name),
    path_prefixes(Parent, Prefixes0),
    append(Prefixes0, [Path], Prefixes).

% ---------------------------------------------------------------------------

% E.g., from 'foo.hooks' to 'foo'
get_bundle_name(M1, M) :-
    ( atom_concat(M, '.hooks', M1) -> true
    ; M = M1
    ).

% An error in the module (it stops its compilation)
tr_error(Msg) :-
    message(error, Msg),
    set_fact(module_error).
