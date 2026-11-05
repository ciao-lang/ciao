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
   @item flags and third-party libraries: @tt{flag(K) @{ ... @}},
     @tt{:- bundle_flag(K, Props)}, @tt{third_party(K) @{ ... @}},
     @tt{:- def_third_party(K, Props)} and @tt{:- third_party_flags(Props)}
     declare the elements of the maps @tt{flag} and @tt{third_party}
     (@tt{'$elem'(flag, K)}) and their members; any block @tt{M(K) @{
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
:- use_module(ciaobld(bundlehooks/manifest_sents), [
    locate_manifest_file/2, manifest_def/2, manifest_item_def/2,
    normalize_depprop/3]).

% item_seen(Item, Mod): the item Item (e.g., 'core.engine') is declared
% in Mod
:- data item_seen/2.
% impl_trait(T, Mod): the bundle and its items implement T (:- impl(T))
:- data impl_trait/2.

defdep(0, _, Mod) :- !,
    clean_hooks(Mod),
    fail.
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
defdep((:- bundle_flag(Name, Props)), Clauses, Mod) :- !,
    bundle_flag_clauses(Name, Props, Clauses, Mod).
defdep((:- def_third_party(Name, Props)), Clauses, Mod) :- !,
    element_clauses(third_party, Name, Props, Clauses, Mod).
defdep((:- third_party_flags(Props)), Clauses, Mod) :- !,
    get_bundle_name(Mod, M),
    findall(Name-Opts, gen_third_party_flag_(M, Props, Name, Opts), Flags),
    bundle_flags_clauses(Flags, Clauses, Mod).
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
    % a definition by the bundle of item_dep/1 or item_alias/1 (full names)
    ( Sent = (Head :- Body) -> true ; Head = Sent, Body = true ),
    nonvar(Head), full_item_names(Head, Mod, Head2), Head2 \== Head,
    !,
    Clauses = [(Head2 :- Body)].

clean_hooks(Mod) :-
    retractall_fact(manifest_file(Mod, _)),
    retractall_fact(item_seen(_, Mod)),
    retractall_fact(impl_trait(_, Mod)).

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
      Clauses = ['$elem'(D, K)|Clauses0]
    ).

% Clauses for the element Name of the map M with a fact per property
element_clauses(M, Name, Props, Clauses, Mod) :-
    get_bundle_name(Mod, Bundle),
    ( atom(Name), nonvar(Props) ->
        findall('\6\dot'('$elem'(M, Name), P), member(P, Props), Clauses0),
        Clauses = ['$elem'(M, Name)|Clauses0]
    ; tr_error(['Invalid declaration of ', M, ' ', ~~(Name), ' at \'', Bundle, '\'']),
      Clauses = []
    ).

% Clauses for :- bundle_flag(Name, Props): the element Name of the map
% flag of the bundle, with a member clause per property (P(V, G) is the
% rule P(V) :- G for rule_default and rule_set_value, needed_if(G) is
% needed_if :- G, the others are facts)
bundle_flag_clauses(Name, Props, Clauses, Mod) :-
    get_bundle_name(Mod, Bundle),
    ( check_bundle_flag_name(Name, Bundle), nonvar(Props) ->
        findall(('\6\dot'('$elem'(flag, Name), H) :- B),
                (member(P, Props), flag_prop_clause(P, H, B)), Clauses0),
        Clauses = ['$elem'(flag, Name)|Clauses0]
    ; Clauses = []
    ).

bundle_flags_clauses([], [], _).
bundle_flags_clauses([Name-Props|Flags], Clauses, Mod) :-
    bundle_flag_clauses(Name, Props, Clauses0, Mod),
    bundle_flags_clauses(Flags, Clauses1, Mod),
    append(Clauses0, Clauses1, Clauses).

% The clause H :- B for the property P of a bundle flag
flag_prop_clause(P, _, _) :- var(P), !, fail.
flag_prop_clause(rule_default(V, G), rule_default(V), G) :- !.
flag_prop_clause(rule_set_value(V, G), rule_set_value(V), G) :- !.
flag_prop_clause(needed_if(G), needed_if, G) :- !.
flag_prop_clause(P, P, true).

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

% ---------------------------------------------------------------------------
% Templates for the default bundle flags for installation of bindings
% for third-party code. E.g.,
%
%   :- third_party_flags([
%   name("SomeLib (third party)"), 
%   bindings_name("SomeLib bindings"),
%   allow_auto_install, % allow auto-installation
%   allow_dummy % allow dummy bindings
%   ]).

third_party_name(Props, Name) :- 
    ( member(name(Name), Props) -> true
    ; Name = "third-party code"
    ).
third_party_bindings_name(Props, Name) :- 
    ( member(bindings_name(Name), Props) -> true
    ; Name = "bindings"
    ).

gen_third_party_flag_(Bundle, Props, preinstalled, [
    comment("Use system-preinstalled "||Name3rd),
    valid_values(ValidValues),
    rule_default(Value,
    default_preinstalled(IsPreinstalled, AllowAutoInstall, Value)),
    interactive([advanced])
]) :-
    preinstalled_call(Bundle, IsPreinstalled),
    third_party_name(Props, Name3rd),
    ( member(allow_auto_install, Props) ->
        AllowAutoInstall = yes
    ; AllowAutoInstall = no
    ),
    ValidValues = ['yes', 'no'].
% NOTE: setting to 'yes' overrides all checks!
gen_third_party_flag_(Bundle, Props, enabled, [
    comment("Enable "||NameBindings),
    valid_values(ValidValues),
    default_value_comment(no, DetailsNo),
    rule_default(Value, (
    flag(preinstalled(UsePreinstalled)),
    default_enabled(IsPreinstalled, UsePreinstalled, Value))),
    interactive([advanced])
]) :-
    preinstalled_call(Bundle, IsPreinstalled),
    third_party_bindings_name(Props, NameBindings),
    ( member(allow_dummy, Props) ->
        ValidValues = ['yes', 'no'],
        DetailsNo = "Using dummy version for "||NameBindings
    ; ValidValues = ['yes'],
      DetailsNo = "Third-party code is missing for "||NameBindings
    ).
% (Not configurable setting)
gen_third_party_flag_(_Bundle, Props, auto_install, [
    comment("Auto-install "||Name3rd),
    valid_values(ValidValues)|Opts
]) :-
    Opts1 = [
      rule_default(Value, (
        flag(enabled(Enabled)),
        flag(preinstalled(UsePreinstalled)),
        need_auto_install(Enabled, UsePreinstalled, Value)))],
    third_party_name(Props, Name3rd),
    ( member(allow_auto_install, Props) ->
        ValidValues = ['yes', 'no'],
        Opts = Opts1
    ; ValidValues = ['no'],
      Opts = [default_value_comment(yes, DetailsYes)|Opts1],
      DetailsYes = "Auto-installation is not available for "||Name3rd
    ).

% The call (Bundle as bundledef_config).third_party_preinstalled, for the
% rules of the flags (a direct call, by the call translation of objtraits)
preinstalled_call(Bundle, '\6\dot'(as(Bundle, bundledef_config), third_party_preinstalled)).
