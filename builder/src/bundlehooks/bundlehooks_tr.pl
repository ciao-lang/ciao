:- module(bundlehooks_tr, [defdep/3, defgoal/3], [assertions, datafacts]).

:- use_module(library(lists), [member/2, append/3]).
:- use_module(library(sort), [sort/2]).
:- use_module(library(aggregates), [findall/3]).
:- use_module(library(objtraits/objtraits_tr), [
    trait_decls/3, record_trait/3, trait_has_member/3,
    record_member_decl/2, check_required/1,
    record_alias/3, resolve_member/4, record_module_impl/2, module_impl/2,
    datum_clauses/6, tas_impl_clauses/4, member_call/4,
    clean_traits/1, tr_error/1]).
:- use_module(ciaobld(bundlehooks/bundlenested_tr), [
    record_children/3, module_impl_items/3, clean_nested/1,
    record_kind/4, is_kind/2, kind_has_decl/2,
    declare_nested/6, is_nested/2, block_sentences/7,
    kind_has_member/2, nested_sentences/3, element_clauses/6,
    nested_member_traits/4,
    path_name/2, datum_path/3]).
%:- use_module(engine(hiord_rt), [call/1]).
:- use_module(engine(internals), ['$bundle_srcdir'/2]).
:- use_module(library(compiler/c_itf), [location/1, translation_error/1]).
:- use_module(ciaobld(bundlehooks/manifest_sents), [
    locate_manifest_file/2, manifest_def/2, manifest_item_def/2,
    normalize_depprop/3]).

% The traits implemented by a hooks module (for the bundle) and by its
% nested implementations (an alias)
module_trait(bundledef).

% by default the separator is '.' but could be ''
% defdep(0,_,M) :-
%   asserta_fact(dependency_separator('.',M)).
defdep(0, _, M) :- !,
    % (traits left by a module whose compilation stopped before its
    % goals, see defgoal/3)
    clean_traits(M),
    clean_nested(M),
    retractall_fact(manifest_file(M, _)),
    fail.
defdep(end_of_file, Clauses, M) :-
    retractall_fact(manifest_file(M, _)),
    get_multifile_preds(Clauses, M),
    check_required(M).
defdep((:- '$bundle_manifest'), Clauses, Mod) :- !,
    % (the last sentence of the package) the Manifest.pl of the bundle,
    % included here: before the hooks
    get_bundle_name(Mod, Bundle),
    ( '$bundle_srcdir'(Bundle, Dir),
      locate_manifest_file(Dir, File) ->
        assertz_fact(manifest_file(Mod, File)),
        Clauses = [(:- include(File))]
    ; tr_error(['No Manifest.pl found for bundle \'', Bundle, '\' (is it registered?)']),
      Clauses = []
    ).
defdep(Sent, Clauses, Mod) :-
    in_manifest(Mod), !,
    manifest_sentence(Sent, Clauses, Mod).
%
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
defdep((:- trait(Trait, Members)), Clauses, Mod) :- !,
    record_trait(Members, Trait, Mod),
    trait_decls(Trait, Members, Clauses).
defdep((:- trait_alias(Alias, Traits)), Clauses, Mod) :- !,
    Clauses = [],
    record_alias(Alias, Traits, Mod).
defdep((:- allow_undefined(Spec)), Clauses, Mod) :- !,
    Clauses = [],
    ( record_member_decl(allow_undefined(Spec), Mod) -> true ; true ).
defdep((:- trait_children(Trait, ChildTrait)), Clauses, Mod) :- !,
    Clauses = [],
    record_children(Trait, ChildTrait, Mod).
defdep((:- impl(Trait)), Clauses, Mod) :- !,
    % (the bundle and its items implement Trait, besides the trait of
    % the module)
    ( record_module_impl(Trait, Mod) ->
        module_impl_items(Trait, Clauses, Mod)
    ; Clauses = []
    ).
defdep((:- nested_decl(D, T)), Clauses, Mod) :- !,
    Clauses = [],
    record_kind(D, T, [], Mod).
defdep((:- nested_decl(D, T, Opts)), Clauses, Mod) :- !,
    Clauses = [],
    record_kind(D, T, Opts, Mod).
defdep((:- Decl), Clauses, Mod) :-
    nonvar(Decl), Decl =.. [D, Path], is_kind(D, Mod), !,
    % the nested object at Path, of kind D (e.g., :- nested(a.b))
    get_bundle_name(Mod, Bundle),
    ( \+ kind_has_decl(D, Mod) ->
        tr_error(['Invalid declaration ', D, '(...) at \'', Bundle, '\' (only as a block, ', D, '(K) { ... })']),
        Clauses = []
    ; declare_nested(Bundle, D, Path, _, Clauses, Mod) -> true
    ; Clauses = []
    ).
defdep(Sent, Clauses, Mod) :-
    nonvar(Sent), Sent = '\6\postfix_block'(Recv, Block), !,
    % a block D(K) { S1. ... Sn. }: the object K, of kind D, and its
    % definitions S1, ..., Sn (for a nested object, the sentences
    % K.S1, ..., K.Sn)
    get_bundle_name(Mod, Bundle),
    ( block_sentences(Recv, Block, Bundle, D, Path, Sents, Mod),
      kind_name_check(D, Path, Bundle),
      declare_nested(Bundle, D, Path, Datum, Clauses0, Mod) ->
        ( kind_has_member(D, Mod) ->
            element_clauses(Sents, D, Datum, Bundle, Clauses1, Mod)
        ; nested_sentences(Path, Sents, Sents1),
          defdeps(Sents1, Clauses1, Mod)
        ),
        append(Clauses0, Clauses1, Clauses)
    ; Clauses = []
    ).
defdep(Sent, Clauses, Mod) :-
    % a definition of a member of the trait, by the bundle (H) or by its
    % nested implementation at Path (Path.H)
    ( Sent = (Head :- Body) -> true ; Head = Sent, Body = true ),
    nonvar(Head),
    ( Head = '\6\dot'(Path, Hook) -> true ; Path = '', Hook = Head ),
    ( Path == '' -> is_member(Hook, Mod) ; true ),
    !,
    member_clause(Path, Hook, Body, Clauses, Mod).
defdep((:- def_third_party(Name, Props)), Clauses, Mod) :- !,
    third_party_clauses(Name, Props, Clauses, Mod).
defdep((:- third_party_flags(Props)), Clauses, Mod) :- !,
    get_bundle_name(Mod, M),
    findall(Name-Opts, gen_third_party_flag_(M, Props, Name, Opts), Flags),
    bundle_flags_clauses(Flags, Clauses, Mod).
defdep((:- bundle_flag(Name, Opts)), Clauses, Mod) :- !,
    bundle_flag_clauses(Name, Opts, Clauses, Mod).
% defdep(Sent, [], _Mod) :- \+ allowed_sent(Sent), !,
%   message(warning, ['Invalid sentence for bundle hooks: ', Sent]).

% allowed_sent((:- Decl)) :- nonvar(Decl), !,
%   allowed_decl(Decl).
% allowed_sent((?- _)) :- fail.
% allowed_sent(_). % TODO: not all rules should be allowed
% 
% allowed_decl(doc(_,_)).
% allowed_decl(discontiguous(_)).
% allowed_decl(multifile(_)).
% allowed_decl(include(M)) :- allowed_import(M).
% allowed_decl(use_module(M)) :- allowed_import(M).
% allowed_decl(use_module(M,_)) :- allowed_import(M).
% 
% % TODO: be more precise
% allowed_import(.(_)). % (for local imports) % TODO: temporary?
% allowed_import(library(_)).
% allowed_import(ciaobld(_)).

% ---------------------------------------------------------------------------

% ---------------------------------------------------------------------------
% The sentences of Manifest.pl (data), included in the hooks module of
% the bundle: each as the same text written as a hook, except that
% depends/1 gives one dep/2 per dependency, an item path declares its
% items (if new), and only the sentences of manifest_sents are allowed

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
    get_bundle_name(Mod, Bundle),
    ( nonvar(Def), path_prefixes(Path, Prefixes) ->
        ( manifest_item_sent(Def) ->
            declare_items(Prefixes, Bundle, Clauses0, Mod),
            member_clause(Path, Def, true, Clauses1, Mod),
            append(Clauses0, Clauses1, Clauses)
        ; manifest_error(['Unknown sentence ', ~~(Def), ' for an item'], Mod),
          Clauses = []
        )
    ; manifest_error(['Invalid item path'], Mod),
      Clauses = []
    ).
manifest_sentence(Sent, Clauses, Mod) :- manifest_def(Sent, _), !,
    member_clause('', Sent, true, Clauses, Mod).
manifest_sentence(Sent, Clauses, Mod) :-
    manifest_error(['Unknown sentence ', ~~(Sent)], Mod),
    Clauses = [].

manifest_item_sent(Def) :- manifest_item_def(Def, _), !.
manifest_item_sent(item_dep(_)).
manifest_item_sent(item_alias(_)).

dep_clauses([], [], _).
dep_clauses([DepProps|Deps], Clauses, Mod) :-
    nonvar(DepProps),
    normalize_depprop(DepProps, Dep, Props),
    member_clause('', dep(Dep, Props), true, Clauses0, Mod),
    dep_clauses(Deps, Clauses1, Mod),
    append(Clauses0, Clauses1, Clauses).

% Prefixes of an item path, shortest first (e.g., a.b.c -> [a, a.b, a.b.c])
path_prefixes(Name, [Name]) :- atom(Name), !.
path_prefixes(Path, Prefixes) :-
    nonvar(Path), Path = '\6\dot'(Parent, Name), atom(Name),
    path_prefixes(Parent, Prefixes0),
    append(Prefixes0, [Path], Prefixes).

% Declare each item of the path (declaring one again has no effect)
declare_items([], _, [], _).
declare_items([Path|Paths], Bundle, Clauses, Mod) :-
    ( declare_nested(Bundle, nested, Path, _, Clauses0, Mod) -> true
    ; Clauses0 = []
    ),
    declare_items(Paths, Bundle, Clauses1, Mod),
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

% Clauses for each of Sents, as written one by one
defdeps([], [], _).
defdeps([Sent|Sents], Clauses, Mod) :-
    ( defdep(Sent, Clauses0, Mod) -> true ; Clauses0 = [Sent] ),
    defdeps(Sents, Clauses1, Mod),
    append(Clauses0, Clauses1, Clauses).

% E.g., from 'foo.hools.pl' to 'foo'
get_bundle_name(M1, M) :-
    ( atom_concat(M, '.hooks', M1) -> true
    ; M = M1
    ).

% Clauses for :- bundle_flag(Name, Props): the element Name of kind
% flag (of the member flag of the bundle), with a member clause per
% property (P(V, G) is the rule
% P(V) :- G for rule_default and rule_set_value, needed_if(G) is
% needed_if :- G, the others are facts)
bundle_flag_clauses(Name, Props, Clauses, Mod) :-
    get_bundle_name(Mod, Bundle),
    ( check_bundle_flag_name(Name, Bundle),
      declare_nested(Bundle, flag, Name, Flag, Clauses0, Mod) ->
        flag_props_clauses(Props, Name, Bundle, Flag, Clauses1, Mod),
        append(Clauses0, Clauses1, Clauses)
    ; Clauses = []
    ).

bundle_flags_clauses([], [], _).
bundle_flags_clauses([Name-Props|Flags], Clauses, Mod) :-
    bundle_flag_clauses(Name, Props, Clauses0, Mod),
    bundle_flags_clauses(Flags, Clauses1, Mod),
    append(Clauses0, Clauses1, Clauses).

flag_props_clauses([], _, _, _, [], _).
flag_props_clauses([P|Ps], Name, Bundle, Flag, Clauses, Mod) :-
    ( flag_prop_clause(P, H, B), trait_has_member(bundle_flag, H, Mod) ->
        datum_clauses(bundle_flag, H, Flag, B, Clauses0, Mod)
    ; tr_error(['Unknown property ', ~~(P), ' of the bundle flag ', Name, ' at \'', Bundle, '\'']),
      Clauses0 = []
    ),
    flag_props_clauses(Ps, Name, Bundle, Flag, Clauses1, Mod),
    append(Clauses0, Clauses1, Clauses).

% The clause H :- B for the property P of a bundle flag
flag_prop_clause(P, _, _) :- var(P), !, fail.
flag_prop_clause(rule_default(V, G), rule_default(V), G) :- !.
flag_prop_clause(rule_set_value(V, G), rule_set_value(V), G) :- !.
flag_prop_clause(needed_if(G), needed_if, G) :- !.
flag_prop_clause(P, P, true).

% The names of flags, also in flag(K) { ... } (a rule of the builder,
% not of nesting)
kind_name_check(flag, Name, Bundle) :- !,
    ( atom(Name) -> check_bundle_flag_name(Name, Bundle) ; true ).
kind_name_check(_, _, _).

check_bundle_flag_name(Name, _M) :-
    valid_bundle_flag_name(Name), !.
check_bundle_flag_name(Name, M) :-
    tr_error(['Invalid bundle flag name \'', Name, '\' at \'', M, '\' (it must match [a-z][0-9a-z_]*)']),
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

% The traits of the bundle and its items: the trait of the module and
% those of :- impl(T)
self_traits(Mod, [TA|Ts]) :-
    module_trait(TA),
    findall(T, module_impl(T, Mod), Ts).

% Ts: the traits of the bundle with the member Hook
self_member_traits(Hook, Ts, Mod) :-
    self_traits(Mod, TAs),
    findall(T, (member(TA, TAs), resolve_member(TA, Hook, T, Mod)), Ts0),
    sort(Ts0, Ts). % (a trait may be named twice, e.g., in the alias too)

% Hook is a member of the traits of the module
is_member(Hook, Mod) :-
    self_member_traits(Hook, [_|_], Mod).

% Clauses for a definition of the member Hook (by the bundle if Path
% is '', else by its nested object at Path, as the trait it implements
% with that member)
member_clause(Path, Hook, Body, Clauses, Mod) :-
    get_bundle_name(Mod, Bundle),
    module_trait(Trait),
    ( Path == '' ->
        self_member_traits(Hook, Ts, Mod),
        item_member_clause(Ts, Bundle, Bundle, Trait, Bundle, Hook, Body, Clauses, Mod)
    ; path_name(Path, PathName) ->
        datum_path(Bundle, PathName, Item),
        ( \+ is_nested(Item, Mod) ->
            tr_error(['Item ', PathName, ' at \'', Bundle, '\' not declared (use :- nested(', PathName, '))']),
            Clauses = []
        ; nested_member_traits(Item, Hook, Ts, Mod),
          item_member_clause(Ts, Bundle, PathName, Trait, Item, Hook, Body, Clauses, Mod)
        )
    ; tr_error(['Invalid item path in a definition at \'', Bundle, '\'']),
      Clauses = []
    ).

% (Ts: the traits of Item with the member Hook)
item_member_clause([ItemTrait], Bundle, _, _, Item, Hook, Body, Clauses, Mod) :- !,
    item_clause(Bundle, ItemTrait, Item, Hook, Body, Clauses, Mod).
item_member_clause([], Bundle, _, Trait, _, Hook, _, Clauses, _) :- !,
    unknown_member(Hook, Trait, Bundle),
    Clauses = [].
item_member_clause(Ts, Bundle, PathName, _, _, Hook, _, Clauses, _) :-
    functor(Hook, F, A),
    tr_error(['Member ', F, '/', A, ' of ', PathName, ' at \'', Bundle, '\' in more than one of its traits (', Ts, ')']),
    Clauses = [].

unknown_member(Hook, Trait, Bundle) :-
    ( callable(Hook) -> functor(Hook, F, A), Name = [F, '/', A] ; Name = [Hook] ),
    append(['Unknown member '|Name], [' of ', Trait, ' at \'', Bundle, '\''], Msg),
    tr_error(Msg).

% Clauses for the definition of the member Hook of Trait by Item (a
% full target), indexed by Item
item_clause(Bundle, Trait, Item, Hook, Body, Clauses, Mod) :-
    full_item_names(Hook, Bundle, Cmd),
    datum_clauses(Trait, Cmd, Item, Body, Clauses, Mod).

% Full targets for item names in Cmd: item_dep/1 and item_alias/1
% (relative to the bundle)
full_item_names(item_dep(X), Bundle, Cmd) :- path_name(X, N), !,
    datum_path(Bundle, N, Y),
    Cmd = item_dep(Y).
full_item_names(item_alias(X), Bundle, Cmd) :- path_name(X, N), !,
    datum_path(Bundle, N, Y),
    Cmd = item_alias(Y).
full_item_names(Cmd, _Bundle, Cmd).

% A call (X as T).H on a member H of T (a trait or an alias: its trait
% with H) for the object X: the direct call of its dispatch predicate,
% as library(traits) (the multifile declarations come from the included
% traits); the traits of Mod are forgotten after its last goal
defgoal(end_of_file, _, Mod) :- !,
    clean_traits(Mod),
    clean_nested(Mod),
    fail.
defgoal(Goal, Goal2, Mod) :-
    nonvar(Goal), Goal = '\6\dot'(Recv, H),
    nonvar(Recv), Recv = as(X, T), !,
    ( atom(T), nonvar(H) ->
        ( resolve_member(T, H, T1, Mod) ->
            member_call(T1, X, H, Goal2)
        ; get_bundle_name(Mod, Bundle),
          ( callable(H) -> functor(H, F, A), Shown = [F, '/', A] ; Shown = [H] ),
          append(['Unknown member '|Shown], [' of trait ', T, ' in a call at \'', Bundle, '\''], Msg),
          translation_error(Msg),
          Goal2 = fail
        )
    ; % (the trait or the member known only at run time)
      Goal2 = obj_invoke(X, T, H)
    ).

get_multifile_preds(Clauses, M) :-
    % (the bundle implements the traits of the module)
    get_bundle_name(M, Bundle),
    self_traits(M, TAs),
    tas_impl_clauses(TAs, Bundle, Clauses1, M),
    append(Clauses1, [end_of_file], Clauses).

% Clauses for :- def_third_party(Name, Props): the element Name of kind
% third_party (of the member third_party of the bundle), with a fact
% per property
third_party_clauses(Name, Props, Clauses, Mod) :-
    get_bundle_name(Mod, Bundle),
    ( declare_nested(Bundle, third_party, Name, Lib, Clauses0, Mod) ->
        third_party_props_clauses(Props, Name, Bundle, Lib, Clauses1, Mod),
        append(Clauses0, Clauses1, Clauses)
    ; Clauses = []
    ).

third_party_props_clauses([], _, _, _, [], _).
third_party_props_clauses([P|Ps], Name, Bundle, Lib, Clauses, Mod) :-
    ( trait_has_member(third_party, P, Mod) ->
        datum_clauses(third_party, P, Lib, true, Clauses0, Mod)
    ; tr_error(['Unknown property ', ~~(P), ' of the third-party library ', Name, ' at \'', Bundle, '\'']),
      Clauses0 = []
    ),
    third_party_props_clauses(Ps, Name, Bundle, Lib, Clauses1, Mod),
    append(Clauses0, Clauses1, Clauses).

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

:- use_module(library(aggregates), [findall/3]).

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
% rules of the flags (made a direct call by defgoal/3)
preinstalled_call(Bundle, '\6\dot'(as(Bundle, bundledef_config), third_party_preinstalled)).
