:- module(bundlehooks_tr, [defdep/3], [assertions, datafacts]).

:- use_module(library(lists), [member/2, append/3]).
:- use_module(library(aggregates), [findall/3]).
:- use_module(ciaobld(bundlehooks/bundletraits_tr), [
    trait_decls/3, record_trait/3, trait_has_member/3,
    datum_clauses/6, datum_impl_clauses/4, clean_traits/1,
    record_kind/4, is_kind/2, kind_has_decl/2,
    declare_nested/5, is_nested/2, block_sentences/7,
    nested_member_traits/4,
    path_name/2, datum_path/3,
    tr_error/1]).
%:- use_module(engine(hiord_rt), [call/1]).

% The trait implemented by a hooks module (for the bundle) and by its
% nested implementations
module_trait(bundledef).

% by default the separator is '.' but could be ''
% defdep(0,_,M) :-
%   asserta_fact(dependency_separator('.',M)).
defdep(end_of_file, Clauses, M) :-
    get_multifile_preds(Clauses, M).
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
    ; declare_nested(Bundle, D, Path, Clauses, Mod) -> true
    ; Clauses = []
    ).
defdep(Sent, Clauses, Mod) :-
    nonvar(Sent), Sent = '\6\postfix_block'(Recv, Block), !,
    % a block D(K) { S1. ... Sn. }: the nested object K, of kind D, and
    % the sentences K.S1, ..., K.Sn
    get_bundle_name(Mod, Bundle),
    ( block_sentences(Recv, Block, Bundle, D, Path, Sents, Mod),
      declare_nested(Bundle, D, Path, Clauses0, Mod) ->
        defdeps(Sents, Clauses1, Mod),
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
    gen_third_party(Name, Props, Clauses, Mod).
defdep((:- third_party_flags(Props)), Clauses, Mod) :- !,
    get_bundle_name(Mod, M),
    findall(Clause, gen_third_party_flag(M, Props, Clause), Clauses).
defdep((:- bundle_flag(Name, Opts)), Clauses, Mod) :- !,
    get_bundle_name(Mod, M),
    check_bundle_flag_name(Name, M),
    Clauses = [('$bundleconfig_entry'(Name, M, Opts))].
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

check_bundle_flag_name(Name, _M) :-
    valid_bundle_flag_name(Name), !.
check_bundle_flag_name(Name, M) :-
    tr_error(['Invalid bundle flag name \'', Name, '\' at \'', M, '\' (it must match [a-z][0-9a-z_]*)']).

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

% Hook is a member of the trait of the module
is_member(Hook, Mod) :-
    module_trait(Trait),
    trait_has_member(Trait, Hook, Mod).

% Clauses for a definition of the member Hook (by the bundle if Path
% is '', else by its nested object at Path, as the trait it implements
% with that member)
member_clause(Path, Hook, Body, Clauses, Mod) :-
    get_bundle_name(Mod, Bundle),
    module_trait(Trait),
    ( Path == '' ->
        ( is_member(Hook, Mod) ->
            item_clause(Bundle, Trait, Bundle, Hook, Body, Clauses, Mod)
        ; unknown_member(Hook, Trait, Bundle),
          Clauses = []
        )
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

get_multifile_preds(Clauses, M) :-
    % (the bundle implements the trait of the module)
    get_bundle_name(M, Bundle),
    module_trait(Trait),
    datum_impl_clauses(Trait, Bundle, Clauses1, M),
    append(Clauses1, Clauses2, Clauses),
    clean_traits(M),
    %
    Clauses2 = [
      (m_bundle_config_call(Bundle,G) :- call(G)),
      (m_bundle_config_entry(Bundle,Name,Props) :- '$bundleconfig_entry'(Name,Bundle,Props))
      |Clauses3],
    %
    Clauses3 = [end_of_file].

% TODO: improve (share with other code, generalize, errors, etc.)
gen_third_party(Name, Props, Clauses, Mod) :-
    Props2 = [name|Props],
    gen_third_party_(Props2, Name, Clauses, Mod).

gen_third_party_([], _, [], _).
gen_third_party_([P|Ps], Name, Clauses, Mod) :-
    P =.. [N|Args],
    atom_concat('m_third_party_', N, N2),
    P2 =.. [N2, Name|Args],
    Clauses = [P2|Clauses0],
    gen_third_party_(Ps, Name, Clauses0, Mod).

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

gen_third_party_flag(Bundle, Props, Clause) :-
    gen_third_party_flag_(Bundle, Props, Name, Opts),
    Clause = '$bundleconfig_entry'(Name, Bundle, Opts).

gen_third_party_flag_(Bundle, Props, preinstalled, [
    comment("Use system-preinstalled "||Name3rd),
    valid_values(ValidValues),
    rule_default(Value,
    default_preinstalled(third_party_preinstalled(Bundle),
                         AllowAutoInstall, Value)),
    interactive([advanced])
]) :-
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
    default_enabled(third_party_preinstalled(Bundle),
                    UsePreinstalled, Value))),
    interactive([advanced])
]) :-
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
