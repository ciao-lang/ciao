:- module(bundlehooks_tr, [defdep/3], [assertions, datafacts]).

:- use_module(library(lists), [member/2, append/3]).
:- use_module(library(aggregates), [findall/3, findall/4]).
:- use_module(library(sort), [sort/2]).
:- use_module(engine(messages_basic), [message/2]).
%:- use_module(engine(hiord_rt), [call/1]).

:- data hook_decl/3.
% item_seen(Item, Mod): Item (a target, e.g., 'core.engine') is nested
% in its parent
:- data item_seen/2.
% trait_member(Trait, F, A, Mod), trait_children(Trait, ChildTrait,
% Mod): the trait declarations seen in Mod (see bundlehooks_defs.pl)
:- data trait_member/4.
:- data trait_children/3.

% The trait implemented by a hooks module (for the bundle) and by its
% nested implementations
module_trait(bundledef).

% by default the separator is '.' but could be ''
% defdep(0,_,M) :-
%   asserta_fact(dependency_separator('.',M)).
defdep(end_of_file, Clauses, M) :-
    get_multifile_preds(Clauses, M).
%
defdep('$builder_hook'(ItemCmd), Clauses, Mod) :- !,
    defdep(('$builder_hook'(ItemCmd) :- true), Clauses, Mod).
defdep(('$builder_hook'(ItemCmd) :- Body), Clauses, Mod) :- 
    nonvar(ItemCmd),
    !,
    hook_clause(ItemCmd, Body, Clauses, Mod).
defdep((:- trait(Trait, Members)), Clauses, Mod) :- !,
    Clauses = [],
    record_trait(Members, Trait, Mod).
defdep((:- impl(Trait, Path)), Clauses, Mod) :- !,
    % a nested implementation of Trait at Path (a child of the item
    % at Path without its last name, which must exist)
    get_bundle_name(Mod, Bundle),
    module_trait(T0),
    ( \+ trait_children(T0, Trait, Mod) ->
        message(error, ['Invalid declaration impl(', Trait, ', ...) at \'', Bundle, '\' (', T0, ' has no children of trait ', Trait, ')']),
        Clauses = []
    ; path_name(Path, Name) ->
        item_target(Bundle, Name, Item),
        parent_item(Item, Parent, _),
        ( ( Parent = Bundle ; item_seen(Parent, Mod) ) ->
            gen_nested(Item, Mod, Clauses, [])
        ; message(error, ['Invalid declaration impl(', Trait, ', ', Name, ') at \'', Bundle, '\' (its parent is not declared before)']),
          Clauses = []
        )
    ; message(error, ['Invalid declaration impl(', Trait, ', ', Path, ') at \'', Bundle, '\' (the path of an item, e.g., a.b)']),
      Clauses = []
    ).
defdep(Sent, Clauses, Mod) :-
    % a definition of a member of the trait, by the bundle (H) or by its
    % nested implementation at Path (Path.H)
    ( Sent = (Head :- Body) -> true ; Head = Sent, Body = true ),
    nonvar(Head),
    ( Head = '\6\dot'(Path, Hook) -> true ; Path = '', Hook = Head ),
    ( Path == '' -> is_member(Hook, Mod) ; true ),
    !,
    member_clause(Path, Hook, Head, Body, Clauses, Mod).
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

% E.g., from 'foo.hools.pl' to 'foo'
get_bundle_name(M1, M) :-
    ( atom_concat(M, '.hooks', M1) -> true
    ; M = M1
    ).

check_bundle_flag_name(Name, _M) :-
    valid_bundle_flag_name(Name), !.
check_bundle_flag_name(Name, M) :-
    message(error, ['Invalid bundle flag name \'', Name, '\' at \'', M, '\' (it must match [a-z][0-9a-z_]*)']).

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

record_trait([], _, _).
record_trait([M|Ms], Trait, Mod) :-
    ( nonvar(M), M = '$children'(ChildTrait) ->
        assertz_fact(trait_children(Trait, ChildTrait, Mod))
    ; nonvar(M), M = F/A ->
        assertz_fact(trait_member(Trait, F, A, Mod))
    ; message(error, ['Invalid member ', M, ' of trait ', Trait])
    ),
    record_trait(Ms, Trait, Mod).

% Hook is a member of the trait of the module
is_member(Hook, Mod) :-
    callable(Hook),
    functor(Hook, F, A),
    module_trait(Trait),
    trait_member(Trait, F, A, Mod).

% Clauses for a definition of the member Hook (by the bundle if Path
% is '', else by its nested implementation at Path)
member_clause(Path, Hook, Head, Body, Clauses, Mod) :-
    get_bundle_name(Mod, Bundle),
    module_trait(Trait),
    ( \+ is_member(Hook, Mod) ->
        ( callable(Hook) -> functor(Hook, F, A), Name = [F, '/', A] ; Name = [Hook] ),
        append(['Unknown member '|Name], [' of ', Trait, ' at \'', Bundle, '\''], Msg),
        message(error, Msg),
        Clauses = []
    ; Path == '' ->
        hook_clause(Hook, Body, Clauses, Mod)
    ; path_name(Path, PathName) ->
        item_target(Bundle, PathName, Item),
        ( item_seen(Item, Mod) ->
            hook_clause(Head, Body, Clauses, Mod)
        ; message(error, ['Item ', PathName, ' at \'', Bundle, '\' not declared (use :- impl(', Trait, ', ', PathName, '))']),
          Clauses = []
        )
    ; message(error, ['Invalid item path in a definition at \'', Bundle, '\'']),
      Clauses = []
    ).

% Clauses for the hook ItemCmd (H or Path.H) with Body
hook_clause(ItemCmd, Body, Clauses, Mod) :-
    get_bundle_name(Mod, Bundle),
    ( ItemCmd = _:_ ->
        message(error, ['Invalid bundle hook \'', ItemCmd, '\' at \'', Bundle, '\' (use Item.Hook for an item)']),
        Clauses = []
    ; ( ItemCmd = '\6\dot'(Path, Cmd0), path_name(Path, Item0) -> true
      ; Item0 = '', Cmd0 = ItemCmd
      ),
      % Hooks are indexed by the full target of the item (e.g.,
      % 'core.engine'), and each item is nested in its parent
      item_target(Bundle, Item0, Item),
      gen_nested(Item, Mod, Clauses, Clauses0),
      full_item_names(Cmd0, Bundle, Item, Cmd),
      ( Cmd = item_nested(Item2) ->
          ( Body == true ->
              % (as the implicit one, if not seen before)
              gen_nested(Item2, Mod, Clauses0, [])
          ; % (conditional)
            parent_item(Item2, _, Key),
            gen_clause_target('$children'(Key, Item2), Item, Body, Clauses0, Mod)
          )
      ; gen_clause_target(Cmd, Item, Body, Clauses0, Mod)
      )
    ).

% Target for an item name, relative to the bundle (e.g., '' -> 'core',
% engine -> 'core.engine')
item_target(Bundle, '', Target) :- !, Target = Bundle.
item_target(Bundle, Item, Target) :-
    atom_concat(Bundle, '.', Target0),
    atom_concat(Target0, Item, Target).

% Name for an item path, relative to the bundle (e.g., foo.bar ->
% 'foo.bar')
path_name(Name, Name) :- atom(Name), !.
path_name('\6\dot'(Path, Name), PathName) :- atom(Name),
    path_name(Path, PathName0),
    item_target(PathName0, Name, PathName).

% Full targets for item names in Cmd: item_nested/1 (the old form of
% a child, see gen_nested/4) relative to Item,
% item_dep/1 and item_alias/1 relative to the bundle
full_item_names(item_nested(X), _Bundle, Item, Cmd) :- path_name(X, N), !,
    item_target(Item, N, Y),
    Cmd = item_nested(Y).
full_item_names(item_dep(X), Bundle, _Item, Cmd) :- path_name(X, N), !,
    item_target(Bundle, N, Y),
    Cmd = item_dep(Y).
full_item_names(item_alias(X), Bundle, _Item, Cmd) :- path_name(X, N), !,
    item_target(Bundle, N, Y),
    Cmd = item_alias(Y).
full_item_names(Cmd, _Bundle, _Item, Cmd).

% Clauses for '$children'(Key, Item) in its parent (and so on for the
% parent), unless seen before (or Item is the bundle)
gen_nested(Item, Mod, Clauses, Clauses0) :-
    ( item_seen(Item, Mod) -> Clauses = Clauses0
    ; get_bundle_name(Mod, Item) -> Clauses = Clauses0
    ; parent_item(Item, Parent, Key) ->
        assertz_fact(item_seen(Item, Mod)),
        gen_nested(Parent, Mod, Clauses, Clauses1),
        gen_clause_target('$children'(Key, Item), Parent, true, Clauses2, Mod),
        append(Clauses2, Clauses0, Clauses1)
    ; Clauses = Clauses0
    ).

% (E.g., 'core.foo.bar' -> 'core.foo', bar)
parent_item(Item, Parent, Key) :-
    atom_codes(Item, Codes),
    append(ParentCodes, "."||Name, Codes),
    \+ member(0'., Name),
    !,
    atom_codes(Parent, ParentCodes),
    atom_codes(Key, Name).

gen_clause_target(Target, Item, Body, Clauses, Mod) :-
    functor(Target, N, A),
    functor(Target0, N, A),
    Clauses0 = [( '$bundlehook_do'(Target, Item) :- Body )],
    ( hook_decl(Target0, Item, Mod) ->
        Clauses1 = Clauses0
    ;
        Clauses1 = [('$bundlehook_decl'(Target0, Item) :- true)|Clauses0],
        assertz_fact(hook_decl(Target0, Item, Mod))
    ),
    Clauses = Clauses1.

get_multifile_preds(Clauses, M) :-
    % (one pair for each item, indexed by its target)
    findall(Item, hook_decl(_, Item, M), Items0),
    sort(Items0, Items),
    findall(( m_bundlehook_do(Item, A) :- M:'$bundlehook_do'(A, Item) ),
            member(Item, Items), Clauses, Clauses1),
    findall(( m_bundlehook_decl(Item, A) :- M:'$bundlehook_decl'(A, Item) ),
            member(Item, Items), Clauses1, Clauses2),
    retractall_fact(hook_decl(_, _, M)),
    retractall_fact(item_seen(_, M)),
    retractall_fact(trait_member(_, _, _, M)),
    retractall_fact(trait_children(_, _, M)),
    %
    get_bundle_name(M, Bundle),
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
