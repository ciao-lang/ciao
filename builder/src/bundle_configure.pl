:- module(bundle_configure, [], [assertions, basicmodes, fsyntax, hiord, datafacts, ciaobld(bundledef_calls)]).

:- doc(title, "Bundle configuration").
:- doc(author, "The Ciao Development Team").

:- doc(module, "This module computes the values of bundle
   configuration flags (@lib{bundle_flags}) based on configuration
   parameters the configuration rules (@tt{Manifest/*.hooks.pl}
   files).

@begin{alert}
TODO: Write documentation for the syntax and semantics of
configuration rules.
@end{alert}

   The configuration process may invoke external configuration tools
   if required.

   The flags given in a configuration are recorded for each bundle
   (in @tt{build/bundlereg/<bundle>.bundlecfg_input}) and given again
   in its next configurations, so that a configuration changes only
   the flags it names.  The other values are computed again by the
   configuration rules, since they may depend on the environment.  The
   option @tt{--fresh} ignores the recorded flags, @tt{--unset
   <flag>} forgets the recorded value of a flag, and @tt{--show-input}
   shows the recorded flags.").

% TODO: Define more precisely what is the semantics of configuration
%   parameters
% TODO: export some config values as condcomp conditions

:- use_module(library(lists)).
:- use_module(library(process), [process_call/3]).
:- use_module(library(messages)).
:- use_module(library(port_reify)).

:- use_module(ciaobld(builder_flags), [get_builder_flag/2]).

% ---------------------------------------------------------------------------

% Configuration flags (persistent)
:- use_module(library(bundle/bundle_flags), [
    bundle_flags_file/2,
    clean_bundle_flags/1,
    current_bundle_flag/2,
    get_bundle_flag/2,
    set_bundle_flag/2,
    save_bundle_flags/1]).

% ---------------------------------------------------------------------------
% Input for configuration

% input_flag(Name, Bundle, Value)
:- data input_flag/3.

:- pred set_config_input(Flags) # "Select the input values for configuration".
set_config_input(Flags) :-
    retractall_fact(input_flag(_, _, _)),
    set_config_input_(Flags).

set_config_input_([flag(Flag, Value)|Flags]) :- !,
    ( get_input_flag(Flag, _) ->
        true % TODO: warn if duplicated?
    ; set_input_flag(Flag, Value)
    ),
    set_config_input_(Flags).
set_config_input_([]).

get_input_flag(Bundle:Name, Value) :-
    current_fact(input_flag(Name, Bundle, Value)).

set_input_flag(Bundle:Name, Value) :-
    retractall_fact(input_flag(Name, Bundle, _)),
    asserta_fact(input_flag(Name, Bundle, Value)).

% ---------------------------------------------------------------------------

:- use_module(library(lists), [member/2, append/3]).


:- export(bundle_flag_datum/3).
:- pred bundle_flag_datum(Bundle, Name, Datum) # "@var{Datum} (which
   implements @tt{bundle_flag}) is the flag @var{Name} of @var{Bundle}:
   the element @var{Name} of its map @tt{flag} (in its hooks), a flag
   derived from one of its foreign dependencies (see
   @tt{foreign_dep_flags}), or the flag of one of its optional items
   (see @tt{item_flags}); in this order.".

bundle_flag_datum(Bundle, Name, Datum) :-
    ( (Bundle as bundledef_config).flag(Name, Datum)
    ; fdep_flag_datum(Bundle, Name, Datum)
    ; item_flag_datum(Bundle, Name, Datum)
    ).

:- use_module(ciaobld(bundlehooks/foreign_dep_flags), [fdep_flag_datum/3]).
:- use_module(ciaobld(bundlehooks/item_flags), [item_flag_datum/3]).

% The datum of the flag Bundle:Name
flag_datum(Bundle:Name, Datum) :-
    bundle_flag_datum(Bundle, Name, Datum), !.

% Flag is a flag
is_flag(Flag) :-
    flag_datum(Flag, _).

% Enumerate the flags of Bundle (in declaration order)
bundle_flag_name(Bundle, Name) :-
    bundle_flag_datum(Bundle, Name, _).

% The (first) property X of Flag
flag_def(Flag, X) :-
    flag_datum(Flag, Datum),
    obj_invoke(Datum, bundle_flag, X),
    !.

% TODO: Document bundle configuration parameters. Document
%   config_prolog_flag/3 special case.

% The rules of the flag Datum (bundle_flag members): it is needed
% (needed_if, if defined), its unique value (rule_set_value), its
% default value (rule_default, else the default of
% config_prolog_flag/3)
flag_needed(Datum) :-
    ( obj_defines(Datum, bundle_flag, needed_if) ->
        (Datum as bundle_flag).needed_if
    ; true
    ).

flag_set_value(Datum, Value) :-
    (Datum as bundle_flag).rule_set_value(Value).

flag_default(Datum, Value) :-
    ( obj_defines(Datum, bundle_flag, rule_default(_)) ->
        (Datum as bundle_flag).rule_default(Value)
    ; (Datum as bundle_flag).config_prolog_flag(_, _, Value)
    ).

% ---------------------------------------------------------------------------
% The flag being configured and those that need it (innermost first),
% for flag/1 in the rules (see config_flag_lit/1)

:- data rule_stack/1.

% Call G (once) with Stack as the rule stack
with_rule_stack(Stack, G) :-
    ( current_fact(rule_stack(Old)) -> true ; Old = [] ),
    set_fact(rule_stack(Stack)),
    once_port_reify(G, Port),
    set_fact(rule_stack(Old)),
    port_call(Port).

:- export(config_flag_lit/1).
:- pred config_flag_lit(Flag) # "@tt{flag(F(V))} in the rules of a
   bundle flag (see @lib{bundlehooks_rt}): the flag @tt{F} (of the
   bundle of the flag being configured, unless qualified as
   @tt{B:F(V)}) is configured, if not yet, and its value is
   @tt{V}".

config_flag_lit(Flag0) :-
    ( current_fact(rule_stack([HeadFlag|Seen])) -> true
    ; throw(error_msg("flag(~w) outside the rules of a bundle flag", [Flag0]))
    ),
    HeadFlag = ThisBundle:_,
    eval_config_lit(flag(Flag0), HeadFlag, Seen, ThisBundle).
      
% ---------------------------------------------------------------------------

:- use_module(ciaobld(interactive_aux)).

% TODO: Be careful with get_vers and get_patch: when uninstalling, the patch
%   version may differ with the version that we try to uninstall.

% ---------------------------------------------------------------------------

:- use_module(library(bundle/bundle_paths), [bundle_path/3]).

% ---------------------------------------------------------------------------

:- use_module(library(system), [file_exists/1]).

:- export(bundle_config_stale/1).
% Bundle has a configuration that lacks a flag derived by the builder
% (of an optional item or a foreign dependency), which configure always
% gives a value: e.g., an item added after it was configured (the flags
% of its hooks may have no value, see needed_if)
bundle_config_stale(Bundle) :-
    ( item_flag_datum(Bundle, Name, _)
    ; fdep_flag_datum(Bundle, Name, _)
    ),
    \+ current_bundle_flag(Bundle:Name, _),
    !.

:- export(bundle_has_config/1).
bundle_has_config(Bundle) :-
    FlagsFile = ~bundle_flags_file(Bundle),
    file_exists(FlagsFile).

% ---------------------------------------------------------------------------

% The full configuration of a Bundle is stored in bundlereg/ under the
% build directory, in different formats for different tools:
%
%   - Bundle.bundlecfg: internal format (saved, no sysdep)
%   - Bundle.bundlecfg_sh: version in sh format for config-sysdep.sh
%     (named in the meta_sh of an engine car, see car_maker:eng_build/1)
%
% (only for bundles listed in bundle_export_sh/1)
%
% See config-sysdep.sh (run by ciaoc --car, see nativelink__car) for the
% sysdep configuration output for engine and C code compilation.

:- use_module(library(bundle/bundle_flags),
    [restore_all_bundle_flags/0,
     reset_bundle_flags/1]).

:- use_module(ciaobld(car_maker), [bundle_flags_sh_file/1]).
% TODO: ensure_load_manifest/1: not unloaded! (do refcount or gc of modules)
:- use_module(ciaobld(manifest_compiler), [ensure_load_manifest/1]).
:- use_module(library(objtraits/objtraits_rt),
    [obj_invoke/3, obj_defines/3]).

:- export(bundleset_configure/2).
:- pred bundleset_configure(BundleSet, Flags) # "Configure the bundles
   specified in @var{BundleSet} using their configuration rules and
   the input provided by @var{Flags} and/or user interaction (if
   @tt{interactive_config} flag is specified).".

bundleset_configure(BundleSet0, Flags0) :-
    % Whole groups (a host and its fragments are configured together)
    BundleSet = ~bundleset_groups(BundleSet0),
    % Load config rules
    ( % (failure-driven loop)
      in_bundleset(BundleSet, Bundle),
        ensure_load_manifest(Bundle),
        fail
    ; true
    ),
    % Set input flags (the given ones and the recorded input)
    configure_input(BundleSet, Flags0, Flags, Inputs),
    set_config_input(Flags),
    % Materialize configuration values (based on user preferences)
    check_bundle_params(BundleSet), % (for user prefs)
    check_bundle_deps(BundleSet),
    eval_config_rules(BundleSet), % (can be interactive)
    check_bundle_config(BundleSet),
    % Save changes on configuration
    save_modified_flags(BundleSet),
    save_inputs(Inputs).

% ---------------------------------------------------------------------------
% Recorded input: the configuration flags given by the user for each
% bundle, replayed in later configurations (other values are computed
% again by the rules, since they may depend on the environment)

% Flags: Flags0 (given) followed by the recorded input of each bundle in
% BundleSet that they do not override (none with the configure_fresh
% builder flag, and without those in configure_unset); Inputs: the input
% to record for each bundle in BundleSet, as Bundle-[Name=Value, ...]
configure_input(BundleSet, Flags0, Flags, Inputs) :-
    ( get_builder_flag(configure_fresh, true) -> Fresh = yes ; Fresh = no ),
    ( get_builder_flag(configure_unset, Unset) -> true ; Unset = [] ),
    findall(Bundle-Input,
            ( in_bundleset(BundleSet, Bundle),
              bundle_input(Bundle, Fresh, Unset, Flags0, Input) ),
            Inputs),
    findall(flag(Bundle:Name, Value),
            ( member(Bundle-Input, Inputs),
              member(Name=Value, Input),
              \+ member(flag(Bundle:Name, _), Flags0) ),
            Replayed),
    show_replayed(Replayed),
    append(Flags0, Replayed, Flags).

:- use_module(ciaobld(messages_aux), [normal_message/2]).
:- use_module(library(format), [format/3, format_to_string/3]).

% (as command-line options, so that they can be copied)
show_replayed([]) :- !.
show_replayed(Replayed) :-
    findall(Opt, (member(flag(Flag, Value), Replayed),
                  flag_option(Flag, Value, Opt0),
                  Opt = " "||Opt0), Opts),
    normal_message("using the recorded flags (--fresh to ignore them):~s",
                   [~append_all(Opts)]).

append_all([]) := [].
append_all([X|Xs]) := ~append(X, ~append_all(Xs)).

% Opt: --Bundle:Name=Value, quoted for the shell if needed
flag_option(Bundle:Name, Value, Opt) :-
    V = ~format_to_string("~w", [Value]),
    ( member(C, V), \+ shell_plain(C) ->
        Opt = ~format_to_string("--~w:~w='~s'", [Bundle, Name, ~shell_quote(V)])
    ; Opt = ~format_to_string("--~w:~w=~s", [Bundle, Name, V])
    ).

shell_plain(C) :- C >= 0'a, C =< 0'z, !.
shell_plain(C) :- C >= 0'A, C =< 0'Z, !.
shell_plain(C) :- C >= 0'0, C =< 0'9, !.
shell_plain(C) :- member(C, "_-+.,/:=@%").

% (' as '\'' inside single quotes)
shell_quote([]) := [].
shell_quote([0''|Cs]) := ~append("'\\''", ~shell_quote(Cs)) :- !.
shell_quote([C|Cs]) := [C|~shell_quote(Cs)].

:- export(config_show_input/1).
% Show the recorded input of the bundles in BundleSet, one configure
% option per line
config_show_input(BundleSet) :-
    ( % (failure-driven loop)
      in_bundleset(BundleSet, Bundle),
        recorded_input(Bundle, Input),
        member(Name=Value, Input),
        flag_option(Bundle:Name, Value, Opt),
        format(user_output, "~s~n", [Opt]),
        fail
    ; true
    ).

bundle_input(Bundle, Fresh, Unset, Flags0, Input) :-
    findall(Name=Value,
            ( member(flag(Bundle:Name, Value), Flags0),
              is_flag(Bundle:Name) ),
            Given),
    ( Fresh = yes -> Recorded = []
    ; recorded_input(Bundle, Recorded)
    ),
    findall(Name=Value,
            ( member(Name=Value, Recorded),
              \+ member(Name=_, Given),
              \+ member(Bundle:Name, Unset),
              known_recorded_flag(Bundle, Name) ),
            Kept),
    append(Given, Kept, Input).

known_recorded_flag(Bundle, Name) :-
    ( is_flag(Bundle:Name) -> true
    ; show_message(warning, "Ignoring the recorded configuration flag `~w:~w' (unknown)", [Bundle, Name]),
      fail
    ).

:- use_module(engine(stream_basic), [open/3, close/1]).
:- use_module(library(read), [read/2]).
:- use_module(library(system_extra), [del_file_nofail/1]).
:- use_module(ciaobld(builder_aux), [update_file_from_clauses/3]).

% (next to Bundle.bundlecfg)
bundle_input_file(Bundle) := ~atom_concat(~bundle_flags_file(Bundle), '_input').

recorded_input(Bundle, Input) :-
    File = ~bundle_input_file(Bundle),
    ( file_exists(File) ->
        open(File, read, S),
        read_input(S, Input),
        close(S)
    ; Input = []
    ).

read_input(S, Input) :-
    read(S, T),
    ( T = end_of_file -> Input = []
    ; T = input(Name, Value) -> Input = [Name=Value|Input0], read_input(S, Input0)
    ; read_input(S, Input)
    ).

save_inputs([]).
save_inputs([Bundle-Input|Inputs]) :-
    File = ~bundle_input_file(Bundle),
    ( Input = [] ->
        del_file_nofail(File)
    ; findall(input(Name, Value), member(Name=Value, Input), Clauses),
      update_file_from_clauses(Clauses, File, _)
    ),
    save_inputs(Inputs).

% Refuse a combination of values, before any is saved: the needs of the
% flag values (see check_bundle_flag_needs/1), then each bundle's
% check_config hook, if it has one (it throws error_msg/2)
check_bundle_config(BundleSet) :-
    ( % (failure-driven loop)
      in_bundleset(BundleSet, Bundle),
        check_bundle_flag_needs(Bundle),
        ( (Bundle as bundledef_config).check_config -> true ; true ),
        fail
    ; true
    ).

:- pred check_bundle_flag_needs(Bundle) # "Throw error_msg/2 if a flag
   of @var{Bundle} has a value whose needs do not hold: the option
   @tt{needs(Value, Needs)} of a flag declaration says that the value
   @var{Value} requires each element of @var{Needs}, either
   @tt{Bundle2:Name2=Value2} (another flag value), @tt{path(Dir)} (a
   directory of @var{Bundle}, e.g., sources that a distribution may
   leave out), or @tt{active(Dep)} (an optional dependency of
   @var{Bundle} that is active, see
   @pred{bundle_group:active_optional_dep/2}).  It is checked when configuring (the tree is not checked
   again before each build).  A flag value of another bundle should
   only be needed if that bundle is a dependency, so that it is fetched
   and configured with this one.".

check_bundle_flag_needs(Bundle) :-
    ( % (failure-driven loop)
      bundle_flag_name(Bundle, Name),
        flag_datum(Bundle:Name, Datum),
        (Datum as bundle_flag).needs(Value, Needs),
        current_bundle_flag(Bundle:Name, Value),
        member(Need, Needs),
        \+ flag_need_holds(Bundle, Need),
        flag_need_error(Bundle:Name, Value, Need),
        fail
    ; true
    ).

flag_need_holds(_, Flag=Value) :- current_bundle_flag(Flag, Value).
flag_need_holds(Bundle, path(Dir)) :- file_exists(~bundle_path(Bundle, Dir)).
flag_need_holds(Bundle, active(Dep)) :- active_optional_dep(Bundle, Dep).

flag_need_error(Flag, Value, Flag2=Value2) :-
    throw(error_msg("~w=~w needs ~w=~w", [Flag, Value, Flag2, Value2])).
flag_need_error(Bundle:Name, Value, path(Dir)) :-
    throw(error_msg("~w=~w needs ~w/~w/, which this source tree does not have",
                    [Bundle:Name, Value, Bundle, Dir])).
flag_need_error(Flag, Value, active(Dep)) :-
    throw(error_msg("~w=~w needs the bundle ~w, which is absent or disabled",
                    [Flag, Value, Dep])).

save_modified_flags(BundleSet) :-
    save_modified_flags_sh(BundleSet),
    ( % (failure-driven loop)
      in_bundleset(BundleSet, Bundle),
        ( needs_save(Bundle) ->
            save_bundle_flags(Bundle) % (save .bundlecfg files)
        ; true
        ),
        fail
    ; true
    ).

needs_save(Bundle) :- dirty_bundle(Bundle), !.
needs_save(Bundle) :- \+ bundle_has_config(Bundle). 

% ---------------------------------------------------------------------------
% Auxiliary code for the sysdep configuration of engines

% (for the next engine builds, see car_maker:eng_build/1)
save_modified_flags_sh(BundleSet) :-
    ( in_bundleset(BundleSet, Bundle),
      needs_save(Bundle), bundle_export_sh(Bundle) -> 
        export_bundle_flags_as_sh(~bundle_flags_sh_file)
    ; true
    ).

% Bundles whose configuration flags are exported to sh
% TODO: only some core__ are really needed; customize
% TODO: make configurable?
bundle_export_sh(core).

:- use_module(library(stream_utils), [string_to_file/2]).
:- use_module(library(aggregates), [findall/3]).

export_bundle_flags_as_sh(FileName) :-
    Text = ~list_concat([
        "# Warning: This file has been created automatically\n\n",
        ~flags_to_sh_string]),
    string_to_file(Text, FileName).

flags_to_sh_string(String) :-
    findall(Line, flag_to_sh_assign(Line), L),
    list_concat(L, String).

% (nondet)
flag_to_sh_assign(Line) :-
    bundle_export_sh(Bundle),
    current_bundle_flag(Bundle:Name0, Value),
      atom_codes(Bundle, BundleS),
      toupper(Name0, Name),
      atom_codes(Name, NameS),
      atom_codes(Value, ValueS),
      list_concat([BundleS, "__", NameS, "=\"", ValueS, "\"\n"], Line).

:- use_module(library(hiordlib), [maplist/3]).

toupper(Name, Upper) :-
    atom_codes(Name, NameC),
    maplist(touppercode, NameC, UpperC),
    atom_codes(Upper, UpperC).

touppercode(C, U) :-
    0'a =< C,
    C =< 0'z,
    !,
    U is C + 0'A - 0'a.
touppercode(C, C).

% ---------------------------------------------------------------------------
% Verify that all user provided options (from the command-line)
% corresponds to configuration settings (a flag, is_flag/1); an
% error otherwise (a mistyped or removed flag; recorded flags that are
% no longer known are only ignored, see known_recorded_flag/2)

check_bundle_params(BundleSet) :-
    ( in_bundleset(BundleSet, Bundle),
      get_input_flag(Bundle:Name, _),
        ( Bundle = boot, is_flag(core:Name) ->
            % (special 'boot' configuration flags -- see scan_bootstrap_opts.sh)
            true
        ; is_flag(Bundle:Name) ->
            true
        ; throw(error_msg("Unknown configuration flag `~w:~w'", [Bundle, Name]))
        ),
        fail
    ; true
    ).

% ---------------------------------------------------------------------------
% Bundles in a configuration bundle set

in_bundleset(set(Bundles), Bundle) :- member(Bundle, Bundles).

:- use_module(ciaobld(bundle_group), [bundle_group/2, check_fragment_decls/1,
    active_optional_dep/2]).

:- export(bundleset_groups/2).
% The bundle set with the groups of its bundles (see bundle_group/2)
bundleset_groups(set(Bundles0)) := set(Bundles) :-
    Bundles = ~add_groups(Bundles0, Bundles0).

add_groups([], Acc) := Acc.
add_groups([B|Bs], Acc0) := ~add_groups(Bs, ~add_new(~bundle_group(B), Acc0)).

add_new([], Acc) := Acc.
add_new([X|Xs], Acc) := ~add_new(Xs, Acc2) :-
    ( member(X, Acc) -> Acc2 = Acc ; append(Acc, [X], Acc2) ).

% ---------------------------------------------------------------------------
% Check bundle dependencies

% TODO: Mark errors, abort configuration
% TODO: Hang on cyclic dependencies

:- use_module(engine(internals), ['$bundle_id'/1, '$bundle_id_off'/1]).
:- use_module(library(bundle/bundle_info), [bundle_version/2]).

check_bundle_deps(BundleSet) :-
    ( in_bundleset(BundleSet, Bundle),
      \+ '$bundle_id_off'(Bundle), % (a disabled bundle: when enabled)
        check_bundle_deps_(Bundle),
        fail
    ; true
    ).

check_bundle_deps_(Bundle) :-
    % show_message(warning, "checking deps for `~w'", [Bundle]),
    check_fragment_decls(Bundle),
    ( % (failure-driven loop)
      (Bundle as bundledef_desc).dep(Dep, Props),
        check_bundle_deps__(Bundle, Dep, Props),
        fail
    ; true
    ).

check_bundle_deps__(Bundle, Dep, Props) :- '$bundle_id'(Dep), !, % bundle is available
    ( check_bundle_constraints(Props, Dep) ->
        true
    ; throw(error_msg("requirements for bundle `~w' (required by `~w') are not met: ~q", [Dep, Bundle, Props]))
    ).
check_bundle_deps__(_Bundle, _Dep, Props) :-
    member(optional, Props), !. % ignore missing bundle if it was optional
check_bundle_deps__(Bundle, Dep, _Props) :-
    '$bundle_id_off'(Dep), !,
    throw(error_msg("bundle `~w' (required by `~w') is disabled (ciao enable ~w)", [Dep, Bundle, Dep])).
check_bundle_deps__(Bundle, Dep, _Props) :-
    throw(error_msg("missing bundle `~w' (required by `~w')", [Dep, Bundle])).

:- use_module(library(version_strings), [version_compare/3]).

% Check that constraints Cs on Bundle are met
check_bundle_constraints([], _Bundle).
check_bundle_constraints([C|Cs], Bundle) :-
    check_bundle_constraint(C, Bundle),
    check_bundle_constraints(Cs, Bundle).

check_bundle_constraint(C, Bundle) :-
    version_constraint(C, Ver2, Op), !,
    bundle_version(Bundle, Ver1), % fail if no version
    version_compare(Comp, Ver1, Ver2),
    ( eval_op(Op, Comp) -> true
    ; fail
    ).
check_bundle_constraint(_C, _Bundle). % ignore others

version_constraint(version=V, V, (=)).
version_constraint(version>=V, V, (>=)).
version_constraint(version>V, V, (>)).
version_constraint(version=<V, V, (=<)).
version_constraint(version<V, V, (<)).
version_constraint(version\=V, V, (\=)).

eval_op((=), (=)).
eval_op((>=), (>)).
eval_op((>=), (=)).
eval_op((>), (>)).
eval_op((=<), (<)).
eval_op((=<), (=)).
eval_op((<), (<)).
eval_op((\=), (>)).
eval_op((\=), (<)).

% ---------------------------------------------------------------------------
% Force a configuration flag (dangerous!)

% (the value is not checked by the configuration rules nor recorded
% as input, see configure_input/4; a configure with the flag changes
% it and runs the rules, --force-flag is for debugging)

:- export(config_force_flag/2).
% Pre: flags loaded
config_force_flag(Flag, Value) :-
    Flag = Bundle:_,
    BundleSet = set([Bundle]),
    %
    init_config_fixpo(BundleSet, yes),
    once_port_reify(config_set_flag_(Flag, Value), Port),
    reset_config_fixpo(BundleSet),
    port_call(Port),
    %
    save_modified_flags(BundleSet).

% TODO: Detect after fixpoint, not before? (for nondet flags)
config_set_flag_(Flag, Value) :-
    Flag = Bundle:Name,
    ( old_bundle_flag(Name, Bundle, OldValue),
      OldValue == Value ->
        true
    ; % value changed, mark bundle as dirty
      set_dirty_bundle(Bundle)
    ),
    set_bundle_flag(Flag, Value).

set_dirty_bundle(Bundle) :-
    ( dirty_bundle(Bundle) -> true
    ; assertz_fact(dirty_bundle(Bundle))
    ).

% ---------------------------------------------------------------------------
% Get value of a configuration flag

:- export(config_get_flag/2).
% Pre: flags loaded
config_get_flag(Flag) := Value :-
    Value = ~get_bundle_flag(Flag).

% ---------------------------------------------------------------------------
% Display the configuration options (for the command-line interface)

:- use_module(engine(io_basic)).
:- use_module(engine(messages_basic), [message/2, display_list/1]).
:- use_module(library(stream_utils), [write_string/1]).

:- export(config_list_flags/1).
% TODO: use Bundle
config_list_flags(Bundle) :-
    display_list(['Available configuration flags for bundle `', Bundle, '\'\n\n']),
    config_list_custom_flags(Bundle),
    display_list(['\n',
                  'Use --describe-flag OPT for help about a particular flag.\n',
                  '\n']).

config_list_custom_flags(Bundle) :-
    ( bundle_flag_name(Bundle, Name),
        Flag = Bundle:Name,
        show_flag_and_domain(Flag),
        fail
    ; true
    ).

show_flag_and_domain(Flag) :-
    ( flag_def(Flag, valid_values(ValidValues)) ->
        true
    ; ValidValues = 'VALUE'
    ),
    Flag = Bundle:Name,
    display_list(['  ', '--', Bundle, ':', Name, '=', ValidValues, '\n']).

:- export(config_describe_flag/1).
config_describe_flag(Flag) :-
    Flag = Bundle:Name,
    ( is_flag(Flag) ->
        describe_flag(Flag)
    ; display_list(['Unknown flag \'', Bundle, ':', Name, '\'\n\n'])
    ).

describe_flag(Flag) :-
    show_flag_and_domain(Flag),
    nl,
    flag_help_string(Flag, Help),
    write_string(Help), nl.

% Extract help text from the detailed or brief help
% TODO: compose both?
% TODO: similar to 'pred foo/1 # <txt>' and 'doc(foo/1, <txt>)'
flag_help_string(Flag, Help) :-
    ( flag_def(Flag, details(Text)) ->
        Help = Text
    ; flag_def(Flag, comment(Text)) ->
        Help = Text
    ; Help = "(No description available)"
    ).

% ===========================================================================

% Determine the values for the configuration entries (automatically or
% via user interaction, depending on bundle flag
% @tt{interactive_config})
eval_config_rules(BundleSet) :-
    init_config_fixpo(BundleSet, no),
    once_port_reify(eval_config_rules_(BundleSet), Port),
    reset_config_fixpo(BundleSet),
    port_call(Port).

eval_config_rules_(BundleSet) :-
    eval_config_mode_flag,
    ( % (failure-driven loop)
      in_bundleset(BundleSet, Bundle),
      bundle_flag_name(Bundle, Name),
      Flag = Bundle:Name,
        % display(eval_config_rule(Flag, [])), nl,
        eval_config_rule(Flag, []),
        fail
    ; true
    ).

% Evaluate rule for configuration mode flag
eval_config_mode_flag :-
    ( get_builder_flag(interactive_config, true) ->
        eval_config_rule(builder:configuration_mode, [])
    ; true
    ).

% old_bundle_flag(Name, Bundle, Value): old flag value (detect modified flags for saving)
:- data old_bundle_flag/3.
% prev_bundle_flag(Name, Bundle, Value): previous flag value (for fixpoint)
:- data prev_bundle_flag/3.
% dirty_bundle(Bundle): @var{Bundle} is dirty (flags changed)
:- data dirty_bundle/1.

init_config_fixpo(BundleSet, OneFlag) :-
    retractall_fact(dirty_bundle(_)),
    reset_config_fixpo(BundleSet), % (just in case)
    % Save old values
    restore_all_bundle_flags, % TODO: Necessary? bundle(bundle_flags) contains an initialization directive
    bundleset_bak_flags(BundleSet),
    % Clean flags if needed (for non-interactive)
    ( OneFlag = no ->
        ( get_builder_flag(interactive_config, true) ->
            % use saved config values
            true
        ; bundleset_clean_flags(BundleSet)
        )
    ; % TODO: reset only one flag? allow interactive_config?
      true
    ),
    % Copy current values (for fixpoint) to prev, and clean
    ( OneFlag = no ->
        bundleset_copy_flags(BundleSet),
        bundleset_clean_flags(BundleSet)
    ; % TODO: otherwise all flags are erased
      true
    ).

% Save current bundle flags in old_bundle_flag/3 data
bundleset_bak_flags(BundleSet) :-
    ( % (failure-driven loop)
      in_bundleset(BundleSet, Bundle),
      Flag = Bundle:Name,
      current_bundle_flag(Flag, Value),
        assertz_fact(old_bundle_flag(Name, Bundle, Value)),
        fail
    ; true
    ).

% Save current bundle flags in prev_bundle_flag/3 data
bundleset_copy_flags(BundleSet) :-
    ( % (failure-driven loop)
      in_bundleset(BundleSet, Bundle),
      Flag = Bundle:Name,
      current_bundle_flag(Flag, Value),
        assertz_fact(prev_bundle_flag(Name, Bundle, Value)),
        fail
    ; true
    ).

bundleset_clean_flags(BundleSet) :-
    ( % (failure-driven loop)
      in_bundleset(BundleSet, Bundle),
        clean_bundle_flags(Bundle),
        fail
    ; true
    ).

reset_config_fixpo(BundleSet) :-
    ( % (failure-driven loop)
      in_bundleset(BundleSet, Bundle),
        retractall_fact(old_bundle_flag(_, Bundle, _)),
        retractall_fact(prev_bundle_flag(_, Bundle, _)),
        fail
    ; true
    ).

% TODO: fix 'rule_default' and 'rule_set_value':
%  - allow 'undefined'?
%  - rule_default(_) is used for two different purposes (default values and
%    possible values)
%  - rule_set_value(_) does not allow interactive (i.e., only one possible value)
%  - rule_default(_) allow interactive (i.e., many possible values)

% Evaluate config rule for config value Name at Bundle.
eval_config_rule(Flag, _Seen) :-
    current_bundle_flag(Flag, _),
    !,
    % Already computed
    true.
eval_config_rule(Flag, Seen) :-
    member(Flag, Seen),
    !,
    % Loop in rule evaluation (not allowed)
    % TODO: This should be an error
    throw(loop_in_bundle_config_rule(Flag, Seen)).
eval_config_rule(Flag, Seen) :-
    Flag = Bundle:Name,
    ( flag_datum(Flag, Datum) ->
        true
    ; throw(undefined_bundle_config_parameter(Bundle, Name))
    ),
    % (the stack for flag/1 in its rules)
    Stack = [Flag|Seen],
    % Get config value domain
    ( flag_def(Flag, valid_values(ValidValues)) ->
        true
    ; true
    ),
    % Get configuration value:
    %
    % (1) from a bundle parameter
    % TODO: use as input instead?
    ( get_input_flag(Flag, Value) ->
        % TODO: allow it only for 'interactive'?
        Explanation = parameter
    % (2) unique possible value, from rule_set_value
    ; with_rule_stack(Stack, (flag_needed(Datum), flag_set_value(Datum, Value))) ->
        Explanation = propagated % (no other possible choice)
    % (3) choose one option (greedy or with user interaction)       
    ; with_rule_stack(Stack, flag_needed(Datum)),
      ( with_rule_stack(Stack, flag_default(Datum, DefaultValue)) ->
          ExplanationDefault = default % (default value)
      ; ExplanationDefault = none,
        show_message(warning, "No possible value for `~w', which is a required parameter.", [Flag]),
        fail
      ),
      % TODO: Default sometimes means a possible value
      ( % \+ flag_def(Flag, noprevious),
        prev_bundle_flag(Name, Bundle, PrevValue) ->
          ExplanationPrev = previous % (previous value)
      ; ExplanationPrev = none,
        PrevValue = DefaultValue
      ),
      % TODO: split in a different set of rules?
      % TODO: explain only if not customizing?
      % Explain default value
      ( flag_def(Flag, default_comment(Message)) ->
          display_default(Flag, Message, DefaultValue)
      ; true
      ),
      % Explain a particular default value
      ( nonvar(DefaultValue),
        flag_def(Flag, default_value_comment(DefaultValue, MessageVal)) ->
          message(warning, $$(MessageVal))
      ; true
      ),
      % Choose value
      ( interactive_flag(Flag) ->
          % ask for a value, interactively from the user
          flag_help_string(Flag, Help),
          ask_option_value(Help, Name, ValidValues, DefaultValue, PrevValue, Value)
      ; % choose default value
        Value = DefaultValue
      ),
      ( Value == DefaultValue ->
          Explanation = using_default(ExplanationDefault)
      ; Explanation = customized
      )
    ),
    !,
    % TODO: do proper type check and definition
    check_bundle_flag_domain(Flag, Value, ValidValues),
    % Set value
    %display(config_value(Bundle, Name, Value, Explanation)), nl,
    config_set_flag_(Flag, Value),
    % Show selected value
    show_bundle_flag(Flag, Value).

% The flag can be configured interactively
interactive_flag(_) :-
    % none if not interactive
    \+ get_builder_flag(interactive_config, 'true'),
    !,
    fail.
interactive_flag(builder:configuration_mode) :- % (always ask on interactive)
    !.
interactive_flag(Flag) :-
    ( flag_def(Flag, interactive(ConfigModes))
    ; flag_def(Flag, interactive), ConfigModes = ['basic', 'advanced']
    ),
    current_bundle_flag(builder:configuration_mode, ConfigMode),
    member(ConfigMode, ConfigModes),
    !.

eval_config_lit(flag(Flag0), HeadFlag, Seen, ThisBundle) :-
    decomp_flag(Flag0, ThisBundle, Flag, Value),
    eval_config_rule(Flag, [HeadFlag|Seen]),
    ( current_bundle_flag(Flag, Value0) ->
        true
    ; fail
    ),
    Value = Value0.

% Split flag from value in flag(_), bundle-qualifying if not qualified.
decomp_flag(BundleNameVal, ThisBundle, Bundle:Name, Value) :- !,
    ( BundleNameVal = Bundle:NameVal0 ->
        NameVal = NameVal0
    ; NameVal = BundleNameVal,
      Bundle = ThisBundle
    ),
    NameVal =.. [Name, Value].

% TODO: do proper type checking
check_bundle_flag_domain(Flag, Value, ValidValues) :-
    ( var(ValidValues) ->
        true
    ; ground(Value), member(Value, ValidValues) ->
        true
    ; throw(error_msg("invalid value \'~w\' for ~w. Valid values are: ~w", [Value, Flag, ValidValues]))
    ).

show_bundle_flag(Flag, Value) :-
    % TODO: Do not show values that are not configurable by the user?
    % This shows the value for the configuration option
    flag_show_string(Flag, ShowName),
    display_option(ShowName, Value).

% ---------------------------------------------------------------------------
% Pretty print bundle flags

flag_show_string(Flag, ShowName) :-
    ( flag_def(Flag, comment(Comment)) ->
        true
    ; Comment = ""
    ),
    flag_show_string_(Flag, Comment, ShowName).

flag_show_string_(Flag, Comment, ShowName) :-
    Flag = Bundle:Name,
    atom_codes(Bundle, BundleS),
    atom_codes(Name, NameS),
    ( Comment = "" ->
        list_concat([BundleS, ":", NameS], ShowName)
    ; list_concat([Comment/*, BundleS, ":", NameS*/], ShowName)
    ).

% TODO: messages can still be confusing
display_default(Flag, Comment, Value) :-
    flag_show_string_(Flag, Comment, ShowName),
    display('   [ '),
    write_string(ShowName),
    display('? '),
    display(Value),
    display(' ]\n').

display_option(ShowName, Value) :-
    display('   '),
    write_string(ShowName),
    display('... '),
    display_list([Value, '\n']).

% ---------------------------------------------------------------------------
% Set of set_prolog_flags from bundle config values (non-default values)

% TODO: Does it belong to this module or to bundle_flags?
% TODO: Bundle is missing

:- use_module(library(aggregates), [findall/3]).
:- use_module(engine(runtime_control), [set_prolog_flag/2]).

:- export(set_prolog_flags_from_bundle_flags/1).
set_prolog_flags_from_bundle_flags(Gs) :-
    findall(
        set_prolog_flag(FlagName, CurrValue),
        (
            config_flag_entry(FlagName, _Values, Default, CurrValue),
            (CurrValue \== Default)
        ),
        Gs0),
    % Import set_prolog_flag/2 if needed
    ( Gs0 = [] -> Gs = []
    ; Gs = [use_module(engine(runtime_control), [set_prolog_flag/2])|Gs0]
    ).

% TODO: Store in saved configuration instead?
config_flag_entry(Flag, Values, Default, CurrValue) :-
    % (the bundles with flags)
    obj_defines(Bundle, bundledef_config, flag(_, _)),
    (Bundle as bundledef_config).flag(Name, Datum), % (not derived: none has config_prolog_flag/3)
    (Datum as bundle_flag).config_prolog_flag(Flag, Values, Default),
    CurrValue = ~get_bundle_flag(Bundle:Name).


