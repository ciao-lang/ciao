% ============================================================================
% Definitions for builder hooks

% The traits of a bundle definition (Manifest.pl and the hooks module)
% and of each of its nested items, grouped by the alias bundledef (see
% bundlehooks_tr; their dispatch predicates, see bundletraits_tr).
% Each trait is data (facts in Manifest.pl or the hooks, also rules in
% the hooks) or actions (only in the hooks).
:- new_declaration(trait/2).
:- new_declaration(trait_alias/2).

% Description of the bundle (data)
:- trait(bundledef_desc, [
    version/1,
    alias_paths/1,
    dep/2,                   % (Dep, Props), from depends/1
    service/2
]).

% Configuration (data)
:- trait(bundledef_config, [
    % Flags: flag(Key, Datum), the elements of kind flag (see
    % nested_decl below)
    flag/2,
    % Third-party libraries: third_party(Key, Datum), the elements of
    % kind third_party (see nested_decl below)
    third_party/2,
    foreign_dep/3,           % (Kind, Name, Desc), Kind is cmd or npm
    foreign_config_tool/2,   % (Lib, Tool)
    cond_config_fact/3
]).

% Configuration (actions)
:- trait(bundledef_config_rules, [
    check_config/0,
    third_party_preinstalled/0,
    optional_dep_active/1
]).

% Structure (data)
:- trait(bundledef_item, [
    % Children: the nested objects (see nested_decl below)
    '$children'(bundledef),
    item_alias/1,
    item_dep/1,
    explicit_only/0
]).

% Targets of the bin grade (data)
:- trait(bundledef_bin, [
    lib/1,
    lib_force_build/1,
    src/1,
    assets/1,
    assets/2,
    cmd/1,
    cmd/2,
    cmd_raw/3,
    eng/2
]).

% Steps of the bin grade (actions; a definition replaces the default of
% the grade, if any)
:- trait(bundledef_bin_steps, [
    prepare_build_bin/0,
    build_bin/0,
    clean_bin/0,
    install_bin/0,
    uninstall_bin/0,
    register/0,
    unregister/0
]).

% Targets of the docs grade (data)
:- trait(bundledef_docs, [
    manual/2,
    readme/2
]).

% Steps of the docs grade (actions)
:- trait(bundledef_docs_steps, [
    prepare_build_docs/0,
    build_docs/0,
    clean_docs/0,
    install_docs/0,
    uninstall_docs/0
]).

% Steps of the analyze grade (actions)
:- trait(bundledef_analyze_steps, [
    analyze_/0 % TODO: the step of the command analyze (rename?)
]).

% Tasks (actions)
:- trait(bundledef_tasks, [
    test/0,
    bench/0,
    custom_run/2
]).

:- trait_alias(bundledef, [
    bundledef_desc,
    bundledef_config,
    bundledef_config_rules,
    bundledef_item,
    bundledef_bin,
    bundledef_bin_steps,
    bundledef_docs,
    bundledef_docs_steps,
    bundledef_analyze_steps,
    bundledef_tasks
]).

% Kinds of nested objects: D(K) { ... } declares the nested object K
% of the current object, which implements T (see bundletraits_tr);
% with decl, also :- D(K)
:- new_declaration(nested_decl/2).
:- new_declaration(nested_decl/3).
:- nested_decl(nested, bundledef, [decl]). % (items)

% % Third-party libraries

% The trait of a third-party library: :- def_third_party(Lib, Props)
% or the block third_party(Lib) { ... } declare the element Lib of the
% member third_party of the bundle (see the kind third_party below)
% with these members, all optional
:- trait(third_party, [
    version/1,
    source_url/1,
    source_url/2,            % (Platform, URL)
    source_md5/1,
    source_md5/2,            % (Platform, MD5)
    libdir/1,
    patch/1,
    build_system/1,
    update_config_scripts/0,
    option1/1,
    option2/2,
    custom_configure/1,
    custom_build/1,
    custom_install/1
]).
:- nested_decl(third_party, third_party, [member(third_party)]). % (libraries)

% % Bundle flags (configuration)

% The trait of a bundle flag: :- bundle_flag(Name, Props) or the
% block flag(Name) { ... } declare the element Name of the member flag
% of the bundle (see the kind flag below) with these members, all
% optional (needed_if holds if not defined)
:- trait(bundle_flag, [
    comment/1,
    details/1,
    valid_values/1,
    default_comment/1,
    default_value_comment/2, % (Value, Comment)
    rule_default/1,
    rule_set_value/1,
    needed_if/0,
    needs/2,                 % (Value, Needs)
    interactive/0,           % (= interactive([basic, advanced]))
    interactive/1,           % (ConfigModes)
    config_prolog_flag/3     % (FlagName, Values, Default)
]).
:- nested_decl(flag, bundle_flag, [member(flag)]). % (flags)
