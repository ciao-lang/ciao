% ============================================================================
% Definitions for builder hooks

% The traits of a bundle definition (Manifest.pl and the hooks module)
% and of each of its nested items, one per part of the builder that
% reads them, grouped by the alias bundledef (see bundlehooks_tr; their
% dispatch predicates, see objtraits_tr in library(objtraits))
:- new_declaration(trait/2).
:- new_declaration(trait_alias/2).
% :- trait_children(T, CT): the member '$children'(Key, Item) of T is a
% collection of nested objects that implement CT (see bundlenested_tr)
:- new_declaration(trait_children/2).
% Members are required unless declared otherwise (see objtraits_tr):
% :- allow_shallow(T) or (T.F/N): may have facts in Manifest.pl (the
% shallow part); :- allow_undefined(T) or (T.F/N): optional (every hook
% is optional)

% Description of the bundle (read by manifest_compiler, bundle_fetch,
% bundle_update, bundle_group)
:- trait(bundledef_desc, [
    version/1,
    alias_paths/1,
    dep/2,                   % (Dep, Props), from depends/1
    service/2
]).
:- allow_shallow(bundledef_desc).

% Configuration (read by bundle_configure, third_party_*, bundle_group)
:- trait(bundledef_config, [
    % Flags: flag(Key, Datum), the elements of kind flag (see
    % nested_decl below)
    flag/2,
    % Third-party libraries: third_party(Key, Datum), the elements of
    % kind third_party (see nested_decl below)
    third_party/2,
    foreign_dep/3,           % (Kind, Name, Desc), Kind is cmd or npm
    foreign_config_tool/2,   % (Lib, Tool)
    third_party_preinstalled/0,
    cond_config_fact/3,
    optional_dep_active/1,
    check_config/0
]).
:- allow_undefined(bundledef_config).

% Structure (read by the traversal of builder_cmds and ciao info)
:- trait(bundledef_item, [
    % Children: the nested objects (see trait_children and nested_decl
    % below)
    '$children'/2,
    item_alias/1,
    item_dep/1,
    explicit_only/0
]).
:- allow_shallow(bundledef_item).
:- trait_children(bundledef_item, bundledef).

% The bin grade: its targets and steps (a step replaces the default of
% the grade, if any)
:- trait(bundledef_bin, [
    lib/1,
    lib_force_build/1,
    src/1,
    assets/1,
    assets/2,
    cmd/1,
    cmd/2,
    cmd_raw/3,
    eng/2,
    prepare_build_bin/0,
    build_bin/0,
    clean_bin/0,
    install_bin/0,
    uninstall_bin/0,
    register/0,
    unregister/0
]).
:- allow_shallow(bundledef_bin.lib/1).
:- allow_shallow(bundledef_bin.cmd/1).
:- allow_shallow(bundledef_bin.cmd/2).
:- allow_shallow(bundledef_bin.eng/2).
:- allow_undefined(bundledef_bin).

% The docs grade: its targets and steps
:- trait(bundledef_docs, [
    manual/2,
    readme/2,
    prepare_build_docs/0,
    build_docs/0,
    clean_docs/0,
    install_docs/0,
    uninstall_docs/0
]).
:- allow_shallow(bundledef_docs.manual/2).
:- allow_shallow(bundledef_docs.readme/2).
:- allow_undefined(bundledef_docs).

% The analyze grade (its targets: those of bin)
:- trait(bundledef_analyze, [
    analyze_/0 % TODO: the step of the command analyze (rename?)
]).
:- allow_undefined(bundledef_analyze).

% Tasks (read by builder_cmds)
:- trait(bundledef_tasks, [
    test/0,
    bench/0,
    custom_run/2
]).
:- allow_undefined(bundledef_tasks).

:- trait_alias(bundledef, [
    bundledef_desc,
    bundledef_config,
    bundledef_item,
    bundledef_bin,
    bundledef_docs,
    bundledef_analyze,
    bundledef_tasks
]).

% Kinds of nested objects: D(K) { ... } declares the nested object K
% of the current object, which implements T (see bundlenested_tr);
% with decl, also :- D(K)
:- new_declaration(nested_decl/2).
:- new_declaration(nested_decl/3).

% :- impl(T): the bundle and its items implement T, besides bundledef
% (e.g., the trait of a grade defined outside the builder, whose
% declaration the hooks module includes)
:- new_declaration(impl/1).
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
:- allow_undefined(third_party).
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
:- allow_undefined(bundle_flag).
:- nested_decl(flag, bundle_flag, [member(flag)]). % (flags)
