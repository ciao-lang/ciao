% ============================================================================
% Definitions for builder hooks

% The trait of a bundle definition (Manifest.pl and the hooks module)
% and of each of its nested items (see bundlehooks_tr; its dispatch
% predicates, see bundletraits_tr)
:- new_declaration(trait/2).
:- trait(bundledef, [
    % Children: the nested objects (see nested_decl below)
    '$children'(bundledef),
    % Flags: flag(Key, Datum), the elements of kind flag (see
    % nested_decl below)
    flag/2,
    % Third-party libraries: third_party(Key, Datum), the elements of
    % kind third_party (see nested_decl below)
    third_party/2,
    % Steps (a definition replaces the default of the grade, if any)
    prepare_build_bin/0,
    build_bin/0,
    prepare_build_docs/0,
    build_docs/0,
    clean_bin/0,
    clean_docs/0,
    install_bin/0,
    uninstall_bin/0,
    install_docs/0,
    uninstall_docs/0,
    register/0,
    unregister/0,
    test/0,
    bench/0,
    analyze_/0, % TODO: the step of the command analyze (rename?)
    custom_run/2,
    check_config/0,
    % Targets
    lib/1,
    lib_force_build/1,
    src/1,
    assets/1,
    assets/2,
    cmd/1,
    cmd/2,
    cmd_raw/3,
    eng/2,
    manual/2,
    readme/2,
    % Structure
    item_alias/1,
    item_dep/1,
    explicit_only/0,
    % Configuration
    cond_config_fact/3,
    optional_dep_active/1,
    % Data of Manifest.pl
    version/1,
    alias_paths/1,
    dep/2,                   % (Dep, Props), from depends/1
    service/2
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

% m_bundle_foreign_config_tool(<Mod>,Name,Path)
:- multifile m_bundle_foreign_config_tool/3.
% m_bundle_foreign_dep(<Mod>,Kind,Name,Desc)
:- multifile m_bundle_foreign_dep/4.

% TODO: replace m_bundle_foreign_config_tool/3 and
%   m_bundle_foreign_dep/4 (written by hand in hooks modules) by
%   members of bundledef, and add third_party_preinstalled/0 (a plain
%   predicate today, called by name by the flags that
%   :- third_party_flags generates); needs a way to call a hook from
%   the bodies of the hooks module, e.g.,
%   ~foreign_config_tool(gsl) in third_party_preinstalled:
%
%     foreign_config_tool/2, % (Lib, Tool)
%     foreign_dep/3,         % (Kind, Name, Desc)
%     third_party_preinstalled/0
