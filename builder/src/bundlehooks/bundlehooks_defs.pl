% ============================================================================
% Definitions for builder hooks

% The trait of a bundle definition (Manifest.pl and the hooks module)
% and of each of its nested items (see bundlehooks_tr; its dispatch
% predicates, see bundletraits_tr)
:- new_declaration(trait/2).
:- trait(bundledef, [
    % Children: the nested objects, of any kind (see nested_decl
    % below)
    '$children'(bundledef),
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
    optional_dep_active/1
]).

% Kinds of nested objects: D(K) { ... } declares the nested object K
% of the current object, which implements T (see bundletraits_tr);
% with decl, also :- D(K)
:- new_declaration(nested_decl/2).
:- new_declaration(nested_decl/3).
:- nested_decl(nested, bundledef, [decl]). % (items)

% % Hooks for third-party components
% (generated from :- def_third_party(Lib, Props), see bundlehooks_tr)

% TODO: replace the m_third_party_* multifiles by this trait
%   (receiver: the third-party library, e.g., gsl); the optional
%   members need a default (X.M :- fail) since traits dispatches
%   every member
%
% :- trait(third_party, [
%     name/0,
%     version/1,
%     source_url/1,
%     source_url/2, % (Platform, URL)
%     source_md5/1,
%     source_md5/2, % (Platform, MD5)
%     libdir/1,
%     patch/1,
%     build_system/1,
%     update_config_scripts/0,
%     option1/1,
%     option2/2,
%     custom_configure/1,
%     custom_build/1,
%     custom_install/1
% ]).
:- discontiguous m_third_party_name/1.
:- multifile m_third_party_name/1.
:- discontiguous m_third_party_version/2.
:- multifile m_third_party_version/2.
:- discontiguous m_third_party_source_url/2.
:- multifile m_third_party_source_url/2.
:- discontiguous m_third_party_source_md5/2.
:- multifile m_third_party_source_md5/2.
:- discontiguous m_third_party_source_url/3.
:- multifile m_third_party_source_url/3.
:- discontiguous m_third_party_source_md5/3.
:- multifile m_third_party_source_md5/3.
:- discontiguous m_third_party_libdir/2.
:- multifile m_third_party_libdir/2.
:- discontiguous m_third_party_patch/2.
:- multifile m_third_party_patch/2.
:- discontiguous m_third_party_build_system/2.
:- multifile m_third_party_build_system/2.
:- discontiguous m_third_party_update_config_scripts/1.
:- multifile m_third_party_update_config_scripts/1.
:- discontiguous m_third_party_option1/2.
:- multifile m_third_party_option1/2.
:- discontiguous m_third_party_option2/3.
:- multifile m_third_party_option2/3.
:- discontiguous m_third_party_custom_configure/2.
:- multifile m_third_party_custom_configure/2.
:- discontiguous m_third_party_custom_build/2.
:- multifile m_third_party_custom_build/2.
:- discontiguous  m_third_party_custom_install/2.
:- multifile m_third_party_custom_install/2.

% % Hooks for configuration rules
% (generated for each hooks module, see bundlehooks_tr)

% TODO: write :- bundle_flag(Name, Props) as flag(Name) { ... }, a
%   child of the bundle in the collection flag, with this trait; its
%   members are the properties (a rule P(V) :- G is the property
%   P(V, G), needed_if :- G is needed_if(G)); later, replace
%   m_bundle_config_call/2 and m_bundle_config_entry/3 by its dispatch
%
% :- trait(bundle_flag, [
%     (_.comment(_) :- fail),
%     (_.details(_) :- fail),
%     (_.valid_values(_) :- fail),
%     (_.default_comment(_) :- fail),
%     (_.default_value_comment(_, _) :- fail), % (Value, Comment)
%     (_.rule_default(_) :- fail),             % (or a rule)
%     (_.rule_set_value(_) :- fail),           % (or a rule)
%     (_.needed_if :- true),                   % (or a rule)
%     (_.needs(_, _) :- fail),                 % (Value, Needs)
%     (_.interactive :- fail),                 % (= interactive([basic, advanced]))
%     (_.interactive(_) :- fail),              % (ConfigModes)
%     (_.config_prolog_flag(_, _, _) :- fail)  % (FlagName, Values, Default)
% ]).

% m_bundle_config_call(<Mod>,G) :- call(G).
% m_bundle_config_entry(<Mod>,Name,Props) :- '$bundleconfig_entry'(Name,<Mod>,Props).
:- multifile m_bundle_config_call/2.
:- multifile m_bundle_config_entry/3.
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
