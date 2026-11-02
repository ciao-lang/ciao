% ============================================================================
% Definitions for builder hooks

% (interface via multifiles)
:- multifile m_bundlehook_decl/2.
:- multifile m_bundlehook_do/2.

% The trait of a bundle definition (Manifest.pl and the hooks module)
% and of each of its nested items (see bundlehooks_tr)
:- new_declaration(trait/2).
:- trait(bundledef, [
    % Children: a keyed collection of nested bundledef, declared
    % with :- nested(Path) (see bundlehooks_tr)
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

% % Hooks for third-party components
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

% m_bundle_config_call(<Mod>,G) :- call(G).
% m_bundle_config_entry(<Mod>,Name,Props) :- '$bundleconfig_entry'(Name,<Mod>,Props).
:- multifile m_bundle_config_call/2.
:- multifile m_bundle_config_entry/3.
% m_bundle_foreign_config_tool(<Mod>,Name,Path)
:- multifile m_bundle_foreign_config_tool/3.
% m_bundle_foreign_dep(<Mod>,Kind,Name,Desc)
:- multifile m_bundle_foreign_dep/4.
