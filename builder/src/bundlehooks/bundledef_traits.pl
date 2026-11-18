:- module(bundledef_traits, [], [assertions, objtraits]).

:- doc(title, "The traits of bundle definitions").

:- doc(module, "The traits of a bundle definition (@tt{Manifest.pl} and
   its hooks module, see @tt{bundlehooks_tr}) and of its nested items,
   one per part of the builder that reads them, grouped by the alias
   @tt{bundledef}: this module defines them (see @lib{objtraits}); the
   hooks modules and the parts of the builder that call them import
   it.  Members are required unless declared @tt{:- allow_undefined(T)}
   or @tt{(T.F/N)}, optional (every hook is optional).  What
   @tt{Manifest.pl} may define is the policy of @tt{manifest_sents}.").

% Description of the bundle (read by manifest_compiler, bundle_fetch,
% bundle_update, bundle_group)
:- trait(bundledef_desc, [
    version/1,
    alias_paths/1,
    dep/2,                   % (Dep, Props), from depends/1
    service/2
]).
:- allow_undefined(bundledef_desc).

% Configuration (read by bundle_configure, foreign_*, bundle_group)
:- trait(bundledef_config, [
    % Flags: flag(Key, Datum), objects of bundle_flag (flag(K) { ... }
    % in hooks, see bundlehooks_tr)
    map(flag, bundle_flag),
    % Foreign dependencies: foreign_dep(Key, Datum), objects of
    % foreign_dep (foreign_dep(K) { ... }: how to get it)
    map(foreign_dep, foreign_dep),
    cond_config_fact/3,
    optional_dep_active/1,
    can_enable/1,            % yes or no(Why): whether the bundle can be
                             % enabled here, after its flags are
                             % configured (none: yes; see bundle_switch)
    check_config/0
]).
:- allow_undefined(bundledef_config).

% Structure (read by the traversal of builder_cmds and ciao info)
:- trait(bundledef_item, [
    % Children: '$children'(Key, Item), the items (nested objects, named
    % by their path: core.engine), which implement bundledef (a block
    % K { ... } in hooks) and the other traits of the bundle (:- impl(T)
    % in hooks)
    map('$children', bundledef, [key_path, inherit_impl]),
    item_alias/1,
    item_dep/1,
    item_dep/2,              % (Item, Props), Props as for bundles ([optional])
    explicit_only/0,
    % An optional item: built when its flag is yes (see item_flags)
    optional/0,
    optional/1,              % (RelPath) present when RelPath exists
    needs_dep/1,             % (Bundle) an optional dependency of the bundle that must be active
    comment/1,
    details/1
]).
:- allow_undefined(bundledef_item).
% (a path of items from the bundle, e.g. engine, is the datum of the
% item, core.engine)
:- meta_predicate bundledef_item.item_alias('$elem'('$children')),
                  bundledef_item.item_dep('$elem'('$children')),
                  bundledef_item.item_dep('$elem'('$children'), ?).

% The bin grade: its targets and steps (a step replaces the default of
% the grade, if any)
:- trait(bundledef_bin, [
    lib/1,
    lib_force_build/1,
    skip_lib/1,              % (Path) a subdirectory that lib/1 leaves out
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
:- allow_undefined(bundledef_docs).

% The analyze grade (its targets: those of bin)
:- trait(bundledef_analyze, [
    analyze_/0 % TODO: the step of the command analyze (rename?)
]).
:- allow_undefined(bundledef_analyze).

% Tasks (read by builder_cmds)
:- trait(bundledef_tasks, [
    test_dir/1,              % (Path) unit tests, run by test/0 by default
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


% % Foreign dependencies

% The trait of a foreign dependency: the block foreign_dep(Lib) { ... }
% declares the element Lib of the map foreign_dep of the bundle, with
% these members, all optional (config_tool/1, pkg_config/1 and cmd/1:
% how the system's copy is detected; the first two also give its
% location and version)
:- trait(foreign_dep, [
    config_tool/1,           % (Tool) e.g. 'gsl-config', with --prefix, --version
    pkg_config/1,            % (Name) for pkg-config
    cmd/1,                   % (Name) a command of the system, in the PATH
    comment/1,               % (Str) what it is (e.g., in reasons)
    package/1,               % (Name) a package, for build_system(M) of a
                             % package manager M (e.g., npm)
    depends/1,               % (Ls) blocks of the bundle that our build
                             % of this one needs
    indirect/0,              % the bundle uses it only through the
                             % blocks that depend on it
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
:- allow_undefined(foreign_dep).

% % Bundle flags (configuration)

% The trait of a bundle flag: the block flag(Name) { ... } declares
% the element Name of the map flag of
% the bundle, with these members, all optional (needed_if holds if not
% defined)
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
