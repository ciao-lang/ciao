:- module(_, [], [fsyntax, hiord, assertions, regtypes, isomodes, datafacts, ciaobld(bundledef_calls)]).

:- doc(title, "Manifest compiler").
:- doc(author, "Jose F. Morales").

:- doc(module, "This module implements predicates to load, consult,
   and compile @tt{Manifest.pl} files. A Manifest file allows the
   specification of a bundle:

   @begin{itemize}
   @item dependencies to other bundles
   @item configuration flags (see @lib{bundle_configure})
   @item primitive targets (see @lib{grade_bin}, @lib{grade_docs}, etc.)
   @item nested definitions for bundle parts
   @item custom definitions for build commands (see @lib{builder_cmds})
   @end{itemize}

@begin{note}
NOTE: Configuration flags and nested definitions must be defined in a
@tt{<bundle>.hooks.pl} module. 
@end{note}

   The dependencies are given with @tt{depends(Deps)}, where each
   element is a bundle name or @tt{Bundle-Props}.  The properties are:

   @begin{itemize}
   @item @tt{optional}: the bundle is used when it is present.
   @item @tt{host}: this bundle is an @concept{extension} of
     @tt{Bundle}, its @concept{host}.
   @item @tt{fragment} (in a host): an extension that must be available
     when the host is compiled, since the compiled code of the host
     depends on its presence and configuration.  It must declare the
     host as @tt{Host-[host]}.  A host and its present fragments are
     configured together and built together, whatever the order in
     which they are given to the build commands (see
     @lib{bundle_group}): first the dependencies of all of them, then
     the preparation step of each one (e.g., generating files that the
     host includes), then the host, and then the fragments.
   @end{itemize}

   An optional dependency is @concept{active} when it is present,
   enabled (if it has an @tt{enabled} configuration flag), and accepted
   by the hook @tt{optional_dep_active/1} of the bundle, if it defines
   one (e.g., a reduced version of the bundle may accept none).  The
   hooks of a bundle can generate its configuration facts for its active
   optional dependencies with @tt{generate_config_auto/2} (see
   @lib{builder_aux}), and a host builds only its active fragments.

   Use @pred{make_bundlereg/3} for processing of @tt{Manifest.pl}
   files into bundle registry entries. Bundle registries are written
   using @lib{fastrw} so that the support code to load them is
   minimal. They include cheaper runtime meta-information (like
   dependencies, versions, @concept{path alias}es, etc.).

   For registered bundles, you can use @pred{ensure_load_manifest/1}
   and @pred{manifest_call/2} for loading and consulting a bundle
   specification.

   @begin{note}
   NOTE: Users should never call custom build command definitions
   directly with @pred{manifest_call/2}. Use @lib{builder_cmds}
   instead.
   @end{note}
").

:- doc(bug, "Simplify reusing the module compiler and some translation
   modules").

:- use_module(engine(stream_basic)).
:- use_module(engine(io_basic)).
% TODO: error_messages are ignored; mark erroneous Manifests
:- use_module(library(messages), [error_message/2]).

% ===========================================================================
:- doc(section, "_Database").

% manifest_loaded(Bundle, Status): Manifest.pl and the .hooks.pl
% module loaded by ensure_load_manifest/1 (loaded), or being loaded
% (loading)
:- data manifest_loaded/2.

% (calls on members of bundles and items)
:- use_module(library(objtraits/objtraits_rt), [
    obj_invoke/3, obj_defines/3, obj_implements/2]).
% (the dispatch predicates and tables of the traits of bundle definitions)
:- use_module(ciaobld(bundlehooks/bundledef_traits), []).

% (module that does dynamic use_module of manifest_hooks)
:- use_module(ciaobld(bundlehooks_holder)).

% ===========================================================================
:- doc(section, "Location of bundles and manifests").

:- use_module(library(pathnames), [path_concat/3, path_split/3, path_is_root/1]).
:- use_module(library(system), [file_exists/1]).

:- export(is_bundledir/1).
:- pred is_bundledir(BundleDir) # "@var{BundleDir} is the directory
   for a bundle (i.e., contains a Manifest.pl file".

is_bundledir(BundleDir) :-
    locate_manifest_file(BundleDir, _).

:- use_module(ciaobld(bundlehooks/manifest_sents), [locate_manifest_file/2]).

:- export(manifest_bundle_name/2).
:- pred manifest_bundle_name(BundleDir, Bundle) # "@var{Bundle} is
   the name declared in the manifest of the bundle at
   @var{BundleDir} (its first sentence, @tt{:- bundle(Bundle)}).
   Fails with an error message if there is none.".

manifest_bundle_name(BundleDir, Bundle) :-
    locate_manifest_file(BundleDir, ManifestFile),
    open(ManifestFile, read, S),
    once_port_reify(read(S, Sent), Port),
    close(S),
    port_call(Port),
    ( Sent = (:- bundle(Bundle0)), atom(Bundle0) ->
        Bundle = Bundle0
    ; error_message("Missing ':- bundle/1' declaration on ~w", [ManifestFile]),
      fail
    ).

:- export(lookup_bundle_root/2).
:- pred lookup_bundle_root(File, BundleDir) # "Detect the bundle root
   dir for the given File (a directory or normal file)".

lookup_bundle_root(File, BundleDir) :-
    fixed_absolute_file_name(File, '.', Path),
    lookup_bundle_root_(Path, BundleDir).

lookup_bundle_root_(File, BundleDir) :-
    is_bundledir(File),
    !,
    % Found a bundle dir
    BundleDir = File.
lookup_bundle_root_(File, BundleDir) :-
    % Not a bundle dir, visit the parent
    \+ path_is_root(File),
    path_split(File, Dir, _),
    lookup_bundle_root_(Dir, BundleDir).

% ===========================================================================
:- doc(section, "Load manifest and hooks").
% NOTE: The bundle Manifest must be already registered.

:- use_module(library(system), [cd/1, working_directory/2, file_exists/1]).
:- use_module(library(port_reify), [once_port_reify/2, port_call/1]).
:- use_module(library(bundle/bundle_paths), [bundle_path/3, bundle_path/4]).
:- use_module(engine(internals), ['$bundle_id'/1]).
:- use_module(ciaobld(builder_aux), [ensure_builddir/2, known_bundle/1]).

:- doc(bug, "ensure_load_manifest/1 requires previous make_bundlereg").
:- doc(bug, "ensure_load_manifest/1 not unloaded; no refcount or module GC").

%:- export(check_known_bundle/1).
:- pred check_known_bundle(Bundle) # "Check that Bundle is registered
   (enabled or disabled)".
check_known_bundle(Bundle) :-
    ( nonvar(Bundle), known_bundle(Bundle) ->
        true
    ; throw(unknown_bundle(Bundle))
    ).

:- export(ensure_load_manifest/1).
:- pred ensure_load_manifest(Target) # "Ensure that the manifest for
   @var{Target} is loaded (including Manifest sentences and .hooks.pl
   modules). The bundle must have been scanned before, so that its
   source directory is known.".

ensure_load_manifest(Target) :-
    ensure_load_manifest_(Target).
%   % If target is an item of a bundle, check that it is a valid item
%   % TODO: we can use '$children' but it is not declared for all items (e.g., static_engine)
%   ( _Item = '' -> true
%   ; ...
%   ).

% If the load fails or throws, nothing is marked loaded (so that a
% later call loads again and reports the same error).
ensure_load_manifest_(Target) :-
    split_target(Target, Bundle, _Item),
    ( manifest_loaded(Bundle, Loaded) -> true ; Loaded = none ),
    ( Loaded = loading ->
        throw(error_msg("loading the manifest of ~w needs it already loaded (cycle)", [Bundle]))
    ; Loaded = loaded ->
        true
    ; set_manifest_loaded(Bundle, loading),
      once_port_reify(load_manifest_full(Bundle), Port),
      ( Port = success -> set_manifest_loaded(Bundle, loaded)
      ; set_manifest_loaded(Bundle, none)
      ),
      port_call(Port)
    ).

% (the hooks module includes Manifest.pl, see bundlehooks_tr; then the
% rules that are not syntax, see bundle_check)
load_manifest_full(Bundle) :-
    check_known_bundle(Bundle), % TODO: bundle must have been scanned before
    BundleDir = ~bundle_path(Bundle, '.'),
    ensure_builddir(Bundle, 'cache'), % (for out-of-tree builds) % TODO: create dir from ciaoc?
    load_manifest_hooks(Bundle, BundleDir),
    validate_bundle(Bundle).

:- use_module(ciaobld(bundle_check), [validate_bundle/1]).

set_manifest_loaded(Bundle, Status) :-
    retractall_fact(manifest_loaded(Bundle, _)),
    ( Status = none -> true
    ; assertz_fact(manifest_loaded(Bundle, Status))
    ).

% Load the hooks module (with its Manifest.pl)
load_manifest_hooks(Bundle, BundleDir) :-
    HooksFile = ~hooks_module_file(Bundle, BundleDir),
    working_directory(PWD, BundleDir), % TODO: Needed here?
    once_port_reify(load_hooks(HooksFile), Port),
    cd(PWD),
    port_call(Port),
    ( retract_fact(hooks_compilation_error) ->
        throw(error_msg("the hooks of bundle `~w' do not compile (~w)", [Bundle, HooksFile]))
    ; true
    ).

:- data hooks_compilation_error/0.

load_hooks(HooksFile) :-
    retractall_fact(hooks_compilation_error),
    intercept(bundlehooks_holder:do_use_module(HooksFile),
              compilation_error,
              set_fact(hooks_compilation_error)).

% TODO: add unload_manifest/1
% TODO: add reference counting or GC
unload_manifest_hooks(Bundle, BundleDir) :-
    HooksFile = ~hooks_module_file(Bundle, BundleDir),
    bundlehooks_holder:do_unload(HooksFile).

% Module that implements manifest_hooks (.hooks.pl file) for Bundle
hooks_mod(Bundle) := ~atom_concat(Bundle, '.hooks').

% Note: hooks must be defined in a Manifest/<bundle>.hooks.pl file
hooks_file(Bundle, BundleDir) := File :-
    Pl = ~atom_concat(~hooks_mod(Bundle), '.pl'),
    File = ~path_concat(~path_concat(BundleDir, 'Manifest'), Pl).

% The hooks module of Bundle: its hooks file, or else a module of its
% Manifest.pl alone, build/manifest/<bundle>.hooks.pl in the build
% area of its workspace (written if missing; always the same text)
hooks_module_file(Bundle, BundleDir) := File :-
    File0 = ~hooks_file(Bundle, BundleDir),
    ( file_exists(File0) -> File = File0
    ; ensure_builddir(Bundle, 'manifest'),
      Pl = ~atom_concat(~hooks_mod(Bundle), '.pl'),
      File = ~bundle_path(Bundle, builddir, ~path_concat('manifest', Pl)),
      ( file_exists(File) -> true
      ; string_to_file(":- module(_, [], [ciaobld(bundlehooks)]).\n", File)
      )
    ).

:- use_module(library(stream_utils), [string_to_file/2]).

% ===========================================================================
:- doc(section, "_Manifest reader").

:- use_module(library(read), [read/2]).

% TODO: Use standard compiler? (with a package to delimit the language)

% The reader of Manifest.pl that writes the bundle registry (see
% make_bundlereg/3; a load compiles Manifest.pl with the hooks module of
% its bundle, see bundlehooks_tr): it keeps, as reg_sent(Bundle, X),
% only what the registry has (version/1, alias_paths/1, dep/2), and
% checks every sentence against manifest_sents (with an error message,
% as the compiled one does with an error)
:- data reg_sent/2.

% load_manifest(+Bundle, +BundleDir):
%   Read the Manifest of Bundle at BundleDir into reg_sent/2 (shows an
%   error message if bundle name does not coincide).
load_manifest(Bundle, BundleDir) :-
    retractall_fact(reg_sent(Bundle, _)),
    ( locate_manifest_file(BundleDir, ManifestFile) -> true
    ; throw(error_msg("no Manifest.pl for bundle `~w' at ~w", [Bundle, BundleDir]))
    ),
    open(ManifestFile, read, S),
    once_port_reify(read_manifest(S, Bundle), Port),
    close(S),
    port_call(Port).

:- use_module(library(operators), [op/3, current_op/3]).
:- use_module(engine(runtime_control), [current_prolog_flag/2, set_prolog_flag/2]).

% Read with infix dot enabled, for item paths (e.g., 'foo.bar.cmd(...)')
read_manifest(S, Bundle) :-
    current_prolog_flag(read_infix_dot, Flag0),
    ( current_op(Prec0, yfx, '.') -> true ; Prec0 = 0 ),
    op(40, yfx, [(.)]),
    set_prolog_flag(read_infix_dot, on),
    once_port_reify(read_manifest_(S, Bundle), Port),
    set_prolog_flag(read_infix_dot, Flag0),
    op(Prec0, yfx, [(.)]),
    port_call(Port).

read_manifest_(S, Bundle) :-
    check_manifest(S, Bundle),
    read_loop(S, Bundle).

% Check that the Manifest is well formed
check_manifest(S, Bundle) :-
    read(S, Sent),
    % Check that this is a manifest file
    ( Sent = (:- bundle(Bundle0)) ->
        % Check that bundle name matches declared
        ( Bundle0 = Bundle -> % OK
            true
        ; error_message("Mismatch in bundle name (expected ~w)", [Bundle])
        )
    ; error_message("Missing ':- bundle/1' declaration on Manifest.pl for ~w", [Bundle])
    ).

read_loop(S, Bundle) :-
    read(S, X),
    X \== end_of_file,
    !,
    treat_sentence(X, Bundle),
    read_loop(S, Bundle).
read_loop(_S, _Bundle).

% ---------------------------------------------------------------------------
% Treat manifest sentences

:- use_module(ciaobld(bundlehooks/manifest_sents),
    [manifest_def/2, manifest_item_def/2, normalize_depprop/3]).
:- use_module(library(aggregates), [findall/3]).

treat_sentence(Sent, Bundle) :- var(Sent), !,
    error_message("Unbound variable is not a valid sentence at Manifest.pl for ~w", [Bundle]).
treat_sentence(depends(Depends), Bundle) :- !,
    ( % (failure-driven loop)
      member(DepProps, Depends),
        normalize_depprop(DepProps, Dep, Props),
        assertz_fact(reg_sent(Bundle, dep(Dep, Props))),
        fail
    ; true
    ).
treat_sentence(Sent, Bundle) :- Sent = '\6\dot'(Path, Def), !,
    % Def for the item at Path (only checked)
    ( item_path(Path), nonvar(Def) ->
        check_item_def(Def, Path, Bundle)
    ; error_message("Invalid item path in ~w at Manifest.pl for ~w", [Sent, Bundle])
    ).
treat_sentence(Sent, Bundle) :- manifest_def(Sent, _), !,
    ( reg_sentence(Sent) -> assertz_fact(reg_sent(Bundle, Sent)) ; true ).
treat_sentence(Sent, Bundle) :-
    error_message("Unknown sentence ~w at Manifest.pl for ~w", [Sent, Bundle]).

% Sentences that the registry has
reg_sentence(version(_)).
reg_sentence(alias_paths(_)).

check_item_def(Def, _Path, Bundle) :-
    ( Def = item_dep(Path) ; Def = item_dep(Path, _) ; Def = item_alias(Path) ), !,
    % (Path is relative to the bundle)
    ( item_path(Path) -> true
    ; error_message("Invalid item path in ~w at Manifest.pl for ~w", [Def, Bundle])
    ).
check_item_def(Def, _Path, _Bundle) :- manifest_item_def(Def, _), !.
check_item_def(Def, Path, Bundle) :-
    error_message("Unknown sentence ~w for item ~w at Manifest.pl for ~w", [Def, Path, Bundle]).

% An item path (e.g., foo.bar)
item_path(Name) :- atom(Name), !.
item_path('\6\dot'(Path, Name)) :- atom(Name), item_path(Path).

% ===========================================================================
:- doc(section, "Call predicates from manifests").

:- use_module(library(lists), [member/2, append/3, delete/3]).
:- use_module(library(terms), [atom_concat/2]).

:- export(manifest_call/2).
:- pred manifest_call(Target, Head) # "Call @tt{Target:Head}, a
   member of (a trait of the alias) bundledef for the bundle or item
   @var{Target} (a fact of its Manifest or a clause of its hooks; see
   obj_invoke/3)".

manifest_call(_Target, Head) :- var(Head), !,
    throw(error(uninstantiated, manifest_call/2)).
manifest_call(Target, Head) :-
    obj_invoke(Target, bundledef, Head).

:- export(manifest_current_predicate/2).
:- pred manifest_current_predicate(Target, Head) # "@var{Head} is
   declared in @var{Target} (see obj_defines/3)".

manifest_current_predicate(_Target, Head) :- var(Head), !,
    throw(error(uninstantiated, manifest_current_predicate/2)).
manifest_current_predicate(Target, Head) :-
    obj_defines(Target, bundledef, Head).

:- export(split_target/3).
% decompose target names: Item, the item after the bundle ('' if none;
% for the foreign:* commands, the name of a foreign dependency)
% E.g., 'core.engine' -> ('core','engine')
split_target(Target, Bundle, Item) :-
    ( atom_codes(Target, Codes),
      append(Bundle0, "."||Item0, Codes) ->
        atom_codes(Bundle, Bundle0),
        atom_codes(Item, Item0)
    ; Bundle = Target, Item = ''
    ).

:- export(compose_target/3).
% compose target names
% E.g., ('core','engine') -> 'core.engine'
compose_target(Bundle, '', Target) :- !, Target = Bundle.
compose_target(Bundle, Item, Target) :-
    atom_concat([Bundle, '.', Item], Target).

:- export(target_is_bundle/1).
% (the bundle, not an item)
target_is_bundle(Target) :-
    split_target(Target, _Bundle, Item),
    Item = ''.

% ===========================================================================
:- doc(section, "Manifest to bundlereg compiler").

:- use_module(library(fastrw), [fast_write/1]).
:- use_module(engine(internals), [bundlereg_version/1]).
:- use_module(library(stream_utils), [open_output/2, close_output/1]).

:- export(make_bundlereg/3).
:- pred make_bundlereg(Bundle, BundleDir, RegFile)
   # "Generate a bundlereg @var{RegFile} for bundle @var{Bundle} at
      @var{BundleDir}. It has no path to the bundle, which is found
      by name (see internals:bundle_lookup/3), and its alias paths
      are relative to the bundle (as in the manifest), so that it
      does not depend on where the workspace or the bundle is.".

% TODO: code in a similar way to itf_data
make_bundlereg(Bundle, BundleDir, RegFile) :-
    load_manifest(Bundle, BundleDir),
    %
    ( reg_sent(Bundle, alias_paths(AliasPaths)) ->
        true
    ; AliasPaths = []
    ),
    %
    open_output(RegFile, UO),
    %
    % Version of bundlereg
    bundlereg_version(V),
    fast_write(bundlereg_version(V)),
    fast_write(bundle_id(Bundle)),
    % Alias paths
    ( % (failure-driven loop)
      member(AliasPath, AliasPaths),
        write_alias_path(AliasPath, Bundle),
        fail
    ; true
    ),
    % Dependencies
    ( % (failure-driven loop)
      reg_sent(Bundle, dep(Dep, Props)),
        % TODO: Use depends in bundlereg loading to ensure that
        %   all requirements are loaded
        fast_write(bundle_prop(Bundle, dep(Dep, Props))),
        fail
    ; true
    ),
    % Version
    ( reg_sent(Bundle, version(Ver)) ->
        fast_write(bundle_prop(Bundle, version(Ver)))
    ; true
    ),
    %
    close_output(UO),
    retractall_fact(reg_sent(Bundle, _)).

write_alias_path(AliasName=AliasPath, Bundle) :- !,
    fast_write(bundle_alias_path(AliasName, Bundle, AliasPath)).
write_alias_path(AliasPath, Bundle) :-
    fast_write(bundle_alias_path(library, Bundle, AliasPath)).

% ===========================================================================
:- doc(section, "Display bundle info").

:- use_module(engine(internals), ['$bundle_prop'/2, '$bundle_srcdir'/2]).
:- use_module(library(bundle/bundle_info), [bundle_status/2]).
:- use_module(library(bundle/bundle_info), [bundle_version/2]).
:- use_module(library(format)).

:- export(bundle_info_src/1).
:- pred bundle_info_src(Bundle) # "Show the source directory of @var{Bundle}
   (one line, for tools)".
bundle_info_src(Bundle) :-
    check_known_bundle(Bundle),
    '$bundle_srcdir'(Bundle, SrcDir),
    format("~w\n", [SrcDir]).

% TODO: Merge with code in autodoc:get_last_version/3
% TODO: customize format (e.g., like in 'git log')

:- use_module(library(bundle/bundle_flags), [current_bundle_flag/2]).
:- use_module(ciaobld(bundlehooks/item_flags), [item_optional/1]).

:- export(bundle_info/1).
:- pred bundle_info(Bundle) # "Show info of @var{Bundle}".
bundle_info(Bundle) :-
    check_known_bundle(Bundle),
    ( '$bundle_srcdir'(Bundle, SrcDir) -> true ; SrcDir = '(none)' ),
    % (looks like .yaml format)
    format("~w:\n", [Bundle]),
    ( Version = ~bundle_version(Bundle) ->
        format("  version: ~w\n", [Version])
    ; true
    ),
    Status = ~bundle_status(Bundle),
    format("  src: ~w\n", [SrcDir]),
    format("  status: ~w\n", [Status]), % TODO: status is not a good name
    ( (Bundle as bundledef_desc).dep(_, _) -> % some dependencies
        format("  depends:\n", []),
        ( % (failure-driven loop)
          (Bundle as bundledef_desc).dep(Dep, Props),
            format("  - ~w", [Dep]),
            ( Props = [] -> true
            ; format(" ~w", [Props])
            ),
            nl,
            fail
        ; true
        )
    ; true
    ),
    % (an item may be declared in the manifest and in the hooks)
    findall(X, ((Bundle as bundledef_item).'$children'(_, X),
                obj_implements(X, bundledef_item)), Xs0),
    Xs = ~remove_repeated(Xs0),
    ( Xs = [_|_] -> % some items
        format("  items:\n", []),
        ( % (failure-driven loop)
            member(X, Xs),
            format("  - ~w", [X]),
            ( (X as bundledef_item).explicit_only -> format(" (explicit only)", []) ; true ),
            ( item_optional(X) ->
                split_target(X, Bundle, P),
                ( current_bundle_flag(Bundle:P, V) -> true ; V = unset ),
                format(" (optional: ~w)", [V])
            ; true
            ),
            nl,
            fail
        ; true
        )
    ; true
    ),
    findall(M, bundle_manual_base(Bundle, M), Ms),
    ( Ms = [_|_] -> % some manuals
        format("  manuals:\n", []),
        ( % (failure-driven loop)
            member(M, Ms),
            format("  - ~w\n", [M]),
            fail
        ; true
        )
    ; true
    ).

% (in order, keeping the first)
remove_repeated([]) := [].
remove_repeated([X|Xs]) := [X| ~remove_repeated(~delete(Xs, X))].

% ===========================================================================
:- doc(section, "Enumerate bundle documentation").

% TODO: some duplicated/reexported in autodoc_lookup.pl

:- use_module(library(bundle/bundle_paths), [bundle_path/3]).

:- export(get_bundle_readme/2).
% Output for bundle README files
get_bundle_readme(Bundle, R) :-
    (Bundle as bundledef_docs).readme(OutName, _Props), % (nondet)
    R = ~bundle_path(Bundle, OutName).

:- export(bundle_manual_base/2).
% Base name for manuals of Bundle
bundle_manual_base(Bundle) := R :-
    (Bundle as bundledef_docs).manual(Base, _Props), % (nondet)
    R = Base.

:- export(main_file_relpath/2).
% Relative path of the main file specified in some Props
% (for manuals, readme, cmds, etc. entries in manifests)
main_file_relpath(Props) := R :-
    ( member(main=SrcPath, Props) -> R = SrcPath
    ; fail
    ).

:- export(main_file_path/3).
% Absolute path of the main file specified in some Props
% (for manuals, readme, cmds, etc. entries in manifests)
main_file_path(Bundle, Props) := R :-
    R = ~bundle_path(Bundle, ~main_file_relpath(Props)).




