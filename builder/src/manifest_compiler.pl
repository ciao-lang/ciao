:- module(_, [], [fsyntax, hiord, assertions, regtypes, isomodes, datafacts]).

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

% manifest_loaded(Bundle, Status): Manifest loaded by
% ensure_load_manifest_/2, with the sentences of Manifest.pl (shallow)
% or also the .hooks.pl module (full), or being loaded (loading(Depth))
:- data manifest_loaded/2.

% manifest_fact(Target, Fact): Facts of Manifest.pl (not hooks) for
% Target, the bundle or one of its items (e.g., 'core.engine')
:- data manifest_fact/2.
% manifest_impl(Target, Trait): Target implements Trait, as the bundle
% or an item of Manifest.pl (the mirror of 'T$impl'/1 of the hooks,
% see bundletraits_tr)
:- data manifest_impl/2.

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

:- export(locate_manifest_file/2).
:- pred locate_manifest_file(BundleDir, ManifestFile) # "Given
   @var{BundleDir} a bundle directory, @var{ManifestFile} is unified
   with the name of the manifest file".

locate_manifest_file(BundleDir, ManifestFile) :-
    ( BundleDir2 = BundleDir
    ; path_concat(BundleDir, 'Manifest', BundleDir2)
    ),
    path_concat(BundleDir2, 'Manifest.pl', ManifestFile),
    file_exists(ManifestFile),
    !.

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
:- use_module(library(bundle/bundle_paths), [bundle_path/3]).
:- use_module(engine(internals), ['$bundle_id'/1]).
:- use_module(ciaobld(builder_aux), [ensure_builddir/2]).

:- doc(bug, "ensure_load_manifest/1 requires previous make_bundlereg").
:- doc(bug, "ensure_load_manifest/1 not unloaded; no refcount or module GC").

%:- export(check_known_bundle/1).
:- pred check_known_bundle(Bundle) # "Check that Bundle is registered".
check_known_bundle(Bundle) :-
    ( nonvar(Bundle), '$bundle_id'(Bundle) ->
        true
    ; throw(unknown_bundle(Bundle))
    ).

:- export(ensure_load_manifest/1).
:- pred ensure_load_manifest(Target) # "Ensure that the manifest for
   @var{Target} is loaded (including Manifest sentences and .hooks.pl
   modules). The bundle must have been scanned before, so that its
   source directory is known.".

ensure_load_manifest(Target) :-
    ensure_load_manifest_(Target, full).
%   % If target is a bundle part, check that it is a valid part
%   % TODO: we can use '$children' but it is not declared for all items (e.g., static_engine)
%   ( _Part = '' -> true
%   ; ...
%   ).

:- export(ensure_load_manifest_shallow/1).
:- pred ensure_load_manifest_shallow(Target) # "Like
   @pred{ensure_load_manifest/1} but only the Manifest sentences, not
   the .hooks.pl module (e.g., for the dependencies of a bundle whose
   hooks need modules of bundles not fetched yet).".

ensure_load_manifest_shallow(Target) :-
    ensure_load_manifest_(Target, shallow).

% Depth: shallow (Manifest sentences) or full (also the hooks).  If
% the load fails or throws, the previous status is restored (so that a
% later call loads again and reports the same error).
ensure_load_manifest_(Target, Depth) :-
    split_target(Target, Bundle, _Part),
    ( manifest_loaded(Bundle, Loaded) -> true ; Loaded = none ),
    ( Loaded = loading(_) ->
        throw(error_msg("loading the manifest of ~w needs it already loaded (cycle)", [Bundle]))
    ; loaded_covers(Loaded, Depth) ->
        true
    ; set_manifest_loaded(Bundle, loading(Depth)),
      once_port_reify(load_manifest_from(Loaded, Depth, Bundle), Port),
      ( Port = success -> set_manifest_loaded(Bundle, Depth)
      ; set_manifest_loaded(Bundle, Loaded)
      ),
      port_call(Port)
    ).

% Load what Depth needs beyond Loaded
load_manifest_from(Loaded, Depth, Bundle) :-
    check_known_bundle(Bundle), % TODO: bundle must have been scanned before
    BundleDir = ~bundle_path(Bundle, '.'),
    ( Loaded = none -> load_manifest(Bundle, BundleDir) ; true ),
    ( Depth = full ->
        ensure_builddir(Bundle, 'cache'), % (for out-of-tree builds) % TODO: create dir from ciaoc?
        load_manifest_hooks(Bundle, BundleDir)
    ; true
    ).

set_manifest_loaded(Bundle, Status) :-
    retractall_fact(manifest_loaded(Bundle, _)),
    ( Status = none -> true
    ; assertz_fact(manifest_loaded(Bundle, Status))
    ).

loaded_covers(full, _).
loaded_covers(shallow, shallow).

% Load manifest_hooks
load_manifest_hooks(Bundle, BundleDir) :-
    HooksFile = ~hooks_file(Bundle, BundleDir),
    ( file_exists(HooksFile) ->
        working_directory(PWD, BundleDir), % TODO: Needed here?
        once_port_reify(load_hooks(HooksFile), Port),
        cd(PWD),
        port_call(Port),
        ( retract_fact(hooks_compilation_error) ->
            throw(error_msg("the hooks of bundle `~w' do not compile (~w)", [Bundle, HooksFile]))
        ; true
        )
    ; true % (no error if it does not exist)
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
    HooksFile = ~hooks_file(Bundle, BundleDir),
    bundlehooks_holder:do_unload(HooksFile).

% Module that implements manifest_hooks (.hooks.pl file) for Bundle
hooks_mod(Bundle) := ~atom_concat(Bundle, '.hooks').

% Note: hooks must be defined in a Manifest/<bundle>.hooks.pl file
hooks_file(Bundle, BundleDir) := File :-
    Pl = ~atom_concat(~hooks_mod(Bundle), '.pl'),
    File = ~path_concat(~path_concat(BundleDir, 'Manifest'), Pl).

% ===========================================================================
:- doc(section, "_Manifest reader").

:- use_module(library(read), [read/2]).

% TODO: Use standard compiler? (with a package to delimit the language)

% load_manifest(+Bundle, +BundleDir):
%   Load Manifest of Bundle at BundleDir. Assert them in manifest_fact/2.
%   (shows an error message if bundle name does not coincide).
load_manifest(Bundle, BundleDir) :-
    clean_manifest_facts(Bundle),
    ( locate_manifest_file(BundleDir, ManifestFile) -> true
    ; throw(error_msg("no Manifest.pl for bundle `~w' at ~w", [Bundle, BundleDir]))
    ),
    open(ManifestFile, read, S),
    once_port_reify(read_manifest(S, Bundle), Port),
    close(S),
    port_call(Port).

% Remove the manifest facts of Target and of its nested items
clean_manifest_facts(Target) :-
    findall(Item, manifest_fact(Target, '$children'(_, Item)), Items),
    retractall_fact(manifest_fact(Target, _)),
    retractall_fact(manifest_impl(Target, _)),
    clean_manifest_facts_(Items).

clean_manifest_facts_([]).
clean_manifest_facts_([Item|Items]) :-
    clean_manifest_facts(Item),
    clean_manifest_facts_(Items).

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

% TODO: post process sentences here instead than in make_bundlereg/3?
read_manifest_(S, Bundle) :-
    check_manifest(S, Bundle),
    assertz_fact(manifest_impl(Bundle, bundledef)),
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

% Sentences allowed in Manifest.pl
manifest_def(version(_)).
manifest_def(alias_paths(_)).
%manifest_def(depends(_,_)). % (normalized as dep/2)
manifest_def(lib(_)). % TODO: bintgt/1?
manifest_def(cmd(_)). % TODO: bintgt/1?
manifest_def(cmd(_,_)). % TODO: bintgt/1?
manifest_def(eng(_,_)). % TODO: bintgt/1?
manifest_def(readme(_,_)). % TODO: docstgt/1?
manifest_def(manual(_,_)). % TODO: docstgt/1?
manifest_def(service(_,_)). % TODO: for service_registry.pl

treat_sentence(Sent, Bundle) :- var(Sent), !,
    error_message("Unbound variable is not a valid sentence at Manifest.pl for ~w", [Bundle]).
treat_sentence(depends(Depends), Bundle) :- !,
    ( % (failure-driven loop)
      member(DepProps, Depends),
        normalize_depprop(DepProps, Dep, Props),
        assertz_fact(manifest_fact(Bundle, dep(Dep, Props))),
        fail
    ; true
    ).
treat_sentence(Sent, Bundle) :- Sent = '\6\dot'(Path, Def), !,
    % Def for the item at Path (declared if new)
    ( path_names(Path, Names), nonvar(Def) ->
        declare_item(Names, Bundle, Item),
        treat_item_def(Def, Item, Bundle)
    ; error_message("Invalid item path in ~w at Manifest.pl for ~w", [Sent, Bundle])
    ).
treat_sentence(Sent, Bundle) :- manifest_def(Sent), !,
    assertz_fact(manifest_fact(Bundle, Sent)).
treat_sentence(Sent, Bundle) :-
    error_message("Unknown sentence ~w at Manifest.pl for ~w", [Sent, Bundle]).

% Sentences allowed for an item (Path.Def)
manifest_item_def(cmd(_)).
manifest_item_def(cmd(_,_)).
manifest_item_def(eng(_,_)).
manifest_item_def(explicit_only).

treat_item_def(Def, Item, Bundle) :-
    ( Def = item_dep(Path) ; Def = item_alias(Path) ), !,
    % (Path is relative to the bundle)
    functor(Def, F, 1),
    ( path_names(Path, Names) ->
        Def2 =.. [F, ~names_target(Names, Bundle)],
        assertz_fact(manifest_fact(Item, Def2))
    ; error_message("Invalid item path in ~w at Manifest.pl for ~w", [Def, Bundle])
    ).
treat_item_def(Def, Item, _Bundle) :- manifest_item_def(Def), !,
    assertz_fact(manifest_fact(Item, Def)).
treat_item_def(Def, Item, Bundle) :-
    error_message("Unknown sentence ~w for item ~w at Manifest.pl for ~w", [Def, Item, Bundle]).

% Names of an item path (e.g., foo.bar -> [foo,bar])
path_names(Path, Names) :- path_names_(Path, Names, []).

path_names_(Name, [Name|Ns], Ns) :- atom(Name), !.
path_names_('\6\dot'(Path, Name), Names, Ns) :- atom(Name),
    path_names_(Path, Names, [Name|Ns]).

% Target for an item path (e.g., [foo,bar] -> 'core.foo.bar')
names_target([], Target) := Target.
names_target([Name|Names], Target0) := ~names_target(Names, ~atom_concat([Target0, '.', Name])).

% Declare (if new) each item of the path, nested in the previous one
declare_item([], Item, Item).
declare_item([Name|Names], Parent, Item) :-
    Item0 = ~atom_concat([Parent, '.', Name]),
    ( manifest_fact(Parent, '$children'(Name, Item0)) -> true
    ; assertz_fact(manifest_fact(Parent, '$children'(Name, Item0))),
      assertz_fact(manifest_impl(Item0, bundledef))
    ),
    declare_item(Names, Item0, Item).

% ---------------------------------------------------------------------------
% Normalize a dependency:
%  - add properties (possibly empty)
%  - add origin=Origin to properties if Dep is a bundle_alias

:- use_module(library(aggregates), [findall/3]).
:- use_module(ciaobld(bundle_fetch), [check_bundle_alias/3]).

normalize_depprop(DepProps, Dep2, Props2) :-
    ( DepProps = Dep-Props -> true
    ; Dep = DepProps, Props = []
    ),
    ( check_bundle_alias(Dep, DepOrigin, Dep2) ->
        Props2 = [origin=DepOrigin|Props]
    ; Dep2 = Dep,
      Props2 = Props
    ).

% ===========================================================================
:- doc(section, "Call predicates from manifests").

:- use_module(library(lists), [member/2, append/3, delete/3]).
:- use_module(library(terms), [atom_concat/2]).

% (with the dispatch predicates of its traits, see bundletraits_tr)
:- load_compilation_module(ciaobld(bundlehooks/bundletraits_tr)).
:- add_sentence_trans(bundletraits_tr:trait_sent/3, 320).
:- include(ciaobld(bundlehooks/bundlehooks_defs)).

:- export(manifest_call/2).
:- pred manifest_call(Target, Head) # "Call @tt{Target:Head}, a
   predicate defined in a Manifest (fact, predicate in hooks, or
   nested predicate)".

manifest_call(_Target, Head) :- var(Head), !,
    throw(error(uninstantiated, manifest_call/2)).
manifest_call(Target, Head) :-
    ( % (nondet)
      manifest_call(Target, bundledef, Head)
    ; % (enumerate also defs from Manifest)
      manifest_fact(Target, Head)
    ).

:- export(manifest_call/3).
:- pred manifest_call(Target, Trait, Head) # "Call @var{Head}, a member
   of @var{Trait}, for @var{Target}, if @var{Target} defines it in the
   hooks (see bundletraits_tr)".

manifest_call(Target, Trait, Head) :-
    ( '$trait_defined'(Head, Trait, Target) -> true ; fail ),
    '$trait_call'(Head, Trait, Target).

:- export(manifest_current_predicate/2).
:- pred manifest_current_predicate(Target, Head) # "@var{Head} is
   declared in @var{Target}".

manifest_current_predicate(_Target, Head) :- var(Head), !,
    throw(error(uninstantiated, manifest_current_predicate/2)).
manifest_current_predicate(Target, Head) :-
    manifest_current_predicate(Target, bundledef, Head).

:- export(manifest_current_predicate/3).
:- pred manifest_current_predicate(Target, Trait, Head) # "@var{Target}
   defines @var{Head}, a member of @var{Trait}, in the hooks".

manifest_current_predicate(Target, Trait, Head) :-
    '$trait_defined'(Head, Trait, Target).

:- export(manifest_implements/2).
:- pred manifest_implements(Target, Trait) # "@var{Target} implements
   @var{Trait} (declared in the hooks, or a bundle or item of
   Manifest.pl)".

manifest_implements(Target, Trait) :-
    ( '$trait_impl'(Trait, Target) -> true % (hooks)
    ; manifest_impl(Target, Trait) -> true % (Manifest.pl)
    ).

:- export(split_target/3).
% decompose target names
% E.g., 'core.engine' -> ('core','engine')
split_target(Target, Bundle, Part) :-
    ( atom_codes(Target, Codes),
      append(Bundle0, "."||Part0, Codes) ->
        atom_codes(Bundle, Bundle0),
        atom_codes(Part, Part0)
    ; Bundle = Target, Part = ''
    ).

:- export(compose_target/3).
% compose target names
% E.g., ('core','engine') -> 'core.engine'
compose_target(Bundle, '', Target) :- !, Target = Bundle.
compose_target(Bundle, Part, Target) :-
    atom_concat([Bundle, '.', Part], Target).

:- export(target_is_bundle/1).
% (the bundle, not a part)
target_is_bundle(Target) :-
    split_target(Target, _Bundle, Part),
    Part = ''.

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
    ( manifest_fact(Bundle, alias_paths(AliasPaths)) ->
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
      manifest_fact(Bundle, dep(Dep, _)),
        % NOTE: bundle dependency properties are ignored in bundlereg
        % TODO: Use depends in bundlereg loading to ensure that
        %   all requirements are loaded
        fast_write(bundle_prop(Bundle, dep(Dep))),
        fail
    ; true
    ),
    % Version
    ( manifest_fact(Bundle, version(Ver)) ->
        fast_write(bundle_prop(Bundle, version(Ver)))
    ; true
    ),
    %
    close_output(UO).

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
    ( manifest_call(Bundle, dep(_, _)) -> % some dependencies
        format("  depends:\n", []),
        ( % (failure-driven loop)
          manifest_call(Bundle, dep(Dep, Props)),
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
    ( manifest_call(Bundle, '$children'(_, _)) -> % some nested
        format("  parts:\n", []),
        % (an item may be declared in the manifest and in the hooks)
        findall(X, (manifest_call(Bundle, '$children'(_, X)),
                    manifest_implements(X, bundledef)), Xs0),
        Xs = ~remove_repeated(Xs0),
        ( % (failure-driven loop)
            member(X, Xs),
            format("  - ~w", [X]),
            ( manifest_call(X, explicit_only) -> format(" (explicit only)", []) ; true ),
            nl,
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
    manifest_call(Bundle, readme(OutName, _Props)), % (nondet)
    R = ~bundle_path(Bundle, OutName).

:- export(bundle_manual_base/2).
% Base name for manuals of Bundle
bundle_manual_base(Bundle) := R :-
    manifest_call(Bundle, manual(Base, _Props)), % (nondet)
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




