:- module(bundle_scan, [], [assertions, fsyntax, datafacts]).

:- doc(title, "Scanning and registering of bundles").
:- doc(author, "Jose F. Morales").
:- doc(author, "The Ciao Development Team").

:- doc(module, "Scanning source for bundles and processing of
   @tt{Manifest.pl} files.

   A registered bundle can be viewed as the result of the compilation
   or processing of a @tt{Manifest.pl} (it should contain plain facts
   and no syntactic sugar).
").

:- use_module(library(lists), [member/2, append/3]).
:- use_module(library(pathnames), [path_concat/3, path_split/3]).
:- use_module(library(system_extra), [del_file_nofail/1]).
:- use_module(library(system), [mkpath/1]).
:- use_module(library(system), [directory_files/2, file_exists/1, delete_file/1]).
:- use_module(library(aggregates), [findall/3]).
:- use_module(library(port_reify)).

% NOTE: be careful with bundle_path/3 (bundles may not be loaded yet)
:- use_module(engine(internals), [get_bundlereg_dir/2]).

% ---------------------------------------------------------------------------
:- doc(section, "Scan bundles at given workspace").

:- use_module(engine(internals), [reload_wksps/0]).

% Note: scanning bundles must be done before configuration
% Note: bundle_path/? cannot be used until bundles are scanned (may
%   fail or report outdated data)

:- export(scan_bundles_at_path/1).
:- pred scan_bundles_at_path(Path) # "Update the bundle registry for
   the given workspace at @var{Path} directory (and reload
   bundleregs): only the bundleregs that are not up to date (see
   @pred{create_bundlereg/4}).".

scan_bundles_at_path(Path) :-
    scan_bundles_at_path(Path, check).

:- export(scan_bundles_at_path/2).
:- pred scan_bundles_at_path(Path, Mode) # "Like
   @pred{scan_bundles_at_path/1}; with @var{Mode} @tt{force} every
   bundlereg is written again (e.g., for @tt{ciao rescan-bundles}).".

scan_bundles_at_path(Path, Mode) :-
    % Find bundles under Path and scan
    find_bundles(Path),
    once_port_reify(scan_bundles_at_path_(Path, Mode), Port),
    cleanup_find_bundles,
    port_call(Port).

% TODO: Assumes that Path corresponds to some valid workspace
scan_bundles_at_path_(Path, Mode) :- % (requires find_bundles/2 data)
    % Create bundleregs
    ensure_bundlereg_dir(Path),
    ( % (failure-driven loop)
      found_bundle(Bundle, BundleDir),
        create_bundlereg(Mode, Bundle, BundleDir, Path, _),
        fail
    ; true
    ),
    % Remove orphan bundleregs (including configuration)
    swipe_bundlereg_dir(Path),
    % Finally reload bundleregs
    reload_wksps. % TODO: was reload_bundleregs; make more incremental?!

swipe_bundlereg_dir(Wksp) :-
    get_bundlereg_dir(Wksp, BundleRegDir),
    directory_files(BundleRegDir, Files),
    ( member(File, Files),
        ( orphan_reg_file(File) ->
            path_concat(BundleRegDir, File, AbsFile),
            delete_file(AbsFile)
        ; true
        ),
        fail
    ; true
    ).

% A .bundlereg, .bundlereg-off, .bundlecfg, or .bundlecfg_sh file for a
% bundle that is no longer available.
orphan_reg_file(File) :-
    ( atom_concat(Name, '.bundlereg', File) -> true
    ; atom_concat(Name, '.bundlereg-off', File) -> true
    ; atom_concat(Name, '.bundlecfg', File) -> true
    ; atom_concat(Name, '.bundlecfg_sh', File) -> true
    ),
    \+ found_bundle(Name, _).

% Ensure that build/bundlereg exists in for Wksp workspace
ensure_bundlereg_dir(Wksp) :-
    get_bundlereg_dir(Wksp, BundleRegDir),
    mkpath(BundleRegDir).

% ---------------------------------------------------------------------------

:- use_module(ciaobld(manifest_compiler), [is_bundledir/1]).

% found_bundle(Name,Dir): found bundle Name at Dir
:- data found_bundle/2.

% Find bundles at @var{Path} workspace using @pred{bundledirs_at_dir/3}.
% Store them at @pred{found_bundle/2} data. Use @pred{cleanup_find_bundles/0}
% when done.
%
% The name of a bundle is the one declared in its manifest. A bundle
% is ignored (with a warning) if the bundle search path of the
% workspace does not find it by that name (see
% internals:bundle_lookup/3), since bundlereg files do not store
% where bundles are.

:- use_module(engine(internals),
    [wksp_base/2, wksp_bundle_dirs/3, bundle_lookup/3]).
:- use_module(ciaobld(manifest_compiler), [manifest_bundle_name/2]).
:- use_module(library(messages), [warning_message/2]).

find_bundles(Path) :-
    cleanup_find_bundles,
    wksp_base(Path, WkspBase),
    wksp_bundle_dirs(Path, WkspBase, Dirs),
    ( % (failure-driven loop)
      ( atom_concat(Dir, '/.wksp', Path), is_bundledir(Dir) % (support for implicit workspaces)
      ; bundledirs_at_dir(Path, no, Dir)
      ),
        manifest_bundle_name(Dir, Bundle),
        bundle_lookup(Dirs, Bundle, Dir0),
        ( Dir0 == Dir ->
            assertz_fact(found_bundle(Bundle, Dir))
        ; file_exists(Dir0) ->
            warning_message("Bundle ~w at ~w ignored (the bundle search path finds ~w first)",
                            [Bundle, Dir, Dir0])
        ; warning_message("Bundle ~w at ~w ignored (its directory must be named ~w)",
                          [Bundle, Dir, Bundle])
        ),
        fail
    ; true
    ).

cleanup_find_bundles :- retractall_fact(found_bundle(_, _)).

% Enumerate of all bundle directories (absolute path) under @var{Src}.
% If @var{Optional} is @tt{yes}, bundles require a @tt{ACTIVATE}
% directory mark to be enabled.
%
% This search is non-recursive by default. If the bndls/ directory at
% the top of the workspace contains a file called BUNDLE_CATALOG,
% search goes into that directory (other catalogs are ignored, with a
% warning). Bundles in a BUNDLE_CATALOG are only recognized if they
% contain a file called ACTIVATE.
%
% (nondet)
bundledirs_at_dir(Src, Optional, BundleDir) :-
    \+ is_bundledir(Src), % (it cannot be a bundle)
    directory_files(Src, Files),
    member(File, Files),
    \+ not_bundle(File),
    path_concat(Src, File, Dir),
    \+ directory_has_mark(nocompile, Dir), % TODO: not needed now?
    %
    ( directory_has_mark(bundle_catalog, Dir) ->
        ( Optional = no, File = 'bndls' ->
            % search on the catalog (only if ACTIVATE is set on the bundle)
            bundledirs_at_dir(Dir, yes, BundleDir)
        ; warning_message("Bundle catalog ~w ignored (only bndls/ at the top of a workspace is a catalog)",
                          [Dir]),
          fail
        )
    ; is_bundledir(Dir) -> % a bundle
        ( Optional = yes -> directory_has_mark(activate, Dir) ; true ),
        BundleDir = Dir
    ; fail % (none, backtrack)
    ).

not_bundle('.').
not_bundle('..').

directory_has_mark(nocompile, Dir) :-
    path_concat(Dir, 'NOCOMPILE', F),
    file_exists(F).
directory_has_mark(bundle_catalog, Dir) :-
    path_concat(Dir, 'BUNDLE_CATALOG', F),
    file_exists(F).
directory_has_mark(activate, Dir) :-
    path_concat(Dir, 'ACTIVATE', F),
    file_exists(F).

% ---------------------------------------------------------------------------

:- doc(section, "Create/destroy bundleregs").
% A bundlereg contains the processed manifest information (with no
% path to the bundle, see find_bundles/1).

:- use_module(ciaobld(manifest_compiler), [make_bundlereg/3]).
:- use_module(ciaobld(bundlehooks/manifest_sents), [locate_manifest_file/2]).
:- use_module(engine(internals), [bundlereg_filename/3, '$bundle_regfile'/2]).
:- use_module(library(system), [modif_time_us/2]).

% Create a bundlereg for bundle Bundle at BundleDir (for workspace
% Wksp), unless (with Mode check) it is up to date; Made is yes if it
% was written; a disabled bundle stays disabled (its B.bundlereg-off is
% written)
create_bundlereg(Mode, Bundle, BundleDir, Wksp, Made) :-
    get_bundlereg_dir(Wksp, BundleRegDir),
    bundlereg_filename(Bundle, BundleRegDir, OnFile),
    atom_concat(OnFile, '-off', OffFile),
    ( file_exists(OffFile) -> RegFile = OffFile ; RegFile = OnFile ),
    ( Mode = check, bundlereg_up_to_date(Bundle, BundleDir, RegFile) ->
        Made = no
    ; make_bundlereg(Bundle, BundleDir, RegFile),
      Made = yes
    ).

% RegFile was loaded (so it has the current version: the loader skips
% a file of another version), or is the B.bundlereg-off of a
% disabled bundle (not loaded by a rescan), and is not older than
% the manifest (the only source of a bundlereg)
bundlereg_up_to_date(Bundle, BundleDir, RegFile) :-
    ( '$bundle_regfile'(Bundle, RegFile) -> true
    ; atom_concat(_, '-off', RegFile)
    ),
    locate_manifest_file(BundleDir, ManifestFile),
    modif_time_us(ManifestFile, TM),
    modif_time_us(RegFile, TR),
    TM =< TR.

% ---------------------------------------------------------------------------
:- doc(section, "Rescan the dependencies of a bundle").

:- use_module(library(bundle/bundle_info), [bundle_dep/3]).
:- use_module(engine(internals), ['$bundle_srcdir'/2]).

:- export(scan_bundle_closure/2).
:- pred scan_bundle_closure(Bundle, Wksp) # "Update the bundle registry
   of the workspace @var{Wksp} for @var{Bundle} and the bundles it
   depends on there, transitively (see @pred{bundle_dep/3}): a bundle
   found by name is registered again if not up to date, the registry
   of one no longer found is removed; bundles of other workspaces are
   not followed.  Repeated (after reloading bundleregs) until nothing
   changes, so that a dependency added to a manifest is followed.".

scan_bundle_closure(Bundle, Wksp) :-
    ensure_bundlereg_dir(Wksp),
    wksp_base(Wksp, WkspBase),
    wksp_bundle_dirs(Wksp, WkspBase, Dirs),
    closure_pass([Bundle], Dirs, Wksp, [], no, Changed),
    ( Changed = yes ->
        reload_wksps,
        scan_bundle_closure(Bundle, Wksp)
    ; true
    ).

closure_pass([], _, _, _, Changed, Changed).
closure_pass([B|Bs], Dirs, Wksp, Seen, Changed0, Changed) :-
    ( member(B, Seen) ->
        closure_pass(Bs, Dirs, Wksp, Seen, Changed0, Changed)
    ; closure_visit(B, Dirs, Wksp, Changed0, Changed1, Deps),
      append(Deps, Bs, Bs1),
      closure_pass(Bs1, Dirs, Wksp, [B|Seen], Changed1, Changed)
    ).

% Deps: the dependencies of B to follow (from the loaded bundlereg)
closure_visit(B, Dirs, Wksp, Changed0, Changed, Deps) :-
    bundle_lookup(Dirs, B, Dir),
    ( is_bundledir(Dir), enabled_bundledir(Dir), bundle_at_dir(B, Dir) ->
        create_bundlereg(check, B, Dir, Wksp, Made),
        ( Made = yes -> Changed = yes ; Changed = Changed0 ),
        Deps = ~findall(D, bundle_dep(B, D, _))
    ; registered_at(B, Wksp) -> % (no longer found)
        remove_reg_files(B, Wksp),
        Changed = yes,
        Deps = []
    ; % (another workspace, or missing)
      Changed = Changed0,
      Deps = []
    ).

% A bundle directory found by name is one that find_bundles/1 finds
% (see bundledirs_at_dir/3): not marked NOCOMPILE, and marked ACTIVATE
% if it is in the catalog
enabled_bundledir(Dir) :-
    \+ directory_has_mark(nocompile, Dir),
    path_split(Dir, Parent, _),
    ( directory_has_mark(bundle_catalog, Parent) ->
        directory_has_mark(activate, Dir)
    ; true
    ).

% Dir (found by name) is the bundle B (it may be the bundle at the base
% of an implicit workspace, see internals:bundle_lookup/3)
bundle_at_dir(B, Dir) :-
    ( '$bundle_srcdir'(B, Dir0) -> Dir0 == Dir
    ; manifest_bundle_name(Dir, B0), B0 == B % (not registered yet)
    ).

% B has a bundlereg in Wksp (enabled or disabled)
registered_at(B, Wksp) :-
    get_bundlereg_dir(Wksp, BundleRegDir),
    bundlereg_filename(B, BundleRegDir, RegFile),
    ( file_exists(RegFile) -> true
    ; atom_concat(RegFile, '-off', OffFile),
      file_exists(OffFile)
    ).

% Remove the .bundlereg, .bundlereg-off, .bundlecfg, and .bundlecfg_sh
% files of B in Wksp (see swipe_bundlereg_dir/1)
remove_reg_files(B, Wksp) :-
    get_bundlereg_dir(Wksp, BundleRegDir),
    ( member(Ext, ['.bundlereg', '.bundlereg-off', '.bundlecfg', '.bundlecfg_sh']),
        atom_concat(B, Ext, File),
        path_concat(BundleRegDir, File, AbsFile),
        del_file_nofail(AbsFile),
        fail
    ; true
    ).

:- export(remove_bundlereg/2).
% Remove the bundlereg for bundle @var{Bundle} (for workspace Wksp)
remove_bundlereg(Bundle, Wksp) :-
    get_bundlereg_dir(Wksp, BundleRegDir),
    bundlereg_filename(Bundle, BundleRegDir, RegFile),
    del_file_nofail(RegFile).

