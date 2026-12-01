% (Included from engine(internals), keep it small and simple!)

:- doc(section, "Bundle registry (bundlereg) load").
% Location and read of bundleregs (bundle registry files produced from
% human-readable Manifest.pl files). See
% @lib{ciaobld(manifest_compiler)} for details about the bundle
% registry.

% IMPORTANT: Keep this code as small as possible. This code must not
%   depend on library predicates not provided by the engine (as C
%   code).

:- export(bundlereg_filename/3).
:- pred bundlereg_filename(Bundle, BundleRegDir, File)
   # "@var{File} is the bundlereg file for bundle @var{Bundle}, where
      @var{BundleRegDir} is the directory where bundleregs are
      stored".

bundlereg_filename(Bundle, BundleRegDir, File) :-
    atom_concat(Bundle, '.bundlereg', File0),
    path_concat(BundleRegDir, File0, File).

:- export(bundlereg_version/1).
bundlereg_version(5). % Version of the bundlereg file

:- export(get_bundlereg_dir/2).
% Directory to store bundlereg, relative to the workspace path Wksp
get_bundlereg_dir(Wksp, BundleRegDir) :-
    path_concat(Wksp, 'build/bundlereg', BundleRegDir).

:- import(system, [extract_paths/2]).
:- import(system, [c_get_env/2]).
:- import(system, [using_windows/0]).

:- export(ciao_path/1).
:- data ciao_path/1.

% :- export(get_ciaopath/0). % NOTE: called only from internals:reload_wksps/0
% Update ciao_path/1 with paths in CIAOPATH (or add default if none)
get_ciaopath :-
    get_ciaopath_(CiaoPaths),
    % assert in ciao_path/1
    retractall_fact(ciao_path(_)),
    ( member(X, CiaoPaths),
        ( ciao_root(X) -> true % avoid repetitions
        ; ciao_path(X) -> true % avoid repetitions
        ; assertz_fact(ciao_path(X))
        ),
        fail
    ; true
    ).

get_ciaopath_(CiaoPaths) :-
    ( c_get_env('CIAOPATH', CiaoPathList) ->
        extract_paths(CiaoPathList, CiaoPaths1),
        norm_paths(CiaoPaths1, CiaoPaths0)
    ; CiaoPaths0 = []
    ),
    ( CiaoPaths0 = [] ->
        % No CIAOPATH or no paths, use default (none with no home
        % directory, e.g., a daemon, or a program embedded in one)
        ( '$home_directory'(_) ->
            '$expand_file_name'('~/.ciao', true, DefCiaoPath),
            CiaoPaths = [DefCiaoPath]
        ; CiaoPaths = []
        )
    ; CiaoPaths = CiaoPaths0
    ).

% On Windows, the paths as the engine writes file names and the root
% (drive in lowercase, '/' as separator; e.g., CIAOPATH=D:\a\b is
% d:/a/b), so that they compare with them (e.g., CIAOPATH set to
% CIAOROOT, as ciao-boot.sh does, is the root)
norm_paths(Ps0, Ps) :-
    ( using_windows ->
        norm_paths_(Ps0, Ps)
    ; Ps = Ps0
    ).

norm_paths_([], []).
norm_paths_([P0|Ps0], [P|Ps]) :-
    '$expand_file_name'(P0, true, P),
    norm_paths_(Ps0, Ps).

:- export(top_ciao_path/1).
% First path in ciao_path/1 (target directory for 'ciao get'), or else
% ciao_root/1: CIAOPATH has no other path (e.g., './ciao-boot.sh' sets
% it to CIAOROOT, so that bundles are fetched next to the system ones)
top_ciao_path(Dir) :-
    ( ciao_path(Dir0) -> true
    ; ciao_root(Dir0)
    ),
    Dir = Dir0.

:- export(ciao_wksp/2).
% Wksp is a workspace path corresponding to prefix WkspBase
% (uses both ciao_path/1 and ciao_root/1, supports implicit workspaces)
ciao_wksp(Wksp, WkspBase) :-
    ( ciao_path(Wksp)
    ; ciao_root(Wksp), Wksp \== '' % (unknown root)
    ),
    wksp_base(Wksp, WkspBase).

:- export(wksp_base/2).
% WkspBase is the prefix of the workspace path Wksp (the directory of
% its bundles): Wksp itself, or its parent for an implicit workspace
% (<WkspBase>/.wksp)
wksp_base(Wksp, WkspBase) :-
    ( atom_concat(WkspBase_, '/.wksp', Wksp) ->
        WkspBase = WkspBase_
    ; WkspBase = Wksp
    ).

% :- use_module(library(system), [file_exists/2, directory_files/2]).
:- import(system, [file_exists/2, directory_files/2]).

% :- export(reload_bundleregs/0). % NOTE: called only from internals:reload_wksps/0
% (Re)Load all bundleregs (registered bundles)
reload_bundleregs :-
    clean_bundlereg_db,
    load_wksps_bundleregs(on).

:- export(reload_bundleregs_off/0).
% Load the bundleregs of the disabled bundles (B.bundlereg-off),
% after reload_bundleregs/0; only the builder calls it, for the
% commands that act on disabled bundles
reload_bundleregs_off :-
    load_wksps_bundleregs(off).

% Load the bundleregs of Kind (on or off) in ciao_path/1 and local (or
% installed) path
load_wksps_bundleregs(Kind) :-
    ( % (failure-driven loop)
      ciao_wksp(Wksp, WkspBase),
        get_bundlereg_dir(Wksp, BundleRegDir),
        reload_bundleregs_(BundleRegDir, Wksp, WkspBase, Kind),
        fail
    ; true
    ).

reload_bundleregs_(BundleRegDir, Wksp, WkspBase, Kind) :-
    ( file_exists(BundleRegDir, 0) ->
        directory_files(BundleRegDir, Files),
        wksp_bundle_dirs(Wksp, WkspBase, Dirs),
        bundlereg_suffix(Kind, Suffix),
        ( % (failure-driven loop)
          member(File, Files),
          atom_concat(_, Suffix, File),
          path_concat(BundleRegDir, File, BundleRegFile),
          load_bundlereg_kind(BundleRegFile, Dirs, Kind),
          fail
        ; true
        )
    ; true
    ).

bundlereg_suffix(on, '.bundlereg').
bundlereg_suffix(off, '.bundlereg-off').

:- export(wksp_bundle_dirs/3).
% Dirs is the bundle search path of the workspace Wksp with prefix
% WkspBase (see wksp_base/2), as search(Ds, Main): a bundle is found
% by name in the first directory of Ds that has it, which are the
% bndls/ catalog of Wksp (if marked with BUNDLE_CATALOG) and Wksp
% itself; in an implicit workspace (<WkspBase>/.wksp) a bundle that
% is not there is Main, the bundle at WkspBase (Main = none otherwise)
wksp_bundle_dirs(Wksp, WkspBase, search(Ds, Main)) :-
    path_concat(Wksp, 'bndls', Bndls),
    path_concat(Bndls, 'BUNDLE_CATALOG', Mark),
    ( file_exists(Mark, 0) -> Ds = [Bndls, Wksp] ; Ds = [Wksp] ),
    ( Wksp == WkspBase -> Main = none ; Main = WkspBase ).

:- export(bundle_lookup/3).
% BundleDir is the directory of Bundle in the bundle search path Dirs
% (see wksp_bundle_dirs/3)
bundle_lookup(search(Ds, Main), Bundle, BundleDir) :-
    bundle_lookup_(Ds, Main, Bundle, BundleDir).

bundle_lookup_([D], none, Bundle, BundleDir) :- !,
    path_concat(D, Bundle, BundleDir).
bundle_lookup_([D|Ds], Main, Bundle, BundleDir) :-
    path_concat(D, Bundle, BundleDir0),
    ( file_exists(BundleDir0, 0) ->
        BundleDir = BundleDir0
    ; bundle_lookup_(Ds, Main, Bundle, BundleDir)
    ).
bundle_lookup_([], Main, _, Main).

% :- use_module(library(fastrw), [fast_read/1]).
:- import(fastrw, [fast_read/1]).
% :- use_module(engine(internals), ['$open'/3]).
:- use_module(engine(stream_basic), [current_input/1, set_input/1, close/1]).
:- if(defined(optim_comp)).
:- import(stream_basic, ['$open'/3]).
:- endif.

:- export(load_bundlereg/2). % (exported for explicit loads)
% Load the bundlereg File of a workspace with bundle search path Dirs
% (see wksp_bundle_dirs/3)
load_bundlereg(File, Dirs) :-
    load_bundlereg_kind(File, Dirs, on).

% (Kind: on, or off for a disabled bundle)
load_bundlereg_kind(File, Dirs, Kind) :-
    '$open'(File, r, Stream),
    current_input(OldIn),
    set_input(Stream),
    ( catch(load_bundlereg_(File, Dirs, Kind), E, true) -> true
    ; E = error(load_bundlereg/2, unexpected_failure(File))
    ),
    close(Stream),
    set_input(OldIn),
    ( nonvar(E) -> throw(E) ; true ).

load_bundlereg_(File, Dirs, Kind) :-
    % Get version
    fast_read(Data),
    ( Data = bundlereg_version(Version) -> true
    ; throw(error(load_bundlereg/2, not_a_bundlereg(File)))
    ),
    % Load items
    load_bundlereg_v(Version, File, Dirs, Kind).

load_bundlereg_v(Version, File, Dirs, Kind) :- bundlereg_version(Version), !,
    ( new_bundlereg_id(File, Kind, Bundle) ->
        % (the bundle is found by name, its alias paths are relative
        % to it)
        bundle_lookup(Dirs, Bundle, BundleDir),
        assertz_fact('$bundle_srcdir'(Bundle, BundleDir)),
        load_bundlereg_loop(BundleDir, Kind)
    ; true
    ).
% load_bundlereg_v(2, _File) :- !,
%       load_bundlereg_loop_v2.
% (other versions are skipped, not thrown, so that the builder can
% start and rescan; version 3 had absolute paths, version 4 no
% properties of dependencies)
load_bundlereg_v(Version, File, _, _) :- !,
    bundlereg_version(Expected),
    message(error, ['Bundle registry ', File, ' has version ', Version,
                    ', expected ', Expected,
                    ': run `ciao rescan-bundles\' to update it']).

% Read the bundle_id of File, fail if that bundle is already loaded,
% on or off (silently ignored)
new_bundlereg_id(File, Kind, Bundle) :-
    fast_read(Data),
    Data = bundle_id(Bundle),
    \+ '$bundle_id'(Bundle),
    \+ '$bundle_id_off'(Bundle),
    ( Kind = on -> assertz_fact('$bundle_id'(Bundle))
    ; assertz_fact('$bundle_id_off'(Bundle))
    ),
    assertz_fact('$bundle_regfile'(Bundle, File)).

% (Base: the directory to which the paths of the items are relative)
load_bundlereg_loop(Base, Kind) :-
    repeat,
    ( fast_read(Data) ->
        process_bundlereg(Data, Base, Kind),
        fail % loop
    ; true % finish
    ),
    !.

process_bundlereg(bundle_prop(Bundle, Prop), _, _) :- !,
    assertz_fact('$bundle_prop'(Bundle, Prop)).
process_bundlereg(bundle_alias_path(Alias, Bundle, RelPath), Base, Kind) :- !,
    ( Kind = on ->
        bundlereg_path(RelPath, Base, Path),
        assertz_fact('$bundle_alias_path'(Alias, Bundle, Path))
    ; true % (an off bundle has no alias paths)
    ).
process_bundlereg(X, _, _) :-
    throw(error(load_bundlereg/2, unrecognized_data(X))).

% A path of a bundlereg: relative to Base, '.' for Base itself, or
% absolute
bundlereg_path('.', Base, Path) :- !, Path = Base.
bundlereg_path(RelPath, Base, Path) :-
    path_concat(Base, RelPath, Path).

% load_bundlereg_loop_v2 :-
%       repeat,
%       ( fast_read(Data) ->
%           process_bundlereg_v2(Data),
%           fail % loop
%       ; true % finish
%       ),
%       !.
% 
% process_bundlereg_v2(bundle_id(Bundle)) :- !,
%       assertz_fact('$bundle_id'(Bundle)).
% process_bundlereg_v2(bundle_prop(Bundle, Prop)) :- !,
%       assertz_fact('$bundle_prop'(Bundle, Prop)).
% process_bundlereg_v2(bundle_srcdir(Bundle, Path)) :- !,
%       assertz_fact('$bundle_srcdir'(Bundle, Path)).
% process_bundlereg_v2(bundle_alias_path(Alias, Bundle, Path)) :- !,
%       assertz_fact('$bundle_alias_path'(Alias, Bundle, Path)).
% process_bundlereg_v2(X) :-
%       throw(error(load_bundlereg/1, unrecognized_data(X))).

% [in basic_props]
% member(X, [X0|Xs]) :- ( X = X0 ; member(X, Xs) ).

