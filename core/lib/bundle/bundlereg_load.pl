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
bundlereg_version(3). % Version of the bundlereg file

:- export(get_bundlereg_dir/2).
% Directory to store bundlereg, relative to the workspace path Wksp
get_bundlereg_dir(Wksp, BundleRegDir) :-
    path_concat(Wksp, 'build/bundlereg', BundleRegDir).

:- import(system, [extract_paths/2]).
:- import(system, [c_get_env/2]).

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
        extract_paths(CiaoPathList, CiaoPaths0)
    ; CiaoPaths0 = []
    ),
    ( CiaoPaths0 = [] ->
        % No CIAOPATH or no paths, use default
        '$expand_file_name'('~/.ciao', true, DefCiaoPath),
        CiaoPaths = [DefCiaoPath]
    ; CiaoPaths = CiaoPaths0
    ).

:- export(top_ciao_path/1).
% First path in ciao_path/1 (target directory for 'ciao get')
top_ciao_path(Dir) :-
    ciao_path(Dir0),
    !,
    Dir = Dir0.

:- export(ciao_wksp/2).
% Wksp is a workspace path corresponding to prefix WkspBase
% (uses both ciao_path/1 and ciao_root/1, supports implicit workspaces)
ciao_wksp(Wksp, WkspBase) :-
    ( ciao_path(Wksp)
    ; ciao_root(Wksp)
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
    % Load bundle regs in ciao_path/1 and local (or installed) path
    ( % (failure-driven loop)
      ciao_wksp(Wksp, WkspBase),
        get_bundlereg_dir(Wksp, BundleRegDir),
        reload_bundleregs_(BundleRegDir, WkspBase),
        fail
    ; true
    ).

reload_bundleregs_(BundleRegDir, WkspBase) :-
    ( file_exists(BundleRegDir, 0) ->
        directory_files(BundleRegDir, Files),
        ( % (failure-driven loop)
          member(File, Files),
          atom_concat(_, '.bundlereg', File),
          path_concat(BundleRegDir, File, BundleRegFile),
          load_bundlereg(BundleRegFile, WkspBase),
          fail
        ; true
        )
    ; true
    ).

% :- use_module(library(fastrw), [fast_read/1]).
:- import(fastrw, [fast_read/1]).
% :- use_module(engine(internals), ['$open'/3]).
:- use_module(engine(stream_basic), [current_input/1, set_input/1, close/1]).

:- export(load_bundlereg/2). % (exported for explicit loads)
% Load the bundlereg File of a workspace with prefix WkspBase (see
% wksp_base/2), to which its paths are relative
load_bundlereg(File, WkspBase) :-
    '$open'(File, r, Stream),
    current_input(OldIn),
    set_input(Stream),
    ( catch(load_bundlereg_(File, WkspBase), E, true) -> true
    ; E = error(load_bundlereg/2, unexpected_failure(File))
    ),
    close(Stream),
    set_input(OldIn),
    ( nonvar(E) -> throw(E) ; true ).

load_bundlereg_(File, WkspBase) :-
    % Get version
    fast_read(Data),
    ( Data = bundlereg_version(Version) -> true
    ; throw(error(load_bundlereg/2, not_a_bundlereg(File)))
    ),
    % Load items
    load_bundlereg_v(Version, File, WkspBase).

% (version 3: the same items with absolute paths, which
% bundlereg_path/3 keeps, so that a registry written before version 4
% is read until it is rewritten)
load_bundlereg_v(Version, File, WkspBase) :- ( Version = 4 ; Version = 3 ), !,
    fast_read(Data),
    Data = bundle_id(Bundle),
    ( '$bundle_id'(Bundle) -> 
        % silently ignore if already loaded
        true
    ; assertz_fact('$bundle_id'(Bundle)),
      assertz_fact('$bundle_regfile'(Bundle, File)),
      load_bundlereg_loop(WkspBase)
    ).
% load_bundlereg_v(2, _File) :- !,
%       load_bundlereg_loop_v2.
load_bundlereg_v(Version, File, _) :- !,
    throw(error(load_bundlereg/2, bad_bundlereg_version(File, Version))).

load_bundlereg_loop(WkspBase) :-
    repeat,
    ( fast_read(Data) ->
        process_bundlereg(Data, WkspBase),
        fail % loop
    ; true % finish
    ),
    !.

process_bundlereg(bundle_prop(Bundle, Prop), _) :- !,
    assertz_fact('$bundle_prop'(Bundle, Prop)).
process_bundlereg(bundle_srcdir(Bundle, RelPath), WkspBase) :- !,
    bundlereg_path(RelPath, WkspBase, Path),
    assertz_fact('$bundle_srcdir'(Bundle, Path)).
process_bundlereg(bundle_alias_path(Alias, Bundle, RelPath), WkspBase) :- !,
    bundlereg_path(RelPath, WkspBase, Path),
    assertz_fact('$bundle_alias_path'(Alias, Bundle, Path)).
process_bundlereg(X, _) :-
    throw(error(load_bundlereg/2, unrecognized_data(X))).

% A path of a bundlereg: relative to its workspace, '.' for the
% workspace itself, or absolute (outside it)
bundlereg_path('.', WkspBase, Path) :- !, Path = WkspBase.
bundlereg_path(RelPath, WkspBase, Path) :-
    path_concat(WkspBase, RelPath, Path).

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

