:- module(_, [], [dcg, fsyntax, hiord, assertions, regtypes, isomodes, datafacts]).

:- doc(title,  "Bundle fetch").
:- doc(author, "Jose F. Morales").

:- doc(module, "This module implements support for fetching bundles
   and their dependencies from remote locations (e.g., the network).

   The predicate @pred{bundle_fetch/2} fetches a bundle and its
   dependencies, as follows:

   @begin{itemize}
   @item if the bundle is in a non-top workspace, stops fetching
     (and do not try to fetch dependencies)
   @item if the bundle is missing, retreive and store it at the
     @em{top workspace} (see @tt{CIAOPATH} environment)
   @item if the bundle is in the top workspace, skips fetching
   @item try fetch bundle dependencies
   @end{itemize}

   A fetched bundle is automatically marked to distinguish them from
   @em{user} bundles, which are manually written by the user. It is
   possible to fetch a user bundle, e.g., to retreive all their
   dependencies.

   Fetched bundles can be removed with @pred{bundle_rm/1}. Removing a
   @em{user} bundle is not allowed with @pred{bundle_rm/1} (it must be
   done manually).

   A bundle can be named with a @em{bundle alias} instead of just its
   name (e.g., in @tt{ciao get} or @tt{ciao fetch}): a name that also
   says where the bundle is and how to fetch it (see
   @pred{bundle_src_origin/2}):
   @begin{itemize}
   @item @tt{github.com/ciao-lang/foo}: downloads an archive from GitHub;
   @item @tt{gitlab.@em{host}/@em{path}/foo}: downloads an archive from
     a (public) GitLab project;
   @item a git repository URL ending in @tt{.git} (e.g.,
     @tt{git@@gitlab.@em{host}:@em{path}/foo.git}): clones it with
     @tt{git}, using the access that the user has for it (e.g., for
     private repositories).
   @end{itemize}

   A bundle named without alias is fetched from the default origin
   (see @pred{default_origin/2}); the dependencies of a fetched bundle
   are fetched from next to it (e.g., the same GitHub organization, or
   the same directory of git repositories).

   A @em{lock file} (see @lib{bundle_lock}) pins the commits of the
   fetched bundles: the lock file given with @tt{--lock=File}, or else
   @tt{ciao.lock} at the root of the Ciao system (e.g., in a snapshot
   of Ciao), if it exists; with @tt{--no-lock}, none. A bundle in the
   lock file is fetched at its commit; one that is not, at its
   @tt{master} branch (and the message says so). The repository is
   the one given for the bundle (by a bundle alias, or by the
   @tt{Manifest.pl} that needs it), unless it is its default origin
   (e.g., the alias @tt{github.com/ciao-lang/B}): then the origin in
   the lock file, if any, or else the default origin. The first origin
   resolved for a bundle is kept (with a warning if another one
   differs).
").

:- use_module(library(lists), [member/2, append/3, length/2]).
:- use_module(library(terms), [atom_concat/2]).
:- use_module(library(pathnames), [path_concat/3, path_split/3]).
:- use_module(library(process), [process_call/3]).
:- use_module(engine(stream_basic), [open/3, close/1]).
:- use_module(engine(io_basic), [display/2]).
:- use_module(library(read), [read/2]).
:- use_module(library(write), [portray_clause/2]).
:- use_module(library(http_get), [http_get/2]).
:- use_module(library(system), [mktemp_in_tmp/2]).
:- use_module(library(system), [delete_directory/1, file_exists/1]).
:- use_module(library(system_extra), [mkpath/1]).
:- use_module(library(source_tree), [remove_dir/1]).

:- use_module(library(bundle/bundle_info), [
  bundle_status/2, bundle_set_status_fetch/1
]).

:- use_module(ciaobld(bundle_scan), [scan_bundles_at_path/1]).
:- use_module(ciaobld(messages_aux), [normal_message/2]).
:- use_module(engine(internals), [top_ciao_path/1, ciao_root/1]).
:- use_module(library(vcs/vcs_git), [git_repo_at_dir/1, git_output/3]).
:- use_module(ciaobld(builder_flags), [get_builder_flag/2]).
:- use_module(library(messages), [warning_message/2]).
:- use_module(ciaobld(bundle_lock), [lock_read/2, is_commit_id/1]).

% ---------------------------------------------------------------------------
:- doc(section, "Bundle origins for fetching").

% TODO: Multiple origins? Error or try alternatives?
% TODO: Customize the default origin? (a lock file names origins only
%   per bundle and with a pinned commit)

:- data bundle_origin/2. % bundle_origin(Bundle, Origin): resolved origin

:- export(resolve_bundle_alias/2).
:- pred resolve_bundle_alias(+BundleAlias, -Bundle)
   # "@var{BundleAlias} is a bundle alias for @var{Bundle}: resolve the
      origin of @var{Bundle} from it (see @pred{resolve_origin/2}).
      Fails if it is not a bundle alias.".

resolve_bundle_alias(BundleAlias, Bundle) :-
    check_bundle_alias(BundleAlias, Origin, Bundle),
    resolve_origin(Bundle, Origin).

:- export(get_bundle_origin/2).
:- pred get_bundle_origin(Bundle, Origin) 
   # "Obtain the origin for a bundle (for fetching): the one resolved
      before, or else its default origin (see @pred{resolve_origin/2}).".

get_bundle_origin(Bundle, Origin) :-
    ( current_fact(bundle_origin(Bundle, _)) -> true
    ; resolve_origin(Bundle, default)
    ),
    current_fact(bundle_origin(Bundle, Origin)).

% resolve_origin(+Bundle, +Given): resolve the origin of Bundle, where
% Given is the origin given for it (by a bundle alias, its Manifest
% dependency, or next to the bundle that needs it), or 'default'. The
% repository is Given, unless it is the default origin (or 'default'):
% then the one in the lock file, or else the default origin. The ref
% is the commit in the lock file, or else master. The first origin
% resolved for a bundle is kept (a warning if another one differs).
resolve_origin(Bundle, Given) :-
    Origin = ~resolved_origin(Bundle, Given),
    ( current_fact(bundle_origin(Bundle, Origin0)) ->
        ( Origin0 = Origin -> true
        ; warning_message("Bundle ~w: origin ~w ignored (using ~w)",
                          [Bundle, ~origin_text(Origin), ~origin_text(Origin0)])
        )
    ; assertz_fact(bundle_origin(Bundle, Origin))
    ).

resolved_origin(Bundle, Given) := Origin :-
    default_origin(Bundle, Default),
    ( \+ Given = default, \+ same_repo(Given, Default) ->
        Repo = Given
    ; locked_repo(Bundle, Repo0) ->
        Repo = Repo0
    ; Repo = Default
    ),
    origin_with_ref(Repo, ~bundle_ref(Bundle), Origin).

% Origins of the same repository (any ref)
same_repo(Origin1, Origin2) :-
    Origin1 =.. [Kind, Loc|_],
    Origin2 =.. [Kind, Loc|_].

:- export(origin_with_ref/3).
% Origin2: Origin with the ref Ref
origin_with_ref(git_clone(URL, _), Ref, git_clone(URL, Ref)).
origin_with_ref(github(Path, _), Ref, github(Path, Ref)).
origin_with_ref(gitlab(Path, _), Ref, gitlab(Path, Ref)).

origin_text(Origin) := Text :-
    Origin =.. [_, Loc, Ref],
    Text = ~atom_concat([Loc, ' (', Ref, ')']).

:- doc(doinclude, default_origin/2).
:- pred default_origin(Bundle, Origin)
   # "Default origin when none is specified: if the Ciao system is a
     git clone of a @tt{ciao} repository, the repository of
     @var{Bundle} next to it, fetched with @tt{git} (so that the
     access that the user has for that clone applies, e.g., for
     private repositories); otherwise its repository at
     @tt{github.com/ciao-lang}.".

default_origin(Bundle, Origin) :-
    ( git_origin_url(~ciao_root, URL),
      repo_url_parts(URL, _, ciao, _) -> % (not, e.g., the monorepository)
        Origin = git_clone(~sibling_repo_url(URL, Bundle), master)
    ; path_concat('github.com/ciao-lang', Bundle, Path),
      Origin = github(Path, master)
    ).

:- export(bundle_ref/2).
% The commit of Bundle in the lock file in use, or master if there is
% none or Bundle is not in it
bundle_ref(Bundle, Ref) :-
    ( lock_entry(Bundle, Commit, _) -> Ref = Commit
    ; Ref = master
    ).

% The repository of Bundle in the lock file in use (fails if there is
% no lock file, Bundle is not in it, or it gives no origin)
locked_repo(Bundle, Repo) :-
    lock_entry(Bundle, _, Alias),
    \+ Alias = default,
    ( bundle_src_origin(Alias, Repo0) -> Repo = Repo0
    ; throw(error_msg("Bad origin for bundle `~w' in the lock file: ~w", [Bundle, Alias]))
    ).

% ---------------------------------------------------------------------------
% The lock file in use (read once per command)

:- data lock_loaded/1. % lock_loaded(yes|no): whether a lock file is in use
:- data locked/3. % locked(Bundle, Commit, Origin): its entries

% Bundle is pinned to Commit, from Origin ('default' or a bundle alias),
% by the lock file in use
lock_entry(Bundle, Commit, Origin) :-
    ensure_lock,
    current_fact(locked(Bundle, Commit, Origin)).

% A lock file is in use
lock_in_use :-
    ensure_lock,
    current_fact(lock_loaded(yes)).

ensure_lock :-
    ( current_fact(lock_loaded(_)) -> true
    ; ( lock_file(File) ->
          lock_read(File, Entries),
          normal_message("using lock file ~w", [File]),
          ( member(lock(Bundle, Commit, Origin), Entries),
              assertz_fact(locked(Bundle, Commit, Origin)),
              fail
          ; true
          ),
          assertz_fact(lock_loaded(yes))
      ; assertz_fact(lock_loaded(no))
      )
    ).

% The lock file to use (fails if none)
lock_file(File) :-
    ( get_builder_flag(no_lock, true) ->
        ( get_builder_flag(lock, _) ->
            throw(error_msg("Use either --lock or --no-lock, not both.", []))
        ; fail
        )
    ; get_builder_flag(lock, File) ->
        ( file_exists(File) -> true
        ; throw(error_msg("Lock file ~w not found.", [File]))
        )
    ; File = ~path_concat(~ciao_root, 'ciao.lock'),
      file_exists(File)
    ).

% URL of the 'origin' remote of the git repository at Dir
git_origin_url(Dir, URL) :-
    git_repo_at_dir(Dir),
    git_output(Dir, ['remote', 'get-url', 'origin'], URL).

% Directory, name, and extension ('.git' or '') of a repository URL
repo_url_parts(URL, Dir, Name, Ext) :-
    path_split(URL, Dir, Base),
    ( atom_concat(Name0, '.git', Base) -> Name = Name0, Ext = '.git'
    ; Name = Base, Ext = ''
    ).

% URL of repository Name next to the repository at URL (with the same
% extension)
sibling_repo_url(URL, Name) := ~path_concat(Dir, ~atom_concat(Name, Ext)) :-
    repo_url_parts(URL, Dir, _, Ext).

:- export(bundle_fetch_cleanup/0).
:- pred bundle_fetch_cleanup # "Cleanup the bundle fetch state".
bundle_fetch_cleanup :-
    retractall_fact(bundle_origin(_, _)),
    retractall_fact(lock_loaded(_)),
    retractall_fact(locked(_, _, _)).

% ---------------------------------------------------------------------------

:- export(check_bundle_alias/3).
:- pred check_bundle_alias(+BundleAlias, -Origin, -Bundle)
   # "Given a URL-like @var{BundleAlias}, obtain its @var{Origin} term
      for fetch and the bundle name @var{Name}. Throws an exception if
      malformed and fails silently if it is not a URL-like alias.".

check_bundle_alias(BundleAlias, Origin, Bundle) :-
    ( check_valid_alias(BundleAlias),
      repo_url_parts(BundleAlias, _, Bundle0, _),
      bundle_src_origin(BundleAlias, Origin0) ->
        Bundle = Bundle0,
        Origin = Origin0
    ; fail % Not a bundle alias
    ).

% Check that bundle alias is well formed
% TODO: allow? add as normalization?
check_valid_alias(BundleAlias) :-
    invalid_protocol(P),
    atom_concat(P, BundleAlias0, BundleAlias),
    !,
    throw(error_msg("Invalid bundle alias, do you mean ~w? (without ~w).~n", [BundleAlias0, P])).
check_valid_alias(_).

invalid_protocol('http://').
invalid_protocol('https://').
invalid_protocol('ssh://').

% (silently fail if it does not look like an URL)
bundle_src_origin(BundleAlias, git_clone(URL, Ref)) :-
    % A git repository URL ending in .git (e.g., git@host:path/B.git),
    % e.g., `ciao get git@host:path/B.git`; the bundle is B
    repo_url_parts(BundleAlias, _, _, '.git'),
    !,
    Ref = master, % TODO: customize Ref
    URL = BundleAlias.
bundle_src_origin(BundleAlias, github(Path, Ref)) :-
    % Github.com
    atom_concat('github.com/', _, BundleAlias),
    !,
    Ref = master, % TODO: customize Ref
    Path = BundleAlias.
bundle_src_origin(BundleAlias, gitlab(Path, Ref)) :-
    % Some gitlab instance (gitlab.[...]/)
    atom_concat('gitlab.', _, BundleAlias),
    !,
    Ref = master, % TODO: customize Ref
    Path = BundleAlias.

% bundle_relative_origin(+ParentOrigin, +Bundle, -Origin):
%   Origin of Bundle based on ParentOrigin.
bundle_relative_origin(github(Path0, _Ref), Bundle, Origin) :-
    path_split(Path0, Path1, _),
    path_concat(Path1, Bundle, Path),
    Origin = github(Path, master).
bundle_relative_origin(gitlab(Path0, _Ref), Bundle, Origin) :-
    path_split(Path0, Path1, _),
    path_concat(Path1, Bundle, Path),
    Origin = gitlab(Path, master).
bundle_relative_origin(git_clone(URL0, _Ref), Bundle, Origin) :-
    Origin = git_clone(~sibling_repo_url(URL0, Bundle), master).

% ---------------------------------------------------------------------------
:- doc(section, "Bundle fetching").

:- use_module(library(aggregates), [findall/3]).
:- use_module(ciaobld(manifest_compiler),
    [ensure_load_manifest_shallow/1]).
:- use_module(ciaobld(bundlehooks/bundleobj_rt), [obj_invoke/3]).

:- data fetched/1.

:- export(bundle_fetch/2).
:- pred bundle_fetch(+Bundle, -Fetched)
   # "Fetch @var{Bundle} and all its dependencies. @var{Fetched} is
     the list of newly fetched bundles.".

bundle_fetch(Bundle, Fetched) :-
    retractall_fact(fetched(_)),
    bundle_fetch0(Bundle),
    findall(B, retract_fact(fetched(B)), Fetched).

bundle_fetch0(Bundle) :-
    fetched(Bundle), !. % just fetched
bundle_fetch0(Bundle) :-
    bundle_status(Bundle, Status),
    ( Status = nontop ->
        normal_message("fetching ~w stopped (exists in a non-top workspace)", [Bundle])
    ; ( Status = fetched ->
          % TODO: allow silent operation, implement 'ciao rm'
          normal_message("fetching ~w skipped (already fetched, remove to force upgrade)", [Bundle])
      ; Status = user ->
          normal_message("fetching ~w skipped (user bundle)", [Bundle])
      ; Status = missing ->
          % Fetch missing
          fetch_missing(Bundle),
          assertz_fact(fetched(Bundle))
      ; throw(bad_status(Status))
      ),
      % Fetch dependencies
      % TODO: scan only one bundle
      % TODO: rescan here or from clients of this module?
      top_ciao_path(RootDir),
      scan_bundles_at_path(RootDir),
      % (not the hooks: they may import modules of the dependencies)
      ensure_load_manifest_shallow(Bundle),
      fetch_deps(Bundle)
    ).

% Try fetch all missing dependencies
fetch_deps(Bundle) :-
    findall(Dep, missing_dep(Bundle, Dep), Missing),
    ( % (failure-driven loop)
      member(B, Missing),
        bundle_fetch0(B),
        fail
    ; true
    ).

% Missing dependencies
missing_dep(Bundle, Dep) :-
    obj_invoke(Bundle, bundledef_desc, dep(Dep, Props)),
    \+ member(optional, Props), % ignore missing bundle if it was optional
    bundle_status(Dep, Status),
    Status = missing,
    % TODO: Not missing and not scanned? classify as missing?
    % \+ '$bundle_id'(Dep),
    % Guess an origin
    guess_bundle_origin(Bundle, Dep, Props).

% Guess origin of Dep, used from Bundle: from Props (its Manifest
% dependency), or else next to Bundle
guess_bundle_origin(Bundle, Dep, Props) :-
    ( member(origin=Given, Props) -> true
    ; get_bundle_origin(Bundle, Origin),
      bundle_relative_origin(Origin, Dep, Given)
    ),
    resolve_origin(Dep, Given).

% ---------------------------------------------------------------------------

fetch_missing(Bundle) :-
    top_ciao_path(RootDir),
    path_concat(RootDir, Bundle, BundleDir),
    get_bundle_origin(Bundle, Origin),
    ( fetch_missing_(Origin, Bundle, BundleDir, Commit) ->
        % Mark as fetched, recording where it came from
        bundle_set_status_fetch(Bundle),
        write_fetch_record(BundleDir, fetch_record(Origin, Commit))
    ; throw(error_msg("Bundle fetch failed for `~w'.", [Origin]))
    ).

% Fetch Bundle from Origin into BundleDir (it must not exist); Commit is
% the commit fetched (or 'unknown').  A git origin gives a git checkout
% (so that it can be updated, see bundle_update.pl), other origins an
% extracted archive.
fetch_missing_(git_clone(URL, Ref), Bundle, BundleDir, Commit) :- !,
    normal_message("fetching ~w source (~w) from ~w", [Bundle, ~ref_note(Bundle, Ref), URL]),
    ( shallow_clone(URL, Ref, BundleDir),
      git_head(BundleDir, Commit) ->
        % (the fetch record is not part of the sources)
        exclude_fetch_record(BundleDir)
    ; ( file_exists(BundleDir) -> remove_dir(BundleDir) ; true ),
      fail
    ).
fetch_missing_(Origin, Bundle, BundleDir, Commit) :-
    % Fetch source
    mktemp_in_tmp('ciao-fetch-XXXXXX', File),
    fetch_src(Origin, Bundle, File),
    archive_commit(File, Commit),
    % Uncompress
    mkpath(BundleDir),
    process_call(path(tar), [
      '-x', '--strip-components', '1',
      '-C', BundleDir,
      '-f', File], [status(S)]),
    ( S = 0 -> true
    ; delete_directory(BundleDir), % delete on error
      fail
    ).

:- export(git_head/2).
% Commit: the commit checked out in the git repository Dir
git_head(Dir, Commit) :-
    process_call(path(git), ['-C', Dir, 'rev-parse', 'HEAD'],
                 [stdout(line(Cs)), status(0)]),
    atom_codes(Commit, Cs).

exclude_fetch_record(Dir) :-
    path_concat(Dir, '.git/info/exclude', F),
    open(F, append, S),
    display(S, '/FETCHED_BUNDLE\n'),
    close(S).

:- export(archive_commit/2).
% Commit: the commit of an archive made by git archive (GitHub and GitLab
% archives too), from the comment of its pax header; 'unknown' if not found
archive_commit(File, Commit) :-
    ( process_call(path(sh), ['-c', 'gzip -dc "$1" 2>/dev/null | head -c 4096', sh, File],
                   [stdout(string(Cs)), status(_)]),
      append(_, "comment="||Rest, Cs),
      length(Hex, 40),
      append(Hex, _, Rest),
      hex_codes(Hex) ->
        atom_codes(Commit, Hex)
    ; Commit = unknown
    ).

hex_codes([]).
hex_codes([C|Cs]) :-
    ( C >= 0'0, C =< 0'9 -> true ; C >= 0'a, C =< 0'f ),
    hex_codes(Cs).

% ---------------------------------------------------------------------------
% Fetch record: where a fetched bundle came from, in its FETCHED_BUNDLE
% mark (see bundle_info.pl): fetch_record(Origin, Commit)

:- export(write_fetch_record/2).
write_fetch_record(BundleDir, fetch_record(Origin, Commit)) :-
    path_concat(BundleDir, 'FETCHED_BUNDLE', F),
    open(F, write, S),
    portray_clause(S, origin(Origin)),
    portray_clause(S, commit(Commit)),
    close(S).

:- export(read_fetch_record/2).
% (origin unknown and commit unknown for the marks of older versions)
read_fetch_record(BundleDir, fetch_record(Origin, Commit)) :-
    path_concat(BundleDir, 'FETCHED_BUNDLE', F),
    ( file_exists(F) -> read_terms(F, Ts) ; Ts = [] ),
    ( member(origin(Origin), Ts) -> true ; Origin = unknown ),
    ( member(commit(Commit), Ts) -> true ; Commit = unknown ).

read_terms(F, Ts) :-
    open(F, read, S),
    read_terms_(S, Ts),
    close(S).

read_terms_(S, Ts) :-
    read(S, T),
    ( T = end_of_file -> Ts = []
    ; Ts = [T|Ts0], read_terms_(S, Ts0)
    ).

:- export(fetch_src/3).
fetch_src(github(Path, Ref), Bundle, File) :-
    atom_concat(['https://', Path, '/archive/', Ref, '.tar.gz'], URL),
    normal_message("fetching ~w source (~w) from ~w", [Bundle, ~ref_note(Bundle, Ref), URL]),
    catch(http_get(URL, file(File)), _E, fail).
fetch_src(gitlab(Path, Ref), Bundle, File) :-
    atom_concat(['https://', Path, '/-/archive/', Ref, '.tar.gz'], URL),
    normal_message("fetching ~w source (~w) from ~w", [Bundle, ~ref_note(Bundle, Ref), URL]),
    catch(http_get(URL, file(File)), _E, fail).
% A clone of URL with only the commit Ref (a branch or a commit id) at
% Dir (a commit id needs a fetch: clone --branch takes only branches
% and tags)
shallow_clone(URL, Ref, Dir) :-
    ( is_commit_id(Ref) ->
        process_call(path(git), ['init', '-q', Dir], [status(0)]),
        process_call(path(git), ['-C', Dir, 'fetch', '-q', '--depth', '1', URL, Ref],
                     [status(0)]),
        process_call(path(git), ['-C', Dir, 'checkout', '-q', 'FETCH_HEAD'],
                     [status(0)])
    ; process_call(path(git), ['clone', '-q', '--depth', '1', '--branch', Ref, URL, Dir],
                   [status(0)])
    ).

% Ref of Bundle for messages (commit ids abbreviated; a note if a
% lock file is in use and Bundle is not in it)
ref_note(Bundle, Ref) := Note :-
    ( is_commit_id(Ref) ->
        atom_codes(Ref, Cs),
        length(Short, 10),
        append(Short, _, Cs),
        atom_codes(Note, ~append("commit ", Short))
    ; lock_in_use, \+ lock_entry(Bundle, _, _) ->
        Note = ~atom_concat([Ref, ', not in the lock file'])
    ; Note = Ref
    ).

% ---------------------------------------------------------------------------
:- doc(section, "Remove fetched bundle").

% TODO: 'ciao rm' just removes, it does not:
%  - check broken dependencies
%  - uninstalls
%
% We must use $bundle_prop(_, dep(_)) at least to detect broken
% dependencies at runtime (while reading bundleregs).

:- export(bundle_rm/1).
% Remove the specified bundle (if it was downloaded)
bundle_rm(Bundle) :-
    top_ciao_path(RootDir),
    bundle_rm0(Bundle, RootDir),
    scan_bundles_at_path(RootDir). % TODO: rescan here or from clients of this module?

bundle_rm0(Bundle, RootDir) :-
    bundle_status(Bundle, Status),
    % Compute bundle dir and check status
    ( Status = fetched ->
        path_concat(RootDir, Bundle, BundleDir),
        bundle_rm1(Bundle, BundleDir)
    ; Status = user ->
        normal_message("user bundle, ignoring rm", [])
    ; Status = nontop ->
        throw(error_msg("bundle `~w' exists in a non-top CIAOPATH", [Bundle]))
    ; Status = missing ->
        throw(error_msg("bundle `~w' does not exist", [Bundle]))
    ; fail
    ).

bundle_rm1(Bundle, BundleDir) :-
    bundle_rm2(Bundle, BundleDir),
    !.
bundle_rm1(Bundle, _) :-
    throw(error_msg("Bundle rm failed for `~w'.", [Bundle])).

bundle_rm2(_Bundle, BundleDir) :-
    remove_dir(BundleDir).

