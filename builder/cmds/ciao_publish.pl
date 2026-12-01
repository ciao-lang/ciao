:- module(_, [], [assertions, fsyntax, datafacts]).

:- doc(title, "Publish from a mono-repository").
:- doc(author, "Jose F. Morales").

:- doc(module, "
   This tool allows publishing pristine views of an @em{annotated} git
   mono-repository. An annotated git repository contains
   @tt{NODISTRIBUTE} empty files that mark directories that must not
   be visible in a pristine copy.

   @begin{alert}
   This tool is tailored for the @tt{ciao-devel} mono-repository but
   it could be easily generalized for other repositories.
   @end{alert}
   
   @section{Usage}
   
   Use @tt{ciao publish list} to list publishable bundles from the
   Ciao devel repository (either the main @tt{ciao} or some bundles at
   @tt{bndls/}). E.g.:
@begin{verbatim}
$ ciao publish list
@end{verbatim}
   
   Each bundle is published in two places:
   @begin{itemize}
   @item @em{staging}: a private project of the bundle
     (@tt{ciao-lang/staging/Bundle} at @tt{gitlab.software.imdea.org}),
     for the developers and testers with access to it;
   @item @em{github}: the public repository of the bundle
     (@tt{github.com/ciao-lang/Bundle}), which only receives what is
     already on staging (the @tt{public} commands).
   @end{itemize}

   Commits are prepared in a local repository at
   @tt{CIAOROOT/build/data/ciao_publish.git}. It is disposable: it is
   fetched again from staging and github when needed.

   Example for publishing the bundle at the current directory (when
   run at the Ciao root directory the special @tt{ciao} bundle is
   selected, which contains @tt{core} and @tt{builder}):
@begin{verbatim}
$ ciao publish pull
$ ciao publish export
<< (please review commits) >>
$ ciao publish check
$ ciao publish push
<< (testing from staging) >>
$ ciao publish public status
$ ciao publish public push
@end{verbatim}

   @tt{sync} does @tt{pull}, @tt{export} and @tt{push} in a row
   (stopping at the first that fails), with no pause to review the
   exported commits (@tt{push} checks them), and @tt{public sync}
   does @tt{pull} and @tt{public push}:
@begin{verbatim}
$ ciao publish sync --all
$ ciao publish public sync --all
@end{verbatim}
   
   A command may be followed by a target bundle name to specify a
   different bundle (e.g., @tt{ciao publish pull ciao_emacs}), and
   @tt{--all} performs it on all publishable bundles (see
   @tt{ciao publish help}). @tt{public push --all} compares all bundles
   first and asks once; like @tt{push --all}, it pushes @tt{ciao} last
   (its push starts the CI of github, which fetches the other bundles).
   With @tt{--all}, @tt{export} and @tt{status}
   skip the bundles that no commit has changed since their last
   export (export marks in the file @tt{ciao-publish-synced} of the
   local repository, a cache like the rest of it), and @tt{sync} also
   does not pull or push those whose local branch is at the tip of
   staging seen last (so it contacts staging only for the bundles that
   changed; a bundle that only staging changed is not pulled).

   @begin{itemize}
   @item @tt{pull} fetches the tips of staging and github, and moves the
     local branch to the tip of staging (of github, before staging
     has one).
   @item @tt{export} publishes each source commit that changes the
     public files of the bundle as a commit with only those files (its
     projection) and a @tt{Src-commit:} annotation; merges are
     published as merges, with the published commits of their
     parents. Only source commits on the @tt{master} branch of the
     source repository's remote are exported (push them first). The
     source is read from the repository, not from the checkout.
   @item @tt{check} checks, independently of @tt{export}, that each
     commit not on staging yet is the projection of its
     @tt{Src-commit} and that its parents follow the source ones.
   @item @tt{push} checks, then pushes the local branch to staging
     (fast-forward only), and the release tags (see below).
   @item @tt{public push} moves github's @tt{master} forward to
     staging's, after showing the range and asking for confirmation.
   @end{itemize}

   @subsection{New bundles and new staging projects}

   The first time that a bundle is published (it is neither on
   staging nor on github), use @tt{export --squash} to create its
   first commit, then @tt{push}, and @tt{public init} for its github
   repository.

   @tt{init} creates the staging project of a bundle, or says how
   (the first @tt{push} can also create it, if the server allows
   it). When the staging project of a bundle that is on github is
   empty, @tt{push} first makes it a copy of github: the whole history
   and the tags of github, as they are (nothing is exported again).
   So staging is populated with:
@begin{verbatim}
$ ciao publish pull --all
$ ciao publish push --all
$ ciao publish public status --all
@end{verbatim}

   @subsection{Release tags}

   Release tags (@tt{vX.Y.Z} and @tt{vX.Y.Z-rc.N}, see the
   versioning policy in the developers guide) are annotated tags of
   the source repository, only for the @tt{ciao} bundle:
   @begin{itemize}
   @item @tt{push} creates, for each such tag on a source commit
     that all bundles are exported up to, a tag of the same name,
     message and tagger on the snapshot of that commit (see below):
     a release pins the commits of all the bundles. It checks the
     snapshot and pushes the tag to staging.
   @item @tt{public tag -- T} copies tag @tt{T} from staging to
     github, after confirmation. It starts the release CI. The
     commits of the snapshot (@tt{ciao} and every bundle in its
     @tt{ciao.lock}) must be on github already
     (@tt{public push --all}).
   @item Tags are never moved. @tt{deltag -- T} and
     @tt{public deltag -- T} delete a tag (only for a mistake made
     moments ago).
   @end{itemize}

   @subsection{Snapshots}

   A snapshot is a state of all the bundles that can be installed
   again: @tt{snapshot [NAME]} makes a commit of @tt{ciao} off its
   @tt{master} branch, whose tree is the published @tt{ciao} plus a
   lock file @tt{ciao.lock} with the published commits of the other
   bundles (fetching from a checkout of the snapshot fetches those
   commits). All bundles must be exported up to the same source
   commit first (e.g., @tt{export --all}). The snapshot is tagged
   @tt{snapshot/NAME} (by default @tt{snapshot/YYYY-MM-DD}, UTC); the
   same state always gives the same commit, so a snapshot of an
   unchanged state makes nothing new. A snapshot can be made for any
   source commit (@tt{--id}) that all bundles are exported up to
   (also an older one). Release tags are put on snapshots too (see
   above). @tt{push} (for @tt{ciao}) checks
   and pushes the snapshot tags to staging once their commits are
   there, and @tt{public tag -- snapshot/NAME} copies one to github
   once its commits are there.

   @subsection{SSH connections}

   With @tt{--all} every bundle needs a few fetches and pushes. If SSH
   does not reuse connections, the tool suggests a
   @tt{ControlMaster} setting for @tt{~/.ssh/config}.
   
   @section{Additional files for publishing}

   Other directories:   
@begin{verbatim}
ci-scripts/      Scripts for CI
ci-status/       Scripts for checking the status of CI
etc/ciao-download-stats.sh
                 Download statistics
@end{verbatim}
   
   @section{Contribution from public repositories}
   
   Assume that Bob maintains the private Ciao repository and Alice wants
   to contribute to it. This is the typical workflow for contributing to
   the project preserving authorship:
   @begin{itemize}
   @item Alice: clone public Git repository (@tt{github.com/ciao-lang/ciao})
   @item Alice: make some changes and commit them
   @item Alice: format patches using @tt{git format-patch} (never push them!)
@begin{verbatim}
$ git format-patch HEAD^n # where n is the number of commits not in master
@end{verbatim}
   @item Alice: send the @tt{????-*.patch} files via email to Bob
   @item Bob: apply back the changes in the private repository with
   
@begin{verbatim}
$ git am < 0001-*.patch
$ git am < 0002-*.patch
$ ...
@end{verbatim}
   
   @item Bob: check with @tt{git log} that the code is pushed correctly
   @item Bob: do @tt{ciao publish pull}, @tt{ciao publish export},
     @tt{ciao publish check}, @tt{ciao publish push}, and
     @tt{ciao publish public push}

   @item Alice: do @tt{git pull} and @tt{git rebase -i}. The first command
     will create a merge commit. The second command will break. After
     some @tt{git rebase --continue} it will end. If everything is fine
     there will be no unpushed changes to master and all new commits
     will be authored as Alice.
   @end{itemize}

   @section{Merging github pull requests}

   You can follow the same steps as in the previous section, just
   obtaining the patches from this custom URL
   @tt{https://github.com/ciao-lang/ciao/pull/NUMBER.patch}.

").

% ===========================================================================

show_help :-
    write_string("Usage: ciao publish CMD [OPTS] [Bundle]
       ciao publish public CMD [OPTS] [Bundle]

Publishes bundles of this repository: 'export' creates commits with only
their public files in a local repository, 'push' sends them to the
private staging projects, and 'public push' copies what staging has to
the public github repositories.

Options:

  --id Id          Select source commit Id (default: HEAD); 'status' and
                   'export' only consider commits reachable from Id
  --all            Select all bundles
  --squash         One commit for the source commit (only for 'export')
  --dry            Do not commit (only for 'export --squash')
  --verbose        Verbose mode
  --pubrepo DIR    Local repository (default:
                   CIAOROOT/build/data/ciao_publish.git)
  --srcgit DIR     Source repository (default: this checkout's)
  --staging BASE   Projects in staging are BASE/Bundle.git (default:
                   git@gitlab.software.imdea.org:ciao-lang/staging)
  --github BASE    Repositories in github are BASE/Bundle.git (default:
                   git@github.com:ciao-lang)

Help:

  help             Show this message
  guide            Show release guide information

Information:

  list             Show publishable bundles
  info             Show publishing info about a bundle
  status           Show commits to export and merges among them
  public status    (below) also lists release tags only on staging

Local repository:

  export           Publish the source commits as commits with only their
                   public files (merges included), in the local branch
  export --squash  One commit with the public files of a source commit
                   (the first commit of a new bundle); if '--dry', the
                   tree is left in a temporary dir (no commit is done)
  check            Check the commits not on staging yet (each tree is
                   the projection of its Src-commit, parents follow the
                   source ones), and (for ciao) the snapshots
  snapshot [NAME]  Make a snapshot of all bundles (all exported up to
                   the source commit): a ciao commit off master with
                   ciao.lock, tagged snapshot/NAME (default: the date,
                   snapshot/YYYY-MM-DD); nothing new if unchanged

Staging (private):

  init             Create the staging project (or say how)
  pull             Fetch staging and github; move the local branch to
                   the tip of staging when it has no unpushed commits
  push             Check, then push the local branch to staging, and
                   (for ciao) the release tags of the source (annotated
                   vX.Y.Z or vX.Y.Z-rc.N tags, on the snapshot of the
                   tagged commit) and the snapshot tags, once their
                   commits are on staging; an empty staging project
                   first becomes a copy of github (whole history and
                   tags, as they are); with --all, ciao goes last
  sync             pull, export and push (stops at the first that
                   fails; no pause to review the exported commits)
  deltag [B] -- TAG
                   Delete a tag on staging

Public (github, each push asks for confirmation):

  public init      Create the github repository (or say how)
  public status    Compare staging and github
  public push      Move github's master forward to staging's
  public sync      pull and public push
  public tag [B] -- TAG
                   Copy release tag TAG from staging to github (it
                   starts the release CI), or a snapshot tag (for ciao,
                   once its commits are on github); tags are never
                   moved
  public deltag [B] -- TAG
                   Delete a tag on github (only for a mistake made
                   moments ago)

If no Bundle is specified, it is automatically detected from the
working directory (this assumes that we have an updated checkout).
The root directory corresponds to the special 'ciao' bundle identifier
(containing core, builder, etc.)

Use --all to work on all publishable bundles (not for 'export --squash'
and the tag commands).

").

% ===========================================================================

:- use_module(library(lists)).
:- use_module(library(aggregates), [findall/3]).
:- use_module(library(terms), [atom_concat/2]).
:- use_module(library(sort), [sort/2]).

:- use_module(engine(messages_basic)).
:- use_module(library(streams)).

:- use_module(library(port_reify)).
:- use_module(library(process)).
:- use_module(library(stream_utils), [write_string/1, string_to_file/2, file_to_string/2, get_line/1]).
:- use_module(library(system_extra), [file_to_line/2]).
:- use_module(library(bundle/bundle_paths), [bundle_path/3]).
:- use_module(library(system)).
:- use_module(library(pathnames)).

:- use_module(ciaobld(git_extra)).
:- use_module(ciaobld(bundle_lock), [lock_read/2, lock_write/2]).
:- use_module(library(system_extra), [del_file_nofail/1]).
:- use_module(ciaobld(config_common), [data_root_dir/1]).

:- export(main/1).
main([H]) :-
    ( H = help ; H = '-h' ; H = '--help' ),
    !,
    show_help.
main(Args) :-
    ( Args = [public, Sub|Args1] -> Cmd = ~atom_concat('public_', Sub)
    ; Args = [Cmd|Args1]
    ),
    parse_opts(Args1, Args2, Opts),
    cmd_decl(Cmd),
    !,
    %
    run_cmd(Cmd, Opts, Args2).
main(_) :-
    message(error, [
        'Invalid usage. See \'ciao publish help\' or \'ciao publish guide\'.']),
    halt(1).

parse_opts(['--id', Id|Args], Args2, [srcid(Id)|Opts]) :- !,
    parse_opts(Args, Args2, Opts).
parse_opts(['--all'|Args], Args2, [allbundles|Opts]) :- !,
    parse_opts(Args, Args2, Opts).
parse_opts(['--verbose'|Args], Args2, [verbose|Opts]) :- !,
    parse_opts(Args, Args2, Opts).
parse_opts(['--dry'|Args], Args2, [dryrun|Opts]) :- !,
    parse_opts(Args, Args2, Opts).
parse_opts(['--squash'|Args], Args2, [squash|Opts]) :- !,
    parse_opts(Args, Args2, Opts).
parse_opts(['--pubrepo', Dir|Args], Args2, [pubrepo(Dir)|Opts]) :- !,
    parse_opts(Args, Args2, Opts).
parse_opts(['--srcgit', Dir|Args], Args2, [srcgit(Dir)|Opts]) :- !,
    parse_opts(Args, Args2, Opts).
parse_opts(['--staging', Base|Args], Args2, [urlbase(staging, Base)|Opts]) :- !,
    parse_opts(Args, Args2, Opts).
parse_opts(['--github', Base|Args], Args2, [urlbase(github, Base)|Opts]) :- !,
    parse_opts(Args, Args2, Opts).
parse_opts(['--'|Args], Args2, [restargs(Args)]) :- !,
    Args2 = []. % consume rest of args unchanged
parse_opts([Arg|Args], [Arg|Args2], Opts) :- !, % (argument)
    parse_opts(Args, Args2, Opts).
parse_opts([], [], []).

% ---------------------------------------------------------------------------
%! # Run command

:- data opt/1.
:- data cmd_opts/1. % options of the command (see with_bundle/2)

run_cmd(list, _, _) :- !, % show publishable bundles
    ( % (failure-driven loop)
      list_bundles(B),
        display(B), nl,
        fail
    ; true
    ).
run_cmd(snapshot, Opts, Args) :- !, % (always for the root bundle)
    ( member(allbundles, Opts) ->
        message(error, ['\'snapshot\' does not take --all (it covers all bundles)']),
        halt(1)
    ; Args = [] -> Name = ''
    ; Args = [Name0] -> Name = ~atom_concat(~snapshot_prefix, Name0)
    ; message(error, ['Usage: ciao publish snapshot [NAME]']),
      halt(1)
    ),
    retractall_fact(opt(_)),
    ( member(verbose, Opts) -> assertz_fact(opt(verbose)) ; true ),
    run_cmd_one(snapshot, ~root_bundle, [snapname(Name)|Opts]).
run_cmd(sync, Opts, Args) :- !,
    ( member(allbundles, Opts), Args = [] ->
        ( Same0 = ~in_sync_bundles(Opts) -> Same = Same0 ; Same = [] ), % (none: e.g., no local repository yet)
        ( Same = [] -> true
        ; lformat(['=> in sync with staging (no changes since their export): ']), show_atoms(Same), lformat(['\n'])
        ),
        Opts1 = [skip(Same)|Opts]
    ; Opts1 = Opts
    ),
    run_cmd(pull, Opts1, Args),
    run_cmd(export, [in_sync|Opts], Args), % (no hint to push)
    run_cmd(push, Opts1, Args).
run_cmd(public_sync, Opts, Args) :- !,
    run_cmd(pull, Opts, Args),
    run_cmd(public_push, Opts, Args).
run_cmd(Cmd, Opts, Args) :-
    ( member(allbundles, Opts) ->
        AllBundles = yes
    ; AllBundles = no
    ),
    % Run command
    retractall_fact(opt(_)),
    ( member(dryrun, Opts) -> assertz_fact(opt(dryrun)) ; true ),
    ( member(squash, Opts) -> assertz_fact(opt(squash)) ; true ),
    ( member(verbose, Opts) -> assertz_fact(opt(verbose)) ; true ),
    ( AllBundles = yes, Args = [] ->
        run_cmd_all(Cmd, Opts)
    ; ( Args = [SrcBundle] -> true
      ; Args = [] -> SrcBundle = ~detect_bundle
      ; message(error, ['Incorrect input']),
        halt(1)
      ),
      run_cmd_one(Cmd, SrcBundle, Opts)
    ).

% Run on all bundles
run_cmd_all(public_push, Opts) :- !,
    % (compare every bundle, ask once, then push them in push order)
    retractall_fact(pending_public_push(_, _)),
    \+ (list_bundles(B),
        \+ run_cmd_one(public_push_plan, B, Opts)),
    ( pending_public_push(_, _) ->
        confirm(all),
        \+ (push_order(B),
            pending_public_push(B, _),
            \+ run_cmd_one(public_push_do, B, Opts))
    ; lformat(['=> nothing to push to github\n'])
    ).
run_cmd_all(Cmd, Opts) :-
    ( cmd_allow_all(Cmd) -> true
    ; message(error, ['Invalid command \'', Cmd, '\' with \'--all\', see help message']),
      halt(1)
    ),
    ( cmd_skips_unchanged(Cmd) ->
        unchanged_bundles(Opts, Target, Skip)
    ; Skip = []
    ),
    \+ (cmd_bundle(Cmd, B),
        \+ ( member(skip(Same), Opts), member(B, Same) -> true % (sync, see in_sync_bundles/2)
            ; member(B-X, Skip) -> skip_unchanged(Cmd, B, X, Target, Opts)
            ; run_cmd_one(Cmd, B, Opts)
            )).

% Bundles for Cmd with --all (nondet)
cmd_bundle(push, B) :- !, push_order(B).
cmd_bundle(_, B) :- list_bundles(B).

% The bundles in push order (nondet), the root bundle last: what is
% pushed after them looks for them (on staging, its snapshot tags find
% the commits of the other bundles; on github, its push starts the CI,
% which fetches the other bundles)
push_order(B) :-
    Root = ~root_bundle,
    ( list_bundles(B), \+ B = Root ; B = Root ).

% Run on a single bundle
run_cmd_one(Cmd, SrcBundle, Opts) :-
    set_fact(cmd_opts(Opts)),
    reset_cfg,
    init_cfg(SrcBundle, Opts),
    %
    ( cmd_needs_check_repos(Cmd) -> check_repos ; true ),
    init_tmpdir,
    cmd_run(Cmd, Opts),
    cleanup_tmpdir.

:- discontiguous(cmd_decl/1).
:- discontiguous(cmd_allow_all/1).
:- discontiguous(cmd_needs_check_repos/1).
:- discontiguous(cmd_run/2).

% ---------------------------------------------------------------------------
%! # List of bundles

% (handled separatedly)
cmd_decl(list).
cmd_decl(sync).
cmd_decl(public_sync).

% ---------------------------------------------------------------------------
%! # Info for publishing

cmd_decl(info).
cmd_run(info, _Opts) :- !, config_summary.

% ---------------------------------------------------------------------------
%! # Temporary file storage

cleanup_tmp_subdir(Dir) :-
    atom_concat(~atom_concat(~tmpdir, '/'), _, Dir), % sanity check
    process_call(path(rm), ['-rf', Dir], [status(0)]).

tmpdir := '/tmp/tmp-ciaopublish'.
treedir := '/tmp/tmp-ciaopublish/treedir'.
drytreedir := '/tmp/tmp-ciaopublish/dry-treedir'.

init_tmpdir :- mkdir_p(~tmpdir).

cleanup_tmpdir :-
    true. % TODO: really cleanup
    %process_call(path(rmdir), [~tmpdir], []).

% ---------------------------------------------------------------------------
%! # Status of dst repo

cmd_decl(status).
cmd_allow_all(status).
cmd_needs_check_repos(status).
cmd_run(status, Opts) :- !, run_status(Opts).

run_status(Opts) :-
    ( member(srcid(Id0), Opts) -> Id = Id0
    ; Id = ~git_latest_commit(~srcgit)
    ),
    Walk = ~check_unpublished_commits(Id), % (report some summary)
    ( opt(verbose) ->
        % More details
        lformat([
            '  Latest source commit: ', Id, '\n',
            '  Latest published commit: ', ~dst_id, '\n'
        ]),
        ( Walk = [FirstId-_|_] ->
            lformat(['  First unpublished commit: ', FirstId, '\n'])
        ; true
        )
    ; true
    ).

% Commits to export up to Head: the walk (see git_bundle_walk/5)
check_unpublished_commits(Head) := Walk :-
    _ = ~require_local_tip,
    lformat(['=> ', ~srcbundle, ':']),
    ( DstId = ~dst_id, \+ DstId = '' ->
        true
    ; lformat([' unknown publishing status!\n']),
      lformat([
          % ___________________________________________________________________________
          'ERROR: Could not find any \'Src-commit\' mark in the local branch.\n',
          'Please export a first commit with \'export --squash --id Id\'.\n'
      ]),
      halt(1)
    ),
    Walk = ~git_bundle_walk(~srcgit, Head, DstId, ~bundle_pathspec),
    length(Walk, N),
    ( N = 0 ->
        lformat([' no unpublished commits\n'])
    ; MsN = ~walk_merges(Walk),
      lformat([' ', N, ' commits to check (', MsN, ' merges)\n'])
    ).

walk_merges(Walk) := ~walk_merges_(Walk, 0).

walk_merges_([], N) := N.
walk_merges_([_-Ps|Walk], N0) := ~walk_merges_(Walk, N1) :-
    ( Ps = [_,_|_] -> N1 is N0 + 1 ; N1 = N0 ).

% ---------------------------------------------------------------------------
%! # Export

% Each source commit S is published as a commit with the public files
% of the bundle at S (its projection), the author, committer and
% message of S, and a "Src-commit: S" annotation.  Its parents are the
% published commits of the parents of S, so merges are published as
% merges.  A commit is created only when the projection changes (or
% when it joins two published branches).  Trees and commits are built
% with git plumbing in the publishing clone, borrowing the objects of
% the source repository through GIT_ALTERNATE_OBJECT_DIRECTORIES; at
% the end the clone is repacked so that it holds every object it uses.

:- data did_commit/0.
:- data export_n/1.
:- data delay_nl/0.
maybe_nl :- ( retract_fact(delay_nl) -> lformat(['\n']) ; true ).

cmd_decl(export).
cmd_allow_all(export).
cmd_needs_check_repos(export).
cmd_run(export, Opts) :- !, run_export(Opts).

% (renamed commands)
cmd_decl(commit).
cmd_run(commit, _Opts) :- !, renamed_cmd(commit, 'export').
cmd_decl(squash).
cmd_run(squash, _Opts) :- !, renamed_cmd(squash, 'export --squash').

renamed_cmd(Old, New) :-
    message(error, ['\'ciao publish ', Old, '\' is now \'ciao publish ', New, '\'']),
    halt(1).

run_export(Opts) :-
    retractall_fact(did_commit),
    TargetId = ~export_target(Opts),
    check_target_published(TargetId),
    ( opt(squash) ->
        init_export_env,
        export_squash(TargetId),
        close_export_env
    ; Walk = ~check_unpublished_commits(TargetId),
      ( Walk = [] ->
          % (no commit changes the bundle: the projection of the target
          % is the tree of the local branch)
          lformat(['=> ', ~srcbundle, ': no new commits\n'])
      ; init_export_env,
        export_commits(TargetId, Walk),
        close_export_env
      )
    ),
    ( opt(dryrun) -> true ; record_export_mark(TargetId) ),
    ( did_commit, \+ member(in_sync, Opts) -> after_export_help ; true ).

% Source commit to export (--id or the latest one)
export_target(Opts) := TargetId :-
    ( member(srcid(Id0), Opts) ->
        ( TargetId = ~git_rev_commit(~srcgit, Id0) -> true
        ; message(error, ['Not a commit: ', Id0]), halt(1)
        )
    ; TargetId = ~git_latest_commit(~srcgit)
    ).

%! ## Environment for building trees and commits

:- data export_env/1. % extra environment for git calls in dstgit
:- data license_entry/1.
:- data export_reader/1. % reader of the source repository
:- data export_writer/1. % tree writer in the local repository

init_export_env :-
    Env = ['GIT_ALTERNATE_OBJECT_DIRECTORIES'= ~git_objects_dir(~srcgit)],
    set_fact(export_env(Env)),
    retractall_fact(license_entry(_)),
    ( member(F-Name, ~license_files),
        Id = ~git_hash_object_w(~dstgit, F),
        assertz_fact(license_entry(te('100644', blob, Id, Name))),
        fail
    ; true
    ),
    git_reader_open(~srcgit, [], R),
    set_fact(export_reader(R)),
    git_tree_writer_open(~dstgit, Env, W),
    set_fact(export_writer(W)),
    retractall_fact(proj_memo(_, _, _)),
    retractall_fact(dst_tree(_, _)).

close_export_env :-
    % (the writer was started after the reader and holds a copy of the
    % reader's pipes: close it first, so the reader sees end of input)
    ( retract_fact(export_writer(W)) -> git_tree_writer_close(W) ; true ),
    ( retract_fact(export_reader(R)) -> git_reader_close(R) ; true ).

% License files added to every published tree (from this checkout)
license_files := Fs :-
    bundle_path('builder', 'dist/licenses', Dir),
    License = ~srclicense,
    ( License = 'LGPL' ->
        Fs = [~path_concat(Dir, 'gpl-3.0.txt')-'COPYING',
              ~path_concat(Dir, 'lgpl-3.0.txt')-'COPYING.LESSER']
    ; License = 'GPL' ->
        Fs = [~path_concat(Dir, 'gpl-3.0.txt')-'COPYING']
    ; Fs = []
    ).

%! ## Projection

% The projection of a source commit is built directory by directory and
% remembered by directory (tree) id: consecutive commits share almost
% all their directories, so a commit only costs the directories it
% changes.  Rules (check implements them separately, see check_tree/2,
% so that each one checks the other):
%  - directories with a NODISTRIBUTE file (blanks after the name
%    allowed) are left out, as well as submodules and empty directories;
%  - at the top of the bundle, the non-public files (nopub_path/1, only
%    for the top of the repository) and the files that the published
%    tree replaces (replaced_path/1) are left out, and the license files
%    added.

:- data proj_memo/3. % proj_memo(TreeId, Where, Result): Where is top or sub
:- data dst_tree/2. % dst_tree(Commit, Tree) for commits of the local repository

% Tree (in dstgit) with the public files of the bundle at source commit
% S, whose (source) tree is SrcTree
project_tree(SrcTree) := Tree :-
    Subdir = ~srcsubdir,
    ( Subdir = '' -> T0 = SrcTree
    ; T0 = ~subtree_at(SrcTree, ~path_split_list(Subdir))
    ),
    ( project_dir(T0, top, tree(Tree0)) -> Tree = Tree0
    ; export_writer(W), Tree = ~git_write_tree(W, [])
    ).

% Subtree of tree T at the path with components Cs
subtree_at(T, []) := T.
subtree_at(T, [C|Cs]) := ~subtree_at(T1, Cs) :-
    export_reader(R),
    member(te(_, tree, T1, C), ~git_read_tree(R, T)),
    !.

% Result: tree(Id) or none (nothing public)
project_dir(T, Where, Result) :-
    proj_memo(T, Where, Result0), !,
    Result = Result0.
project_dir(T, Where, Result) :-
    export_reader(R),
    Es = ~git_read_tree(R, T),
    ( has_nodist_mark(Es), \+ (Where = top, ~srcsubdir = '') ->
        Result = none
    ; Ps0 = ~project_entries(Es, Where),
      ( Where = top -> Ps = ~append(Ps0, ~findall(E, license_entry(E))) ; Ps = Ps0 ),
      ( Ps = [] -> Result = none
      ; export_writer(W), Result = tree(~git_write_tree(W, Ps))
      )
    ),
    assertz_fact(proj_memo(T, Where, Result)).

has_nodist_mark(Es) :-
    member(te(_, blob, _, Name), Es),
    nodist_mark(~path_concat('d', Name), _),
    !.

project_entries([], _, []).
project_entries([E|Es], Where, Ps) :-
    E = te(Mode, Type, Id, Name),
    ( Type = commit -> Ps = Ps0 % (submodule)
    ; Type = tree ->
        ( project_dir(Id, sub, tree(Id2)) -> Ps = [te(Mode, tree, Id2, Name)|Ps0]
        ; Ps = Ps0
        )
    ; Where = top, top_removed(Name) -> Ps = Ps0
    ; Ps = [E|Ps0]
    ),
    project_entries(Es, Where, Ps0).

% Files left out at the top of the bundle
top_removed(Name) :- ~srcsubdir = '', nopub_path(Name), !.
top_removed(Name) :- replaced_path(Name).

% Other non-public files (from the top of the repository)
nopub_path('.arcconfig').
nopub_path('.gitmodules').

% Files (relative to the bundle) that are removed or replaced in the
% published tree
replaced_path(R) :- license_entry(te(_, _, _, R)), !.
replaced_path(R) :- ~srcbundle = 'ciao', !,
    ( R = 'COPYRIGHT' ; R = 'LGPL' ; R = 'GPL' ; R = 'COPYING' ; R = 'COPYING.LESSER' ).
replaced_path('ACTIVATE').

% Tree of commit D of the local repository
dst_commit_tree(D) := T :- dst_tree(D, T0), !, T = T0.
dst_commit_tree(D) := T :-
    T = ~git_rev_tree(~dstgit, D),
    assertz_fact(dst_tree(D, T)).

%! ## Replay

:- data exported/2. % exported(S, D): D is the published commit for source commit S

export_commits(TargetId, Walk) :-
    length(Walk, WalkN),
    OldHead = ~require_local_tip,
    init_export_map(OldHead),
    set_fact(export_n(0)),
    ( % (failure-driven loop)
      member(UId-Ps, Walk),
        retract_fact(export_n(N0)),
        N is N0 + 1,
        assertz_fact(export_n(N)),
        lformat(['\rExporting commit ', UId, ' (', N, '/', WalkN, ')']),
        set_fact(delay_nl),
        export_one(UId, Ps),
        fail
    ; true
    ),
    maybe_nl,
    % The target, when it does not change the bundle (not in the walk),
    % is exported with the heads of the walk as parents
    ( exported(TargetId, _) -> true
    ; export_one(TargetId, ~walk_heads(Walk, ~dst_id))
    ),
    NewHead = ~export_map(TargetId),
    finish_export(OldHead, NewHead).

% Commits of the walk that are not parents of other commits of the walk
% (DstId if the walk is empty)
walk_heads([], DstId) := [DstId] :- !.
walk_heads(Walk, _) := Hs :-
    Hs = ~findall(Id, (member(Id-_, Walk), \+ (member(_-Ps, Walk), member(Id, Ps)))).

% Published commits by their Src-commit
init_export_map(Head) :-
    retractall_fact(exported(_, _)),
    ( member(S-D, ~git_src_map(~dstgit, Head)),
        ( exported(S, _) -> true ; assertz_fact(exported(S, D)) ),
        fail
    ; true
    ).

% Published commit for source commit S (for commits outside the walk:
% the one of its nearest published ancestor on its first-parent line)
export_map(S) := D :- exported(S, D0), !, D = D0.
export_map(S) := D :-
    member(A, ~git_first_parent_line(~srcgit, S)),
    exported(A, D0),
    !,
    D = D0.
export_map(S) := _ :-
    maybe_nl,
    message(error, ['No published commit for an ancestor of ', S]),
    halt(1).

% Export source commit S, with parents Ps rewritten by the walk
export_one(S, Ps) :-
    Ds = ~reduce_parents(~dedup(~export_map_list(Ps))),
    export_reader(R),
    SC = ~git_read_commit(R, S),
    SC = commit(SrcTree, _, _, _),
    Tree = ~project_tree(SrcTree),
    ( Ds = [D], Tree == ~dst_commit_tree(D) ->
        assertz_fact(exported(S, D))
    ; C = ~export_commit(S, SC, Tree, Ds),
      assertz_fact(exported(S, C))
    ).

export_map_list([]) := [].
export_map_list([P|Ps]) := [~export_map(P)| ~export_map_list(Ps)].

dedup([]) := [].
dedup([X|Xs]) := [X| ~dedup(~drop_identical(Xs, X))].

drop_identical([], _, []).
drop_identical([Y|Ys], X, Zs) :-
    ( Y == X -> Zs = Zs0 ; Zs = [Y|Zs0] ),
    drop_identical(Ys, X, Zs0).

% Remove published parents that are ancestors of other ones
reduce_parents(Ds) := ~reduce_parents_(Ds, Ds).

reduce_parents_([], _, []).
reduce_parents_([D|Ds], All, Rs) :-
    ( member(D2, All), \+ D2 == D, git_is_ancestor(~dstgit, D, D2) -> Rs = Rs0
    ; Rs = [D|Rs0]
    ),
    reduce_parents_(Ds, All, Rs0).

% Pathspec for the files of the bundle (from the top of the repository)
bundle_pathspec := Ps :-
    Subdir = ~srcsubdir,
    ( Subdir = '' -> Ps = [':(top)', ':(top,exclude)bndls']
    ; Ps = [~atom_concat(':(top)', Subdir)]
    ).

export_commit(S, commit(_, _, Meta, Body), Tree, Parents) := C :-
    export_env(Env),
    Msg = ~msg_annot_src_id(S, Body),
    C = ~git_commit_tree(~dstgit, Env, Tree, Parents, Meta, Msg),
    assertz_fact(dst_tree(C, Tree)),
    ( did_commit -> true ; assertz_fact(did_commit) ).

% Move the local branch to the published commit of TargetId, with every
% new object copied into the local repository
finish_export(OldHead, NewHead) :-
    ( NewHead == OldHead ->
        lformat(['=> ', ~srcbundle, ': no new commits\n'])
    ; git_is_ancestor(~dstgit, OldHead, NewHead) ->
        export_env(Env),
        git_copy_objects(~dstgit, Env, NewHead, OldHead),
        git_update_ref(~dstgit, ~local_ref, NewHead, OldHead),
        N = ~git_rev_list_count_range(OldHead, NewHead),
        lformat(['=> ', ~srcbundle, ': ', N, ' new commits, local branch at ', NewHead, '\n'])
    ; message(error, ['The new local branch ', NewHead, ' does not descend from ', OldHead]),
      halt(1)
    ).

git_rev_list_count_range(A, B) := N :-
    length(~git_rev_list(~dstgit, ~atom_concat(~atom_concat(A, '..'), B)), N).

%! ## Export marks

% A line "B X T" in the file export_marks_file means that bundle B was
% exported up to source commit X, leaving its local branch at T.  With
% --all, export and status skip the bundles whose mark is still valid
% (the local branch is at T) when no commit of X..Target changes their
% files: a single git log of X..Target instead of a walk per bundle.
% The file is a cache, as the local repository: without it, every
% bundle is walked.

export_marks_file := ~path_concat(~dstgit, 'ciao-publish-synced').

% Marks as mark(B, X, T)
read_export_marks := Ms :-
    F = ~export_marks_file,
    ( file_exists(F) ->
        file_to_string(F, Str),
        Ms = ~findall(mark(B, X, T),
                      ( ssh_lines(Str, Ls),
                        member(L, Ls),
                        words(L, [B, X, T]) ))
    ; Ms = []
    ).

% Mark this bundle as exported up to X (at the current local branch)
record_export_mark(X) :-
    B = ~srcbundle,
    ( T = ~local_tip ->
        Ms0 = ~findall(M, (member(M, ~read_export_marks), \+ M = mark(B, _, _))),
        Ms = ~sort([mark(B, X, T)|Ms0]),
        string_to_file(~export_mark_lines(Ms), ~export_marks_file)
    ; true
    ).

% Atoms of the blank-separated words of line Cs
words(Cs, Ws) :-
    ( Cs = [] -> Ws = []
    ; Cs = [0' |Cs1] -> words(Cs1, Ws)
    ; word(Cs, W, Cs1), atom_codes(A, W), Ws = [A|Ws1], words(Cs1, Ws1)
    ).

word([], [], []).
word([C|Cs], W, Rest) :-
    ( C = 0'  -> W = [], Rest = [C|Cs]
    ; W = [C|W1], word(Cs, W1, Rest)
    ).

export_mark_lines([]) := [].
export_mark_lines([mark(B, X, T)|Ms]) := ~append(~atom_codes(~atom_concat([B, ' ', X, ' ', T, '\n'])), ~export_mark_lines(Ms)).

% Bundles to skip, as B-X (marked at X, nothing changed since)
unchanged_bundles(Opts, Target, Skip) :-
    reset_cfg,
    init_cfg(~root_bundle, Opts),
    Target = ~export_target(Opts),
    Ms = ~read_export_marks,
    Heads = ~git_ref_ids(~dstgit, 'refs/heads/'),
    Bs = ~findall(B, list_bundles(B)),
    Valid = ~findall(B-X, ( member(B, Bs),
                            member(mark(B, X, T), Ms),
                            atom_concat(B, '/master', Head),
                            member(Head-T, Heads) )),
    Xs = ~sort(~findall(X, member(_-X, Valid))),
    Skip = ~findall(B-X, ( member(X, Xs),
                           changed_bundles(X, Target, Bs, Changed),
                           member(B-X, Valid),
                           \+ member(B, Changed) )),
    reset_cfg.

% Bundles (among Bs) with files changed by X..Target; fails if Target
% does not descend from X
changed_bundles(X, Target, _, Changed) :- X == Target, !, Changed = [].
changed_bundles(X, Target, Bs, Changed) :-
    git_is_ancestor(~srcgit, X, Target),
    Changed = ~sort(~findall(B, ( member(P, ~git_changed_paths(~srcgit, X, Target)),
                                  path_bundle(P, Bs, B) ))).

% Bundle of path P (from the top of the source repository), if any
path_bundle(P, Bs, B) :-
    ( atom_concat('bndls/', R, P) ->
        path_split_list(R, [B|_]),
        member(B, Bs)
    ; B = ~root_bundle
    ).

% Bundles with nothing to pull or push for sync --all: unchanged since
% their export mark (see unchanged_bundles/3), and their local branch at
% the tip of staging seen last (nothing exported is left to push).  No
% network: a bundle that only staging changed since the last fetch is
% not pulled (the snapshot then pins the commit seen last, which
% staging has).
in_sync_bundles(Opts) := Same :-
    unchanged_bundles(Opts, _, Skip),
    Same = ~findall(B, ( member(B-_, Skip), at_staging_tip(B, Opts) )).

at_staging_tip(B, Opts) :-
    reset_cfg,
    init_cfg(B, Opts),
    ( L = ~local_tip, S = ~side_tip(staging), L == S -> Ok = yes ; Ok = no ),
    reset_cfg,
    Ok = yes.

skip_unchanged(Cmd, B, X, Target, Opts) :-
    lformat(['=> ', B, ': no unpublished commits (no changes since ', ~short_id(X), ')\n']),
    ( Cmd = export ->
        % (move the mark forward, so that the next range is short)
        reset_cfg,
        init_cfg(B, Opts),
        record_export_mark(Target),
        reset_cfg
    ; true
    ).

short_id(X) := S :-
    atom_codes(X, Cs),
    ( length(P, 10), append(P, _, Cs) -> atom_codes(S, P) ; S = X ).

cmd_skips_unchanged(export).
cmd_skips_unchanged(status).

%! ## Squash

% One commit with the projection of TargetId on top of the local branch
% (or the first commit of a new bundle)
export_squash(TargetId) :-
    lformat(['Squashing commit ', TargetId, '\n']),
    export_reader(R),
    commit(SrcTree, _, Meta, Body0) = ~git_read_commit(R, TargetId),
    Tree = ~project_tree(SrcTree),
    ( OldHead0 = ~local_tip -> OldHead = OldHead0
    ; OldHead = '' % (a new bundle: the first commit)
    ),
    ( opt(dryrun) ->
        keep_tree(Tree)
    ; \+ OldHead = '', Tree == ~git_rev_tree(~dstgit, OldHead) ->
        lformat(['=> ', ~srcbundle, ': no public changes\n'])
    ; export_env(Env),
      ( OldHead \== '', DstId = ~dst_id, \+ DstId = '' ->
          Body = Body0
      ; Body = "Initial commit\n"
      ),
      Msg = ~msg_annot_src_id(TargetId, Body),
      ( OldHead = '' -> Parents = [] ; Parents = [OldHead] ),
      C = ~git_commit_tree(~dstgit, Env, Tree, Parents, Meta, Msg),
      assertz_fact(did_commit),
      git_copy_objects(~dstgit, Env, C, OldHead),
      git_update_ref(~dstgit, ~local_ref, C, OldHead)
    ).

% Leave the files of Tree in drytreedir
keep_tree(Tree) :-
    cleanup_tmp_subdir(~drytreedir),
    mkdir_p(~drytreedir),
    export_env(Env),
    process_pipe([
        process_call(path(git), [~atom_concat('--git-dir=', ~dstgit), 'archive', Tree], [env(Env)]),
        process_call(path(tar), ['-xf', '-', '-C', ~drytreedir])
    ], []),
    lformat([
        '\n',
        'Running in DRY-RUN mode. No commit has been made.\n',
        'You can inspect the tree at:\n',
        '  ', ~drytreedir, '\n',
        '\n']).

%! ## SSH connection reuse

:- data ssh_checked/1.

% Note (once per host and run) when SSH does not reuse connections to
% the host of URL: then every fetch and push opens a new one, which
% dominates the time with --all.  `ssh -G` only reads the configuration
% (no connection).
check_ssh(URL) :-
    ( ssh_url_host(URL, Host), \+ ssh_checked(Host) ->
        assertz_fact(ssh_checked(Host)),
        ( custom_ssh_command -> true
        ; ssh_reuses_connections(Host) -> true
        ; lformat([
            % ___________________________________________________________________________
            'NOTE: SSH opens a new connection to ', Host, ' for every fetch and push\n',
            '(slow with --all).  To reuse connections, add to ~/.ssh/config:\n',
            '\n',
            '  Host ', Host, '\n',
            '    ControlMaster auto\n',
            '    ControlPath ~/.ssh/cm-%C\n',
            '    ControlPersist 10m\n',
            '\n'])
        )
    ; true
    ).

% Host of an SSH URL (user@host:path or ssh://[user@]host[:port]/path)
ssh_url_host(URL, Host) :-
    atom_codes(URL, Cs),
    ( append("ssh://", Rest, Cs) ->
        ( append(HostPart, "/"||_, Rest) -> true ; HostPart = Rest )
    ; append(HostPart, ":"||_, Cs),
      \+ member(0'/, HostPart)
    ),
    ( append(_, "@"||H1, HostPart) -> true ; H1 = HostPart ),
    ( append(H2, ":"||_, H1) -> true ; H2 = H1 ),
    \+ H2 = [],
    atom_codes(Host, H2).

% The user chose how git runs SSH
custom_ssh_command :- getenvstr('GIT_SSH_COMMAND', _), !.
custom_ssh_command :- getenvstr('GIT_SSH', _), !.
custom_ssh_command :- _ = ~git_config_get(~dstgit, 'core.sshCommand').

% ControlMaster and ControlPersist are on for Host
ssh_reuses_connections(Host) :-
    process_call(path(ssh), ['-G', Host], [stdout(string(Out)), stderr(null), status(0)]),
    ssh_option(Out, "controlmaster", M), \+ M = "no", \+ M = "false",
    ssh_option(Out, "controlpersist", P), \+ P = "no", \+ P = "false".

% Value of option Key in the output of `ssh -G` (one "key value" per line)
ssh_option(Out, Key, Val) :-
    ssh_lines(Out, Lines),
    member(Line, Lines),
    append(Key, " "||Val, Line),
    !.

ssh_lines(Cs, Lines) :-
    ( append(L, "\n"||Cs1, Cs) -> Lines = [L|Lines1], ssh_lines(Cs1, Lines1)
    ; Cs = [] -> Lines = []
    ; Lines = [Cs]
    ).

% ---------------------------------------------------------------------------
%! # Check unpushed commits

cmd_decl(check).
cmd_allow_all(check).
cmd_needs_check_repos(check).
cmd_run(check, _Opts) :- !,
    run_check,
    ( ~srcbundle = ~root_bundle -> check_unpushed_snapshots ; true ).

:- data check_errors/1.

% Check the commits not on staging yet (not on github, before staging
% exists; all, for a new bundle): the tree of each one must be the
% projection of its Src-commit (so that it reverts nothing and leaks no
% NODISTRIBUTE file), computed independently of export (git archive of
% the public files), and the Src-commit of each parent must be an
% ancestor of a parent of its Src-commit
run_check :-
    Local = ~require_local_tip,
    ( Base0 = ~side_tip(staging) -> Base = Base0
    ; Base0 = ~side_tip(github) -> Base = Base0
    ; Base = '' % (a new bundle: its whole history)
    ),
    % (commits already checked are not checked again: same id, same contents)
    ( \+ Base = '',
      Checked = ~git_rev_commit(~dstgit, ~checked_ref),
      git_is_ancestor(~dstgit, Base, Checked),
      git_is_ancestor(~dstgit, Checked, Local) ->
        Start = Checked
    ; Start = Base
    ),
    ( Start = '' -> Range = Local ; Range = ~atom_concat([Start, '..', Local]) ),
    Ids = ~git_rev_list(~dstgit, Range),
    length(Ids, N),
    lformat(['=> ', ~srcbundle, ': checking ', N, ' unpushed commits']),
    ( Start == Base -> true
    ; NC = ~count_range(Base, Start),
      lformat([' (', NC, ' more already checked)'])
    ),
    lformat(['\n']),
    set_fact(check_errors(0)),
    check_open(Start, Local),
    ( member(C, Ids),
        check_commit(C),
        fail
    ; true
    ),
    check_close,
    check_errors(E),
    ( E = 0 ->
        git_set_ref(~dstgit, ~checked_ref, Local),
        lformat(['   OK\n'])
    ; lformat(['   ', E, ' problems found\n']),
      halt(1)
    ).

% Last local commit that passed check
checked_ref := ~atom_concat(['refs/checked/', ~srcbundle, '/master']).

%! ## Readers and per-run data

:- data check_reader/2. % check_reader(src|dst, Reader)
:- data check_licenses/1.
:- data check_attrs/1. % maybe: some commit may use export attributes
:- data check_mark_memo/2. % check_mark_memo(TreeId, yes|no)

% Open the readers (source and local repository), hash the license
% files, and decide whether export attributes may matter in Start..Local
check_open(Start, Local) :-
    git_reader_open(~srcgit, [], SrcR),
    assertz_fact(check_reader(src, SrcR)),
    git_reader_open(~dstgit, [], DstR),
    assertz_fact(check_reader(dst, DstR)),
    set_fact(check_licenses(~check_license_entries)),
    retractall_fact(check_mark_memo(_, _)),
    ( range_without_attributes(Start, Local) -> set_fact(check_attrs(no))
    ; set_fact(check_attrs(maybe))
    ).

check_close :-
    % (in reverse order: the second reader holds a copy of the first one's pipes)
    ( retract_fact(check_reader(dst, DstR)) -> git_reader_close(DstR) ; true ),
    ( retract_fact(check_reader(src, SrcR)) -> git_reader_close(SrcR) ; true ).

% No commit of the source range of Start..Local has a .gitattributes in
% the bundle using export-ignore/export-subst: none at the end of the
% range, and no change to a .gitattributes in the range
range_without_attributes(Start, Local) :-
    \+ Start = '',
    check_reader(dst, DstR),
    commit(_, _, _, M1) = ~git_read_commit(DstR, Start),
    commit(_, _, _, M2) = ~git_read_commit(DstR, Local),
    Src1 = ~msg_src_id(M1),
    Src2 = ~msg_src_id(M2),
    \+ uses_export_attributes(Src2),
    \+ git_changes_in(~srcgit, ~atom_concat([Src1, '..', Src2]), ~attributes_pathspec).

% Src-commit annotation in the message bytes Msg
msg_src_id(Msg) := Id :-
    append(_, "\n"||"Src-commit: "||Rest, Msg),
    !,
    ( append(Cs, "\n"||_, Rest) -> true ; Cs = Rest ),
    atom_codes(Id, Cs).

check_commit(C) :-
    check_reader(src, SrcR),
    check_reader(dst, DstR),
    ( commit(CTree, DstPs, _, Msg) = ~git_read_commit(DstR, C),
      Src = ~msg_src_id(Msg) ->
        ( commit(SrcTree, SrcPs, _, _) = ~git_read_commit(SrcR, Src) ->
            check_parents(C, Src, SrcPs, DstPs),
            check_projection(C, Src, SrcTree, CTree)
        ; check_error(C, ['Src-commit ', Src, ' is not in the source repository'])
        )
    ; check_error(C, ['has no Src-commit'])
    ).

check_parents(C, Src, SrcPs, DstPs) :-
    check_reader(dst, DstR),
    length(SrcPs, NS),
    length(DstPs, ND),
    ( ND > NS -> check_error(C, ['has more parents than its Src-commit ', Src])
    ; true
    ),
    ( member(DP, DstPs),
        ( commit(_, _, _, PMsg) = ~git_read_commit(DstR, DP),
          PSrc = ~msg_src_id(PMsg) ->
            ( member(SP, SrcPs), git_is_ancestor(~srcgit, PSrc, SP) -> true
            ; check_error(C, ['parent ', DP, ' (Src-commit ', PSrc, ') is not an ancestor of a parent of ', Src])
            )
        ; check_error(C, ['parent ', DP, ' has no Src-commit'])
        ),
        fail
    ; true
    ).

check_projection(C, Src, SrcTree, CTree) :-
    ( check_attrs(maybe), uses_export_attributes(Src) ->
        % (git archive applies them, export does not: extract the files)
        prepare_tree(Src, ~git_public_files(~srcgit, ~srcsubdir, Src)),
        with_cwd(~treedir, treedir_tree(C, Tree))
    ; Tree = ~check_tree(Src, SrcTree)
    ),
    ( Tree == CTree -> true
    ; % (Tree may have objects of the source only; never fetch them)
      Env = ['GIT_ALTERNATE_OBJECT_DIRECTORIES'= ~git_objects_dir(~srcgit), 'GIT_NO_LAZY_FETCH'='1'],
      Ds = ~git_diff_names(~dstgit, Env, CTree, Tree),
      length(Ds, N),
      ( Ds = [D|_] -> true ; D = '?' ),
      check_error(C, ['tree is not the projection of ', Src, ' (', N, ' path(s) differ, e.g., ', D, ')'])
    ).

% Tree with the public files of Src (git_public_entries/4) and the
% patches of patch_tree/0, from blob ids (no file contents).  These
% rules are check's own: export implements them separately
% (project_dir/3, top_removed/1), so that each one checks the other.
check_tree(Src, SrcTree) := Tree :-
    Subdir = ~srcsubdir,
    ( Subdir = '' ->
        Prefix = '',
        Paths = ~check_top_paths(SrcTree)
    ; Prefix = ~atom_concat(Subdir, '/'),
      Paths = [Subdir]
    ),
    Es0 = ~git_public_entries_under(~srcgit, Paths, Src),
    patch_removed_files(Removed),
    check_licenses(Licenses),
    Es = ~append(~patch_entries(Es0, Prefix, Removed, Licenses), Licenses),
    Env = ['GIT_ALTERNATE_OBJECT_DIRECTORIES'= ~git_objects_dir(~srcgit)],
    Tree = ~git_write_tree_entries(~dstgit, Env, ~path_concat(~tmpdir, 'check-index'), Es).

% Paths relative to the bundle, without submodules (as git archive),
% and without the files that the patches remove or replace
patch_entries([], _, _, _, []).
patch_entries([e(M, T, I, P)|Es], Prefix, Removed, Licenses, Ps) :-
    atom_concat(Prefix, R, P),
    ( ( T = commit ; member(R, Removed) ; member(e(_, _, _, R), Licenses) ) -> Ps = Ps0
    ; Ps = [e(M, T, I, R)|Ps0]
    ),
    patch_entries(Es, Prefix, Removed, Licenses, Ps0).

check_license_entries := Es :-
    patch_license_files(Ls),
    Es = ~license_entries_(Ls).

license_entries_([]) := [].
license_entries_([Name-File|Ls]) := [e('100644', blob, ~git_hash_object_w(~dstgit, File), Name)| ~license_entries_(Ls)].

% Names at the top of the repository to list (as listed_paths/3 in
% git_extra): all but directories with a NODISTRIBUTE file at their top
% (such as bndls/), looked up with the reader and remembered by tree id
check_top_paths(SrcTree) := Ps :-
    check_reader(src, R),
    Es = ~git_read_tree(R, SrcTree),
    Ps = ~check_top_paths_(Es).

check_top_paths_([], []).
check_top_paths_([te(_, Type, Id, Name)|Es], Ps) :-
    ( Type = tree, check_has_mark(Id) -> Ps = Ps0 ; Ps = [Name|Ps0] ),
    check_top_paths_(Es, Ps0).

check_has_mark(Id) :-
    ( check_mark_memo(Id, M) -> true
    ; check_reader(src, R),
      ( member(te(_, _, _, Name), ~git_read_tree(R, Id)),
        nodist_mark(~path_concat('d', Name), _) -> M = yes
      ; M = no
      ),
      assertz_fact(check_mark_memo(Id, M))
    ),
    M = yes.

% Some .gitattributes of the bundle at Src uses export-ignore or
% export-subst (git archive applies them)
uses_export_attributes(Src) :-
    git_tree_grep(~srcgit, Src, 'export-(ignore|subst)', ~attributes_pathspec).

attributes_pathspec := Ps :-
    Subdir = ~srcsubdir,
    ( Subdir = '' -> Ps = [':(top,glob)**/.gitattributes', ':(top,exclude)bndls']
    ; Ps = [~atom_concat([':(top,glob)', Subdir, '/**/.gitattributes'])]
    ).

% Tree that the published tree would have for treedir on top of C
treedir_tree(C, Tree) :-
    Tree = ~git_tree_of_cwd(~dstgit, C, ~path_concat(~tmpdir, 'check-index')).

check_error(C, Msg) :-
    lformat(['   ', C, ' '|Msg]),
    lformat(['\n']),
    retract_fact(check_errors(E0)),
    E is E0 + 1,
    assertz_fact(check_errors(E)).

% Files of the bundle at Id in treedir (git archive), as published
prepare_tree(Id, Fs) :-
    cleanup_tmp_subdir(~treedir),
    mkdir_p(~treedir),
    with_cwd(~treedir, git_checkout_tree(~srcgit, Id, Fs, ~srcsubdir)),
    patch_tree.

% ---------------------------------------------------------------------------
%! # Remote projects

% Each bundle B is published to two remote projects: staging (private,
% e.g. ciao-lang/staging/B on GitLab) and github (public,
% ciao-lang/B).  The local repository keeps, for each bundle, the
% branch refs/heads/B/master with exported commits and the tips last
% fetched from both remotes, refs/remotes/staging/B/master and
% refs/remotes/github/B/master.  Remotes are fetched lazily: the first
% time only their last commit and its trees (no file contents), then
% only what is new; file contents are fetched on demand when pushing.

%! ## Init

cmd_decl(init).
cmd_allow_all(init).
cmd_needs_check_repos(init).
cmd_run(init, _Opts) :- !, run_init(staging).

cmd_decl(public_init).
cmd_allow_all(public_init).
cmd_needs_check_repos(public_init).
cmd_run(public_init, _Opts) :- !, run_init(github).

% Create the project of this bundle in Side if it is a local path, or
% say how to create it
run_init(Side) :-
    URL = ~remote_url(Side),
    ( git_ping_remote(URL) ->
        lformat(['=> ', ~srcbundle, ': ', Side, ' project exists: ', URL, '\n'])
    ; local_url(URL) ->
        mkdir_p(~path_dirname(URL)),
        process_call(path(git), ['init', '--bare', '-q', URL], []),
        lformat(['=> ', ~srcbundle, ': created ', URL, '\n'])
    ; Side = staging ->
        lformat([
            % ___________________________________________________________________________
            'NOTE: create the private project ', URL, '\n',
            '(or let \'ciao publish push\' create it, if the server allows it)\n'])
    ; lformat([
            'NOTE: create the empty public repository ', URL, '\n'])
    ).

% URL is a path in this file system
local_url(URL) :- atom_codes(URL, Cs), \+ member(0':, Cs).

%! ## Pull

cmd_decl(pull).
cmd_allow_all(pull).
cmd_needs_check_repos(pull).
cmd_run(pull, _Opts) :- !, run_pull.

% Fetch the tips of staging and github and move the local branch to the
% tip of staging (of github, before staging has one) unless it has
% commits not pushed yet
run_pull :-
    pull_side(github),
    pull_side(staging),
    ( Base = ~side_tip(staging) -> run_pull_(Base)
    ; Base = ~side_tip(github) -> run_pull_(Base)
    ; lformat(['=> ', ~srcbundle, ': not on staging or github (a new bundle: \'ciao publish export --squash\')\n'])
    ).

% Fetch the tip of Side; note when Side had a tip and cannot be reached
% now (fetch_side/1 forgets the tip of a reachable Side without master)
pull_side(Side) :-
    ( fetch_side(Side) -> true
    ; T = ~side_tip(Side) ->
        lformat(['=> ', ~srcbundle, ': could not reach ', Side, ' (', ~remote_url(Side), '); using the tip seen last, ', T, '\n'])
    ; true
    ).

run_pull_(Base) :-
    ( Local = ~local_tip ->
        ( Local == Base -> true
        ; git_is_ancestor(~dstgit, Local, Base) ->
            git_update_ref(~dstgit, ~local_ref, Base, Local)
        ; git_is_ancestor(~dstgit, Base, Local) ->
            true % (commits not pushed yet)
        ; lformat(['=> ', ~srcbundle, ': the local branch (', Local, ') and ', Base, ' have diverged\n']),
          halt(1)
        )
    ; git_update_ref(~dstgit, ~local_ref, Base, '')
    ),
    show_positions.

% (fetches use --no-tags: the local repository holds every bundle, and
% their tag names collide, e.g., v1.16)

% Fetch the tip of Side (see above); fails if it has none
fetch_side(Side) :-
    Remote = ~remote_name(Side),
    ( _ = ~side_tip(Side) ->
        Args = ['fetch', '-q', '--no-tags', Remote]
    ; Args = ['fetch', '-q', '--no-tags', '--depth=1', '--filter=blob:none', Remote]
    ),
    ( git_fetch_status(Side, Args) -> true
    ; % (reachable but without master, e.g., a project deleted and
      % created again: forget the tip seen before)
      _ = ~side_tip(Side),
      git_ping_remote(~remote_url(Side)),
      git_delete_ref(~dstgit, ~tracking_ref(Side)),
      fail
    ).

% Fetch the whole history of Side (commits and trees)
fetch_side_history(Side) :-
    git_fetch_status(Side, ['fetch', '-q', '--no-tags', '--filter=blob:none', '--depth=2147483647', ~remote_name(Side)]).

% Fetch the whole history of Side with file contents, and its tags as
% they are under side_tags_prefix(Side) (to push both to a new
% repository)
fetch_side_full(Side) :-
    git_fetch_status(Side, ['fetch', '-q', '--no-tags', '--prune', '--refetch', '--depth=2147483647', ~remote_url(Side),
                            ~atom_concat('+refs/heads/master:', ~tracking_ref(Side)),
                            ~atom_concat(['+refs/tags/*:', ~side_tags_prefix(Side), '*'])]).

git_fetch_status(Side, Args) :-
    check_ssh(~remote_url(Side)),
    git_call_status(~dstgit, Args, St, Err),
    ( St = 0 -> true
    ; ( opt(verbose) ->
          atom_codes(ErrA, Err),
          lformat(['   (', Side, ': ', ErrA, ')\n'])
      ; true
      ),
      fail
    ).

show_positions :-
    lformat(['=> ', ~srcbundle, ':\n']),
    ( L = ~local_tip ->
        ( S = ~side_tip(staging), \+ L == S, git_is_ancestor(~dstgit, S, L) ->
            N = ~count_range(S, L),
            Note = ~atom_concat([' (', ~num_atom(N), ' commits not on staging)'])
        ; Note = ''
        ),
        lformat(['   local    ', L, Note, '\n'])
    ; lformat(['   local    (none)\n'])
    ),
    show_tip('staging', staging),
    show_tip('github ', github).

show_tip(Name, Side) :-
    ( T = ~side_tip(Side) -> lformat(['   ', Name, '  ', T, '\n'])
    ; lformat(['   ', Name, '  (none)\n'])
    ).

count_range(A, B) := N :-
    length(~git_rev_list(~dstgit, ~atom_concat([A, '..', B])), N).

num_atom(N) := A :- number_codes(N, Cs), atom_codes(A, Cs).

%! ## Push

cmd_decl(push).
cmd_allow_all(push).
cmd_needs_check_repos(push).
cmd_run(push, _Opts) :- !, run_push.

% Check the local commits and push them to staging (fast-forward only)
run_push :-
    Local = ~require_local_tip,
    ( S0 = ~side_tip(staging), S0 == Local ->
        % (nothing new since the last fetch: no need to contact staging;
        % if staging moved since, there is nothing to push anyway)
        lformat(['=> ', ~srcbundle, ': nothing to push\n'])
    ; run_push_(Local)
    ),
    push_tags.

run_push_(Local) :-
    ( fetch_side(staging) -> Populate = no
    ; \+ _ = ~side_tip(github) ->
        % (a bundle not on github: the local branch has its whole history)
        lformat(['=> ', ~srcbundle, ': staging and github have no master, pushing the local history\n']),
        Populate = no
    ; % (a new repository needs the whole history, not a shallow one;
      % it starts as a copy of github, tags included)
      lformat(['=> ', ~srcbundle, ': staging has no master, pushing the whole history and the tags of github\n']),
      ( fetch_side_full(github) -> true
      ; lformat(['=> ', ~srcbundle, ': could not fetch the history from github\n']),
        halt(1)
      ),
      Populate = yes
    ),
    ( S = ~side_tip(staging), S == Local ->
        lformat(['=> ', ~srcbundle, ': nothing to push\n'])
    ; run_check,
      push_side(staging, Local),
      ( Populate = yes -> push_side_tags(github, staging) ; true ),
      ( fetch_side(staging) -> true ; true ),
      show_positions
    ).

% Push to Dst the tags of Side fetched by fetch_side_full/1 (Dst must
% not have them: tags are not moved)
push_side_tags(Side, Dst) :-
    Prefix = ~side_tags_prefix(Side),
    Tags = ~git_ref_names(~dstgit, Prefix),
    ( Tags = [] -> true
    ; push_ref(Dst, ~atom_concat([Prefix, '*:refs/tags/*'])),
      lformat(['=> ', ~srcbundle, ': tags of ', Side, ' -> ', Dst, ': ']), show_atoms(Tags), lformat(['\n'])
    ).

push_side(Side, Id) :-
    check_ssh(~remote_url(Side)),
    git_call_status(~dstgit, ['push', '-q', ~remote_name(Side),
                              ~atom_concat(Id, ':refs/heads/master')], St, Err),
    ( St = 0 -> true
    ; atom_codes(ErrA, Err),
      lformat(['=> ', ~srcbundle, ': push to ', Side, ' failed:\n', ErrA]),
      halt(1)
    ).

%! ## Public status and push

cmd_decl(public_status).
cmd_allow_all(public_status).
cmd_needs_check_repos(public_status).
cmd_run(public_status, _Opts) :- !, public_compare(_), show_tag_differences.

cmd_decl(public_push).
cmd_allow_all(public_push).
cmd_needs_check_repos(public_push).
cmd_run(public_push, _Opts) :- !,
    retractall_fact(pending_public_push(_, _)),
    public_compare(Pending),
    ( Pending = yes ->
        confirm(~srcbundle),
        public_push_pending
    ; true
    ).

cmd_needs_check_repos(public_push_plan).
cmd_run(public_push_plan, _Opts) :- !, public_compare(_).

cmd_needs_check_repos(public_push_do).
cmd_run(public_push_do, _Opts) :- !, public_push_pending.

:- data pending_public_push/2. % pending_public_push(Bundle, StagingTip)

% Compare staging and github; Pending=yes (and a pending_public_push/2
% fact) if github can move forward to the tip of staging
public_compare(Pending) :-
    Bundle = ~srcbundle,
    ( S0 = ~remote_master(staging), S0 = ~remote_master(github) ->
        % (equal: no need to fetch their histories)
        lformat(['=> ', Bundle, ': github = staging (', S0, ')\n']),
        Pending = no
    ; public_compare__(Bundle, Pending)
    ).

public_compare__(Bundle, Pending) :-
    ( fetch_side_history(staging), S = ~side_tip(staging) -> true
    ; lformat(['=> ', Bundle, ': staging has nothing\n']),
      Pending = no
    ),
    ( var(Pending) ->
        ( fetch_side_history(github), G = ~side_tip(github) -> true
        ; G = none
        ),
        public_compare_(Bundle, S, G, Pending)
    ; true
    ).

public_compare_(Bundle, S, none, Pending) :- !,
    ( git_ping_remote(~remote_url(github)) ->
        N = ~length_of(~git_rev_list(~dstgit, S)),
        lformat(['=> ', Bundle, ': github is empty; staging ', S, ' (', N, ' commits)\n']),
        assertz_fact(pending_public_push(Bundle, S)),
        Pending = yes
    ; lformat(['=> ', Bundle, ': no github repository (see \'ciao publish public init\')\n']),
      Pending = no
    ).
public_compare_(Bundle, S, G, Pending) :-
    ( S == G ->
        lformat(['=> ', Bundle, ': github = staging (', S, ')\n']),
        Pending = no
    ; git_is_ancestor(~dstgit, G, S) ->
        Ids = ~git_rev_list(~dstgit, ~atom_concat([G, '..', S])),
        length(Ids, N),
        Ids = [First|_],
        lformat([
            '=> ', Bundle, ': github ', G, ' .. staging ', S, ': ', N, ' commits\n',
            '     first: ', ~git_commit_oneline(~dstgit, First), '\n',
            '     last:  ', ~git_commit_oneline(~dstgit, S), '\n']),
        assertz_fact(pending_public_push(Bundle, S)),
        Pending = yes
    ; lformat(['=> ', Bundle, ': github ', G, ' has commits that staging ', S, ' does not have\n']),
      Pending = no
    ).

length_of(Xs) := N :- length(Xs, N).

% The commit of master in the repository of Side (git ls-remote, which
% fetches nothing); fails if it has none or cannot be reached
remote_master(Side) := C :-
    check_ssh(~remote_url(Side)),
    process_call(path(git), ['ls-remote', ~remote_url(Side), 'refs/heads/master'],
                 [stdout(line(L)), stderr(null), status(0)]),
    append(H, [0'\t|_], L), !,
    atom_codes(C, H).

public_push_pending :-
    ( pending_public_push(~srcbundle, S) ->
        push_side(github, S),
        ( fetch_side(github) -> true ; true ),
        lformat(['=> ', ~srcbundle, ': github master is now ', S, '\n'])
    ; true
    ).

% Ask the user to type Word; halt if it does not match
confirm(Word) :-
    lformat(['PUBLIC: type \'', Word, '\' to push to github: ']),
    flush_output,
    get_line(Line),
    ( Line \== end_of_file, atom_codes(Word, Line) -> true
    ; lformat(['Not confirmed; nothing pushed to github.\n']),
      halt(1)
    ).

%! ## Release tags

% Release tags are made in the source repository (annotated tags named
% vX.Y.Z or vX.Y.Z-rc.N).  `push` projects them to staging (same name,
% tagger and message, on the published commit of the tagged commit);
% `public tag` copies a tag from staging to github, which starts the
% release CI there.  Published tags are never moved.

% Bundles whose release tags are projected (the system release)
tag_bundle(ciao).

% T is a release tag name: vX.Y.Z or vX.Y.Z-rc.N
release_tag(T) :-
    atom_codes(T, "v"||Cs),
    ( append(V, "-rc."||N, Cs) -> number_part(N) ; V = Cs ),
    append(A, "."||R1, V),
    append(B, "."||C, R1),
    !,
    number_part(A), number_part(B), number_part(C).

number_part("0") :- !.
number_part([D|Ds]) :- D >= 0'1, D =< 0'9, digit_codes(Ds).

digit_codes([]).
digit_codes([D|Ds]) :- D >= 0'0, D =< 0'9, digit_codes(Ds).

% Project to staging the release tags of the source that staging does
% not have yet (each onto the snapshot of its commit, once all bundles
% are exported up to it and their commits are on staging)
push_tags :-
    ( tag_bundle(~srcbundle) -> push_tags_ ; true ),
    ( ~srcbundle = ~root_bundle -> push_snapshot_tags ; true ).

push_tags_ :-
    SrcTags = ~git_source_tags(~srcgit, 'v'),
    Cands = ~findall(tag(T, Obj, C),
                     ( member(tag(T, Obj, C), SrcTags),
                       release_tag(T) )),
    ( Cands = [] -> true
    ; ( StagingTags = ~git_remote_tags(~dstgit, ~remote_name(staging)) -> true
      ; StagingTags = []
      ),
      git_reader_open(~srcgit, [], R),
      ( member(Tag, Cands),
          push_tag(R, Tag, StagingTags),
          fail
      ; true
      ),
      git_reader_close(R)
    ).

push_tag(_, tag(T, '', _), _) :- !,
    lformat(['=> ', ~srcbundle, ': tag ', T, ' is not annotated (use git tag -a); not published\n']).
push_tag(_, tag(T, _, _), StagingTags) :-
    member(T-_, StagingTags), !. % (already on staging)
push_tag(R, tag(T, Obj, C), _) :-
    % (a release is the snapshot of the tagged source commit)
    snapshot_state(C, Tips, Lagging),
    ( Lagging = [] ->
        S = ~snapshot_of(Tips),
        check_snapshots([snap(T, S, C)]),
        Missing = ~findall(B, (member(B-D, Tips), \+ on_staging(B, D))),
        ( Missing = [] ->
            tagobj(_, _, Tagger, Msg) = ~git_read_tag(R, Obj),
            Id = ~git_mktag(~dstgit, S, T, Tagger, Msg),
            Ref = ~atom_concat(['refs/projected-tags/', ~srcbundle, '/', T]),
            git_set_ref(~dstgit, Ref, Id),
            push_ref(staging, ~atom_concat([Ref, ':refs/tags/', T])),
            lformat(['=> ', ~srcbundle, ': tag ', T, ' -> staging (snapshot ', S, ')\n'])
        ; lformat(['=> ', ~srcbundle, ': tag ', T, ' not pushed yet: these bundles are not on staging (as last fetched): ']),
          show_atoms(Missing),
          lformat(['\n   (push them, or \'push --all\', which pushes ', ~root_bundle, ' last)\n'])
        )
    ; lformat(['=> ', ~srcbundle, ': tag ', T, ' not published yet: not exported up to ', C, ': ']),
      show_atoms(Lagging),
      lformat(['\n'])
    ).

cmd_decl(public_tag).
cmd_needs_check_repos(public_tag).
cmd_run(public_tag, Opts) :- !, run_public_tag(~tag_arg(Opts, 'public tag')).

cmd_decl(public_deltag).
cmd_needs_check_repos(public_deltag).
cmd_run(public_deltag, Opts) :- !, run_deltag(github, ~tag_arg(Opts, 'public deltag')).

cmd_decl(deltag).
cmd_needs_check_repos(deltag).
cmd_run(deltag, Opts) :- !, run_deltag(staging, ~tag_arg(Opts, 'deltag')).

tag_arg(Opts, Cmd) := T :-
    ( member(restargs([T0]), Opts) -> T = T0
    ; lformat(['Usage: ciao publish ', Cmd, ' [Bundle] -- TAG\n']),
      halt(1)
    ).

% Copy tag T from staging to github (it must name a commit already on
% github's master, and not exist on github)
run_public_tag(T) :-
    Bundle = ~srcbundle,
    ( release_tag(T) -> true
    ; snapshot_tag(T), Bundle = ~root_bundle -> true
    ; lformat(['=> ', Bundle, ': ', T, ' is not a release tag name (vX.Y.Z or vX.Y.Z-rc.N), or a snapshot (', ~root_bundle, ' only)\n']),
      halt(1)
    ),
    StRef = ~atom_concat(['refs/staging-tags/', Bundle, '/', T]),
    ( git_fetch_status(staging, ['fetch', '-q', '--no-tags', ~remote_name(staging),
                                 ~atom_concat(['+refs/tags/', T, ':', StRef])]) -> true
    ; lformat(['=> ', Bundle, ': staging has no tag ', T, ' (projected tags reach staging with \'ciao publish push\')\n']),
      halt(1)
    ),
    TagId = ~git_rev_id(~dstgit, StRef),
    C = ~git_rev_commit(~dstgit, StRef),
    ( fetch_side_history(github), G = ~side_tip(github) -> true
    ; lformat(['=> ', Bundle, ': github has no master\n']), halt(1)
    ),
    ( GithubTags = ~git_remote_tags(~dstgit, ~remote_name(github)) -> true
    ; lformat(['=> ', Bundle, ': could not read the tags of github\n']), halt(1)
    ),
    ( member(T-GId, GithubTags) ->
        ( GId == TagId -> lformat(['=> ', Bundle, ': github already has tag ', T, '\n'])
        ; lformat(['=> ', Bundle, ': github has a different tag ', T, ' (', GId, '); tags are not moved\n']),
          halt(1)
        )
    ; is_snapshot(C) ->
        snapshot_on_github(T, C, G),
        lformat(['=> ', Bundle, ': PUBLIC tag ', T, ' on github\n',
                 '     ', C, ' (snapshot of ', ~git_commit_oneline(~dstgit, ~snapshot_parent(C)), ')\n']),
        confirm(T),
        push_ref(github, ~atom_concat([StRef, ':refs/tags/', T])),
        lformat(['=> ', Bundle, ': tag ', T, ' is on github\n'])
    ; \+ git_is_ancestor(~dstgit, C, G) ->
        lformat(['=> ', Bundle, ': tag ', T, ' names ', C, ', which is not on github master yet (\'ciao publish public push\' first)\n']),
        halt(1)
    ; lformat(['=> ', Bundle, ': PUBLIC tag ', T, ' on github\n',
               '     ', ~git_commit_oneline(~dstgit, C), '\n',
               '   This starts the release CI on github.\n']),
      confirm(T),
      push_ref(github, ~atom_concat([StRef, ':refs/tags/', T])),
      lformat(['=> ', Bundle, ': tag ', T, ' is on github\n'])
    ).

% Delete tag T on Side (only for a tag published by mistake moments ago)
run_deltag(Side, T) :-
    Bundle = ~srcbundle,
    ( Tags = ~git_remote_tags(~dstgit, ~remote_name(Side)) -> true
    ; lformat(['=> ', Bundle, ': could not read the tags of ', Side, '\n']), halt(1)
    ),
    ( member(T-_, Tags) -> true
    ; lformat(['=> ', Bundle, ': ', Side, ' has no tag ', T, '\n']), halt(1)
    ),
    ( Side = github -> Where = 'PUBLIC: delete' ; Where = 'delete' ),
    lformat(['=> ', Bundle, ': ', Where, ' tag ', T, ' on ', Side, '\n']),
    ( Side = staging ->
        lformat(['   (if ', T, ' is still in the source repository, the next push puts it back)\n'])
    ; true
    ),
    confirm(T),
    push_ref(Side, ~atom_concat(':refs/tags/', T)).

% Release tags that differ between staging and github
show_tag_differences :-
    ( SPs = ~git_remote_tags(~dstgit, ~remote_name(staging)) -> true ; SPs = [] ),
    ( GPs = ~git_remote_tags(~dstgit, ~remote_name(github)) -> true ; GPs = [] ),
    OnlyS = ~findall(T, (member(T-_, SPs), published_tag(T), \+ member(T-_, GPs))),
    Diff = ~findall(T, (member(T-I1, SPs), published_tag(T), member(T-I2, GPs), \+ I1 == I2)),
    ( OnlyS = [] -> true
    ; lformat(['     tags only on staging: ']), show_atoms(OnlyS), lformat(['\n'])
    ),
    ( Diff = [] -> true
    ; lformat(['     tags that differ between staging and github: ']), show_atoms(Diff), lformat(['\n'])
    ).

show_atoms([]).
show_atoms([A]) :- !, lformat([A]).
show_atoms([A|As]) :- lformat([A, ' ']), show_atoms(As).

%! ## Snapshots

% A snapshot is a commit of the root bundle off its master branch: its
% parent is the published commit of the root bundle for a source commit
% T, and its tree is the parent's plus ciao.lock, which pins every
% other publishable bundle at its published commit for T (see
% bundle_lock).  Fetching from a checkout of the snapshot fetches those
% commits.  Snapshot commits depend only on their contents (fixed
% author, committer and message; the newest committer date among the
% commits involved), so the same public state always gives the same
% commit.  They are reachable only through annotated tags
% snapshot/NAME (made in the local repository, pushed to staging by
% push, copied to github by 'public tag'), with "Src-commit: T" in
% the message, for check.

snapshot_prefix := 'snapshot/'.
snapshot_ident := 'Ciao snapshot'.
snapshot_msg := "Snapshot of the Ciao bundles (see ciao.lock)\n".

snapshot_tag(T) :- atom_concat(~snapshot_prefix, _, T).

% Tags that the root bundle publishes
published_tag(T) :- release_tag(T).
published_tag(T) :- snapshot_tag(T).

% Local ref of snapshot tag Name (snapshot/...)
snapshot_ref(Name) := ~atom_concat(['refs/projected-tags/', ~root_bundle, '/', Name]).

% Local snapshot tags, as Name-Commit
local_snapshots := ~local_snapshots_(~git_ref_names(~dstgit, ~snapshot_ref(~snapshot_prefix))).

local_snapshots_([]) := [].
local_snapshots_([N|Ns]) := [Name-C| ~local_snapshots_(Ns)] :-
    Name = ~atom_concat(~snapshot_prefix, N),
    C = ~git_rev_commit(~dstgit, ~snapshot_ref(Name)).

cmd_decl(snapshot).
cmd_needs_check_repos(snapshot).
cmd_run(snapshot, Opts) :- !,
    member(snapname(Name), Opts),
    run_snapshot(Name, Opts).

run_snapshot(Name0, Opts) :-
    T = ~export_target(Opts),
    check_target_published(T),
    snapshot_state(T, Tips, Lagging),
    ( Lagging = [] -> true
    ; lformat(['=> not exported up to ', T, ': ']), show_atoms(Lagging), lformat(['\n',
               '   (\'ciao publish pull --all\' and \'ciao publish export --all\' first;\n',
               '   a new bundle needs \'export --squash\')\n']),
      halt(1)
    ),
    S = ~snapshot_of(Tips),
    length(Tips, NB0), NB is NB0 - 1,
    Root = ~root_bundle,
    member(Root-P, Tips),
    Ss = ~local_snapshots,
    Same = ~findall(N, member(N-S, Ss)),
    ( Name0 = '' ->
        ( Same = [N|_] ->
            lformat(['=> unchanged: ', N, ' (', S, ')\n']), Name = ''
        ; Name = ~default_snapshot_name(Ss)
        )
    ; member(Name0-C0, Ss) ->
        ( C0 == S -> lformat(['=> ', Name0, ' already names this snapshot (', S, ')\n'])
        ; lformat(['=> ', Name0, ' already names another snapshot (', C0, '); tags are not moved\n']),
          halt(1)
        ),
        Name = ''
    ; Name = Name0,
      ( Same = [N|_] -> lformat(['=> unchanged since ', N, ': another name for it\n']) ; true )
    ),
    ( Name = '' -> true
    ; Msg = ~atom_codes(~atom_concat(['Snapshot ', Name, '\n\nSrc-commit: ', T, '\n'])),
      TagId = ~git_mktag(~dstgit, S, Name, ~git_committer_ident(~srcgit), Msg),
      git_set_ref(~dstgit, ~snapshot_ref(Name), TagId),
      lformat(['=> ', Name, ': ', S, '\n',
               '   ', ~root_bundle, ' at ', ~git_commit_oneline(~dstgit, P), '\n',
               '   and ', NB, ' bundles (ciao.lock), for source commit ', T, '\n',
               '\n',
               'Use \'ciao publish push\' (', ~root_bundle, ') to send it to staging.\n'])
    ).

% snapshot/YYYY-MM-DD (UTC), or snapshot/YYYY-MM-DD-HHMMSS if taken
default_snapshot_name(Ss) := Name :-
    Day = ~utc_date('+%Y-%m-%d'),
    Name0 = ~atom_concat(~snapshot_prefix, Day),
    ( member(Name0-_, Ss) ->
        Name = ~atom_concat([Name0, '-', ~utc_date('+%H%M%S')])
    ; Name = Name0
    ).

utc_date(Fmt) := A :-
    process_call(path(date), ['-u', Fmt], [stdout(line(Cs))]),
    atom_codes(A, Cs).

% Publishable bundles at source commit T (as list_bundles/1, but from
% the committed tree), the root bundle first
bundles_at(T) := [~root_bundle|Bs] :-
    git_reader_open(~srcgit, [], R),
    commit(Tree, _, _, _) = ~git_read_commit(R, T),
    ( member(te(_, tree, BndlsId, bndls), ~git_read_tree(R, Tree)) ->
        Es = ~git_read_tree(R, BndlsId)
    ; Es = []
    ),
    Bs = ~findall(B, ( member(te(_, tree, Id, B), Es),
                       publishable_dir(R, Id) )),
    git_reader_close(R).

publishable_dir(R, Id) :-
    Ns = ~findall(N, member(te(_, _, _, N), ~git_read_tree(R, Id))),
    ( member('Manifest', Ns) ; member('Manifest.pl', Ns) ), !,
    \+ (member(N, Ns), nodist_mark(~path_concat('d', N), _)).

% The published commits of the bundles publishable at source commit T
% (Tips, as B-D), and the bundles not exported up to T (Lagging).  A
% bundle is exported up to T if its export mark (see record_export_mark/1) is
% at T or after it, or before it and no commit in between changes the
% bundle; its published commit for T is then the newest one of its
% local branch whose Src-commit is an ancestor of T
snapshot_state(T, Tips, Lagging) :-
    Bs = ~bundles_at(T),
    Ms = ~read_export_marks,
    Heads = ~git_ref_ids(~dstgit, 'refs/heads/'),
    Marked = ~findall(B-X-Tip, ( member(B, Bs),
                                 member(mark(B, X, Tip), Ms),
                                 atom_concat(B, '/master', Head),
                                 member(Head-Tip, Heads) )),
    Xs = ~sort(~findall(X, member(_-X-_, Marked))),
    % (marked at some X before T, but changed in X..T; or at an X that is
    % neither before nor after T)
    Changed = ~findall(B, ( member(X, Xs),
                            \+ X == T,
                            \+ git_is_ancestor(~srcgit, T, X),
                            ( changed_bundles(X, T, Bs, Cs) -> true ; Cs = all ),
                            member(B-X-_, Marked),
                            ( Cs = all -> true ; member(B, Cs) ) )),
    Exported = ~findall(B-Tip, ( member(B-_-Tip, Marked), \+ member(B, Changed) )),
    Tips = ~published_for(Exported, T),
    Lagging = ~findall(B, ( member(B, Bs), \+ member(B-_, Tips) )).

% Published commits for T of the bundles in B-Tip pairs (those with
% none are left out)
published_for([], _) := [].
published_for([B-Tip|BTs], T) := Ds :-
    ( D = ~published_for_(B, Tip, T) -> Ds = [B-D|Ds0] ; Ds = Ds0 ),
    Ds0 = ~published_for(BTs, T).

published_for_(B, Tip, T) := D :-
    ( D0 = ~newest_covered(~git_src_list_topo(~dstgit, Tip), T) -> D = D0
    ; % (the local branch may lack old history: fetch it, once)
      with_bundle(B, fetch_side_history(staging)),
      D = ~newest_covered(~git_src_list_topo(~dstgit, Tip), T)
    ).

% The first Dst (children first) whose Src is an ancestor of T
newest_covered([Src-Dst|Ps], T) := D :-
    ( git_is_ancestor(~srcgit, Src, T) -> D = Dst
    ; D = ~newest_covered(Ps, T)
    ).

% The snapshot commit of published commits Tips (B-D, the root bundle
% included)
snapshot_of(Tips) := S :-
    Root = ~root_bundle,
    member(Root-P, Tips),
    Entries = ~findall(lock(B, D, default), (member(B-D, Tips), \+ B = Root)),
    S = ~snapshot_commit(P, Entries).

% The snapshot commit with parent P and lock Entries
snapshot_commit(P, Entries) := S :-
    git_reader_open(~dstgit, [], R),
    commit(PTree, _, _, _) = ~git_read_commit(R, P),
    PEs = ~git_read_tree(R, PTree),
    Ds = ~findall(D, member(lock(_, D, _), Entries)),
    Date = ~newest_date(R, [P|Ds]),
    git_reader_close(R),
    ( member(te(_, _, _, 'ciao.lock'), PEs) ->
        message(error, ['The tree of ', P, ' has a ciao.lock already']), halt(1)
    ; true
    ),
    mktemp_in_tmp('ciaolockXXXXXX', File),
    lock_write(File, Entries),
    Blob = ~git_hash_object_w(~dstgit, File),
    del_file_nofail(File),
    % (the sides are fetched without blobs: the parent's tree may name
    % blobs that only the source has)
    Env = ['GIT_ALTERNATE_OBJECT_DIRECTORIES'= ~git_objects_dir(~srcgit)],
    git_tree_writer_open(~dstgit, Env, W),
    Tree = ~git_write_tree(W, [te('100644', blob, Blob, 'ciao.lock')|PEs]),
    git_tree_writer_close(W),
    Id = ~snapshot_ident,
    S = ~git_commit_tree(~dstgit, [], Tree, [P], meta(Id, '', Date, Id, '', Date), ~snapshot_msg).

% Newest committer date (raw "seconds tz") of commits Cs
newest_date(R, Cs) := Date :-
    sort(~commit_dates(R, Cs), Sorted),
    append(_, [_-Date], Sorted).

% Committer dates of commits Cs, as Seconds-Date
commit_dates(_, []) := [].
commit_dates(R, [C|Cs]) := [Secs-D| ~commit_dates(R, Cs)] :-
    commit(_, _, meta(_, _, _, _, _, D), _) = ~git_read_commit(R, C),
    atom_codes(D, DCs),
    append(SecsCs, " "||_, DCs),
    number_codes(Secs, SecsCs).

% Commit C is a snapshot (its tree has ciao.lock)
is_snapshot(C) :-
    git_call_status(~dstgit, ['cat-file', '-e', ~atom_concat(C, ':ciao.lock')], 0, _).

% Parent of snapshot commit S
snapshot_parent(S) := P :-
    [P] = ~git_commit_parents(~dstgit, S).

% Lock entries of snapshot commit S
snapshot_lock(S) := Entries :-
    mktemp_in_tmp('ciaolockXXXXXX', File),
    git_blob_to_file(~dstgit, ~atom_concat(S, ':ciao.lock'), File),
    catch(lock_read(File, Entries), E, (del_file_nofail(File), throw(E))),
    del_file_nofail(File).

% Run Goal with the configuration of bundle B (then back to the current
% one)
:- meta_predicate with_bundle(?, goal).
with_bundle(B, Goal) :-
    Cur = ~srcbundle,
    cmd_opts(Opts),
    reset_cfg, init_cfg(B, Opts),
    once_port_reify(Goal, Port),
    reset_cfg, init_cfg(Cur, Opts),
    port_call(Port).

% Local branch of bundle B (fails if missing)
bundle_local_tip(B) := ~git_rev_commit(~dstgit, ~atom_concat(['refs/heads/', B, '/master'])).

%! ### Checking snapshots

% Check the local snapshot tags that staging does not have (halt on
% errors)
check_unpushed_snapshots :-
    Names = ~unpushed_snapshots,
    ( Names = [] -> true
    ; check_snapshots(~snapshot_items(Names))
    ).

% Snapshot tags Names as snap(Name, S, T): the snapshot commit and the
% source commit of its tag
snapshot_items([]) := [].
snapshot_items([Name|Names]) := [snap(Name, S, T)| ~snapshot_items(Names)] :-
    S = ~git_rev_commit(~dstgit, ~snapshot_ref(Name)),
    ( T = ~tag_src_id(~git_rev_id(~dstgit, ~snapshot_ref(Name))) -> true
    ; T = '' % (no Src-commit: check reports it)
    ).

% Src-commit annotation of tag object TagId
tag_src_id(TagId) := T :-
    git_reader_open(~dstgit, [], R),
    tagobj(_, _, _, Msg) = ~git_read_tag(R, TagId),
    git_reader_close(R),
    T = ~msg_src_id(Msg).

unpushed_snapshots := Names :-
    ( StTags = ~git_remote_tags(~dstgit, ~remote_name(staging)) -> true ; StTags = [] ),
    Ss = ~local_snapshots,
    Names = ~findall(N, (member(N-_, Ss), \+ member(N-_, StTags))).

% Each snapshot S (tag Name, "Src-commit: T") must have: one parent P on
% the local branch of the root bundle, whose tree is the projection of
% T; the tree of P plus ciao.lock; the fixed metadata; in ciao.lock,
% exactly the other bundles publishable at T, each at a commit of its
% local branch whose tree is the projection of T (check_projection/4,
% independent of the export marks that snapshot uses)
check_snapshots(Items) :-
    length(Items, N),
    lformat(['=> ', ~srcbundle, ': checking ', N, ' snapshots\n']),
    set_fact(check_errors(0)),
    check_open('', ''),
    ( member(Item, Items),
        check_snapshot(Item),
        fail
    ; true
    ),
    check_close,
    check_errors(E),
    ( E = 0 -> lformat(['   OK\n'])
    ; lformat(['   ', E, ' problems found\n']),
      halt(1)
    ).

check_snapshot(snap(Name, S, T)) :-
    check_reader(src, SrcR),
    ( \+ T = '',
      commit(TTree, _, _, _) = ~git_read_commit(SrcR, T) ->
        check_snapshot_(Name, S, T, TTree)
    ; check_error(S, [Name, ': its tag has no Src-commit of the source repository'])
    ).

check_snapshot_(Name, S, T, TTree) :-
    check_reader(dst, R),
    Root = ~root_bundle,
    commit(STree, SPs, SMeta, SMsg) = ~git_read_commit(R, S),
    ( SPs = [P] -> true
    ; check_error(S, [Name, ': a snapshot has one parent']), fail
    ),
    % Tree: the parent's plus ciao.lock
    commit(PTree, _, _, _) = ~git_read_commit(R, P),
    SEs = ~git_read_tree(R, STree),
    ( select(te('100644', blob, _, 'ciao.lock'), SEs, Rest),
      ~sort(Rest) == ~sort(~git_read_tree(R, PTree)) -> true
    ; check_error(S, [Name, ': the tree is not the tree of its parent plus ciao.lock'])
    ),
    % The lock
    ( catch(snapshot_lock(S, Entries), error_msg(_, _), fail) ->
        Bs = ~bundles_at(T),
        Expected = ~sort(~findall(B, (member(B, Bs), \+ B = Root))),
        Got = ~sort(~findall(B, member(lock(B, _, _), Entries))),
        ( Got == Expected -> true
        ; check_error(S, [Name, ': ciao.lock does not list the bundles publishable at ', T])
        ),
        ( member(lock(B, D, O), Entries),
            ( O = default -> true ; check_error(S, [Name, ': ', B, ' has an origin in ciao.lock']) ),
            check_snapshot_commit(Name, B, D, T, TTree),
            fail
        ; true
        ),
        check_snapshot_commit(Name, Root, P, T, TTree),
        % Metadata
        Id = ~snapshot_ident,
        Ds = ~findall(D, member(lock(_, D, _), Entries)),
        Date = ~newest_date(R, [P|Ds]),
        ( SMeta = meta(Id, '', Date, Id, '', Date), SMsg == ~snapshot_msg -> true
        ; check_error(S, [Name, ': not the author, committer, date or message of a snapshot'])
        )
    ; check_error(S, [Name, ': no valid ciao.lock'])
    ).

% D is on the local branch of B and its tree is the projection of T
check_snapshot_commit(Name, B, D, T, TTree) :-
    check_reader(dst, R),
    ( Tip = ~bundle_local_tip(B), git_is_ancestor(~dstgit, D, Tip) ->
        commit(DTree, _, _, _) = ~git_read_commit(R, D),
        with_bundle(B, check_projection(D, T, TTree, DTree))
    ; check_error(D, [Name, ': not on the local branch of ', B])
    ).

%! ### Pushing snapshots

% Push to staging the local snapshot tags that it does not have, once
% their commits are there (as last fetched)
push_snapshot_tags :-
    Names = ~unpushed_snapshots,
    ( Names = [] -> true
    ; check_snapshots(~snapshot_items(Names)),
      ( member(Name, Names),
          push_snapshot_tag(Name),
          fail
      ; true
      )
    ).

push_snapshot_tag(Name) :-
    S = ~git_rev_commit(~dstgit, ~snapshot_ref(Name)),
    Entries = ~snapshot_lock(S),
    Commits = [~root_bundle-(~snapshot_parent(S))| ~findall(B-D, member(lock(B, D, _), Entries))],
    Missing = ~findall(B, (member(B-D, Commits), \+ on_staging(B, D))),
    ( Missing = [] ->
        push_ref(staging, ~atom_concat([~snapshot_ref(Name), ':refs/tags/', Name])),
        lformat(['=> ', ~srcbundle, ': tag ', Name, ' -> staging (', S, ')\n'])
    ; lformat(['=> ', ~srcbundle, ': tag ', Name, ' not pushed yet: these bundles are not on staging (as last fetched): ']),
      show_atoms(Missing),
      lformat(['\n   (push them, or \'push --all\', which pushes ', ~root_bundle, ' last)\n'])
    ).

% Commit D of bundle B is on staging (as last fetched)
on_staging(B, D) :-
    G = ~git_rev_commit(~dstgit, ~atom_concat(['refs/remotes/staging/', B, '/master'])),
    git_is_ancestor(~dstgit, D, G).

% The parent of snapshot S on github master G, and every commit of its
% lock on github (halt otherwise)
snapshot_on_github(T, S, G) :-
    P = ~snapshot_parent(S),
    ( git_is_ancestor(~dstgit, P, G) -> true
    ; lformat(['=> ', ~srcbundle, ': tag ', T, ': ', P, ' is not on github master yet (\'ciao publish public push\' first)\n']),
      halt(1)
    ),
    Entries = ~snapshot_lock(S),
    Missing = ~findall(B, ( member(lock(B, D, _), Entries),
                            \+ with_bundle(B, on_github(D)) )),
    ( Missing = [] -> true
    ; lformat(['=> ', ~srcbundle, ': tag ', T, ': these bundles are not on github yet (\'ciao publish public push\' first): ']),
      show_atoms(Missing), lformat(['\n']),
      halt(1)
    ).

% Commit D (of this bundle) is on github master
on_github(D) :-
    ensure_remotes, % (its remotes, as configured for this command)
    fetch_side(github),
    G = ~side_tip(github),
    git_is_ancestor(~dstgit, D, G).

%! ## Exporting only what ciao-devel has

% TargetId is on the master branch of the source's remote (as last
% fetched): what is published must exist in the source repository
check_target_published(TargetId) :-
    ( Remote = ~git_remote_for_url(~srcgit, ~srcremote) -> true
    ; lformat(['=> ', ~srcbundle, ': no remote of the source repository is ', ~srcremote, '\n']),
      halt(1)
    ),
    Master = ~atom_concat(['refs/remotes/', Remote, '/master']),
    ( git_is_ancestor(~srcgit, TargetId, Master) -> true
    ; lformat(['=> ', ~srcbundle, ': ', TargetId, ' is not on ', Remote, '/master (as last fetched):\n',
               '   push it to the source repository first (or git fetch)\n']),
      halt(1)
    ).

% ---------------------------------------------------------------------------
push_ref(Side, Refspec) :-
    check_ssh(~remote_url(Side)),
    git_call_status(~dstgit, ['push', '-q', ~remote_name(Side), Refspec], St, Err),
    ( St = 0 -> true
    ; atom_codes(ErrA, Err),
      lformat(['=> ', ~srcbundle, ': push to ', Side, ' failed:\n', ErrA]),
      halt(1)
    ).

% ---------------------------------------------------------------------------
%! # Help on next steps

% Help after export
after_export_help :-
    lformat([
        % ___________________________________________________________________________
        '\n',
        'Use \'ciao publish check\' to check the new commits.\n',
        'Use \'ciao publish push\' to check them and send them to staging.\n']).

cmd_decl(guide).
cmd_needs_check_repos(guide).
cmd_run(guide, _Opts) :- !, show_guide.

show_guide :-
     ~srcbundle = ciao, !,
    lformat([
        % ___________________________________________________________________________
        '\n',
        'Read \'HowToReleaseCiao.md\' for Ciao release instructions\n',
        '\n']).
show_guide.

% ---------------------------------------------------------------------------
%! # Patch a tree before publishing

patch_tree :-
    with_cwd(~treedir, patch_tree_).

patch_tree_ :-
    patch_removed_files(Fs),
    rmfiles(Fs),
    % patch_readme,
    % patch_ci_scripts
    patch_license.

% Files (relative to the bundle) removed from the published tree
patch_removed_files(Fs) :-
    ( ~srcbundle = 'ciao' ->
        Fs = ['COPYRIGHT', 'LGPL', 'GPL', 'COPYING', 'COPYING.LESSER'] % (added somewhere else) TODO: move?
    ; Fs = ['ACTIVATE'] % (ACTIVATE mark)
    ).

% patch_readme :-
%     ( file_exists('README.md') ->
%         file_to_string('README.md', PrevText)
%     ; PrevText = ""
%     ),
%     append(
%         "[![Build Status](https://travis-ci.org/ciao-lang/ciao.svg)](https://travis-ci.org/ciao-lang/ciao)\n"||
%         "[![Build Status](https://ci.appveyor.com/api/projects/status/fu2eb23je22xc228?svg=true)](https://ci.appveyor.com/project/jfmc/ciao)\n"||
%         "\n",
%         Text0, Text),
%     append(PrevText, Text1, Text0),
%     Text1 = ("\n"||
%       "---\n"||
%       "**NOTE**: Repository automatically projected from the Ciao monorepo.\n"),
%     string_to_file(Text, 'README.md').

% patch_ci_scripts :-
%     bundle_path('builder', 'dist/ci-scripts', Dir),
%     cpfile(~path_concat(Dir, 'travis.yml'), '.travis.yml'),
%     cpfile(~path_concat(Dir, 'appveyor.yml'), '.appveyor.yml').

patch_license :-
    patch_license_files(Ls),
    ( member(Name-File, Ls),
        cpfile(File, Name),
        fail
    ; true
    ).

% License files added to the published tree (Name-File)
patch_license_files(Ls) :-
    bundle_path('builder', 'dist/licenses', Dir),
    License = ~srclicense,
    ( License = 'LGPL' ->
        Ls = ['COPYING.LESSER'-(~path_concat(Dir, 'lgpl-3.0.txt')),
              'COPYING'-(~path_concat(Dir, 'gpl-3.0.txt'))]
    ; License = 'GPL' ->
        Ls = ['COPYING'-(~path_concat(Dir, 'gpl-3.0.txt'))]
    ; Ls = [] % none
    ).

% ---------------------------------------------------------------------------
%! # Bundles

:- use_module(engine(internals), [ciao_root/1]).

root_bundle(ciao). % Minimum system (not really a bundle!)

src_ciao_root := ~ciao_root. % TODO: customize?

% List publishable bundles (nondet)
% (Note: even if they are not ACTIVATEd!)
list_bundles(Bundle) :-
    Bundle = ~root_bundle.
list_bundles(Bundle) :-
    BndlsDir = ~path_concat(~src_ciao_root, 'bndls'),
    directory_files(BndlsDir, Fs),
    member(Bundle, Fs), % (nondet)
    F = ~path_concat(BndlsDir, Bundle),
    ( ( file_exists(~path_concat(F, 'Manifest'))
      ; file_exists(~path_concat(F, 'Manifest.pl'))
      ) -> true
    ; fail
    ),
    \+ file_exists(~path_concat(F, 'NODISTRIBUTE')).

detect_bundle(Bundle) :-
    BndlsDir = ~path_concat(~src_ciao_root, 'bndls'),
    % Check if we are in root or any bndls/ subdirectory
    working_directory(Tmp, Tmp),
    ( path_get_relative(BndlsDir, Tmp, Curr) ->
        % inside a bndls/ subdir, get first component
        path_split_list(Curr, [Bundle|_])
    ; Bundle = ~root_bundle
    ).

% ---------------------------------------------------------------------------
%! # Configuration of source and published repos

:- data srcbundle/1.
:- data srcgit/1.
:- data srcsubdir/1.
:- data srclicense/1.
:- data srcremote/1.
:- data dstgit/1. % local repository (bare), with a branch per bundle
:- data url_base/2. % url_base(Side, Base): projects of Side are at Base/B.git

reset_cfg :-
    retractall_fact(srcbundle(_)),
    retractall_fact(srcgit(_)),
    retractall_fact(srcsubdir(_)),
    retractall_fact(srclicense(_)),
    retractall_fact(srcremote(_)),
    retractall_fact(dstgit(_)),
    retractall_fact(url_base(_, _)).

% src and dst config
init_cfg(SrcBundle, Opts) :-
    % Source bundle
    set_fact(srcbundle(SrcBundle)),
    % Path to source git clone .git directory
    ( member(srcgit(SrcGit), Opts) -> true
    ; SrcGit = ~path_concat(~src_ciao_root, '.git')
    ),
    set_fact(srcgit(SrcGit)),
    % Expected remote
    set_fact(srcremote('git@gitlab.software.imdea.org:ciao-lang/ciao-devel.git')),
    % Bundle subdirectory in source repository
    ( SrcBundle = ciao ->
        SrcSubdir = ''
    ; % TODO: customize?
      SrcSubdir = ~path_concat('bndls', SrcBundle) % (Prefix from src)
    ),
    set_fact(srcsubdir(SrcSubdir)),
    % License
    set_fact(srclicense('LGPL')), % TODO: customize, extract from Manifest.pl
    % Local repository (disposable: it can be fetched again)
    ( member(pubrepo(PubRepo), Opts) -> true
    ; PubRepo = ~path_concat(~data_root_dir, 'ciao_publish.git')
    ),
    set_fact(dstgit(PubRepo)),
    % Remote projects
    ( member(urlbase(staging, StagingBase), Opts) -> true
    ; StagingBase = 'git@gitlab.software.imdea.org:ciao-lang/staging'
    ),
    ( member(urlbase(github, GithubBase), Opts) -> true
    ; GithubBase = 'git@github.com:ciao-lang'
    ),
    assertz_fact(url_base(staging, StagingBase)),
    assertz_fact(url_base(github, GithubBase)).

remote_url(Side) := URL :-
    url_base(Side, Base),
    URL = ~atom_concat(~path_concat(Base, ~srcbundle), '.git').

% Name of the remote of Side for this bundle in the local repository
remote_name(Side) := ~atom_concat([Side, '-', ~srcbundle]).

local_ref := ~atom_concat(['refs/heads/', ~srcbundle, '/master']).
tracking_ref(Side) := ~atom_concat(['refs/remotes/', Side, '/', ~srcbundle, '/master']).
side_tags_prefix(Side) := ~atom_concat(['refs/', Side, '-tags/', ~srcbundle, '/']).

% Tips (fail if missing)
local_tip := ~git_rev_commit(~dstgit, ~local_ref).
side_tip(Side) := ~git_rev_commit(~dstgit, ~tracking_ref(Side)).

require_local_tip := T :-
    ( T0 = ~local_tip -> T = T0
    ; lformat(['=> ', ~srcbundle, ': no local branch; run \'ciao publish pull\' first\n']),
      halt(1)
    ).

config_summary :-
    lformat([
        % ___________________________________________________________________________
        '[Bundle \'', ~srcbundle, '\']\n',
        '  srcgit: ', ~srcgit, '\n',
        '  srcsubdir: ', ~srcsubdir, '\n',
        '  srclicense: ', ~srclicense, '\n',
        '  srcremote: ', ~srcremote, '\n',
        ' ===>\n',
        '  local repository: ', ~dstgit, '\n',
        '  local branch: ', ~local_ref, '\n',
        '  staging: ', ~remote_url(staging), '\n',
        '  github: ', ~remote_url(github), '\n',
        '\n']).

% ---------------------------------------------------------------------------
%! # Some src/dst repo sanity checks

check_repos :-
    check_srcgit,
    ensure_dstgit,
    ensure_remotes.

check_srcgit :-
    ( git_check_remote(~srcgit, ~srcremote) ->
        true
    ; config_summary,
      lformat([
          % ___________________________________________________________________________
          'ERROR: Source directory does not seem the right clone.\n',
          '\n',
          '  Make sure that directory:\n',
          '    ', ~srcgit, '\n',
          '  contains a clone of:\n',
          '    ', ~srcremote, '\n',
          '\n'
      ]),
      halt(1)
    ).

% Create the local repository if needed
ensure_dstgit :-
    ( file_exists(~dstgit) -> true
    ; mkdir_p(~path_dirname(~dstgit)),
      process_call(path(git), ['init', '--bare', '-q', ~dstgit], [])
    ).

% Configure the remotes of this bundle (promisor remotes: missing file
% contents are fetched from them on demand)
ensure_remotes :-
    ( member(Side, [staging, github]),
        Remote = ~remote_name(Side),
        URL = ~remote_url(Side),
        ( Cur = ~git_config_get(~dstgit, ~atom_concat(['remote.', Remote, '.url'])) ->
            ( Cur == URL -> true
            ; git_config_set(~dstgit, ~atom_concat(['remote.', Remote, '.url']), URL)
            )
        ; git_config_set(~dstgit, ~atom_concat(['remote.', Remote, '.url']), URL),
          git_config_set(~dstgit, ~atom_concat(['remote.', Remote, '.fetch']),
                         ~atom_concat('+refs/heads/master:', ~tracking_ref(Side))),
          git_config_set(~dstgit, ~atom_concat(['remote.', Remote, '.promisor']), 'true'),
          git_config_set(~dstgit, ~atom_concat(['remote.', Remote, '.partialclonefilter']), 'blob:none')
        ),
        fail
    ; true
    ).

% ---------------------------------------------------------------------------

% Source commit of the local branch
dst_id := ~git_commit_src_id(~dstgit, ~local_ref).

% ---------------------------------------------------------------------------
%! # Helper predicates

% Execute Goal under Dir
:- meta_predicate with_cwd(?, goal).
with_cwd(Dir, Goal) :-
    working_directory(OldDir, Dir),
    once_port_reify(Goal, Port),
    working_directory(_, OldDir),
    port_call(Port).

mkdir_p(Dir) :- process_call(path(mkdir), ['-p', Dir], []).
mvdir(Dir1,Dir2) :- process_call(path(mv), [Dir1, Dir2], []).
rmfiles(Files) :- process_call(path(rm), ['-f'|Files], []).
cpfile(From,To) :- process_call(path(cp), [From,To], []).

