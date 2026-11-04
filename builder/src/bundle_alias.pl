:- module(bundle_alias, [], [assertions]).

:- doc(title, "Bundle aliases").

:- doc(module, "A @em{bundle alias} names a bundle and says where it is
   and how to fetch it (see @lib{bundle_fetch}): e.g.,
   @tt{github.com/ciao-lang/foo}, @tt{gitlab.@em{host}/@em{path}/foo},
   or a git repository URL ending in @tt{.git}.  Pure operations on
   names, also used when a manifest is compiled (its dependencies may
   be bundle aliases).").

:- use_module(library(pathnames), [path_split/3]).

:- export(repo_url_parts/4).
% Directory, name, and extension ('.git' or '') of a repository URL
repo_url_parts(URL, Dir, Name, Ext) :-
    path_split(URL, Dir, Base),
    ( atom_concat(Name0, '.git', Base) -> Name = Name0, Ext = '.git'
    ; Name = Base, Ext = ''
    ).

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

:- export(bundle_src_origin/2).
% The origin (for fetch) of a bundle alias (silently fail if it does
% not look like an URL)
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

