:- module(_, [], [assertions, doccomments, fsyntax, datafacts]).

%! \title Extended git interface
%  \author Jose F. Morales
%
%  With support for Src-commit annotations and custom tree projections

:- use_module(library(process)).
:- use_module(engine(messages_basic)).
:- use_module(library(pathnames)).
:- use_module(library(lists)).
:- use_module(library(terms), [atom_concat/2]).
:- use_module(library(aggregates), [findall/3]).
:- use_module(library(stream_utils), [string_to_file/2]).
:- use_module(engine(io_basic)).
:- use_module(engine(stream_basic)).

% ---------------------------------------------------------------------------

git_call(GitDir, Args, Opts) :-
    process_call(path(git), [~atom_concat('--git-dir=', GitDir)|Args], Opts).

% ---------------------------------------------------------------------------

:- export(git_check_remote/2).
% Check that git clone at GitDir has GitRemote as remote
git_check_remote(GitDir, GitRemote) :-
    git_call(GitDir, ['remote', '-v'], [status(0), stdout(string(Out))]),
    RemoteCs = ~atom_codes(GitRemote),
    append(_, ~append(RemoteCs, _), Out), % RemoteCs sublist of Out
    !.

% ---------------------------------------------------------------------------

:- export(git_commit_info/3).
git_commit_info(GitDir, Id) := info(AuthorStr, DateStr, RawBody) :-
    AuthorStr = ~git_commit_info_(GitDir, Id, '--format=%aN <%aE>'),
    DateStr = ~git_commit_info_(GitDir, Id, '--format=%ad'),
    RawBody = ~git_commit_info_(GitDir, Id, '--format=%B').

git_commit_info_(GitDir, Id, Format) := Str :-
    git_call(GitDir, ['log', Format, '-n', '1', '-r', Id], [stdout(line(Str))]).

% ---------------------------------------------------------------------------

:- export(git_latest_commit/2).
% Get Id for latest commit
git_latest_commit(GitDir) := Id :-
    git_call(GitDir, ['log', '--format=%H', '-n', '1'], [stdout(line(Out))]),
    atom_codes(Id, Out).

% ---------------------------------------------------------------------------

:- export(git_public_entries/4).
% Public files of Subdir ('' for the whole repository) at commit Id, as
% entries e(Mode, Type, Obj, Path) with paths from the top: every file
% except those under a directory with a NODISTRIBUTE mark and the
% non-public files (nopub_file/1)
git_public_entries(GitDir, Subdir, Id) := ~git_public_entries_under(GitDir, ~listed_paths(GitDir, Subdir, Id), Id).

:- export(git_public_entries_under/4).
% Public files under Paths (paths from the top; see
% git_public_entries/4) at commit Id
git_public_entries_under(GitDir, Paths, Id) := Es :-
    ( Paths = [] -> Es = []
    ; Es0 = ~git_ls_tree_r(GitDir, Id, Paths),
      Es = ~public_entries(Es0, ~marked_dirs(Es0))
    ).

:- export(git_public_files/4).
% Paths of the entries of git_public_entries/4
git_public_files(GitDir, Subdir, Id) := ~entry_paths(~git_public_entries(GitDir, Subdir, Id)).

% Paths to list: Subdir, or (for the whole repository) the top-level
% names except directories with a NODISTRIBUTE mark at the top, such as
% bndls/ (so that they are not listed at all)
listed_paths(GitDir, '', Id) := Ps :- !,
    Top = ~git_top_names(GitDir, Id),
    Marked = ~entry_dirnames(~git_ls_tree_r(GitDir, Id, ~mark_paths(Top))),
    Ps = ~remove_names(Top, Marked).
listed_paths(_, Subdir, _) := [Subdir].

mark_paths([]) := [].
mark_paths([N|Ns]) := [~path_concat(N, 'NODISTRIBUTE')| ~mark_paths(Ns)].

entry_dirnames([]) := [].
entry_dirnames([e(_, _, _, P)|Es]) := [~path_dirname(P)| ~entry_dirnames(Es)].

entry_paths([]) := [].
entry_paths([e(_, _, _, P)|Es]) := [P| ~entry_paths(Es)].

remove_names([], _, []).
remove_names([N|Ns], Rs, Ps) :-
    ( member(N, Rs) -> Ps = Ps0 ; Ps = [N|Ps0] ),
    remove_names(Ns, Rs, Ps0).

% Directories (with a trailing '/') with a NODISTRIBUTE mark among Es
marked_dirs([], []).
marked_dirs([e(_, _, _, P)|Es], Ds) :-
    ( nodist_mark(P, Dir) -> Ds = [~atom_concat(Dir, '/')|Ds0] ; Ds = Ds0 ),
    marked_dirs(Es, Ds0).

public_entries([], _, []).
public_entries([E|Es], NoDist, Ps) :-
    E = e(_, _, _, P),
    ( ( under_marked_dir(P, NoDist) ; nopub_file(P) ) -> Ps = Ps0
    ; Ps = [E|Ps0]
    ),
    public_entries(Es, NoDist, Ps0).

under_marked_dir(P, Dirs) :-
    member(D, Dirs),
    atom_concat(D, _, P),
    !.

:- export(nodist_mark/2).
% F is a NODISTRIBUTE mark for directory Dir (trailing blanks in the
% name are tolerated, some commits have a 'NODISTRIBUTE ' file)
nodist_mark(F, Dir) :-
    path_split(F, Dir, Base),
    \+ Dir = '',
    atom_concat('NODISTRIBUTE', Blanks, Base),
    atom_codes(Blanks, Cs),
    \+ (member(C, Cs), \+ blank_code(C)).

blank_code(0' ).
blank_code(0'\t).

% Other non-public files (paths from the top)
nopub_file('.arcconfig').
nopub_file('.gitmodules').

% ---------------------------------------------------------------------------

:- export(git_latest_commit_src_id/2).
% Match "Str-commit: ..." in the latest commit from GitDir
git_latest_commit_src_id(GitDir) := ~git_commit_src_id(GitDir, 'HEAD').

:- export(git_commit_src_id/3).
% Match "Str-commit: ..." in commit Rev from GitDir
git_commit_src_id(GitDir, Rev) := Id :-
    git_call(GitDir, ['log', '--format=%B', '-n', '1', Rev], [stdout(string(Out))]),
    append(_, "\n"||"Src-commit: "||Rest, Out),
    % remove trailing nl
    ( append(IdStr, "\n"||_, Rest) ->
        true
    ; IdStr = Rest
    ),
    !,
    atom_codes(Id, IdStr).

% ---------------------------------------------------------------------------

:- export(git_bundle_walk/5).
% Commits reachable from Head and not from Stop that change files under
% pathspec Ps, plus the merges that keep the shape of their history
% (parents before children), as Id-Parents, with Parents rewritten to
% the nearest such commits (git history simplification)
git_bundle_walk(GitDir, Head, Stop, Ps) := Walk :-
    git_call(GitDir, [
        'rev-list', '--topo-order', '--reverse',
        '--full-history', '--simplify-merges', '--parents',
        Head, ~atom_concat('^', Stop), '--'|Ps
    ], [stdout(atmlist(Ls))]),
    Walk = ~walk_lines(Ls).

walk_lines([]) := [].
walk_lines([L|Ls]) := [Id-Ps| ~walk_lines(Ls)] :-
    [Id|Ps] = ~blank_split(~atom_codes(L)).


% ---------------------------------------------------------------------------

:- export(git_checkout_tree/4).
% Checkout files Fs from commit Id, striping Subdir
git_checkout_tree(GitDir, Id, Fs, Subdir) :-
    % Strip option for tar (remove sub dir path components)
    StripOpts = ~tar_strip_comps_opts(Subdir),
    % NOTE: Fs are passed as arguments, not through xargs: xargs splits
    % names at blanks and may run several 'git archive', of which tar
    % only reads the first archive (the list must fit `getconf ARG_MAX`)
    process_pipe([
        process_call(path(git), [
            '--literal-pathspecs',
            ~atom_concat('--git-dir=', GitDir),
            'archive',
            Id|Fs]),
        process_call(path(tar), [
            '-xf',
            '-'|StripOpts])
    ], []).

% Tar options to strip components (if needed)
tar_strip_comps_opts(Subdir) := StripOpts :-
    ( Subdir = '' -> StripOpts = []
    ; path_split_list(Subdir, SubdirComps),
      length(SubdirComps, N),
      number_codes(N, NCs),
      atom_codes(N2, NCs),
      StripOpts = [~atom_concat('--strip-components=', N2)]
    ).

% ---------------------------------------------------------------------------

:- export(git_tree_of_cwd/4).
% Tree that adding the current tree (cwd) to commit Rev would give in
% GitDir (using IndexFile as a temporary index; the index of GitDir is
% not touched)
git_tree_of_cwd(GitDir, Rev, IndexFile) := Tree :-
    Env = env(['GIT_INDEX_FILE'=IndexFile]),
    del_file_nofail(IndexFile),
    git_call(GitDir, ['read-tree', Rev], [Env]),
    git_call(GitDir, ['--work-tree=.', 'add', '-A'], [stdout(null), Env]),
    git_call(GitDir, ['write-tree'], [stdout(line(Cs)), Env]),
    del_file_nofail(IndexFile),
    atom_codes(Tree, Cs).

:- export(git_rev_tree/3).
% Tree of commit Rev
git_rev_tree(GitDir, Rev) := Tree :-
    git_call(GitDir, ['rev-parse', ~atom_concat(Rev, '^{tree}')], [stdout(line(Cs))]),
    atom_codes(Tree, Cs).

:- export(git_changed_paths/4).
% Paths changed by the commits of From..To (merges: against each
% parent)
git_changed_paths(GitDir, From, To) := Ps :-
    git_call(GitDir, ['log', '-m', '--format=', '--name-only', '-z',
                      ~atom_concat([From, '..', To])],
             [stdout(string(Out))]),
    Ps = ~nul_split(Out).

:- export(git_ref_ids/3).
% Refs of GitDir under Prefix (which ends in /) as Name-Id, Name without
% Prefix
git_ref_ids(GitDir, Prefix) := Ps :-
    git_call(GitDir, ['for-each-ref', '--format=%(refname) %(objectname)', Prefix],
             [stdout(atmlist(Ls))]),
    Ps = ~findall(N-Id, (member(L, Ls),
                         atom_codes(L, Cs),
                         blank_split(Cs, [Ref, Id]),
                         atom_concat(Prefix, N, Ref))).

:- export(git_diff_names/4).
% Paths that differ between trees (or commits) A and B
git_diff_names(GitDir, A, B) := ~git_diff_names(GitDir, [], A, B).

:- export(git_diff_names/5).
% Same, reading objects where Env says (e.g., alternates)
git_diff_names(GitDir, Env, A, B) := Fs :-
    git_call(GitDir, [
        'diff-tree', '-r', '-z', '--name-only', '--no-renames', A, B
    ], [env(Env), stdout(string(Out))]),
    Fs = ~nul_split(Out).

% Split a NUL-separated string into atoms (skipping empty ones)
nul_split(Cs, As) :-
    ( append(Cs0, [0|Cs1], Cs) ->
        ( Cs0 = [] -> As = As1 ; atom_codes(A, Cs0), As = [A|As1] ),
        nul_split(Cs1, As1)
    ; Cs = [] -> As = []
    ; atom_codes(A, Cs), As = [A]
    ).

:- export(git_commit_parents/3).
% Parents of commit Id
git_commit_parents(GitDir, Id) := Ps :-
    git_call(GitDir, ['log', '-1', '--format=%P', Id], [stdout(line(Cs))]),
    Ps = ~blank_split(Cs).

blank_split(Cs, As) :-
    ( append(Cs0, [0' |Cs1], Cs) ->
        ( Cs0 = [] -> As = As1 ; atom_codes(A, Cs0), As = [A|As1] ),
        blank_split(Cs1, As1)
    ; Cs = [] -> As = []
    ; atom_codes(A, Cs), As = [A]
    ).

:- export(git_is_ancestor/3).
% Commit A is an ancestor of (or equal to) commit B
git_is_ancestor(GitDir, A, B) :-
    git_call(GitDir, ['merge-base', '--is-ancestor', A, B], [status(0)]).

:- export(git_rev_list/3).
% Commits in Range (oldest first)
git_rev_list(GitDir, Range) := Ids :-
    git_call(GitDir, ['rev-list', '--reverse', Range], [stdout(atmlist(Ids))]).

:- export(git_rev_list_args/3).
% Commits from rev-list with arguments Args (revisions, then optionally
% '--' and paths), oldest first
git_rev_list_args(GitDir, Args) := Ids :-
    git_call(GitDir, ['rev-list', '--reverse'|Args], [stdout(atmlist(Ids))]).

% ---------------------------------------------------------------------------
%! # Long-running git processes
%
% A reader (`git cat-file --batch`) returns objects without starting a
% process per object; a tree writer (`git mktree --batch -z`) creates
% trees.  Both talk through pipes, one request at a time.  Objects are
% bytes; the text in commits, tags and tree names is decoded from UTF-8
% when read and encoded when written (an invalid byte is read as 0xDC00
% plus the byte and written back as it was, see string_bytes/2).

:- export(git_reader_open/3).
% Reader of the objects of GitDir (Env: extra environment, e.g.,
% alternates)
git_reader_open(GitDir, Env, reader(P, In, Out)) :-
    process_call(path(git), [~atom_concat('--git-dir=', GitDir), 'cat-file', '--batch'],
                 [stdin(pipe(In)), stdout(pipe(Out)), env(Env), background(P)]).

:- export(git_reader_close/1).
git_reader_close(reader(P, In, Out)) :-
    close(In), close(Out), process_join(P).

:- export(git_read_object/4).
% Type and contents (bytes) of object Id (fails if it is missing)
git_read_object(reader(_, In, Out), Id, Type, Bytes) :-
    display(In, Id), nl(In), flush_output(In),
    read_line_bytes(Out, Line),
    \+ append(_, " missing", Line),
    append(_, " "||Rest, Line),
    append(TypeCs, " "||SizeCs, Rest),
    !,
    atom_codes(Type, TypeCs),
    number_codes(Size, SizeCs),
    read_bytes(Size, Out, Bytes),
    get_byte(Out, _). % (newline after the contents)

read_line_bytes(S, Line) :-
    get_byte(S, B),
    ( B = 10 -> Line = []
    ; B = -1 -> Line = []
    ; Line = [B|Line1], read_line_bytes(S, Line1)
    ).

read_bytes(0, _, Bs) :- !, Bs = [].
read_bytes(N, S, [B|Bs]) :- get_byte(S, B), N1 is N - 1, read_bytes(N1, S, Bs).

:- export(git_read_commit/3).
% Commit Id as commit(Tree, Parents, Meta, Message): Meta as in
% git_commit_meta/3, Message its text
git_read_commit(R, Id) := commit(Tree, Parents, Meta, Msg) :-
    git_read_object(R, Id, commit, Bytes),
    string_bytes(Cs, Bytes),
    append(Headers, "\n\n"||Msg, Cs),
    !,
    commit_headers(~text_lines(Headers), Tree, Parents, Author, Committer),
    Author = ident(AN, AE, AD),
    Committer = ident(CN, CE, CD),
    Meta = meta(AN, AE, AD, CN, CE, CD).

text_lines(Cs, Ls) :-
    ( append(L, "\n"||Cs1, Cs) -> Ls = [L|Ls1], text_lines(Cs1, Ls1)
    ; Ls = [Cs]
    ).

commit_headers([], _, [], _, _).
commit_headers([L|Ls], Tree, Parents, Author, Committer) :-
    ( append("tree ", T, L) -> atom_codes(Tree, T), Parents = Parents1
    ; append("parent ", P, L) -> atom_codes(PId, P), Parents = [PId|Parents1]
    ; append("author ", A, L) -> Author = ~ident(A), Parents = Parents1
    ; append("committer ", C, L) -> Committer = ~ident(C), Parents = Parents1
    ; Parents = Parents1 % (other headers, continuation lines)
    ),
    commit_headers(Ls, Tree, Parents1, Author, Committer).

% "Name <email> seconds tz" as ident(Name, Email, Date), Date as in
% git's raw date format ("seconds tz")
ident(Cs) := ident(Name, Email, Date) :-
    append(NameCs, " <"||Rest, Cs),
    append(EmailCs, "> "||DateCs, Rest),
    !,
    atom_codes(Name, NameCs),
    atom_codes(Email, EmailCs),
    atom_codes(Date, DateCs).

:- export(git_read_tree/3).
% Entries te(Mode, Type, Id, Name) of tree Id
git_read_tree(R, Id) := Es :-
    git_read_object(R, Id, tree, Bytes),
    Es = ~tree_entries(Bytes).

tree_entries([]) := [] :- !.
tree_entries(Bs) := [te(Mode, Type, Id, Name)| ~tree_entries(Bs3)] :-
    append(ModeCs, " "||Bs1, Bs),
    append(NameBs, [0|Bs2], Bs1),
    !,
    length(Sha, 20),
    append(Sha, Bs3, Bs2),
    atom_codes(Mode, ModeCs),
    string_bytes(NameCs, NameBs),
    atom_codes(Name, NameCs),
    atom_codes(Id, ~hex_bytes(Sha)),
    Type = ~mode_type(Mode).

mode_type('40000') := tree :- !.
mode_type('160000') := commit :- !.
mode_type(_) := blob.

hex_bytes([]) := [].
hex_bytes([B|Bs]) := [~hex_digit(B >> 4), ~hex_digit(B /\ 15)| ~hex_bytes(Bs)].

hex_digit(D) := C :- ( D < 10 -> C is 0'0 + D ; C is 0'a + D - 10 ).

:- export(git_read_tag/3).
% Annotated tag object Id as tagobj(Object, Name, Tagger, Message):
% Tagger is the raw "Name <email> seconds tz" (atom), Message the text
% of the message without a signature block (a signature would not be
% valid for a re-created tag)
git_read_tag(R, Id) := tagobj(Object, Name, Tagger, Msg) :-
    git_read_object(R, Id, tag, Bytes),
    string_bytes(Cs, Bytes),
    append(Headers, "\n\n"||Msg0, Cs),
    !,
    tag_headers(~text_lines(Headers), Object, Name, Tagger),
    Msg = ~strip_signature(Msg0).

tag_headers([], _, _, _).
tag_headers([L|Ls], Object, Name, Tagger) :-
    ( append("object ", O, L) -> atom_codes(Object, O)
    ; append("tag ", N, L) -> atom_codes(Name, N)
    ; append("tagger ", T, L) -> atom_codes(Tagger, T)
    ; true
    ),
    tag_headers(Ls, Object, Name, Tagger).

strip_signature(Msg) := Msg2 :-
    ( append(Msg1, "-----BEGIN "||_, Msg) -> Msg2 = Msg1 ; Msg2 = Msg ).

:- export(git_mktag/6).
% New annotated tag object in GitDir for commit Object (as git mktag)
git_mktag(GitDir, Object, Name, Tagger, Msg) := Id :-
    Input = ~append(~atom_codes(~atom_concat(['object ', Object, '\ntype commit\ntag ', Name,
                                              '\ntagger ', Tagger, '\n\n'])),
                    Msg),
    git_call(GitDir, ['mktag'], [stdin(string(Input)), stdout(line(Cs))]),
    atom_codes(Id, Cs).

:- export(git_source_tags/3).
% Tags of GitDir whose name starts with Prefix, as tag(Name, Object,
% Commit): Object is the tag object (annotated tags) or '' (lightweight
% tags), Commit the commit it names
git_source_tags(GitDir, Prefix) := Ts :-
    git_call(GitDir, ['for-each-ref', '--format=%(refname:short) %(objecttype) %(objectname) %(*objectname)',
                      ~atom_concat(['refs/tags/', Prefix, '*'])],
             [stdout(atmlist(Ls))]),
    Ts = ~source_tag_lines(Ls).

source_tag_lines([], []).
source_tag_lines([L|Ls], Ts) :-
    Ws = ~blank_split(~atom_codes(L)),
    ( Ws = [Name, tag, Obj, Commit] -> Ts = [tag(Name, Obj, Commit)|Ts0]
    ; Ws = [Name, commit, Commit] -> Ts = [tag(Name, '', Commit)|Ts0]
    ; Ts = Ts0
    ),
    source_tag_lines(Ls, Ts0).

:- export(git_ref_names/3).
% Names of the refs of GitDir under Prefix (which ends in /), without
% Prefix
git_ref_names(GitDir, Prefix) := Ns :-
    git_call(GitDir, ['for-each-ref', '--format=%(refname)', Prefix], [stdout(atmlist(Ls))]),
    Ns = ~findall(N, (member(L, Ls), atom_concat(Prefix, N, L))).

:- export(git_remote_tags/3).
% Tags of Remote (a remote name or URL) as Name-Id (Id: the tag object
% or the commit of a lightweight tag); fails if Remote cannot be read
git_remote_tags(GitDir, Remote) := Ps :-
    git_call(GitDir, ['ls-remote', '--tags', Remote], [stdout(atmlist(Ls)), stderr(null), status(0)]),
    Ps = ~remote_tag_lines(Ls).

remote_tag_lines([], []).
remote_tag_lines([L|Ls], Ps) :-
    ( atom_codes(L, Cs),
      append(IdCs, "\trefs/tags/"||NameCs, Cs),
      \+ append(_, "^{}", NameCs) ->
        atom_codes(Id, IdCs), atom_codes(Name, NameCs),
        Ps = [Name-Id|Ps0]
    ; Ps = Ps0
    ),
    remote_tag_lines(Ls, Ps0).

:- export(git_remote_for_url/3).
% Name of the remote of GitDir whose URL is URL
git_remote_for_url(GitDir, URL) := Name :-
    git_call(GitDir, ['config', '--get-regexp', '^remote\\..*\\.url$'], [stdout(atmlist(Ls)), status(0)]),
    member(L, Ls),
    atom_codes(L, Cs),
    append("remote."||NameDot, " "||UrlCs, Cs),
    atom_codes(URL, UrlCs),
    append(NameCs, ".url", NameDot),
    !,
    atom_codes(Name, NameCs).

:- export(git_tree_writer_open/3).
% Writer of trees in GitDir (Env: extra environment, e.g., alternates
% for the objects that the trees refer to)
git_tree_writer_open(GitDir, Env, writer(P, In, Out)) :-
    process_call(path(git), [~atom_concat('--git-dir=', GitDir), 'mktree', '-z', '--batch'],
                 [stdin(pipe(In)), stdout(pipe(Out)), env(Env), background(P)]).

:- export(git_tree_writer_close/1).
git_tree_writer_close(writer(P, In, Out)) :-
    close(In), close(Out), process_join(P).

:- export(git_write_tree/3).
% New tree with entries te(Mode, Type, Id, Name) (in any order)
git_write_tree(writer(_, In, Out), Es) := Tree :-
    write_tree_entries(Es, In),
    put_byte(In, 0), % (end of this tree)
    flush_output(In),
    read_line_bytes(Out, Line),
    atom_codes(Tree, Line).

write_tree_entries([], _).
write_tree_entries([te(Mode, Type, Id, Name)|Es], S) :-
    put_atom_bytes(Mode, S), put_byte(S, 0' ),
    put_atom_bytes(Type, S), put_byte(S, 0' ),
    put_atom_bytes(Id, S), put_byte(S, 0'\t),
    put_atom_utf8(Name, S), put_byte(S, 0),
    write_tree_entries(Es, S).

put_atom_bytes(A, S) :-
    atom_codes(A, Cs),
    put_bytes(Cs, S).

put_atom_utf8(A, S) :-
    atom_codes(A, Cs),
    string_bytes(Cs, Bs),
    put_bytes(Bs, S).

put_bytes([], _).
put_bytes([C|Cs], S) :- put_byte(S, C), put_bytes(Cs, S).

% ---------------------------------------------------------------------------
% Plumbing for building commits without a working directory

:- export(git_copy_objects/4).
% Copy into GitDir (as a new pack) the objects reachable from commit
% New and not from commit Old ('' for none), reading them where Env says
% (e.g., alternates)
git_copy_objects(GitDir, Env, New, Old) :-
    PackBase = ~path_concat(~path_concat(GitDir, 'objects/pack'), 'pack'),
    ( Old = '' -> Revs = [New] ; Revs = [New, ~atom_concat('^', Old)] ),
    process_pipe([
        process_call(path(git), [~atom_concat('--git-dir=', GitDir),
                                 'rev-list', '--objects'|Revs],
                     [env(Env)]),
        process_call(path(git), [~atom_concat('--git-dir=', GitDir),
                                 'pack-objects', '-q', PackBase],
                     [env(Env), stdout(null)])
    ], []).

:- export(git_commit_oneline/3).
% Short description of commit Id: hash, date, author, subject
git_commit_oneline(GitDir, Id) := Desc :-
    git_call(GitDir, ['log', '-1', '--date=short', '--format=%h %ad %an | %s', Id],
             [stdout(line(Cs))]),
    atom_codes(Desc, Cs).

:- export(git_config_get/3).
% Value of configuration Key in GitDir (fails if unset)
git_config_get(GitDir, Key) := Val :-
    git_call(GitDir, ['config', '--get', Key], [stdout(line(Cs)), status(0)]),
    atom_codes(Val, Cs).

:- export(git_config_set/3).
git_config_set(GitDir, Key, Val) :-
    git_call(GitDir, ['config', Key, Val], []).

:- export(git_call_status/4).
% Run git in GitDir with Args; Status is its exit code and Err its
% standard error
git_call_status(GitDir, Args, Status, Err) :-
    git_call(GitDir, Args, [status(Status), stdout(null), stderr(string(Err))]).

:- export(git_first_parent_line/3).
% Commit Id and its first-parent ancestors, newest first
git_first_parent_line(GitDir, Id) := Ids :-
    git_call(GitDir, ['rev-list', '--first-parent', Id], [stdout(atmlist(Ids))]).

:- export(git_rev_commit/3).
% Full id of commit Rev (fails if Rev is not a commit)
git_rev_commit(GitDir, Rev) := Id :-
    git_call(GitDir, ['rev-parse', '--verify', '--quiet', ~atom_concat(Rev, '^{commit}')],
             [stdout(line(Cs)), status(0)]),
    atom_codes(Id, Cs).

:- export(git_rev_id/3).
% Id of the object that Rev names (fails if none)
git_rev_id(GitDir, Rev) := Id :-
    git_call(GitDir, ['rev-parse', '--verify', '--quiet', Rev], [stdout(line(Cs)), status(0)]),
    atom_codes(Id, Cs).

:- export(git_objects_dir/2).
% Absolute path of the object directory of GitDir (shared by worktrees)
git_objects_dir(GitDir) := Dir :-
    git_call(GitDir, ['rev-parse', '--path-format=absolute', '--git-common-dir'],
             [stdout(line(Cs))]),
    atom_codes(CommonDir, Cs),
    Dir = ~path_concat(CommonDir, 'objects').

:- export(git_top_names/3).
% Names at the top of the tree of commit Rev
git_top_names(GitDir, Rev) := Ns :-
    git_call(GitDir, ['ls-tree', '-z', '--name-only', '--full-tree', Rev],
             [stdout(string(Out))]),
    Ns = ~nul_split(Out).

:- export(git_ls_tree_r/4).
% Entries e(Mode, Type, Id, Path) of the files of commit Rev under
% Paths (paths from the top, taken literally)
git_ls_tree_r(GitDir, Rev, Paths) := Es :-
    git_call(GitDir, ['--literal-pathspecs', 'ls-tree', '-r', '-z', '--full-tree', Rev, '--'|Paths],
             [stdout(string(Out))]),
    Es = ~ls_tree_entries(Out).

ls_tree_entries(Cs, Es) :-
    ( append(Rec, [0|Cs1], Cs) -> true
    ; Rec = Cs, Cs1 = []
    ),
    ( Rec = [] -> Es = Es1
    ; append(Ms, [0' |R1], Rec),
      append(Ts, [0' |R2], R1),
      append(Is, [0'\t|Ps], R2),
      atom_codes(M, Ms), atom_codes(T, Ts), atom_codes(I, Is), atom_codes(P, Ps),
      Es = [e(M, T, I, P)|Es1]
    ),
    ( Cs1 = [] -> Es1 = []
    ; ls_tree_entries(Cs1, Es1)
    ).

:- export(git_write_tree_entries/5).
% Tree with entries Es (e(Mode, Type, Id, Path)), built in GitDir
% under the temporary index IndexFile, with extra environment Env
git_write_tree_entries(GitDir, Env, IndexFile, Es) := Tree :-
    del_file_nofail(IndexFile),
    Env2 = ['GIT_INDEX_FILE'=IndexFile|Env],
    git_call(GitDir, ['update-index', '-z', '--index-info'],
             [stdin(string(~index_info(Es))), env(Env2)]),
    git_call(GitDir, ['write-tree'], [stdout(line(Cs)), env(Env2)]),
    del_file_nofail(IndexFile),
    atom_codes(Tree, Cs).

% Input for update-index --index-info -z
index_info([], []).
index_info([e(M, T, I, P)|Es], Cs) :-
    atom_codes(M, Ms), atom_codes(T, Ts), atom_codes(I, Is), atom_codes(P, Ps),
    append(Ms, [0' |Cs1], Cs),
    append(Ts, [0' |Cs2], Cs1),
    append(Is, [0'\t|Cs3], Cs2),
    append(Ps, [0|Cs4], Cs3),
    index_info(Es, Cs4).

:- export(git_hash_object_w/3).
% Store file File as a blob in GitDir
git_hash_object_w(GitDir, File) := Id :-
    git_call(GitDir, ['hash-object', '-w', File], [stdout(line(Cs))]),
    atom_codes(Id, Cs).

:- export(git_commit_meta/3).
% Author and committer of commit Id (dates in raw format):
% meta(AName, AEmail, ADate, CName, CEmail, CDate)
git_commit_meta(GitDir, Id) := meta(AN, AE, AD, CN, CE, CD) :-
    git_call(GitDir, ['log', '-1', '--date=raw',
                      '--format=%an%x00%ae%x00%ad%x00%cn%x00%ce%x00%cd', Id],
             [stdout(line(Cs))]),
    ~nul_fields(Cs) = [AN, AE, AD, CN, CE, CD].

% Split a NUL-separated string into atoms (keeping empty ones)
nul_fields(Cs, As) :-
    ( append(Cs0, [0|Cs1], Cs) ->
        atom_codes(A, Cs0), As = [A|As1], nul_fields(Cs1, As1)
    ; atom_codes(A, Cs), As = [A]
    ).

:- export(git_commit_body/3).
% Message of commit Id, as stored
git_commit_body(GitDir, Id) := Body :-
    git_call(GitDir, ['cat-file', 'commit', Id], [stdout(string(Out))]),
    append(_, "\n\n"||Body0, Out),
    !,
    Body = Body0.

:- export(git_commit_tree/7).
% New commit in GitDir with Tree, Parents, author and committer Meta,
% and message Msg (Env: extra environment)
git_commit_tree(GitDir, Env, Tree, Parents, Meta, Msg) := Id :-
    Meta = meta(AN, AE, AD, CN, CE, CD),
    Env2 = ['GIT_AUTHOR_NAME'=AN, 'GIT_AUTHOR_EMAIL'=AE, 'GIT_AUTHOR_DATE'=AD,
            'GIT_COMMITTER_NAME'=CN, 'GIT_COMMITTER_EMAIL'=CE, 'GIT_COMMITTER_DATE'=CD|Env],
    mktemp_in_tmp('tmpXXXXXX', MsgFile),
    string_to_file(Msg, MsgFile),
    Args = ~append(['commit-tree', '--no-gpg-sign', Tree| ~parent_args(Parents)], ['-F', MsgFile]),
    git_call(GitDir, Args, [stdout(line(Cs)), env(Env2)]),
    del_file_nofail(MsgFile),
    atom_codes(Id, Cs).

parent_args([]) := [].
parent_args([P|Ps]) := ['-p', P| ~parent_args(Ps)].

:- export(git_committer_ident/2).
% Committer of GitDir, as "Name <email> seconds tz" (for tags)
git_committer_ident(GitDir) := Ident :-
    git_call(GitDir, ['var', 'GIT_COMMITTER_IDENT'], [stdout(line(Cs))]),
    atom_codes(Ident, Cs).

:- export(git_blob_to_file/3).
% Write the contents of blob Rev (e.g., Commit:Path) of GitDir to File
git_blob_to_file(GitDir, Rev, File) :-
    git_call(GitDir, ['cat-file', 'blob', Rev], [stdout(file(File))]).

:- export(git_set_ref/3).
% Set Ref to New
git_set_ref(GitDir, Ref, New) :-
    git_call(GitDir, ['update-ref', Ref, New], []).

:- export(git_changes_in/3).
% Some commit in Range changes files under pathspec Ps
git_changes_in(GitDir, Range, Ps) :-
    git_call(GitDir, ['log', '-1', '--format=%H', Range, '--'|Ps], [stdout(line(Cs))]),
    \+ Cs = [].

:- export(git_tree_grep/4).
% Some file of commit Rev under pathspec Ps matches extended regexp Re
git_tree_grep(GitDir, Rev, Re, Ps) :-
    git_call(GitDir, ['grep', '-q', '-E', Re, Rev, '--'|Ps], [status(0)]).

:- export(git_update_ref/4).
% Set Ref to New, only if it is Old
git_update_ref(GitDir, Ref, New, Old) :-
    git_call(GitDir, ['update-ref', Ref, New, Old], []).

:- export(git_delete_ref/2).
git_delete_ref(GitDir, Ref) :-
    git_call(GitDir, ['update-ref', '-d', Ref], []).

:- export(git_repack_all/2).
% Pack every reachable object of GitDir in it, including those that it
% borrows through alternates in Env
git_repack_all(GitDir, Env) :-
    git_call(GitDir, ['repack', '-a', '-d', '-q'], [env(Env)]).

:- export(git_src_list_topo/3).
% Pairs Src-Dst as git_src_map/3, in topological order (children
% first)
git_src_list_topo(GitDir, Rev) := Pairs :-
    git_call(GitDir, ['log', '-z', '--topo-order', '--format=%H%n%B', Rev], [stdout(string(Out))]),
    Pairs = ~src_map_recs(Out).

:- export(git_src_map/3).
% Pairs Src-Dst for the commits Dst reachable from Rev in GitDir with a
% "Src-commit: Src" annotation
git_src_map(GitDir, Rev) := Pairs :-
    git_call(GitDir, ['log', '-z', '--format=%H%n%B', Rev], [stdout(string(Out))]),
    Pairs = ~src_map_recs(Out).

src_map_recs(Cs, Pairs) :-
    ( append(Rec, [0|Cs1], Cs) -> true
    ; Rec = Cs, Cs1 = []
    ),
    ( append(Hs, "\n"||Body, Rec),
      append(_, "\n"||"Src-commit: "||Rest, Body) ->
        ( append(Ss, "\n"||_, Rest) -> true ; Ss = Rest ),
        atom_codes(Dst, Hs), atom_codes(Src, Ss),
        Pairs = [Src-Dst|Pairs1]
    ; Pairs = Pairs1
    ),
    ( Cs1 = [] -> Pairs1 = []
    ; src_map_recs(Cs1, Pairs1)
    ).

% ---------------------------------------------------------------------------

% ---------------------------------------------------------------------------

:- use_module(library(system), [mktemp_in_tmp/2]).
:- use_module(library(system_extra), [del_file_nofail/1]).

:- export(msg_annot_src_id/3).
% Annotate "Src-commit:" in commit message
msg_annot_src_id(Id,RawBody,Msg) :-
    % (a blank line before the annotation, also when RawBody lacks a
    % final newline)
    ( append(_, "\n", RawBody) -> Body = RawBody
    ; append(RawBody, "\n", Body)
    ),
    append(Body, "\n"||"Src-commit: "||Msg0, Msg),
    append(~atom_codes(Id), "\n", Msg0).

% ---------------------------------------------------------------------------

% Check if remote exists
:- export(git_ping_remote/1).
git_ping_remote(Remote) :-
    process_call(path(git), [
        'ls-remote',
        Remote
    ], [status(0), stdout(null), stderr(null)]).

% ---------------------------------------------------------------------------

:- export(git_cmd_atwd/3).
% Git command moving to the parent of Gitdir before
git_cmd_atwd(Gitdir, Args, Opts) :-
    D = ~path_dirname(Gitdir),
    process_call(path(git), Args, [cwd(D)|Opts]).

:- export(git_cmd_atwd_q/2).
% Git command moving to the parent of Gitdir before
git_cmd_atwd_q(Gitdir, Args) :-
    git_cmd_atwd(Gitdir, Args, [stdout(string(Out))]),
    show_gitprefix(Out).

% ---------------------------------------------------------------------------

% Show output prefixing each line with "| "
show_gitprefix(Out) :-
    Out2 = ~prefix_lines(Out, "| "),
    lformat([$$(Out2)]).

% TODO: copied from builder messages_aux.pl

% Add @var{Prefix} to each line in @var{String0}, put result in @var{String}
%:- export(prefix_lines/3).
prefix_lines([], _, String) :- !, String = []. % TODO: fixed! (see builder messages_aux.pl)
prefix_lines(String0, Prefix, String) :-
    append(Prefix, String1, String),
    prefix_lines_(String0, Prefix, String1).

prefix_lines_([], _, []).
prefix_lines_([0'\n], _, NR) :- !, NR = [0'\n]. % TODO: fixed! (see builder messages_aux.pl)
prefix_lines_([0'\n|R], Prefix, NR) :- !,
    NR = [0'\n|NR1],
    append(Prefix, NR0, NR1),
    prefix_lines_(R, Prefix, NR0).
prefix_lines_([C|R], Prefix, [C|NR]) :- !,
    prefix_lines_(R, Prefix, NR).

