:- module(bundlehooks_tr, [defdep/3], [assertions, datafacts]).

:- doc(title, "Translation for bundle hooks").

:- doc(module, "A syntax layer over @lib{objtraits}: the hooks module of
   a bundle (and its @tt{Manifest.pl}, included) implements the bundle
   for the traits of the alias @tt{bundledef} (defined in
   @tt{bundledef_traits}); this sentence translation only rewrites the
   notations of hooks into the forms of @lib{objtraits}, which resolves
   them against the imported traits:

   @begin{itemize}
   @item the module: @tt{:- '$impl_module'(bundledef, Bundle)}, so that
     bare heads (@tt{lib(...)}) are members of the bundle, or helpers,
     and @tt{:- '$path_map'('$children')}, so that a path @tt{a.b} is
     the element @tt{'$elem'('$children', a).'$elem'('$children', b)};
   @item items: the blocks @tt{a.b @{ ... @}} (@tt{a.b @{@}} with no
     hooks) of @lib{objtraits} declare the elements of the map
     @tt{'$children'} and their members, also written as path heads
     @tt{a.b.H :- B};
   @item flags and foreign dependencies: the blocks @tt{flag(K) @{ ...
     @}} and @tt{foreign_dep(K) @{ ... @}} of @lib{objtraits} declare
     the elements of the maps @tt{flag} and @tt{foreign_dep}
     (@tt{'$elem'(flag, K)}) and their members; here each
     @tt{foreign_dep(K)} also gives the flags @tt{K.origin} and
     @tt{K.path} (see @tt{foreign_dep_flags}); the rules of flags and
     foreign dependencies that are not syntax are checked when the
     builder loads the bundle (see @tt{bundle_check});
   @item @tt{:- impl(T)}: the bundle also implements @tt{T} (e.g., the
     trait of a grade defined outside the builder), and so do its items
     (the map @tt{'$children'} has the option @tt{inherit_impl});
   @item @tt{Manifest.pl}: its sentences, the facts of the bundle
     (@tt{(Bundle as bundledef).H}) and of its items, by the policy of
     @tt{manifest_sents}.
   @end{itemize}

   Item names in @tt{item_dep/1} and @tt{item_alias/1} are paths from
   the bundle (e.g., @tt{engine} for @tt{core.engine}): @lib{objtraits}
   makes them datums (their kind @tt{'$elem'('$children')} in
   @tt{bundledef_traits}).").

:- use_module(library(lists), [member/2, append/3]).
:- use_module(library(aggregates), [findall/3]).
:- use_module(engine(internals), ['$bundle_srcdir'/2]).
:- use_module(engine(messages_basic), [message/2]).
:- use_module(library(compiler/c_itf), [location/1, module_error/0, defines_module/2]).
:- use_module(library(pathnames), [path_dirname/2, path_basename/2, path_splitext/3,
    path_split_list/2, path_concat/3]).
:- use_module(library(system), [file_exists/1]).
:- use_module(ciaobld(bundlehooks/foreign_dep_flags), [foreign_dep_flag_clauses/4]).
:- use_module(ciaobld(bundlehooks/manifest_sents), [
    locate_manifest_file/2, manifest_def/2, manifest_item_def/2,
    normalize_depprop/3]).

% fdep_elem(K, Mod): the element K of the map foreign_dep is declared
% in Mod
:- data fdep_elem/2.
% fdep_head(K, H, Mod): a clause of the element K of the map
% foreign_dep, with head H (in its block, or as foreign_dep(K).H)
:- data fdep_head/3.

defdep(0, _, Mod) :- !,
    clean_hooks(Mod),
    fail.
defdep(end_of_file, Clauses, Mod) :- !,
    % (the foreign_dep elements and their flags, now that all their
    % clauses are seen)
    foreign_dep_elems(Mod, Clauses0),
    append(Clauses0, [end_of_file], Clauses). % (allow other translations)
defdep((:- '$bundle_manifest'), Clauses, Mod) :- !,
    % (the last sentence of the package) the module implements the
    % bundle; the Manifest.pl of the bundle, included here: before the
    % hooks
    get_bundle_name(Mod, Bundle),
    ( '$bundle_srcdir'(Bundle, Dir),
      locate_manifest_file(Dir, File) ->
        assertz_fact(manifest_file(Mod, File)),
        include_spec(File, Mod, Spec),
        Clauses = [(:- '$impl_module'(bundledef, Bundle)),
                   (:- '$path_map'('$children')), % (items: a.b, see objtraits)
                   (:- include(Spec))]
    ; tr_error(['No Manifest.pl found for bundle \'', Bundle, '\' (is it registered?)']),
      Clauses = []
    ).
defdep(Sent, Clauses, Mod) :-
    in_manifest(Mod), !,
    manifest_sentence(Sent, Clauses, Mod).
defdep(Sent, Clauses, Mod) :-
    ( Sent = ('$builder_hook'(H) :- _) ; Sent = '$builder_hook'(H) ),
    !,
    get_bundle_name(Mod, Bundle),
    ( nonvar(H), H = '\6\dot'(P, H0), path_name(P, Name) -> Shown = [Name, '.', ~~(H0)]
    ; Shown = [~~(H)]
    ),
    append(['Old form \'$builder_hook\'('|Shown], [') at \'', Bundle, '\' (write H, or Path.H in the block Path { ... } of the item)'], Msg),
    tr_error(Msg),
    Clauses = [].
defdep((:- impl(T)), Clauses, Mod) :- !,
    % the bundle and its items implement T, besides bundledef
    get_bundle_name(Mod, Bundle),
    ( atom(T) ->
        Clauses = [(:- '$impl_module'(T, Bundle))]
    ; tr_error(['Invalid :- impl(', ~~(T), ') at \'', Bundle, '\' (a trait)']),
      Clauses = []
    ).
defdep('$elem'(foreign_dep, K), ['$elem'(foreign_dep, K)], Mod) :- atom(K), !,
    % (checked at the end, see foreign_dep_elems/2)
    ( fdep_elem(K, Mod) -> true ; assertz_fact(fdep_elem(K, Mod)) ).
defdep(Sent, [Sent], Mod) :-
    ( Sent = (Head :- _) -> true ; Head = Sent ),
    nonvar(Head), Head = '\6\dot'(Recv, Hook),
    nonvar(Recv), Recv = '$elem'(foreign_dep, K), atom(K),
    !,
    assertz_fact(fdep_head(K, Hook, Mod)).

clean_hooks(Mod) :-
    retractall_fact(manifest_file(Mod, _)),
    retractall_fact(fdep_elem(_, Mod)),
    retractall_fact(fdep_head(_, _, Mod)).

% ---------------------------------------------------------------------------
% Items

% Clauses for an item of Manifest.pl: the item at Path, the element of
% the map '$children' of the item at Path without its last name
% (objtraits checks that it is declared before)
declare_item(Path, Clauses, Mod) :-
    ( path_name(Path, _) ->
        item_decl(Path, Decl),
        Clauses = [Decl]
    ; get_bundle_name(Mod, Bundle),
      tr_error(['Invalid item ', ~~(Path), ' at \'', Bundle, '\' (the path of an item, e.g., a.b)']),
      Clauses = []
    ).

item_decl(Name, '$elem'('$children', Name)) :- atom(Name), !.
item_decl('\6\dot'(Parent, Name), '\6\dot'(Parent, '$elem'('$children', Name))).


% ---------------------------------------------------------------------------
% Foreign dependencies

% (at the end of Mod) for each element K of foreign_dep, from all its
% clauses, its flags (Clauses, see dep_flag_kind/2)
foreign_dep_elems(Mod, Clauses) :-
    get_bundle_name(Mod, Bundle),
    findall(C, ( fdep_elem(K, Mod),
                 foreign_dep_elem(K, Bundle, Cs, Mod),
                 member(C, Cs) ), Clauses).

foreign_dep_elem(K, Bundle, Cs, Mod) :-
    findall(H, fdep_head(K, H, Mod), Hs),
    findall(C, ( dep_flag_kind(Kind, Hs),
                 foreign_dep_flag_clauses(Kind, Bundle, K, Cs0),
                 member(C, Cs0) ), Cs).

% The flags of a block with heads Hs (see foreign_dep_flags): origin
% if it has a choice (a detection and a source; else fixed, see
% foreign_config:foreign_dep_mode/3), and path if it names a tool of
% the system (config_tool/1 or cmd/1)
dep_flag_kind(origin, Hs) :-
    has_prop(Hs, [config_tool(_), pkg_config(_), cmd(_)]),
    has_prop(Hs, [source_url(_), source_url(_, _), package(_)]).
dep_flag_kind(path, Hs) :- has_prop(Hs, [config_tool(_), cmd(_)]).

% Some head of Hs is one of Ps
has_prop(Hs, Ps) :-
    member(P, Ps), member(P, Hs), !.

% ---------------------------------------------------------------------------
% The sentences of Manifest.pl (data), included in the hooks module of
% the bundle: each a fact of the bundle ((Bundle as bundledef).H, an
% unknown member is an error) or of an item (Path.H, its items declared
% if new), except that depends/1 gives one dep/2 per dependency; only
% the sentences of manifest_sents are allowed

% manifest_file(Mod, File): File, the Manifest.pl included in Mod
:- data manifest_file/2.

% The current sentence of Mod is one of its Manifest.pl
% (by its name: the include is relative, see include_spec/3, and the
% path of the file as read can differ from File, e.g., through a
% symbolic link)
in_manifest(Mod) :-
    current_fact(manifest_file(Mod, _)),
    location(Loc), nonvar(Loc),
    Loc = loc(Src, _, _),
    atom(Src), path_basename(Src, 'Manifest.pl').

manifest_sentence(Sent, Clauses, Mod) :- var(Sent), !,
    manifest_error(['A variable is not a valid sentence'], Mod),
    Clauses = [].
manifest_sentence((:- bundle(B)), Clauses, Mod) :- !,
    get_bundle_name(Mod, Bundle),
    ( B == Bundle -> true
    ; manifest_error(['Mismatch in bundle name ', ~~(B), ' (expected ', Bundle, ')'], Mod)
    ),
    Clauses = [].
manifest_sentence(depends(Deps), Clauses, Mod) :- !,
    ( nonvar(Deps), dep_clauses(Deps, Clauses, Mod) -> true
    ; manifest_error(['Invalid depends/1 (a list of D or D-Props)'], Mod),
      Clauses = []
    ).
manifest_sentence(Sent, Clauses, Mod) :- Sent = '\6\dot'(Path, Def), !,
    ( nonvar(Def), path_prefixes(Path, Prefixes) ->
        ( manifest_item_sent(Def) ->
            % (a bare path, see objtraits)
            declare_items(Prefixes, Clauses0, Mod),
            append(Clauses0, [Sent], Clauses)
        ; manifest_error(['Unknown sentence ', ~~(Def), ' for an item'], Mod),
          Clauses = []
        )
    ; manifest_error(['Invalid item path'], Mod),
      Clauses = []
    ).
manifest_sentence(Sent, Clauses, Mod) :- manifest_def(Sent, _), !,
    bundle_fact(Sent, Clauses, Mod).
manifest_sentence(Sent, Clauses, Mod) :-
    manifest_error(['Unknown sentence ', ~~(Sent)], Mod),
    Clauses = [].

manifest_item_sent(Def) :- manifest_item_def(Def, _), !.
manifest_item_sent(item_dep(_)).
manifest_item_sent(item_alias(_)).

% A fact of the bundle, as a member of bundledef
bundle_fact(Sent, ['\6\dot'(as(Bundle, bundledef), Sent)], Mod) :-
    get_bundle_name(Mod, Bundle).

dep_clauses([], [], _).
dep_clauses([DepProps|Deps], Clauses, Mod) :-
    nonvar(DepProps),
    normalize_depprop(DepProps, Dep, Props),
    bundle_fact(dep(Dep, Props), Clauses0, Mod),
    dep_clauses(Deps, Clauses1, Mod),
    append(Clauses0, Clauses1, Clauses).

% Declare each item of the path (declaring one again has no effect, see
% objtraits)
declare_items([], [], _).
declare_items([Path|Paths], Clauses, Mod) :-
    declare_item(Path, Clauses0, Mod),
    declare_items(Paths, Clauses1, Mod),
    append(Clauses0, Clauses1, Clauses).

manifest_error(Msg, Mod) :-
    get_bundle_name(Mod, Bundle),
    ( current_fact(manifest_file(Mod, File)) -> true ; File = 'Manifest.pl' ),
    ( location(Loc), nonvar(Loc), Loc = loc(_, Ln0, Ln1) ->
        Where = [' (lines ', Ln0, '-', Ln1, ')']
    ; Where = []
    ),
    append(Msg, [' at ', File|Where], Msg1),
    append(Msg1, [' for \'', Bundle, '\''], Msg2),
    tr_error(Msg2).

% ---------------------------------------------------------------------------
% Paths

% Datum for a name relative to Self (e.g., engine -> 'core.engine'; as
% module_concat/3, with '.')
datum_path(Self, Name, Datum) :-
    atom_concat(Self, '.', Datum0),
    atom_concat(Datum0, Name, Datum).

% Name for a path (e.g., foo.bar -> 'foo.bar')
path_name(Name, Name) :- atom(Name), !.
path_name('\6\dot'(Path, Name), PathName) :- atom(Name),
    path_name(Path, PathName0),
    datum_path(PathName0, Name, PathName).

% Prefixes of an item path, shortest first (e.g., a.b.c -> [a, a.b, a.b.c])
path_prefixes(Name, [Name]) :- atom(Name), !.
path_prefixes(Path, Prefixes) :-
    nonvar(Path), Path = '\6\dot'(Parent, Name), atom(Name),
    path_prefixes(Parent, Prefixes0),
    append(Prefixes0, [Path], Prefixes).

% ---------------------------------------------------------------------------

% E.g., from 'foo.hooks' to 'foo'
% Spec: the manifest File (absolute) as included from the hooks module
% Mod, .(Rel) with Rel relative to the directory of the file of Mod,
% since the .itf records it and stays valid when the tree is moved: next
% to Manifest/<bundle>.hooks.pl, Manifest or ../Manifest (as
% locate_manifest_file/2 finds it, from that directory, the same form of
% path as the module's); for a generated hooks module (build/manifest),
% the path from it to File (File if they share no directory)
include_spec(File, Mod, Spec) :-
    ( defines_module(Base, Mod),
      path_dirname(Base, Dir),
      manifest_rel(Dir, File, Rel) ->
        Spec =.. ['.', Rel]
    ; Spec = File
    ).

manifest_rel(Dir, _File, Rel) :-
    path_basename(Dir, 'Manifest'), !,
    path_concat(Dir, '..', Up), path_concat(Up, 'Manifest.pl', UpFile),
    ( file_exists(UpFile) ->
        Rel = '../Manifest'
    ; Rel = 'Manifest'
    ).
manifest_rel(Dir, File, Rel) :-
    path_splitext(File, NoExt, _),
    rel_path(Dir, NoExt, Rel).

% Rel: the path of the file To relative to the directory From (both
% absolute; the common part only of their directories)
rel_path(From, To, Rel) :-
    path_split_list(From, Fs),
    path_split_list(To, Ts),
    append(TDs, [Name], Ts),
    Fs = [R|Fs1], TDs = [R|TDs1],
    drop_common(Fs1, TDs1, Fs2, TDs2),
    ups(Fs2, Ups),
    append(TDs2, [Name], Ts2),
    append(Ups, Ts2, Ps),
    concat_paths(Ps, Rel).

drop_common([X|Xs], [X|Ys], Xs1, Ys1) :- !, drop_common(Xs, Ys, Xs1, Ys1).
drop_common(Xs, Ys, Xs, Ys).

ups([], []).
ups([_|Xs], ['..'|Ups]) :- ups(Xs, Ups).

concat_paths([P], P) :- !.
concat_paths([P|Ps], Path) :- concat_paths(Ps, Path0), path_concat(P, Path0, Path).

get_bundle_name(M1, M) :-
    ( atom_concat(M, '.hooks', M1) -> true
    ; M = M1
    ).

% An error in the module (it stops its compilation)
tr_error(Msg) :-
    message(error, Msg),
    set_fact(module_error).
