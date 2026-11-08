:- module(foreign_install, [], [assertions, ciaobld(bundledef_calls)]).

:- doc(title, "Installation of third-party components").
:- doc(author, "Remy Haemmerle").
:- doc(author, "Jose F. Morales").

:- doc(module, "This module implements automatic fetch and build and
   installation of third-party components, without interfering with
   the system installed software.

   It works similarly to package managers like
   @href{https://www.gnu.org/software/stow/}{GNU stow},
   @href{http://brew.sh/}{Homebrew}, or
   @href{https://www.gnu.org/software/guix/manual/guix.html}{GNU
   Guix}, where each package is installed separately in its own
   directory and symbolic links are created to common @tt{bin/},
   @tt{lib/}, etc. directories.

   The supported build systems are:

   @begin{description}
   @item{@tt{gnu_build_system}} See @href{http://www.gnu.org/prep/standards/standards.html#Configuration}
   @end{description}

   @section{Specification of third-party components}

   @begin{alert}TODO: Document this feature@end{alert}").

:- doc(bug, "Use Bundle to locate the third-party directory").
:- doc(bug, "Write documentation").
:- doc(bug, "Relation between third_party, bundleitem, and bundle?").
:- doc(bug, "Implement more build systems (see GNU Guix manual)").
:- doc(bug, "Easy import packages from other systems?").

:- use_module(engine(system_info), [get_os/1, get_arch/1, get_platform/1]).
:- use_module(library(llists), [flatten/2]).
:- use_module(engine(messages_basic), [message/2]).
:- use_module(library(aggregates), [findall/3]).
:- use_module(library(terms), [atom_concat/2]).
:- use_module(library(lists), [member/2, append/3]).

:- use_module(library(bundle/bundle_paths), [bundle_path/3]).
:- use_module(library(http_get), [http_get/2]).
:- use_module(library(md5sum), [md5sum/2]).
:- use_module(library(pathnames),
    [path_concat/3, path_split/3, path_splitext/3, path_basename/2]).
:- use_module(library(process), [process_call/3]).
:- use_module(library(system),
    [file_exists/1, directory_files/2, file_property/2, delete_file/1, getenvstr/2]).
:- use_module(engine(stream_basic), [open/3, close/1]).
:- use_module(engine(io_basic), [nl/1]).
:- use_module(library(read), [read/2]).
:- use_module(library(sort), [sort/2]).
:- use_module(ciaobld(messages_aux), [cmd_message/3]).
:- use_module(library(write), [writeq/2, write/2]).

:- use_module(engine(internals), [ciao_root/1]).
:- use_module(engine(system_info), [get_arch/1]).

% ============================================================================

:- doc(section, "Third-party libraries").

:- use_module(library(objtraits/objtraits_rt), [obj_invoke/3]).
:- use_module(ciaobld(foreign_config),
    [foreign_dep_depends/3, foreign_dep_choice/2, foreign_dep_detect/2,
     foreign_dep_packages/4]).
:- use_module(ciaobld(foreign_custom),
    [package_installed/2, packages_install/2, packages_uninstall/2]).

% A foreign package is referred to as Bundle:Lib, the element Lib of
% the member foreign_dep of Bundle, which implements foreign_dep
% (see bundlehooks_defs.pl); the predicates of this module take that
% reference (Lib below), and use Lib alone (the key) for paths and
% messages

% The datum of the library Bundle:Lib
dep_datum(Bundle:Lib, Datum) :-
    (Bundle as bundledef_config).foreign_dep(Lib, Datum), !.

% A property P of the library (a member of foreign_dep)
dep_prop(Ref, P) :-
    dep_datum(Ref, Datum),
    obj_invoke(Datum, foreign_dep, P).

% The key of the library (its name)
dep_key(_:Lib, Lib).

:- doc(section, "Default options").

%env('CC', gcc).
%env('CXX', 'g++').
env('CFLAGS', '-m32') :- get_arch(Arch), member(Arch, ['i686']).
env('CXXFLAGS', Flag) :- env('CFLAGS', Flag).
env('CPPFLAGS', Flag) :-
    third_party_path(includedir, Path),
    atom_concat(['-I', Path], Flag).
env('LDFLAGS', Flag) :-
    third_party_path(libdir, Path),
    atom_concat(['-L', Path], Flag).
env('LD_LIBRARY_PATH', Path) :-
    third_party_path(libdir, Path).
env('PATH', Paths):-
    getenvstr('PATH', Paths1),
    third_party_path(bindir, Path),
    atom_codes(Path, PathStr),
    append(PathStr, ":"|| Paths1, Paths2),
    atom_codes(Paths, Paths2).

option1(Lib, Opt) :- dep_prop(Lib, option1(Opt)).

option2(Lib, Opt, Val) :- dep_prop(Lib, option2(Opt, Val)).
% (32-bit builds, see env/2; native builds let configure guess the host)
option2(_Lib, host, 'i386-apple-darwin') :-   get_os('DARWIN'), get_arch('i686').
option2(_Lib, host, 'i386-pc-linux') :-   get_os('LINUX'), get_arch('i686').
option2(Lib, prefix, Prefix) :- third_party_path(private(Lib, storedir), Prefix).

:- doc(section, "Paths").

third_party_name_instance(Lib, Id) :-
    dep_prop(Lib, version(Version)),
    dep_key(Lib, Key),
    atom_concat([Key, -, Version], Id).

% The source of Lib: source_url(Platform, TypedURL) for the current
% platform if there is one, else source_url(TypedURL)
source_url(Lib, TypedURL) :-
    get_platform(Platform),
    dep_prop(Lib, source_url(Platform, TypedURL0)), !,
    TypedURL = TypedURL0.
source_url(Lib, TypedURL) :-
    dep_prop(Lib, source_url(TypedURL0)), !,
    TypedURL = TypedURL0.
source_url(Lib, _) :-
    get_platform(Platform),
    dep_key(Lib, Key),
    message(error, ['No source for third-party \'', Key, '\' in platform ', Platform]),
    fail.

% (the same for the checksum)
source_md5(Lib, Sum) :-
    get_platform(Platform),
    dep_prop(Lib, source_md5(Platform, Sum0)), !,
    Sum = Sum0.
source_md5(Lib, Sum) :-
    dep_prop(Lib, source_md5(Sum0)), !,
    Sum = Sum0.

source_tar(Lib, File) :-
    source_url(Lib, TypedURL),
    ( ( TypedURL = tar(URL) ; TypedURL = zip(URL) ) ->
        path_split(URL, _Dir, File)
    ; ( TypedURL = tar(_URL, File0) ; TypedURL = zip(_URL, File0) ) ->
        File = File0
    ; TypedURL = git(_URL, Branch) ->
        dep_key(Lib, Key),
        atom_concat([Key, '-', Branch, '.tgz'], File)
    ; throw(error(bad_foreign_source_url(Lib), foreign_install:source_tar/2))
    ).

% level1(DirId, Base): Paths in level-1 (in third-party prefix)
level1(bindir,     'bin').
level1(includedir, 'include').
level1(libdir,     'lib').
level1(srcdir,     'src').
%
level1(storedir,   'store').
level1(cachedir,   'cache').

% level2(DirId): Paths in level-2 (+ instance name)
level2(srcdir).
level2(storedir).

% level3(DirId, DirId2): Level-3 paths (Level-2 + subdir)
level3(bindir, storedir).
level3(includedir, storedir).
level3(libdir, storedir).

% TODO: add Bundle so that it can go next to build/ for each workspace
:- export(third_party_path/2).
% Level-0 absolute paths (prefix)
third_party_path(prefix, Prefix) :- !,
    % TODO: duplicated in source_tree.pl
    % bundle_workspace(core, Dir) % TODO: Add bundle!
    ciao_root(Dir),
    path_concat(Dir, 'third-party', Prefix).
%
% Level-1 absolute paths
third_party_path(DirId, Path) :- level1(DirId, Base), !,
    third_party_path(prefix, Prefix),
    path_concat(Prefix, Base, Path).
%
% Level-2 absolute paths (contains instance name)
third_party_path(private(Lib, DirId), Path) :- level2(DirId), !,
    third_party_path(DirId, Dir),
    third_party_name_instance(Lib, Instance),
    path_concat(Dir, Instance, Path).
third_party_path(cachetar(Lib), Path) :- !, % tarball path
    third_party_path(cachedir, Dir),
    source_tar(Lib, Source),
    path_concat(Dir, Source, Path).
%
% Level-3 absolute paths (subdirs of level-2)
third_party_path(private(Lib, DirId), Path) :- level3(DirId, DirId2), !,
    third_party_path(private(Lib, DirId2), Prefix),
    level1(DirId, Base),
    path_concat(Prefix, Base, Path).
third_party_path(real_sourcedir(Lib), Path) :- !,
    % (get unique dir inside private(Lib, srcdir)),
    source_url(Lib, TypedURL),
    ( member(TypedURL, [tar(_), tar(_,_), zip(_), zip(_,_)]) ->
        third_party_path(private(Lib, srcdir), PrivateSrcDir),
        directory_files(PrivateSrcDir, List),
        ( member(SourceDir, List), \+ dotdir(SourceDir) -> true
        ; throw(error(empty_source(Lib), foreign_install:third_party_path/2))
        ),
        path_concat(PrivateSrcDir, SourceDir, Path)
    ; member(TypedURL, [git(_, _)]) ->
        third_party_path(private(Lib, srcdir), Path)
    ).

% Relative path to level-3 from level-1 path
%   ../store/INSTANCE/...
third_party_relpath31(private(Lib, DirId), Path) :- level3(DirId, DirId2), !,
    third_party_name_instance(Lib, Instance),
    level1(DirId2, Base2),
    path_concat(Base2, Instance, RelPrefix),
    path_concat('..', RelPrefix, Path_),
    level1(DirId, Base),
    path_concat(Path_, Base, Path).

:- doc(section, "_Aggregates").

% Env: the environment for building Lib: env/2, with the system's copy
% of each dependency of Lib (depends/1 of its block, whose choice is
% system) first: -I P/include in CPPFLAGS, -L P/lib in LDFLAGS and
% P/lib/pkgconfig in PKG_CONFIG_PATH, for its prefix P as detected
% (our own copies are in third-party/, already in env/2)
get_env(Lib, Env) :-
    findall(Var=Value, env(Var, Value), Env0),
    Lib = Bundle:L,
    findall(P, ( foreign_dep_depends(Bundle, L, Ds), member(D, Ds),
                 foreign_dep_choice(Bundle:D, system),
                 foreign_dep_detect(Bundle:D, found(P, _)), P \== unknown ), Ps),
    ( Ps = [] -> Env = Env0
    ; findall(F, (member(P, Ps), path_concat(P, include, Dir), atom_concat('-I', Dir, F)), Is),
      findall(F, (member(P, Ps), path_concat(P, lib, Dir), atom_concat('-L', Dir, F)), Ls),
      findall(Dir, (member(P, Ps), path_concat(P, 'lib/pkgconfig', Dir)), Ks0),
      ( getenvstr('PKG_CONFIG_PATH', Cs), Cs = [_|_] -> atom_codes(K0, Cs), append(Ks0, [K0], Ks)
      ; Ks = Ks0
      ),
      prepend_env('CPPFLAGS', Is, ' ', Env0, Env1),
      prepend_env('LDFLAGS', Ls, ' ', Env1, Env2),
      prepend_env('PKG_CONFIG_PATH', Ks, ':', Env2, Env)
    ).

% Env: Env0 with the values Xs (joined by Sep) before the value of Var
prepend_env(Var, Xs, Sep, Env0, Env) :-
    join_atoms(Xs, Sep, A),
    ( member(Var=V0, Env0) ->
        atom_concat([A, Sep, V0], V),
        replace_env(Env0, Var, V, Env)
    ; Env = [Var=A|Env0]
    ).

replace_env([], _, _, []).
replace_env([Var0=V0|Env0], Var, V, [Var0=V1|Env]) :-
    ( Var0 == Var -> V1 = V ; V1 = V0 ),
    replace_env(Env0, Var, V, Env).

join_atoms([X], _, X) :- !.
join_atoms([X|Xs], Sep, A) :- join_atoms(Xs, Sep, A0), atom_concat([X, Sep, A0], A).

get_config_options(Lib, Options) :-
    findall(Option, (
              option2(Lib, Flag, Value),
              atom_concat(['--', Flag, '=', Value], Option);
              option1(Lib, Flag), atom_concat(['--', Flag], Option)
            ), Options).

:- doc(section, "Commands").

make(Lib, List) :-
    third_party_path(real_sourcedir(Lib), SrcDir),
    get_env(Lib, Env),
    process_call(path(make), List, [ cwd(SrcDir), env(Env), status(0) ]).

mkdir(Dir) :-
    process_call(path(mkdir), ['-p', Dir], [status(0)]).

% Link all files from DirDest to DirSrc using RelativePath.
% Subdirectories from rec_link_dir/1 are created and treated recursively.
link_all_files(DirDest, DirSrc, RelativePath) :-
    file_exists(DirSrc),
    mkdir(DirDest),
    directory_files(DirSrc, Files),
    member(File, Files), \+ dotdir(File),
    path_concat(RelativePath, File, RelFileSrc),
    path_concat(DirSrc, File, FileSrc),
    ( rec_link_dir(File),
      \+ file_property(FileSrc, linkto(_)),
      file_property(FileSrc, type(directory)) ->
        path_concat(DirDest, File, FileDest),
        path_concat('..', RelFileSrc, RelFileSrc2),
        link_all_files(FileDest, FileSrc, RelFileSrc2)
    ; ln(RelFileSrc, DirDest) -> true 
    ; ! 
    ),
    fail.
link_all_files(_, _, _).

ln(FileSrc, DirDest) :-
    process_call(path(ln), ['-s', FileSrc], [cwd(DirDest), status(0)]).

% Undo link_all_files/3
unlink_all_files(DirDest, DirSrc, RelativePath) :-
    file_exists(DirSrc),
    directory_files(DirSrc, Files),
    member(File, Files), \+ dotdir(File),
    path_concat(DirDest, File, FileDest),
    path_concat(RelativePath, File, RelFileSrc),
    file_exists(FileDest),
    ( rec_link_dir(File),
      file_property(FileDest, type(directory)) ->
        path_concat(DirSrc, File, FileSrc),
        path_concat('..', RelFileSrc, RelFileSrc2),
        unlink_all_files(FileDest, FileSrc, RelFileSrc2)
    ; file_property(FileDest, linkto(FileSrc_)),
      FileSrc_ = RelFileSrc,
      delete_file(FileDest) ->
        true
    ; !
    ),
    fail.
unlink_all_files(_, _, _).

% TODO: customize per DirId; treat specially more directories? 
rec_link_dir('pkgconfig').

:- export(clean/1).
clean(Lib) :-
    delete_cachetar(Lib),
    source_clean(Lib).

delete_cachetar(Lib) :-
    Operation = "delete tarball",
    message_start(Lib, Operation),
    third_party_path(cachetar(Lib), Tar),
    ( file_exists(Tar) -> delete_file(Tar) ; true ),
    message_end(Lib, Operation), !.

source_clean(Lib) :-
    Operation = "clean sources",
    message_start(Lib, Operation),
    third_party_path(private(Lib, srcdir), Dir),
    rec_delete_file_nofail(Dir),
    message_end(Lib, Operation),!.

:- export(download/1).
download(Lib) :-
    third_party_path(cachetar(Lib), Tar),
    file_exists(Tar), !.
download(Lib) :-
    Operation = "download tarball",
    message_start(Lib, Operation),
    third_party_path(cachedir, CacheDir), mkdir(CacheDir),
    third_party_path(cachetar(Lib), TarPath),
    source_url(Lib, TypedURL),
    ( member(TypedURL, [tar(URL), tar(URL,_), zip(URL), zip(URL,_)]) ->
        http_get(URL, file(TarPath))
    ; TypedURL = git(URL, Ref) ->
        process_call(path(git),
                     ['archive', '--format', 'tgz', '--remote', URL, '--output', TarPath, Ref],
                     [status(0)])
    ; throw(error(bad_foreign_source_url(Lib), foreign_install:download/1))
    ),
    message_end(Lib, Operation),!.

:- export(decompress_and_patch/1).
decompress_and_patch(Lib) :-
    Operation = "decompress tarball",
    message_start(Lib, Operation),
    third_party_path(private(Lib, srcdir), SrcDir), mkdir(SrcDir),
    third_party_path(cachetar(Lib), TarPath),
    source_url(Lib, TypedURL),
    ( member(TypedURL, [zip(_), zip(_,_)]) ->
        process_call(path(unzip), ['-q', TarPath], [cwd(SrcDir), status(0)])
    ; process_call(path(tar), ['-x', '-f', TarPath], [cwd(SrcDir), status(0)])
    ),
    patch(Lib),
    message_end(Lib, Operation),!.

% (assume patches are local to the bundle root dir)
patch(Lib) :-
    dep_prop(Lib, patch(PatchFile)), !,
    Lib = Bundle:_,
    Operation = "patch source",
    message_start(Lib, Operation),
    bundle_path(Bundle, '.', BundleDir),
    path_concat(BundleDir, PatchFile, PatchFilePath),
    third_party_path(real_sourcedir(Lib), SrcDir),
    process_call(path(patch), ['-p0'], [cwd(SrcDir), stdin(file(PatchFilePath)), status(0)]),
    message_end(Lib, Operation),!.
patch(_).

:- export(checksum/1).
checksum(Lib) :-
    source_md5(Lib, Sum), !,
    Operation = "verify tarball checksum",
    message_start(Lib, Operation),
    third_party_path(cachetar(Lib), TarPath),
    md5sum(TarPath, Sum),
    message_end(Lib, Operation),!.
checksum(_Lib).

:- export(configure/1).
configure(Lib) :-
    Operation = "configure",
    message_start(Lib, Operation),
    get_build_system(Lib, BuildSystem),
    get_env(Lib, Env),
    ( BuildSystem = gnu_build_system ->
        third_party_path(real_sourcedir(Lib), SrcDir),
        update_config_scripts(Lib, SrcDir),
        path_concat(SrcDir, configure, ConfigurePath),
        ( file_exists(ConfigurePath) ->
            true
        ; % No 'configure' script, try call 'autoreconf' ourselves
          process_call(path(autoreconf), ['-i'], [cwd(SrcDir)])
        ),
        get_config_options(Lib, Options),
        process_call(ConfigurePath, Options,
          [cwd(SrcDir), env(Env), status(0)])
    ; BuildSystem = prebuilt ->
        true
    ; BuildSystem = custom ->
        dep_prop(Lib, custom_configure(Env))
    ; dep_key(Lib, Key),
      message(error, ['Unknown build system \'', BuildSystem, '\' for third-party \'', Key, '\'']),
      fail
    ),
    message_end(Lib, Operation),!.

% (property update_config_scripts) The config.guess and config.sub of
% the sources are replaced by the ones of automake, since old copies do
% not know newer platforms (e.g., arm64 macOS)
update_config_scripts(Lib, SrcDir) :-
    dep_prop(Lib, update_config_scripts), !,
    ( catch(process_call(path(automake), ['--print-libdir'],
                         [stdout(line(Cs)), stderr(null), status(0)]), _, fail) ->
        atom_codes(AmDir, Cs)
    ; dep_key(Lib, Key),
      message(error, ['automake is needed to update config.guess and config.sub of \'', Key, '\'']),
      fail
    ),
    ( member(Script, ['config.guess', 'config.sub']),
        path_concat(AmDir, Script, NewScript),
        process_call(path(find), [SrcDir, '-name', Script, '-exec', 'cp', NewScript, '{}', ';'],
                     [status(0)]),
        fail
    ; true
    ).
update_config_scripts(_, _).

:- export(build/1).
build(Lib) :-
    Operation = "build",
    message_start(Lib, Operation),
    get_build_system(Lib, BuildSystem),
    ( BuildSystem = gnu_build_system ->
        make(Lib, []) % (the default target, as in ./configure && make && make install)
    ; BuildSystem = prebuilt ->
        true
    ; BuildSystem = custom ->
        get_env(Lib, Env),
        dep_prop(Lib, custom_build(Env))
    ; dep_key(Lib, Key),
      message(error, ['Unknown build system \'', BuildSystem, '\' for third-party \'', Key, '\'']),
      fail
    ),
    message_end(Lib, Operation),!.

:- export(installed/1).
installed(Lib) :-
    packages_block(Lib, M, Ps), !, % (every package)
    \+ ( member(P, Ps), \+ package_installed(M, P) ).
installed(Lib) :-
    third_party_path(private(Lib, storedir), Dir),
    file_exists(Dir).

% Lib is the packages Ps of the package manager M (they are installed
% where the manager puts them: not in the store, not activated)
packages_block(Bundle:L, M, Ps) :-
    foreign_dep_packages(Bundle, L, M, Ps).

:- export(install/1).
install(Lib) :- Operation = "install",
    installed(Lib), !,
    message_status(Lib, Operation, already_done).
install(Lib) :- Operation = "install",
    message_start(Lib, Operation),
    get_build_system(Lib, BuildSystem),
    ( BuildSystem = gnu_build_system ->
        make(Lib, [install])
    ; BuildSystem = prebuilt ->
        install_prebuilt(Lib)
    ; BuildSystem = custom ->
        get_env(Lib, Env),
        dep_prop(Lib, custom_install(Env))
    ; dep_key(Lib, Key),
      message(error, ['Unknown build system \'', BuildSystem, '\' for third-party \'', Key, '\'']),
      fail
    ),
    fix_install_names(Lib),
    message_end(Lib, Operation),!.

% (build_system(prebuilt)) The unpacked distribution is the package:
% copied to the store; with the property libdir(Dir) its lib/ is a link
% to Dir (e.g., bin); and the links to its shared libraries that an
% installer would make are added (see shlib_links/1)
install_prebuilt(Lib) :-
    third_party_path(real_sourcedir(Lib), SrcDir),
    third_party_path(private(Lib, storedir), StoreDir),
    mkdir(StoreDir),
    atom_concat(SrcDir, '/.', SrcDirContents), % (its contents, for cp -R)
    process_call(path(cp), ['-R', SrcDirContents, StoreDir], [status(0)]),
    ( dep_prop(Lib, libdir(Dir)) ->
        process_call(path(ln), ['-s', Dir, lib], [cwd(StoreDir), status(0)])
    ; true
    ),
    shlib_links(Lib).

% (macOS) The libraries of Lib are identified as @rpath/<name>, <name>
% from their own install name (and so are their references to each
% other), so that whatever links them finds them through its
% rpaths (see use_foreign_library_dir/1) and not by their absolute
% install path; re-signed (ad hoc), since editing them invalidates their
% signature
fix_install_names(Lib) :-
    get_os('DARWIN'), !,
    third_party_path(private(Lib, libdir), LibDir),
    directory_files(LibDir, Fs),
    findall(F-Id, ( member(F0, Fs), atom_concat(_, '.dylib', F0),
                    path_concat(LibDir, F0, F),
                    \+ file_property(F, linkto(_)),
                    install_name(F, Id) ), Libs),
    findall(['-change', Id, R], (member(_-Id, Libs), rpath_name(Id, R)), Changes0),
    flatten(Changes0, Changes),
    ( member(F-Id, Libs),
        rpath_name(Id, NewId),
        append(['-id', NewId|Changes], [F], Args),
        process_call(path(install_name_tool), Args, [stderr(null), status(0)]),
        process_call(path(codesign), ['-f', '-s', '-', F], [stderr(null), status(0)]),
        fail
    ; true
    ).
fix_install_names(_).

% Install name of the library F (otool -D prints "F:" and the name)
install_name(F, Id) :-
    process_call(path(otool), ['-D', F], [stdout(string(Cs)), status(0)]),
    append(Cs1, "\n", Cs),
    append(_, [0'\n|IdCs], Cs1), \+ member(0'\n, IdCs), !,
    atom_codes(Id, IdCs).

% The links to the shared libraries of Lib that are missing, as an
% installer (or ldconfig) makes them: the name that is loaded (the
% install name on macOS, the soname otherwise) and the unversioned name
% used when linking (lib<name>.dylib, lib<name>.so)
shlib_links(Lib) :-
    third_party_path(private(Lib, libdir), LibDir),
    directory_files(LibDir, Fs),
    ( member(F, Fs), shlib_file(F),
        path_concat(LibDir, F, Path),
        \+ file_property(Path, linkto(_)),
        ( loaded_name(Path, Loaded) -> missing_link(LibDir, F, Loaded) ; true ),
        dev_name(F, Dev),
        missing_link(LibDir, F, Dev),
        fail
    ; true
    ).

shlib_file(F) :- get_os('DARWIN'), !, atom_concat(_, '.dylib', F).
shlib_file(F) :- atom_concat(_, '.so', F), !.
shlib_file(F) :- atom_codes(F, Cs), append(_, ".so."||_, Cs), !.

loaded_name(Path, Name) :- get_os('DARWIN'), !,
    install_name(Path, Id),
    path_basename(Id, Name).
loaded_name(Path, Name) :- % (soname, from readelf -d)
    process_call(path(readelf), ['-d', Path], [stdout(string(Cs)), status(0)]),
    append(_, "(SONAME)"||Cs1, Cs),
    append(_, "["||Cs2, Cs1),
    append(NameCs, "]"||_, Cs2), !,
    atom_codes(Name, NameCs).

dev_name(F, Dev) :-
    atom_codes(F, Cs),
    append(BaseCs, "."||_, Cs), \+ member(0'., BaseCs), !,
    atom_codes(Base, BaseCs),
    ( get_os('DARWIN') -> Ext = '.dylib' ; Ext = '.so' ),
    atom_concat(Base, Ext, Dev).

missing_link(Dir, Target, Name) :-
    ( Name = Target -> true
    ; path_concat(Dir, Name, Path), file_exists(Path) -> true
    ; process_call(path(ln), ['-s', Target, Name], [cwd(Dir), status(0)])
    ).

rpath_name(Id, Name) :-
    path_basename(Id, Base),
    atom_concat('@rpath/', Base, Name).

:- export(activated/1).
% Lib is activated if there is at least one linked file (see activate/1)
% (NOTE: assume that activation links at least one file at base directory)
activated(Lib) :-
    packages_block(Lib, _, _), !,
    installed(Lib).
activated(Lib) :-
    ( DirId = bindir ; DirId = libdir ; DirId = includedir ),
    third_party_path(DirId, Dir), third_party_path(private(Lib, DirId), PrivDir),
    file_exists(Dir), file_exists(PrivDir),
    % 
    directory_files(PrivDir, PrivFiles),
    member(PrivFile, PrivFiles), \+ dotdir(PrivFile),
    path_concat(PrivDir, PrivFile, PrivFileAbs),
    \+ file_property(PrivFileAbs, linkto(_)),
    \+ file_property(PrivFileAbs, type(directory)),
    %
    path_concat(Dir, PrivFile, File),
    file_exists(File),
    !.

:- export(activate/1).
activate(Lib) :-
    packages_block(Lib, _, _), installed(Lib), !,
    message_status(Lib, "activate", already_done).
activate(Lib) :- Operation = "activate",
    installed(Lib), activated(Lib), !,
    message_status(Lib, Operation, already_done).
activate(Lib) :-
    Operation = "activate",
    message_start(Lib, Operation),
    %
    ( installed(Lib) -> true; install(Lib) ),
    %
    third_party_link(Lib, bindir),
    third_party_link(Lib, libdir),
    third_party_link(Lib, includedir),
    %
    message_end(Lib, Operation), !.
    
:- export(deactivate/1).
deactivate(Lib) :- Operation = "deactivate library",
    ( packages_block(Lib, _, _) ; \+ installed(Lib) ; \+ activated(Lib) ), !,
    message_status(Lib, Operation, already_done).
deactivate(Lib) :- Operation = "deactivate",
    message_start(Lib, Operation),
    %
    third_party_unlink(Lib, bindir),
    third_party_unlink(Lib, libdir),
    third_party_unlink(Lib, includedir),
    %
    message_end(Lib, Operation), !.

third_party_link(Lib, DirId) :-
    PrivDirId = private(Lib, DirId),
    third_party_path(DirId, Dir),
    third_party_path(PrivDirId, PrivDir),
    third_party_relpath31(PrivDirId, RelativePrivDir),
    link_all_files(Dir, PrivDir, RelativePrivDir).

third_party_unlink(Lib, DirId) :-
    PrivDirId = private(Lib, DirId),
    third_party_path(DirId, Dir),
    third_party_path(PrivDirId, PrivDir),
    third_party_relpath31(PrivDirId, RelativePrivDir),
    unlink_all_files(Dir, PrivDir, RelativePrivDir).

:- export(uninstall/1).
uninstall(Lib) :-
    packages_block(Lib, M, Ps), !,
    Operation = "uninstall",
    message_start(Lib, Operation),
    packages_uninstall(M, Ps),
    message_end(Lib, Operation).
uninstall(Lib) :- Operation = "uninstall",
    (\+ installed(Lib)), !,
    message_status(Lib, Operation, already_done).
uninstall(Lib) :- Operation = "uninstall",
    message_start(Lib, Operation),
    %
    ( activated(Lib) -> deactivate(Lib) ; true ),
    third_party_path(private(Lib, storedir), Path),
    rec_delete_file_nofail(Path),
    delete_cachetar(Lib),
    %
    message_end(Lib, Operation), !.
    
:- export(auto_install/2).
% Auto-install (if needed) and activate the library Lib of Bundle,
% after those of its dependencies whose choice is own
auto_install(Bundle, Lib0) :-
    deps_of(Bundle, Lib0, Ds),
    install_own_deps(Ds, Bundle),
    Lib = Bundle:Lib0,
    auto_install_(Lib).

deps_of(Bundle, L, Ds) :-
    ( foreign_dep_depends(Bundle, L, Ds0) -> Ds = Ds0 ; Ds = [] ).

% Auto-install first the dependencies of a library whose choice is own
install_own_deps([], _).
install_own_deps([D|Ds], Bundle) :-
    ( foreign_dep_choice(Bundle:D, own) -> auto_install(Bundle, D) ; true ),
    install_own_deps(Ds, Bundle).

:- export(foreign_deps_install/1).
% Auto-install (if needed) and activate every foreign dependency of
% Bundle whose choice is own, once each, after its dependencies
foreign_deps_install(Bundle) :-
    findall(L, foreign_dep_choice(Bundle:L, own), Ls),
    ( Ls = [] -> true
    ; cmd_message(Bundle, "foreign dependencies", []),
      install_all(Ls, Bundle, [], _)
    ).

% (Done: those already installed and activated)
install_all([], _, Done, Done).
install_all([L|Ls], Bundle, Done0, Done) :-
    install_one(L, Bundle, Done0, Done1),
    install_all(Ls, Bundle, Done1, Done).

install_one(L, _, Done, Done) :- member(L, Done), !.
install_one(L, Bundle, Done0, [L|Done1]) :-
    deps_of(Bundle, L, Ds),
    findall(D, (member(D, Ds), foreign_dep_choice(Bundle:D, own)), Os),
    install_all(Os, Bundle, Done0, Done1),
    auto_install_(Bundle:L).

% ---------------------------------------------------------------------------
% The store record: the store entry of a library (third-party/store/
% <lib>-<version>) is shared by the bundles with a block of that name
% and version; FOREIGN_DEP in it records the bundle that installed it
% and the properties of its block that affect the build, so that a
% block with other properties is not given that build

store_record_file(Lib, File) :-
    third_party_path(private(Lib, storedir), Dir),
    path_concat(Dir, 'FOREIGN_DEP', File).

% Ps: the properties of the block of Lib that affect its build
% (sorted)
build_props(Lib, Ps) :-
    findall(P, ( member(P, [source_url(_), source_url(_, _), source_md5(_),
                            source_md5(_, _), patch(_), build_system(_),
                            option1(_), option2(_, _), libdir(_),
                            update_config_scripts]),
                 dep_prop(Lib, P) ), Ps0),
    sort(Ps0, Ps).

write_store_record(Lib) :-
    Lib = Bundle:_,
    build_props(Lib, Ps),
    store_record_file(Lib, File),
    open(File, write, S),
    writeq(S, foreign_dep(Bundle, Ps)), write(S, '.'), nl(S),
    close(S).

:- export(store_record/2).
% R: the store record of Lib, record(Bundle, Ps), or none (installed
% before the records, or not installed)
store_record(Lib, R) :-
    store_record_file(Lib, File),
    ( file_exists(File) ->
        open(File, read, S), read(S, T), close(S),
        ( T = foreign_dep(B, Ps) -> R = record(B, Ps) ; R = none )
    ; R = none
    ).

:- export(store_record_mismatch/2).
% The store entry of Lib was built for another block: Missing (in the
% block, not in the record) and Extra (in the record, not in the block)
store_record_mismatch(Lib, mismatch(B, Missing, Extra)) :-
    store_record(Lib, record(B, Ps)),
    build_props(Lib, Ps1),
    Ps1 \== Ps,
    findall(P, (member(P, Ps1), \+ member(P, Ps)), Missing),
    findall(P, (member(P, Ps), \+ member(P, Ps1)), Extra).

check_store_record(Lib) :-
    ( store_record_mismatch(Lib, mismatch(B, Missing, Extra)) ->
        Lib = _:L,
        third_party_name_instance(Lib, Id),
        throw(error_msg("~w in third-party/store was built for ~w.~w with other properties (missing there: ~w; extra there: ~w); uninstall it (ciao foreign:uninstall ~w.~w) or make the blocks agree",
                        [Id, B, L, Missing, Extra, B, L]))
    ; true
    ).

auto_install_(Lib) :-
    packages_block(Lib, M, Ps), !,
    ( installed(Lib) -> message_status(Lib, "install", already_done)
    ; packages_install(M, Ps)
    ).
auto_install_(Lib) :-
    \+ installed(Lib), !,
    % Fetch source
    source_clean(Lib),
    download(Lib),
    checksum(Lib),
    decompress_and_patch(Lib),
    % Configure, build, and install
    configure(Lib),
    build(Lib),
    install(Lib),
    write_store_record(Lib),
    % Activate (the downloaded source stays in the cache, for a
    % reinstall without the network, until uninstall/1 or clean/1)
    activate(Lib).
auto_install_(Lib) :-
    check_store_record(Lib),
    activate(Lib).

get_build_system(Lib, BuildSystem) :-
    ( dep_prop(Lib, build_system(BuildSystem0)) ->
        BuildSystem = BuildSystem0
    ; BuildSystem = unknown
    ).

:- doc(section, "_Utils").

:- doc(bug, "We use our system recursive, because the one available in
   the system pollutes the atom table.").

% TODO: merge
rec_delete_file_nofail(FILE) :-
    process_call(path(rm), ['-Rf', FILE], [status(0)]).

% TODO: merge with normal_message
message_status(Lib, Msg, Status) :-
    % message(user, ['**',  ' ', Lib, ' ', 'auto', ' ', 'installation', ':', ' ', $$(Msg), ' ', [Status], ' ', '**']).
    dep_key(Lib, Key),
    message(user, ['   ', Key, ' auto-installation', ':', ' ', $$(Msg), ' (', Status, ')']).
    
message_start(Lib, Msg) :- message_status(Lib, Msg, start).
message_start(Lib, Msg) :- message_status(Lib, Msg, fail), fail.

message_end(Lib, Msg) :- message_status(Lib, Msg, completed).
    
dotdir('.').
dotdir('..').


