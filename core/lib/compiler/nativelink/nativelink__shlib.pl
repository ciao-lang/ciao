:- module(nativelink__shlib, [], [assertions, fsyntax, hiord]).

:- doc(title, "Native link: shared libraries (references, closure, relocation)").
:- doc(author, "The Ciao Development Team").

:- doc(module, "Reading and rewriting how shared libraries refer to
   each other, for the foreign dependencies installed in
   @tt{third-party/} (by the builder, @tt{ciaobld(foreign_install)}) and for directories
   that are copied to other machines (see @lib{nativelink__foreign}):

   @begin{itemize}
   @item the references of a library to others, resolved to files as
     the dynamic loader does (macOS: @tt{@@rpath}, @tt{@@loader_path}
     against the @tt{LC_RPATH} entries of the library; Linux:
     @tt{ldd}; Windows: PE imports read by @tt{objdump}), and their
     transitive closure;
   @item the classification of a library: a library provided by the
     system (the base list of @tt{/usr/lib} and
     @tt{/System} on macOS, and on Linux a list in the manner of the
     @em{manylinux} policy; Windows also uses the engine DLL installed
     with Ciao), ours (under the Ciao root or a
     workspace), or other;
   @item relocation of a copied library: its name @tt{@@rpath/Base},
     its references to the other copies as @tt{@@rpath/Base}, and a
     single rpath, the directory of the library (@tt{@@loader_path},
     @tt{$ORIGIN} with @apl{patchelf}); macOS libraries are signed
     again (ad hoc).
   @end{itemize}").

:- use_module(library(lists), [member/2, append/3]).
:- use_module(library(aggregates), [findall/3]).
:- use_module(library(process), [process_call/3]).
:- use_module(library(pathnames),
    [path_split/3, path_concat/3, path_norm/2, path_is_relative/1,
     path_basename/2, path_is_basename/1]).
:- use_module(library(system),
    [extract_paths/2, file_exists/1, file_property/2, find_executable/2,
     getenvstr/2]).
:- use_module(library(compiler/nativelink/eng_defs), [get_engine_dir/2]).
:- use_module(engine(system_info), [get_os/1, get_platform/1]).
:- use_module(engine(stream_basic), [fixed_absolute_file_name/3]).
:- use_module(engine(internals), [ciao_root/1, ciao_path/1]).

% ---------------------------------------------------------------------------
:- doc(section, "References").

:- export(shlib_refs/2).
% Refs: the references of the shared library (or executable) F to other
% shared libraries, as Ref-File (Ref as written in F, File the file it
% resolves to, or not_found)
shlib_refs(F, Refs) :-
    get_os('DARWIN'), !,
    process_call(path(otool), ['-L', F], [stdout(atmlist(Xs)), status(0)]),
    Xs = [_|Xs2], % (the first line is the file)
    install_name_or_none(F, Id),
    Rpaths = ~shlib_rpaths(F),
    findall(Ref-File,
            ( member(X, Xs2),
              atom_codes(X, Cs),
              Cs = [0'\t|Cs0],
              append(RefCs, " (compatibility"||_, Cs0),
              atom_codes(Ref, RefCs),
              Ref \== Id, % (itself)
              resolve_ref(Ref, F, Rpaths, File) ),
            Refs).
shlib_refs(F, Refs) :-
    get_os('LINUX'), !,
    % (ldd: every library loaded with F, transitively, resolved; with
    % its stderr, see ldd_ref/3)
    process_call(path(ldd), [F],
                 [stdout(atmlist(Xs)), stderr(stdout), status(_)]),
    findall(Ref-File, ( member(X, Xs), ldd_ref(X, Ref, File) ), Refs).
shlib_refs(F, Refs) :-
    get_os('Win32'), !,
    fixed_absolute_file_name(F, '.', Path),
    path_split(Path, Dir, _),
    process_call(path(objdump), ['-p', Path],
                 [env(['LC_ALL'='C']), stdout(atmlist(Lines))]),
    findall(Ref-File,
            ( member(Line, Lines),
              atom_codes(Line, Cs),
              pe_import(Cs, Name),
              atom_codes(Ref, Name),
              win32_dll_key(Ref, Key),
              \+ win32_api_set(Key),
              win32_resolve_ref(Dir, Ref, Key, File) ),
            Refs).
shlib_refs(_, _) :-
    get_os(OS),
    throw(error(os_not_supported(OS), shlib_refs/2)).

% Ref-File for a line X of the output of ldd: "\tRef => File (0x...)"
% or "\tRef => not found" (glibc), or, from its stderr, "Error loading
% shared library Ref: Reason (needed by Lib)" (musl, e.g., in Alpine
% Linux, which reports so, and only so, a library not found); it fails
% for the other lines, e.g., "Error relocating Lib: Sym: symbol not
% found" of musl, for each symbol that a library takes from the
% executable that loads it (as the libraries of foreign code take from
% the engine), which glibc does not report
ldd_ref(X, Ref, File) :-
    atom_codes(X, Cs),
    ldd_ref_(Cs, RefCs, File),
    atom_codes(Ref, RefCs).

ldd_ref_("Error loading shared library "||Cs, RefCs, not_found) :-
    append(RefCs, ": "||_, Cs), !.
ldd_ref_([0'\t|Cs], RefCs, File) :-
    append(RefCs, " => "||Cs1, Cs),
    ( append("not found"||_, _, Cs1) -> File = not_found
    ; append(FileCs, " (0x"||_, Cs1), FileCs \== "",
      atom_codes(File, FileCs)
    ).

pe_import([C|Cs], Name) :-
    ( C = 0'  ; C = 0'\t ), !,
    pe_import(Cs, Name).
pe_import("DLL Name: "||Name, Name) :-
    Name = [_|_].

% Windows resolves API set contracts when loading a PE image.
win32_api_set(Name) :- atom_concat('api-ms-', _, Name), !.
win32_api_set(Name) :- atom_concat('ext-ms-', _, Name).

win32_resolve_ref(Dir, Ref, Key, File) :-
    ( Key == 'libciaoengine.dll', win32_engine_dll(EngineDLL) ->
        File = EngineDLL
    ; path_is_basename(Ref),
      win32_search_dll_dir(Dir, SearchDir),
      path_concat(SearchDir, Ref, Candidate),
      file_exists(Candidate),
      \+ file_property(Candidate, type(directory)) ->
        fixed_absolute_file_name(Candidate, '.', File)
    ; File = not_found
    ).

win32_search_dll_dir(Dir, Dir).
win32_search_dll_dir(_, Dir) :- win32_system_dir(Dir).
win32_search_dll_dir(_, Dir) :-
    getenvstr('PATH', Cs),
    atom_codes(Path, Cs),
    extract_paths(Path, Dirs),
    member(Dir, Dirs).

win32_system_dir(Dir) :-
    getenvstr('SystemRoot', Cs),
    atom_codes(Path, Cs),
    fixed_absolute_file_name(Path, '.', Root),
    ( path_concat(Root, 'System32', Dir) ; Dir = Root ).

win32_engine_dll(File) :-
    get_platform(Platform),
    get_engine_dir(Platform, Dir),
    path_concat(Dir, 'libciaoengine.dll', File),
    file_exists(File).

% Compare the ASCII part of Windows DLL names and paths without case.
win32_dll_key(Name, Key) :-
    atom_codes(Name, Cs),
    win32_lower_codes(Cs, Lower),
    atom_codes(Key, Lower).

win32_lower_codes([], []).
win32_lower_codes([C|Cs], [L|Ls]) :-
    ( C >= 0'A, C =< 0'Z -> L is C + 32 ; L = C ),
    win32_lower_codes(Cs, Ls).

install_name_or_none(F, Id) :-
    ( install_name(F, Id0) -> Id = Id0 ; Id = none ).

% File: the reference Ref of F, with its rpaths Rpaths, resolved (macOS)
resolve_ref(Ref, F, Rpaths, File) :-
    path_split(F, Dir, _),
    ( atom_concat('@rpath/', Rel, Ref) ->
        ( member(R, Rpaths),
          subst_loader(R, Dir, RDir),
          path_concat(RDir, Rel, File0), path_norm(File0, File1),
          file_exists(File1) ->
            File = File1
        ; File = not_found
        )
    ; atom_concat('@loader_path/', Rel, Ref) ->
        path_concat(Dir, Rel, File0), path_norm(File0, File)
    ; atom_concat('@executable_path/', _, Ref) ->
        File = not_found % (relative to an executable we do not know)
    ; File = Ref
    ).

subst_loader(R, Dir, RDir) :-
    ( atom_concat('@loader_path', Rest, R) -> atom_concat(Dir, Rest, RDir)
    ; RDir = R
    ).

:- export(shlib_rpaths/2).
% Rs: the rpaths of the shared library F (macOS, LC_RPATH; [] elsewhere)
shlib_rpaths(F, Rs) :-
    get_os('DARWIN'), !,
    process_call(path(otool), ['-l', F], [stdout(atmlist(Xs)), status(0)]),
    findall(R, ( append(_, [X1, _, X3|_], Xs),
                 atom_concat(_, 'cmd LC_RPATH', X1),
                 atom_codes(X3, Cs),
                 append(_, "path "||Cs1, Cs),
                 append(RCs, " (offset"||_, Cs1),
                 atom_codes(R, RCs) ), Rs).
shlib_rpaths(_, []).

:- export(install_name/2).
% The install name of the library F (macOS; otool -D prints "F:" and
% the name)
install_name(F, Id) :-
    process_call(path(otool), ['-D', F], [stdout(string(Cs)), status(0)]),
    append(Cs1, "\n", Cs),
    append(_, [0'\n|IdCs], Cs1), \+ member(0'\n, IdCs), !,
    atom_codes(Id, IdCs).

% ---------------------------------------------------------------------------
:- doc(section, "Closure and classification").

:- export(shlib_closure/2).
% Ls: the libraries that the files Fs need, transitively (without Fs), as
% lib(File, Kind) (Kind: base, ours, other, or not_found(Ref)), each once
shlib_closure(Fs, Ls) :-
    closure_(Fs, Fs, [], Ls0),
    Ls = Ls0.

% (Seen: files visited; Acc: libraries found)
closure_([], _, Acc, Acc).
closure_([F|Fs], Seen, Acc, Ls) :-
    shlib_refs(F, Refs),
    new_libs(Refs, Seen, Acc, News, Acc1),
    append(Seen, News, Seen1),
    findall(N, ( member(N, News), shlib_kind(N, K), K \== base ), Next),
    append(Fs, Next, Fs1),
    closure_(Fs1, Seen1, Acc1, Ls).

new_libs([], _, Acc, [], Acc).
new_libs([Ref-File|Rs], Seen, Acc0, News, Acc) :-
    ( File == not_found ->
        ( member(lib(not_found(Ref), _), Acc0) -> Acc1 = Acc0
        ; append(Acc0, [lib(not_found(Ref), not_found(Ref))], Acc1)
        ),
        News = News1
    ; member(File, Seen) -> Acc1 = Acc0, News = News1
    ; member(lib(File, _), Acc0) -> Acc1 = Acc0, News = News1
    ; shlib_kind(File, K),
      append(Acc0, [lib(File, K)], Acc1),
      News = [File|News1]
    ),
    new_libs(Rs, Seen, Acc1, News1, Acc).

:- export(shlib_kind/2).
% K: base (provided by the platform or the Windows engine), ours (under
% the Ciao root or a workspace) or other
shlib_kind(File, K) :-
    ( base_lib(File) -> K = base
    ; our_lib(File) -> K = ours
    ; K = other
    ).

base_lib(File) :-
    get_os('DARWIN'), !,
    ( atom_concat('/usr/lib/', _, File) ; atom_concat('/System/', _, File) ), !.
base_lib(File) :-
    get_os('LINUX'), !,
    path_basename(File, Base),
    member(B, ['linux-vdso.so', 'ld-linux', 'libc.so', 'libm.so',
               'libdl.so', 'librt.so', 'libpthread.so', 'libutil.so',
               'libresolv.so', 'libnsl.so', 'libgcc_s.so', 'libstdc++.so',
               'libcrypt.so']),
    atom_concat(B, _, Base), !.
base_lib(File) :-
    get_os('Win32'), !,
    ( win32_engine_dll(EngineDLL),
      win32_dll_key(EngineDLL, Key),
      win32_dll_key(File, Key)
    ; path_split(File, Dir, _),
      win32_system_dir(SystemDir),
      win32_dll_key(SystemDir, Key),
      win32_dll_key(Dir, Key)
    ), !.

our_lib(File) :-
    lib_path_key(File, FileKey),
    ( ciao_root(Dir) ; ciao_path(Dir) ),
    lib_path_key(Dir, DirKey),
    atom_concat(DirKey, Rest, FileKey), atom_concat('/', _, Rest), !.

lib_path_key(Path, Key) :-
    ( get_os('Win32') -> win32_dll_key(Path, Key) ; Key = Path ).

% ---------------------------------------------------------------------------
:- doc(section, "Relocation").

:- export(shlib_relocate/3).
% Rewrite the copy F of a shared library so that it is found, and finds
% the other copies, in its own directory: Changes are Ref-Base, its
% references Ref to the libraries copied as Base (macOS: its name
% @rpath/Base(F), each Ref as @rpath/Base, its rpaths replaced by
% @loader_path, signed again; Linux: its rpath $ORIGIN, as DT_RPATH, if
% it needs another copy: its references are by SONAME, unchanged).
% Keep: directories that stay in its rpaths, after those (of the
% libraries it refers to by search and that are not copied)
shlib_relocate(F, Changes, Keep) :-
    get_os('DARWIN'), !,
    path_basename(F, FBase),
    % (no ~ in a findall template: it is evaluated before the findall)
    findall(['-change', Ref, New], ( member(Ref-Base, Changes),
                                     atom_concat('@rpath/', Base, New) ), Cs0),
    shlib_rpaths(F, Rs),
    findall(['-delete_rpath', R], member(R, Rs), Ds0),
    flatten2(Cs0, Cs), flatten2(Ds0, Ds),
    append(['-id', ~atom_concat('@rpath/', FBase)|Cs], Ds, Args0),
    findall(['-add_rpath', D], member(D, ['@loader_path'|Keep]), As0),
    flatten2(As0, As),
    append(Args0, As, Args1), append(Args1, [F], Args),
    process_call(path(install_name_tool), Args, [stderr(null), status(0)]),
    shlib_resign(F).
shlib_relocate(_F, [], _Keep) :-
    get_os('LINUX'), !. % (its rpath, unchanged, still finds those in Keep)
shlib_relocate(F, _Changes, Keep) :-
    get_os('LINUX'), !,
    ( find_executable(patchelf, _) -> true
    ; throw(error_msg("patchelf is needed to relocate ~w (install it, e.g., apt install patchelf)", [F]))
    ),
    rpath_value(['$ORIGIN'|Keep], RPath),
    process_call(path(patchelf), ['--force-rpath', '--set-rpath', RPath, F], [status(0)]).
shlib_relocate(_, _, _) :-
    % PE imports keep their names. The loader searches beside the module.
    get_os('Win32'), !.
shlib_relocate(_, _, _) :-
    get_os(OS),
    throw(error(os_not_supported(OS), shlib_relocate/2)).

:- export(shlib_resign/1).
% (macOS) sign F again (ad hoc), since editing it invalidates its
% signature (arm64 refuses to load it otherwise)
shlib_resign(F) :-
    ( get_os('DARWIN') ->
        process_call(path(codesign), ['-f', '-s', '-', F], [stderr(null), status(0)])
    ; true
    ).

% (Ds separated by :)
rpath_value([D], D) :- !.
rpath_value([D|Ds], V) :- rpath_value(Ds, V0), atom_concat(D, ':', V1), atom_concat(V1, V0, V).

flatten2([], []).
flatten2([L|Ls], Xs) :- append(L, Xs0, Xs), flatten2(Ls, Xs0).
