:- module(exemaker,
        [make_exec/2,
         make_archive/2,
         make_car/2,
         dynamic_all/0],
        [assertions, define_flag, datafacts]).

:- use_module(library(aggregates), [findall/3]).

:- use_module(library(compiler/c_itf),
        [handle_exc/1,
         itf_hash_now/2,
         process_file/7,
         process_files_from/7,
         false/1,
         make_po_file/1,
         base_name/2,
         file_data/3,
         module_error/1,
         defines_module/2,
         cleanup_c_itf_data/0,
         processed/2,
         get_file_itf/3,
         make_gluecode/1,
         exports/5,
         decl/2,
         load_compilation_module/1,
         lib_rel/2,
         boot_base/1]).
:- use_module(library(compiler/file_buffer)).
:- use_module(engine(stream_basic)).
:- use_module(engine(io_basic)).
:- use_module(engine(messages_basic), [message/2]).
:- use_module(engine(runtime_control), [current_prolog_flag/2, set_prolog_flag/2]).
:- use_module(engine(internals),
        [po_filename/2,
            so_filename/2,
            itf_filename/2,
            '$fast_write_hash'/2,
            '$push_qlinfo'/0,
            '$pop_qlinfo'/0,
            '$qread'/2]).
:- use_module(library(system),
        [file_exists/1,
            modif_time0_us/2,
            mktemp_in_tmp/2,
            winpath/2,
            set_exec_mode/2,
            delete_file/1,
            file_property/2,
            fmode/2,
            chmod/2]).
:- use_module(library(lists), [append/3, length/2, member/2, contains1/2]).
:- use_module(library(sort), [sort/2]).
:- use_module(engine(internals), [ciao_root/1, '$bundle_alias_path'/3, '$bundle_srcdir'/2, find_pl_filename/4]).
:- use_module(library(pathnames), [path_concat/3, path_get_relative/3]).
:- use_module(engine(system_info), [get_platform/1, get_os/1]).
:- use_module(library(compiler/nativelink/eng_defs),
    [get_engine_file/2, get_engine_base_dir/1, path_under/3, rel_eng_path/4]).
:- use_module(library(compiler/pl2wam)).

:- use_module(library(ctrlcclean), [delete_on_ctrlc/2]).
:- use_module(engine(internals),   [module_concat/3]).
:- use_module(library(compiler/build_foreign_interface)). % JFMC

% Extension for ciao executables in Win32
:- include(win_exec_ext).

define_flag(executables, [static, eagerload], eagerload).
define_flag(check_libraries, [on, off], off).
% The prefix of executables (before the bytecode): header (a script
% that runs the engine on the executable), engine (the engine binary,
% for a self-contained executable, see exec_target) or none (run as
% `ciaoengine ARGS -C -b Exec`)
define_flag(exec_prefix, [header, engine, none], header).
% The engine configuration for exec_prefix=engine
% (see eng_defs:eng_cfg/2 for possible values)
define_flag(exec_target, atom, none).
% The foreign libraries of the modules included in an executable (for
% this platform) are copied, with the shared libraries they need, into
% this directory, relative to the one of the executable (with symbolic
% links resolved), and loaded from there (see
% nativelink__foreign)
define_flag(foreign_libdir, atom, lib).
% The directory of the engine that the executable runs on, whose boot
% archive it includes or embeds ('' for the one of this build, see
% get_engine_base_dir/1; a program car, its own, see nativelink__car)
define_flag(exec_engine_dir, atom, '').
% A library instead of an executable (none, static or shared; see
% nativelink__foreign): its bytecode in a section, its foreign
% code linked in, and the engine too for exec_prefix=engine (-S)
define_flag(exec_lib, [none, static, shared], none).
% The libraries of the system that those need (not ours, and not the
% OS's base ones, never copied): referred to where they are (refer), or
% copied and relocated as ours (copy; see nativelink__foreign)
define_flag(system_libs, [refer, copy], refer).
% How a standalone executable for this platform (exec_prefix=engine)
% embeds its bytecode: section (linked, with the C toolchain, with the
% engine library and the foreign code of its modules; see
% nativelink__foreign) or tail (appended to a copy of the
% engine executable; the foreign code in foreign_libdir)
define_flag(exec_po_embed, [section, tail], section).

make_exec(Files, ExecName) :-
    catch(make_exec_prot(Files, ExecName), Error, handle_exc(Error)).

make_exec_prot(Files, ExecName) :-
    check_po_embed,
    process_files_from(Files, po, any,
        treat_file, stopOnlib, skipOnlib, redo_po),
    \+ current_fact(module_error(_)),
    ensure_interfaces,
    Files = [MainFile|_],
    base_name(MainFile, Base),
    defines_module(Base, Module),
    get_file_itf(1, Base, any), % (its exports, see maingoal/4)
    compute_main_def(Module, Base, MainDef),
    current_prolog_flag(executables, ExecMode),
    use_boot_archive(ExecMode),
    findall(B, (member(F, Files), base_name(F, B)), StaBases),
    compute_objects_loads(ExecMode, StaBases, ExecFiles0, InitLoads),
    archive_mark(ExecFiles0, ExecFiles),
    create_init(Module, ExecMode, MainDef, InitLoads, InitFile),
    ( current_prolog_flag(exec_lib, Kind), Kind \== none ->
        create_image(Kind, ExecName, Base, InitFile, ExecFiles)
    ; linked_exec ->
        file_data(Base, PlName, _),
        get_os(OS),
        resolve_execname(ExecName, Base, PlName, OS),
        create_image(exec, ExecName, Base, InitFile, ExecFiles)
    ; create_exec(ExecName, Base, InitFile, ExecFiles),
      create_interfaces, % JFMC
      standalone_after_link(ExecName)
    ),
    !,
    cleanup_boot_archive,
    delete_temp,
    cleanup_c_itf_data.
make_exec_prot(_, _) :-
    message(user, '{Executable generation aborted}'),
    retractall_fact(needs_interface(_, _)), % JFMC
    retractall_fact(skipped_lib(_)),
    cleanup_boot_archive,
    cleanup_c_itf_data,
    % (ciaoc exits with status 1; ignored if there is no handler)
    send_signal(compilation_error, _).

% ---------------------------------------------------------------------------
%! # Bytecode archives

% ArchName: a bytecode archive of everything that Files (the boot
% program of an engine, not packed itself) reach, as a static link,
% with no header, no main and no initialization of its own: a version,
% then '$archive'(Hash, Mods, OwnMods), then their .po.  Mods are the
% boot modules (boot_base/1), sorted, which every engine's archive has
% and executables are linked against; OwnMods the others, the
% engine's own (e.g., the runtime of the WebAssembly engine); each is
% m(Bundle, Rel, Module, ItfHash) (its interface hash, see
% itf_hash_now/2), and Hash is that of Mods only, so that an executable
% runs on any engine whose boot modules have those interfaces.  The
% engine loads it when an executable says so (include_archive() in
% eng_start.c).  Modules with foreign code are not supported.
make_archive(Files, ArchName) :-
    catch(make_archive_prot(Files, ArchName), Error, handle_exc(Error)).

make_archive_prot(Files, ArchName) :-
    current_prolog_flag(executables, Mode),
    set_prolog_flag(executables, static),
    ( make_archive_(Files, ArchName) -> Ok = yes ; Ok = no ),
    set_prolog_flag(executables, Mode),
    Ok = yes,
    !,
    delete_temp,
    cleanup_c_itf_data.
make_archive_prot(_, _) :-
    message(user, '{Archive generation aborted}'),
    delete_temp,
    cleanup_c_itf_data,
    send_signal(compilation_error, _).

make_archive_(_, ArchName) :- var(ArchName), !,
    message(error, ['no name for the bytecode archive (use -o)']),
    fail.
make_archive_(Files, ArchName) :-
    process_files_from(Files, po, any,
        treat_file, stopOnlib, skipOnlib, redo_po),
    \+ current_fact(module_error(_)),
    % (not the given modules themselves, e.g., an engine module: they
    % name what to pack)
    findall(B, (member(F, Files), base_name(F, B)), ProgBases),
    findall(Base, (processed(Base, po), \+ member(Base, ProgBases)), Bases),
    archive_mods(Bases, AllMods, PoFiles),
    split_boot_mods(Bases, AllMods, Mods0, OwnMods),
    sort(Mods0, Mods), % (the same list for every engine)
    '$fast_write_hash'(Mods, Hash),
    load_term_po('$archive'(Hash, Mods, OwnMods), HeaderPo),
    current_prolog_flag(exec_prefix, Prefix),
    set_prolog_flag(exec_prefix, none),
    ( create_exec_(ArchName, [HeaderPo|PoFiles]) -> Ok = yes ; Ok = no ),
    set_prolog_flag(exec_prefix, Prefix),
    Ok = yes,
    % (readable as its first source, as an executable without the
    % execute permissions; else private, as the temporary file)
    Files = [File|_], base_name(File, Base0), file_data(Base0, PlName, _),
    fmode(PlName, Mode), chmod(ArchName, Mode).

archive_mods([], [], []).
archive_mods([Base|Bases], [m(Bundle, Rel, Module, H)|Mods], [PoName|PoFiles]) :-
    file_data(Base, PlName, _),
    ( really_has_so_file(Base) ->
        message(error, ['bytecode archives do not support foreign code: ', PlName]),
        fail
    ; bundle_rel(PlName, Bundle, Rel) ->
        true
    ; bundle_dirs_note(Note),
      message(error, ['not in a bundle, cannot be in a bytecode archive: ', PlName|Note]),
      fail
    ),
    defines_module(Base, Module),
    itf_hash_now(Base, H),
    po_filename(Base, PoName),
    archive_mods(Bases, Mods, PoFiles).

% (the entries of the boot modules, and of the others, in order)
split_boot_mods([], [], [], []).
split_boot_mods([Base|Bases], [M|Ms], Mods, OwnMods) :-
    ( boot_base(Base) -> Mods = [M|Mods1], OwnMods = OwnMods1
    ; Mods = Mods1, OwnMods = [M|OwnMods1]
    ),
    split_boot_mods(Bases, Ms, Mods1, OwnMods1).

% (a temporary .po with a version and the term T: the first .po of an
% archive, or the mark of an executable that includes one)
load_term_po(T, TmpPoFile) :-
    temp_filename(TmpPoFile, Ref),
    open(TmpPoFile, write, Out, [bytes(true)]), % (.po: text and bytes)
    set_compiler_mode_out(ql(unprofiled), Out),
    emit_load_term(T),
    cleanup_compilation_data,
    close(Out),
    erase(Ref).

% ---------------------------------------------------------------------------
% The boot archive of the engine

boot_archive_name('ciaoengine.boot').

% use_boot_archive/1 sets it: the boot archive Name (of hash Hash) of
% the engine, that the executable includes (How = include) or embeds
% whole (How = embed(Path)), instead of embedding its modules
:- data boot_archive/3.
% archive_entry(Bundle, Rel, Module, H, Kind): a module of that
% archive, Kind boot (its boot modules) or own (the engine's own, see
% make_archive/2)
:- data archive_entry/5.

% A default link (dynamic libraries, a plain executable) and a static
% one (-s: every other module embedded) include the boot archive found
% in the engine directory of this build; a standalone executable or a
% library image carries it, as part of the engine it carries; no
% archive is an error (it is built with the engine).  Either way the
% executable contains no module of the archive (a second copy would
% replace it, see po_module() in eng_start.c).
use_boot_archive(ExecMode) :-
    cleanup_boot_archive,
    ( ( ExecMode == eagerload ; ExecMode == static ),
      current_prolog_flag(exec_lib, none),
      \+ current_prolog_flag(exec_prefix, engine) ->
        How = include
    ; ( current_prolog_flag(exec_prefix, engine)
      ; \+ current_prolog_flag(exec_lib, none)
      ) ->
        How = embed(_)
    ; fail
    ),
    !,
    boot_archive_name(Name),
    ( current_prolog_flag(exec_engine_dir, EngDir), EngDir \== '' -> true
    ; get_engine_base_dir(EngDir)
    ),
    path_concat(EngDir, Name, Path),
    ( file_exists(Path) -> true
    ; message(error, ['no boot archive ', Path, ' (rebuild the engine)']),
      fail
    ),
    ( read_archive_header(Path, Hash, Mods, OwnMods) -> true
    ; message(error, ['not a bytecode archive: ', Path, ' (rebuild the engine)']),
      fail
    ),
    ( How = embed(Path) -> true ; true ),
    assertz_fact(boot_archive(Name, Hash, How)),
    ( member(m(Bundle, Rel, M, H), Mods),
        assertz_fact(archive_entry(Bundle, Rel, M, H, boot)),
        fail
    ; member(m(Bundle, Rel, M, H), OwnMods),
        assertz_fact(archive_entry(Bundle, Rel, M, H, own)),
        fail
    ; true
    ).
use_boot_archive(_).

cleanup_boot_archive :-
    retractall_fact(boot_archive(_, _, _)),
    retractall_fact(archive_entry(_, _, _, _, _)).

% (the version and '$archive'(Hash, Mods, OwnMods) that start an
% archive, see make_archive/2)
read_archive_header(Path, Hash, Mods, OwnMods) :-
    '$push_qlinfo',
    open(Path, read, S),
    ( '$qread'(S, _Version),
      '$qread'(S, '$archive'(Hash0, Mods0, OwnMods0)) ->
        Ok = yes
    ; Ok = no
    ),
    '$pop_qlinfo',
    close(S),
    Ok = yes,
    Hash = Hash0, Mods = Mods0, OwnMods = OwnMods0.

% Base is in the boot archive of the executable
archived(Base) :-
    current_fact(boot_archive(_, _, _)),
    file_data(Base, PlName, _),
    bundle_rel(PlName, Bundle, Rel),
    current_fact(archive_entry(Bundle, Rel, _, _, _)).

% The interface of archived Base is the one in the archive, else the
% archive is stale
check_archived(Base) :-
    file_data(Base, PlName, _),
    bundle_rel(PlName, Bundle, Rel),
    current_fact(archive_entry(Bundle, Rel, _, H0, _)),
    itf_hash_now(Base, H),
    ( H == H0 -> true
    ; boot_archive_name(Name),
      message(error, ['boot archive ', Name, ' has ', PlName,
                      ' with interface ', H0, ', now ', H,
                      ' (rebuild the engine)']),
      fail
    ).

% ExecFiles: the .po of the executable, after the mark that includes
% the boot archive, with the engine's own modules that it uses (their
% interfaces are checked when it is included), or after the archive
% itself (embedded)
archive_mark(ExecFiles0, ExecFiles) :-
    ( current_fact(boot_archive(Name, Hash, include)) ->
        findall(m(Bundle, Rel, M, H), own_used(Bundle, Rel, M, H), OwnUsed),
        load_term_po('internals:$include_archive'(Name, Hash, OwnUsed), MarkPo),
        ExecFiles = [MarkPo|ExecFiles0]
    ; current_fact(boot_archive(_, _, embed(Path))) ->
        ExecFiles = [Path|ExecFiles0]
    ; ExecFiles = ExecFiles0
    ).

% (an own module of the archive that the executable reaches)
own_used(Bundle, Rel, M, H) :-
    current_fact(load_type(Base, archive)),
    file_data(Base, PlName, _),
    bundle_rel(PlName, Bundle, Rel),
    current_fact(archive_entry(Bundle, Rel, M, H, own)).

treat_file(Base) :-
    treat_so_lib(Base), % JFMC
    make_po_file(Base).

% Base or Base related files will not be treated if:
%   Base is in /lib and not a module required for boot (see engine(internals))
%   'check_libraries' flag is off
%   'executables' flag is not static
stopOnlib(Base) :-
    current_prolog_flag(check_libraries, off),
    current_prolog_flag(executables,     Mode), Mode \== static,
    lib_rel(Base, _).

% Base (not related files) will not be treated if:
%   Base is in /lib
%   'check_libraries' flag is off
skipOnlib(Base) :-
    current_prolog_flag(check_libraries, off),
    in_lib_or_boot(Base),
    assertz_fact(skipped_lib(Base)),
    % TODO: collect in a different way
    ( so_filename(Base, SoName), file_exists(SoName) ->
        assertz_fact(has_so_file(Base))
    ; true
    ).

:- data skipped_lib/1.

% ---------------------------------------------------------------------------
% Classification of modules
%
%   lib ---> under /core/lib (see c_itf:lib_rel/2)
%   boot --> needed for booting the system (see c_itf:boot_base/1)

in_lib_or_boot(Base) :-
    boot_base(Base),
    !.
in_lib_or_boot(Base) :-
    ciao_root(CiaoRoot),
    atom_concat(CiaoRoot, Name, Base),
    ( atom_concat('/core/lib', _, Name) -> true % In lib/ or library/
    ; atom_concat('/core/engine/', _, Name) -> true % In engine/
    ; fail
    ).

% ---------------------------------------------------------------------------

redo_po(Base) :-
    po_filename(Base, PoName),
    modif_time0_us(PoName, PoTime),
    itf_filename(Base, ItfName),
    modif_time0_us(ItfName, ItfTime),
    PoTime < ItfTime.

:- export(needs_interface/2).

% The foreign interface of every module of the executable that is not
% skipped (see skipOnlib/1), also when its .po is up to date (e.g., its
% foreign library is missing after an aborted ciaoc): built, if missing
% or older, by create_interfaces/0, as ciaoc -c does (see
% c_itf:make_gluecode/1); treat_so_lib/1 does it for the others
ensure_interfaces :-
    ( % (failure-driven loop)
      processed(Base, po),
      \+ current_fact(needs_interface(Base, _)),
      \+ current_fact(skipped_lib(Base)),
        make_gluecode(Base),
        ( current_fact(needs_interface(Base, _)) ->
            assertz_fact(has_so_file(Base))
        ; true
        ),
        fail
    ; true
    ),
    retractall_fact(skipped_lib(_)).
:- data has_so_file/1, needs_interface/2. % JFMC

treat_so_lib(Base) :-
    ( findall(X, decl(Base, X), Decls),
      do_interface(Decls) -> % JFMC
        assertz_fact(needs_interface(Base, Decls)),
        assertz_fact(has_so_file(Base))
    ; ( so_filename(Base, SoName), file_exists(SoName) ->
          assertz_fact(has_so_file(Base))
      ; true
      )
    ).

compute_main_def(user(_), _, Def) :- !, Def = void.
compute_main_def(Module, Base, Def) :- maingoal(Module, Base, Args, MainGoal), !,
    Def = clause(UserMain, MainGoal),
    module_concat(user, '$main'(Args), UserMain). % TODO: use other entry point?
compute_main_def(Module, _, _) :-
    message(error, ['module ', Module, ' should export main/0 or main/1']),
    fail.

maingoal(Module, Base, _Args, MainGoal) :- exports(Base, main, 0, _, _), !,
    module_concat(Module, main, MainGoal).
maingoal(Module, Base, Args, MainGoal) :- exports(Base, main, 1, _, _), !,
    module_concat(Module, main(Args), MainGoal).

%%% --- Creating foreign interfaces - JFMC --- %%%

:- data interface_creation_error/0.

:- export(create_interfaces/0).
create_interfaces :-
    retract_fact(needs_interface(Base, Decls)),
    ( build_foreign_interface_explicit_decls(Base, Decls) -> true
    ; set_fact(interface_creation_error)
    ),
    fail.
create_interfaces :-
    \+ retract_fact(interface_creation_error).

%%% --- Computing load type for each module --- %%%

% (StaBases: the bases of the files given to make_exec/2, always in the
% executable: no '$ldlibs' loads them, even under core/lib*)
compute_objects_loads(ExecMode, StaBases, ExecFiles, InitLoads) :-
    findall(Base, processed(Base, po), Bases),
    compute_load_types(ExecMode, StaBases),
    compute_exec_data(Bases, ExecFiles, InitLoads).

:- data load_type/2. % BASE should be loaded as TYPE: static (in the
% executable), dynamic (from its .po when the executable starts, see
% c_itf:module_lib/3) or archive (in the boot archive it includes)

compute_load_types(_, _) :- retractall_fact(load_type(_, _)), fail.
compute_load_types(static, _) :-
    \+ current_fact(boot_archive(_, _, _)), !,
    assertz_fact(load_type(_Base, static)).
compute_load_types(static, _) :- % (archived ones are in the archive)
    ( processed(Base, po),
        ( archived(Base) -> Type = archive ; Type = static ),
        asserta_fact(load_type(Base, Type)),
        fail
    ; true
    ).
compute_load_types(eagerload, StaBases) :-
    ( processed(Base, po),
        sta_or_dyn_type(Base, StaBases),
        fail
    ; true
    ).

base_is_sta(Base, _) :-
    \+ current_fact(boot_archive(_, _, _)),
    boot_base(Base), !.
base_is_sta(Base, StaBases) :-
    contains1(StaBases, Base).

% A module is archive if it is in the boot archive that the executable
% includes (see use_boot_archive/1); else static if it is needed to
% boot (with no archive) or given to make_exec/2; else dynamic if it is
% in a registered bundle (core/lib* through the '$ldlibs' of its
% importers, see c_itf:module_lib/4; any other, core/engine ones not in
% the archive too, by the executable itself, see dyn_load/4) or with
% dynamic_all/0; else (a file outside any bundle, e.g., of the user's
% program) static
sta_or_dyn_type(Base, StaBases) :-
    ( archived(Base) ->
        Type = archive
    ; base_is_sta(Base, StaBases) ->
        Type = static
    ; lib_rel(Base, _) -> % (as c_itf:module_lib/3)
        Type = dynamic
    ; dynamic_all ->
        Type = dynamic
    ; file_data(Base, PlName, _),
      bundle_rel(PlName, _, _) ->
        Type = dynamic
    ; Type = static
    ),
    asserta_fact(load_type(Base, Type)).

:- data dynamic_all/0.
% (ciaoc -d) also the modules outside any bundle are dynamic, loaded by
% their absolute source path

%%% --- Compiling changed files, computing info to make executable --- %%%

compute_exec_data([],           [],   'basiccontrol:fail').
compute_exec_data([Base|Bases], ExFs, Lds) :- % both .so and .po - JFMC
    defines_module(Base, Module),
    load_type(Base, LdType),
    po_filename(Base, PoName),
    ( LdType = archive ->
        check_archived(Base),
        ExFs = ExFs_, Lds = Lds_
    ; really_has_so_file(Base) ->
        ( LdType = static ->
            so_load(Module, Base, Load),
            embedded_po(Base, PoName, ExFs, ExFs_), Lds = 'basiccontrol:,'(Load, Lds_)
        ; LdType = dynamic ->
            ExFs = ExFs_, dyn_load(Base, Module, Lds, Lds_)
        )
    ; ( LdType = static ->
            embedded_po(Base, PoName, ExFs, ExFs_), Lds = Lds_
        ; LdType = dynamic ->
            ExFs = ExFs_, dyn_load(Base, Module, Lds, Lds_)
        )
    ), !,
    compute_exec_data(Bases, ExFs_, Lds_).

% ExFs: the .po PoName of embedded Base, preceded, for a module of a
% bundle, by internals:'$po_module'(Module, ItfHash, Bundle, Rel), by
% which the engine never loads it over the same module of an archive
% (see po_module() in eng_start.c)
embedded_po(Base, PoName, [MarkPo, PoName|ExFs], ExFs) :-
    file_data(Base, PlName, _),
    bundle_rel(PlName, Bundle, Rel), !,
    defines_module(Base, Module),
    itf_hash_now(Base, H),
    load_term_po('internals:$po_module'(Module, H, Bundle, Rel), MarkPo).
embedded_po(_, PoName, [PoName|ExFs], ExFs).

% Lds: Lds_ preceded by the load of dynamic Base (of Module) if no
% '$ldlibs' loads it (see dynamic_all/0): by its path in its bundle
% (see bundle_rel/3), else by its absolute source path
dyn_load(Base, _Module, Lds, Lds_) :- lib_rel(Base, _), !,
    Lds = Lds_.
dyn_load(Base, Module, Lds, Lds_) :-
    file_data(Base, PlName, _),
    ( bundle_rel(PlName, Bundle, Rel) -> File = bundle(Bundle, Rel)
    ; File = PlName
    ),
    itf_hash_now(Base, H),
    Lds = 'basiccontrol:,'('internals:$load_lib'(Module, File, executable, H), Lds_).

% File is Rel in the source directory of a registered Bundle (the
% innermost one), as internals:'$load_lib'/4 finds it wherever the
% bundle is; before the bundles are registered (e.g., the boot of a
% fresh tree), a file under core at the Ciao root is of bundle core (as
% internals:lib_file/2 finds it then, and as setup_paths/0 places the
% library and engine aliases)
bundle_rel(File, Bundle, Rel) :-
    findall(N-(B-R), ( '$bundle_srcdir'(B, Dir),
                       atom_concat(Dir, '/', DirS),
                       atom_concat(DirS, R, File),
                       atom_length(Dir, N) ), Ms),
    ( Ms = [_|_] ->
        max_match(Ms, _-(Bundle-Rel))
    ; \+ '$bundle_srcdir'(core, _),
      ciao_root(Root),
      atom_concat(Root, '/core/', CoreDir),
      atom_concat(CoreDir, Rel, File),
      Bundle = core
    ).

% (for the error of a file in no bundle: the message items of what
% bundle_rel/3 compared it with)
bundle_dirs_note(Note) :-
    findall(['\n   bundle ', B, ' at ', Dir], '$bundle_srcdir'(B, Dir), Ls),
    ciao_root(Root),
    append_all(Ls, Note0),
    append(Note0, ['\n   root: ', Root], Note).

append_all([], []).
append_all([L|Ls], Xs) :- append(L, Xs0, Xs), append_all(Ls, Xs0).

max_match([M], M) :- !.
max_match([N-X|Ms], Max) :-
    max_match(Ms, N1-X1),
    ( N >= N1 -> Max = N-X ; Max = N1-X1 ).

% Load: how the executable loads the .so of Base (of Module, included
% in the executable) when it starts: for this platform, as the
% extension nativelink__foreign says (from the directory
% foreign_libdir next to the executable, where it is copied), else by
% its spec (see so_spec/2)
so_load(Module, Base, Load) :-
    standalone_foreign, !,
    ensure_ext,
    ( exec_foreign_so_load(Module, Base, Load0) -> Load = Load0
    ; ext_missing(exec_foreign_so_load/3)
    ),
    assertz_fact(standalone_so(Base)).
so_load(Module, Base, 'internals:load_so'(Module, SoSpec)) :-
    so_spec(Base, SoSpec).

% (the .so of Base is loaded by a standalone executable, see so_load/3)
:- data standalone_so/1.

% A linked image LibName (Kind: static or shared, from exec_lib, or
% exec, see linked_exec/0): the bytecode (with no prefix) in a temporary
% file, from which the extension makes the image, with the foreign code
% of the modules standalone_so/1 linked in
create_image(Kind, LibName, Base, InitFile, ExecFiles) :-
    current_prolog_flag(exec_prefix, Prefix),
    ( Prefix == engine -> WithEngine = yes ; WithEngine = no ),
    atom_concat(LibName, '.bc', BcFile),
    set_prolog_flag(exec_prefix, none),
    ( create_exec(BcFile, Base, InitFile, ExecFiles) -> Ok = yes ; Ok = no ),
    set_prolog_flag(exec_prefix, Prefix),
    Ok = yes,
    create_interfaces,
    findall(B, retract_fact(standalone_so(B)), Bases),
    ensure_ext,
    catch(( exec_lib_link(Kind, LibName, BcFile, Bases, WithEngine) -> Linked = yes
          ; Linked = no
          ),
          E, (delete_file(BcFile), throw(E))),
    delete_file(BcFile),
    Linked = yes.

% A standalone executable linked with the C toolchain (for this
% platform, exec_po_embed=section)
linked_exec :-
    current_prolog_flag(exec_prefix, engine),
    standalone_foreign,
    current_prolog_flag(exec_po_embed, section).

% exec_po_embed=tail is for standalone executables only
check_po_embed :-
    ( current_prolog_flag(exec_po_embed, tail),
      ( \+ current_prolog_flag(exec_prefix, engine)
      ; \+ current_prolog_flag(exec_lib, none)
      ) ->
        message(error, ['--po-embed tail is only for standalone executables (-S, not --lib)']),
        fail
    ; true
    ).

% An executable for this platform, with the engine of this build (the
% section embedding links with its library)
standalone_foreign :-
    ( current_prolog_flag(exec_prefix, engine) ->
        current_prolog_flag(exec_target, Target),
        get_platform(Target),
        current_prolog_flag(exec_engine_dir, '')
    ; true
    ).

% After the link of ExecName: the extension copies (and relocates) the
% .so files that it loads, and what they need
standalone_after_link(ExecName) :-
    findall(Base, retract_fact(standalone_so(Base)), Bases),
    ( Bases = [] -> true
    ; exec_foreign_after_link(ExecName, Bases) -> true
    ; delete_file(ExecName), fail % (not a standalone executable)
    ).

% Hooks defined by the native link, nativelink__foreign (it is not
% part of ciaoc: loaded as a compilation module the first time that an
% executable needs it, see ensure_ext/0):
:- multifile exec_foreign_so_load/3.
% exec_foreign_so_load(Module, Base, Load): Load is how the executable
% loads the .so of Base (of Module) when it starts
:- multifile exec_foreign_after_link/2.
% exec_foreign_after_link(ExecName, Bases): after the link of ExecName,
% the .so of Bases (and what they need) are where the loads expect them
:- multifile exec_lib_link/5.
% exec_lib_link(Kind, LibName, BcFile, Bases, WithEngine): make the
% image LibName (Kind: static, shared, or exec) with the bytecode in
% BcFile, the foreign code of the modules Bases and, if WithEngine =
% yes (always for exec), the engine

:- data ext_loaded/0.
ensure_ext :-
    ( ext_loaded -> true
    ; load_compilation_module(library(compiler/nativelink/nativelink__foreign)),
      assertz_fact(ext_loaded)
    ).

ext_missing(Hook) :-
    message(error, ['The native link (nativelink__foreign) does not define ', Hook]),
    fail.

% ---------------------------------------------------------------------------
%! # Cars

% Dir: the car of What (engine(EngFile, Cfg) or program(File, EngCar),
% see nativelink__car), made by the native link of cars (nativelink__car,
% loaded as a compilation module the first time, as
% nativelink__foreign)
make_car(Dir, What) :-
    catch(make_car_(Dir, What), Error, handle_exc(Error)).

make_car_(Dir, What) :-
    ( car_ext_loaded -> true
    ; load_compilation_module(library(compiler/nativelink/nativelink__car)),
      assertz_fact(car_ext_loaded)
    ),
    ( car_make(Dir, What) -> true
    ; message(user, '{Car generation aborted}'),
      fail
    ).

:- data car_ext_loaded/0.

:- multifile car_make/2.
% car_make(Dir, What): defined by nativelink__car

% The spec by which the executable finds the .so of Base when it runs: a
% spec through library/1, engine/1 or a bundle alias (resolved in the Ciao
% tree that runs it, so that it can be moved): the one Base was loaded
% by, else one whose directory contains Base and that resolves to it;
% else the absolute Base
so_spec(Base, Spec) :-
    base_name(File, Base), alias_spec(File), !,
    Spec = File.
so_spec(Base, Spec) :-
    alias_dir(Alias, Dir),
    path_get_relative(Dir, Base, Rel),
    Spec0 =.. [Alias, Rel],
    catch(find_pl_filename(Spec0, _, Base0, _), _, fail),
    Base0 == Base, !,
    Spec = Spec0.
so_spec(Base, Base).

alias_dir(Alias, Dir) :- '$bundle_alias_path'(Alias, _, Dir).
alias_dir(library, Dir) :-
    ( Rel = 'core/lib' ; Rel = 'core/library' ),
    ciao_root(Root), path_concat(Root, Rel, Dir).
alias_dir(engine, Dir) :-
    ciao_root(Root), path_concat(Root, 'core/engine', Dir).

alias_spec(File) :-
    functor(File, Alias, 1),
    ( Alias = library -> true
    ; Alias = engine -> true
    ; '$bundle_alias_path'(Alias, _, _) -> true
    ).

really_has_so_file(Base) :-
    has_so_file(Base), !.
really_has_so_file(Base) :-
    so_filename(Base, SoName), file_exists(SoName).

%%% --- Making executable file --- %%%


create_init(Module, ExecMode, MainDef, Loads, TmpPoFile) :-
    temp_filename(TmpPoFile, Ref),
    open(TmpPoFile, write, Out, [bytes(true)]), % (.po: text and bytes)
    verbose_message(['{Compiling auxiliary file ', TmpPoFile]),
    Mode = ql(unprofiled),
    set_compiler_mode_out(Mode, Out),
    compile_clause('internals:main_module'(Module), 'basiccontrol:true'), % used in engine(internals)
    compile_loads(ExecMode, Loads),
    compile_main_def(MainDef),
    cleanup_compilation_data,
    close(Out),
    erase(Ref),
    verbose_message('}').

compile_loads(static,   'basiccontrol:fail') :- !.
compile_loads(_,        _) :-
    proc_declaration(multifile, 'multifile:$load_libs',
        'multifile:$load_libs', 0),
    fail.
compile_loads(eagerload, _) :-
    compile_clause('multifile:$load_libs', 'basiccontrol:,'(
            'multifile:$ldlibs'(_), 'basiccontrol:fail')),
    fail.
compile_loads(_, Loads) :-
    Loads \== 'basiccontrol:fail', !,
    compile_clause('multifile:$load_libs', Loads).
compile_loads(_, _).

compile_main_def(void).
compile_main_def(clause(UserMain, ModMain)) :-
    compile_clause(UserMain, ModMain).

create_exec(ExecName, Base, InitPo, PoFiles) :-
    file_data(Base, PlName, _),
    get_os(OS),
    resolve_execname(ExecName, Base, PlName, OS),
    % Regenerate ExecName if needed
    % TODO: this is not correct if InitPo changes, make it optional? or save config for incremental builds?
%   modif_time0_us(ExecName, ExecTime),
%   ( member(PoFile, PoFiles),
%     modif_time0_us(PoFile, PoTime),
%     ExecTime < PoTime -> % (InitPo is not checked)
        % Recompile, some Po is more recent
        create_exec_(ExecName, [InitPo|PoFiles]),
        set_exec_mode(PlName, ExecName),
        % Generate batch file if needed
        generate_batch(OS, ExecName).
%   ; true
%   ).

create_exec_(ExecName, PoFiles) :-
    file_buffer_begin(ExecName, Buffer, Stream),
    current_input(Si),
    current_output(So),
    set_output(Stream),
    current_prolog_flag(exec_prefix, Kind),
    exec_prefix(Kind),
    dump_pos(PoFiles),
    exec_trailer(Kind),
    set_input(Si),
    set_output(So),
    ( file_buffer_commit(Buffer) -> true
    ; fail % TODO: handle error in a better way?
    ).

% The header of bytecode executables (core/lib/compiler/header, a
% fixed file copied before the bytecode; the engine skips it).  A shell
% script that runs the engine: CIAOENGINE, or the one under CIAOROOT,
% or else found without any absolute path (so that executables can be
% moved with the Ciao root): next to the executable (<dir>/../eng/...,
% as in the build/bin of a root or of a global installation, also
% through symlinks), or next to the `ciao' command in PATH (e.g.,
% executables in a workspace, or made with `ciaoc -o').  CIAOOS+CIAOARCH
% and CIAODBG select another engine of the same root.  Only following
% a symlink starts another process (readlink).
% TODO: native .exe stubs for win32?
exec_prefix(header) :-
    absolute_file_name(library(compiler/header), '', '', '.', Header, _, _),
    copy_stdout(Header).
exec_prefix(engine) :-
    current_prolog_flag(exec_target, EngCfg),
    % TODO: merge with eng(_,dostat) in builder_cmd.pl
    %   (collect foreign code here, build static engine filling 'eng_addobj')
    ( exec_engine_file(EngCfg, EngPath) ->
        verbose_message(['{Using ', EngPath, ' for executable}']),
        copy_stdout(EngPath)
    ; current_prolog_flag(exec_engine_dir, EngDir), EngDir \== '' ->
        message(error, ['Could not find engine for ', EngCfg, ' in ', EngDir]),
        fail
    ; message(error, ['Could not find engine for ', EngCfg]),
      fail
    ).
exec_prefix(none).

% The engine executable for EngCfg: of this build, or in the car
% exec_engine_dir (objs/<EngCfg>/ciaoengine, see build_car.sh)
exec_engine_file(EngCfg, EngPath) :-
    current_prolog_flag(exec_engine_dir, EngDir), EngDir \== '', !,
    rel_eng_path(exec, eng_def(core, ciaoengine, []), EngCfg, Rel),
    path_under(EngDir, Rel, EngPath),
    file_exists(EngPath).
exec_engine_file(EngCfg, EngPath) :-
    get_engine_file(EngCfg, EngPath).

% (exec_prefix=engine) the trailer, after the bytecode, by which the engine
% finds it in its own file: "CIAO-BYTECODE-AT:", the offset of the
% bytecode (the size of the engine) in 22 digits, and a newline (40
% bytes; see open_exec_bytecode() in eng_start.c)
exec_trailer(engine) :- !,
    current_prolog_flag(exec_target, EngCfg),
    exec_engine_file(EngCfg, EngPath),
    file_property(EngPath, size(Size)),
    number_codes(Size, Ds),
    length(Ds, N),
    pad_zeros(22, N, Zs),
    append("CIAO-BYTECODE-AT:", Zs, Cs0),
    append(Cs0, Ds, Cs1),
    append(Cs1, "\n", Cs),
    atom_codes(A, Cs),
    display(A).
exec_trailer(_).

pad_zeros(W, N, Zs) :- N >= W, !, Zs = [].
pad_zeros(W, N, [0'0|Zs]) :- N1 is N+1, pad_zeros(W, N1, Zs).

%% This is called only from Windows: it receives a (Windows) Ciao
%% Prolog executable and generates the corresponding batch file by
%% filling in some values in a skeleton.

generate_batch('Win32', ExecName) :-
    !,
    generate_batch_Win32(ExecName).
generate_batch(_, _).

generate_batch_Win32(ExecName) :-
    exec_ext(ExecExt),
    bat_ext(BatExt),
    ( atom_concat(Base, ExecExt, ExecName) ->
        true
    ; Base = ExecName
    ),
    get_platform(EngCfg),
    get_engine_file(EngCfg, EngPath),
    winpath(EngPath, EngPathP),
    atom_concat(Base, BatExt, BatName),
    open(BatName, write, Stream),
    !,
    %
    % TODO: look for CIAOENGINE in Windows registry too?
    % TODO: generate as a exec_header
    % TODO: compile as a real .exe stub?
    display(Stream, '@REM Stub automatically generated by ciaoc\n'),
    display(Stream, '@echo off\n'),
    display(Stream, 'setlocal\n'),
    display(Stream, 'set instengine='), % (do not use double-quote here)
    display(Stream, EngPathP),
    display(Stream, '\n'),
    display(Stream, 'set engine=%CIAOENGINE%\n'),
    display(Stream, 'if "x%CIAOENGINE%"=="x" set engine=%instengine%\n'),
    display(Stream, '"%engine%" %* -C -b "%~dpn0'),
    display(Stream, ExecExt),
    display(Stream, '"\n'),
    close(Stream).

generate_batch_Win32(_) :-
    message(warning, ['Unable to create batch file']).

resolve_execname(ExecName, _, _,  _) :- nonvar(ExecName), !.
resolve_execname(ExecName, B, Pl, OS) :-
    % Pl file has no .pl extension or we are compiling for Win32
    ( Pl = B 
    ; OS = 'Win32' 
    ; current_prolog_flag(exec_prefix, engine),
      current_prolog_flag(exec_target, EngCfg),
      atom_concat('Win32', _, EngCfg) % Any of Win32
    ),
    !,
    exec_ext(Ext),
    atom_concat(B, Ext, ExecName).
resolve_execname(ExecName, B, _, _) :- ExecName = B.

:- import(io_basic, ['$raw_copy_stdout'/1]).

dump_pos([File|Files]) :-
    verbose_message(['{Adding ', File, '}']),
    open(File, read, Stream),
    '$raw_copy_stdout'(Stream),
    close(Stream),
    nl,
    dump_pos(Files).
dump_pos([]).

% ---------------------------------------------------------------------------

:- data tmp_file/1.

temp_filename(File, Ref) :-
    mktemp_in_tmp('tmpciaoXXXXXX', File),
    assertz_fact(tmp_file(File)),
    delete_on_ctrlc(File, Ref).

delete_temp :-
    retract_fact(tmp_file(File)),
    del_file_nofail(File),
    fail.
delete_temp.

% ---------------------------------------------------------------------------

verbose_message(M) :-
    ( current_prolog_flag(verbose_compilation, off), !
    ; message(user, M)
    ).

% ---------------------------------------------------------------------------

:- pred copy_stdout(File): sourcename(File) 
   # "Copies file @var{File} to standard output.".

copy_stdout(File) :-
    open(File, read, S, [type(binary)]),
    repeat,
      get_byte(S, Code),
      ( Code = -1
      ; put_byte(Code),
        fail
      ),
    !,
    close(S).



