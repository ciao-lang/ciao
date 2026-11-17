:- module(nativelink__image, [], [assertions, fsyntax, hiord]).

:- doc(title, "Native link: images linked with the C toolchain").
:- doc(author, "The Ciao Development Team").

:- doc(module, "@tt{ciaoc -S -o EXEC MAIN} (with @tt{--po-embed section},
   the default) links a standalone executable: the engine library, the
   foreign code of the modules (from their @tt{.a}, as below), the
   bytecode in a section, and a @tt{main()} that registers those modules,
   points the engine at the bytecode in memory and starts it (as the
   @tt{main()} of the engine executable, @tt{eng_main.c}).

   @tt{ciaoc --lib archive|shared -o DIR/libNAME.EXT MAIN}
   (see @lib{nativelink__foreign}, of which this is a part) makes a
   library with the bytecode of the program (in a read-only section,
   with @tt{.incbin}), the foreign code of its modules (from their
   @tt{.a}, and the @tt{.a} of our own libraries that they need; a
   missing one is an error), and with @tt{-S} the engine, plus:

   @begin{itemize}
   @item @tt{DIR/libNAME.h}: @tt{ciao_ctx NAME_open(int argc, char
     **argv)} (initialize the engine if needed, register the modules
     whose foreign code is linked in, load the bytecode from memory, and
     run the initialization of its modules, @pred{boot_lib/0} of
     @lib{engine(internals)}) and @tt{void NAME_close(ciao_ctx ctx)};
     the host then uses the API of @tt{ciao_prolog.h} (e.g.,
     @tt{ciao_commit_call()}), which is inlined with @tt{-S} (the
     library has its own engine: its directory is self-contained), and
     included from the Ciao whose engine the host links otherwise;
   @item @tt{DIR/libNAME.pc}: for @apl{pkg-config} (@tt{Cflags},
     @tt{Libs}; without @tt{-S}, also the engine library and its
     headers).
   @end{itemize}

   A shared library exports only @tt{NAME_open}, @tt{NAME_close} and
   the @tt{ciao_*} API.  Tools: those of @apl{ciao-config} (the C
   compiler and flags of the engine), @apl{libtool} (macOS) or
   @apl{ar} (an archive).").

:- use_module(library(lists), [member/2, append/3, contains1/2]).
:- use_module(library(terms), [atom_concat/2]).
:- use_module(library(aggregates), [findall/3]).
:- use_module(library(pathnames),
    [path_split/3, path_concat/3, path_basename/2, path_splitext/3]).
:- use_module(library(system), [file_exists/1, delete_file/1]).
:- use_module(library(system_extra), [mktempdir_in_tmp/2, rmtempdir/1]).
:- use_module(library(process), [process_call/3]).
:- use_module(library(stream_utils), [string_to_file/2, file_to_string/2]).
:- use_module(library(parse_shell_args), [parse_shell_args/2]).
:- use_module(engine(internals), [ciao_root/1, a_filename/2, so_filename/2]).
:- use_module(engine(system_info), [get_os/1]).
:- use_module(engine(messages_basic), [message/2]).
:- use_module(engine(runtime_control), [current_prolog_flag/2]).
:- use_module(library(compiler/nativelink/nativelink__shlib), [shlib_closure/2]).

:- export(image_link/5).
image_link(Kind, LibName, BcFile, Bases, WithEngine) :-
    path_split(LibName, Dir0, File),
    ( Dir0 == '' -> Dir = '.' ; Dir = Dir0 ),
    lib_name(File, Name),
    Cfg = ~ciao_config(Kind), % (first: it checks the C toolchain)
    % the .a of the foreign code of the modules, and of what they need
    foreign_archives(Bases, ModAs, OtherAs, SysLibs),
    mktempdir_in_tmp('ciao_nativelink_XXXXXX', Tmp),
    ( link_(Kind, Cfg, Dir, File, Name, BcFile, Bases, ModAs, OtherAs, SysLibs, WithEngine, Tmp) ->
        Ok = yes
    ; Ok = no
    ),
    rmtempdir(Tmp),
    Ok = yes.

link_(exec, Cfg, Dir, File, _, BcFile, Bases, ModAs, OtherAs, SysLibs, _, Tmp) :- !,
    contains1(Cfg, cc(CC)), contains1(Cfg, cflags(CFlags)), contains1(Cfg, ldflags(LdFlags)),
    contains1(Cfg, engine_a(EngA)), contains1(Cfg, libs(EngLibs)),
    Name = ciao_exec,
    BcS = ~path_concat(Tmp, 'bc.S'), BcO = ~path_concat(Tmp, 'bc.o'),
    string_to_file(~bc_asm(Name, BcFile), BcS),
    MainC = ~path_concat(Tmp, 'main.c'), MainO = ~path_concat(Tmp, 'main.o'),
    string_to_file(~main_c(Name, Bases), MainC),
    run(CC, ['-c'|~append(CFlags, ['-o', BcO, BcS])]),
    run(CC, ['-c'|~append(CFlags, ['-o', MainO, MainC])]),
    Out = ~path_concat(Dir, File),
    ( file_exists(Out) -> delete_file(Out) ; true ),
    ( get_os('DARWIN') -> WholeEng = ~force_load_darwin([EngA])
    ; WholeEng = ~whole_archive_gnu([EngA])
    ),
    Args = ~append_all_l([LdFlags, ['-o', Out, MainO, BcO], ModAs, OtherAs,
                          WholeEng, EngLibs, SysLibs]),
    run(CC, Args).
link_(Kind, Cfg, Dir, File, Name, BcFile, Bases, ModAs, OtherAs, SysLibs, WithEngine, Tmp) :-
    contains1(Cfg, cc(CC)), contains1(Cfg, cflags(CFlags)),
    contains1(Cfg, engine_a(EngA)), contains1(Cfg, libs(EngLibs)),
    % the bytecode (a section) and the entry
    BcS = ~path_concat(Tmp, 'bc.S'), BcO = ~path_concat(Tmp, 'bc.o'),
    string_to_file(~bc_asm(Name, BcFile), BcS),
    EntryC = ~path_concat(Tmp, 'entry.c'), EntryO = ~path_concat(Tmp, 'entry.o'),
    string_to_file(~entry_c(Name, Bases), EntryC),
    run(CC, ['-c', '-fPIC'|~append(CFlags, ['-o', BcO, BcS])]),
    run(CC, ['-c', '-fPIC'|~append(CFlags, ['-o', EntryO, EntryC])]),
    Out = ~path_concat(Dir, File),
    ( WithEngine = yes -> EngAs = [EngA] ; EngAs = [] ),
    Objs = [EntryO, BcO],
    append(ModAs, OtherAs, ForeignAs),
    ( Kind = archive ->
        make_archive(Out, Objs, ~append(ForeignAs, EngAs), Tmp)
    ; Kind = shared ->
        make_shared(Out, File, Name, Objs, ForeignAs, EngAs, WithEngine, EngA, EngLibs, SysLibs, CC, Tmp)
    ),
    % the header of the library and the pkg-config file (relocatable:
    % ${pcfiledir}, and with -S self-contained)
    ApiH = ~api_header(CFlags),
    ( WithEngine = yes -> ExtraI = '', file_to_string(ApiH, Api)
    ; path_split(ApiH, ApiDir, _), ExtraI = ~atom_concat(' -I', ApiDir), Api = no
    ),
    LinkLine = ~link_line(Kind, Name, WithEngine, EngA, EngLibs, SysLibs),
    string_to_file(~header(Name, ExtraI, LinkLine, Api),
                   ~path_concat(Dir, ~atom_concat(['lib', Name, '.h']))),
    string_to_file(~pc_file(Name, ExtraI, LinkLine),
                   ~path_concat(Dir, ~atom_concat(['lib', Name, '.pc']))),
    message(user, ['{Compile a host with: -IDIR', ExtraI, ', link it with: -LDIR ', LinkLine,
                   ' (DIR: ', Dir, '; see lib', Name, '.pc)}']).

% Name: from libNAME.EXT, as a C identifier (for a library)
lib_name(File, Name) :-
    path_splitext(File, Base0, _),
    ( atom_concat(lib, Base, Base0), Base \== '' -> true ; Base = Base0 ),
    atom_codes(Base, Cs),
    c_ident(Cs, Ds),
    atom_codes(Name, Ds).

c_ident([], []).
c_ident([C|Cs], [D|Ds]) :-
    ( ( C >= 0'a, C =< 0'z ; C >= 0'A, C =< 0'Z ; C >= 0'0, C =< 0'9 ; C =:= 0'_ ) -> D = C
    ; D = 0'_
    ),
    c_ident(Cs, Ds).

% ---------------------------------------------------------------------------
% The archives of the foreign code

% ModAs: the .a of the modules Bases; OtherAs: the .a of our own
% libraries that their .so need; SysLibs: -l options for the base
% libraries of the OS that they need (not those always linked), and
% the other libraries of the system by their path (referred to where
% they are; on Linux with an rpath to their directory)
foreign_archives(Bases, ModAs, OtherAs, SysLibs) :-
    findall(A, ( member(B, Bases), a_filename(B, A) ), ModAs),
    ( member(A, ModAs), \+ file_exists(A) ->
        message(error, ['No archive (.a) of the foreign code: ', A]), fail
    ; true
    ),
    findall(SO, ( member(B, Bases), so_filename(B, SO) ), SOs),
    shlib_closure(SOs, Ls),
    ( member(lib(_, not_found(Ref)), Ls) ->
        message(error, ['A shared library is not found: ', Ref]), fail
    ; true
    ),
    ( member(lib(_, other), Ls), current_prolog_flag(system_libs, copy) ->
        message(error, ['--system-libs copy is not for a linked -S or --lib',
                        ' (their foreign code is linked in; see --po-embed tail)']), fail
    ; true
    ),
    findall(A, ( member(lib(F, ours), Ls), \+ member(F, SOs), our_archive(F, A) ), OtherAs0),
    ( member(lib(F, ours), Ls), \+ member(F, SOs), \+ our_archive(F, _) ->
        message(error, ['No archive (.a) next to ', F, ' (needed to link it into a library image)']), fail
    ; true
    ),
    OtherAs = OtherAs0,
    findall(L, ( member(lib(F, base), Ls), sys_lib_opt(F, L) ), BaseLibs),
    findall(F, member(lib(F, other), Ls), Systems),
    findall(O, ( member(F, Systems), system_lib_opt(F, O) ), SysOpts),
    append(BaseLibs, SysOpts, SysLibs),
    ( Systems = [] -> true
    ; current_prolog_flag(exec_lib, none) ->
        message(note, ['The executable refers to these libraries of the system,',
                       ' which are not linked in (they must exist where it runs): ', Systems])
    ; message(note, ['The library refers to these libraries of the system,',
                     ' which are not linked in (they must exist where it is used): ', Systems])
    ).

% (a library of the system by its path; on Linux, where the reference
% is by SONAME, also an rpath to its directory)
system_lib_opt(F, F).
system_lib_opt(F, O) :-
    get_os('LINUX'),
    path_split(F, D, _),
    atom_concat('-Wl,-rpath,', D, O).

% A: the archive next to the shared library F (libX.N.dylib, libX.so.N -> libX.a)
our_archive(F, A) :-
    path_split(F, D, Base),
    atom_codes(Base, Cs),
    append("lib", Rest, Cs),
    stem(Rest, Stem),
    atom_codes(StemA, Stem),
    A = ~path_concat(D, ~atom_concat(['lib', StemA, '.a'])),
    file_exists(A).

stem([], []).
stem([0'.|_], []) :- !.
stem([C|Cs], [C|Ds]) :- stem(Cs, Ds).

% -l option for a library of the system (not libSystem/libc, always linked)
sys_lib_opt(F, L) :-
    path_basename(F, Base),
    atom_codes(Base, Cs),
    append("lib", Rest, Cs),
    stem(Rest, Stem),
    atom_codes(S, Stem),
    \+ member(S, ['System', c, dl, pthread, rt, 'gcc_s']),
    atom_concat('-l', S, L).

% ---------------------------------------------------------------------------
% Generated sources

bc_asm(Name, BcFile) := Text :-
    ( get_os('DARWIN') -> Sec = "    .section __DATA,__const\n", P = "_"
    ; Sec = "    .section .rodata\n", P = ""
    ),
    atom_codes(Name, N), atom_codes(BcFile, F),
    Text = ~append_all([Sec,
        "    .globl ", P, N, "_bc\n",
        "    .globl ", P, N, "_bc_end\n",
        "    .p2align 4\n",
        P, N, "_bc:\n",
        "    .incbin \"", F, "\"\n",
        P, N, "_bc_end:\n"]).

entry_c(Name, Bases) := Text :-
    atom_codes(Name, N),
    % (the default mode: the library modules are loaded from the Ciao
    % that built the library, unless the host sets CIAOROOT)
    ( current_prolog_flag(executables, eagerload) ->
        atom_codes(~ciao_root, Root),
        SetRoot = ~append_all(["    setenv(\"CIAOROOT\", \"", Root, "\", 0);\n"])
    ; SetRoot = ""
    ),
    findall(M, ( member(B, Bases), path_split(B, _, M) ), Ms),
    ( Ms = [] -> Init = "", SetInit = ""
    ; Init = ~append_all(["static void init_everything(void) {\n",
                          ~append_all(~mod_inits(Ms)), "}\n"]),
      SetInit = "    eng_set_init_everything(init_everything);\n"
    ),
    Text = ~append_all([
        "/* Generated by ciaoc --lib (see nativelink__image.pl) */\n",
        "#include <stdlib.h>\n",
        "#include <ciao_prolog.h>\n",
        "#include <ciao/eng.h>\n",
        "extern const unsigned char ", N, "_bc[], ", N, "_bc_end[];\n",
        Init,
        "ciao_ctx ", N, "_open(int argc, char **argv) {\n",
        "  ciao_ctx ctx;\n",
        "  int status;\n",
        "  if (ciao_implicit_ctx == NULL) {\n",
        SetRoot,
        SetInit,
        "    ciao_opts(argc > 0 ? argv[0] : \"", N, "\", argc > 0 ? argc-1 : 0, (const char **)(argc > 0 ? argv+1 : argv), 0, NULL, NULL);\n",
        "    ciao_init(NULL);\n",
        "    ciao_implicit_ctx = ciao_ctx_new();\n",
        "  }\n",
        "  ctx = ciao_implicit_ctx;\n",
        "  ciao_load_qfile_mem_s(ctx, ", N, "_bc, (size_t)(", N, "_bc_end - ", N, "_bc));\n",
        "  ciao_frame_begin_s(ctx);\n",
        "  status = ciao_boot_lib(ctx);\n",
        "  ciao_frame_end_s(ctx);\n",
        "  return status == 0 ? ctx : NULL;\n",
        "}\n",
        "void ", N, "_close(ciao_ctx ctx) {\n",
        "  (void)ctx;\n",
        "}\n"]).

% The main() of a linked executable (as the one of the engine executable,
% eng_main.c, with the bytecode in memory)
main_c(Name, Bases) := Text :-
    atom_codes(Name, N),
    findall(M, ( member(B, Bases), path_split(B, _, M) ), Ms),
    ( Ms = [] -> Init = "", SetInit = ""
    ; Init = ~append_all(["static void init_everything(void) {\n",
                          ~append_all(~mod_inits(Ms)), "}\n"]),
      SetInit = "  eng_set_init_everything(init_everything);\n"
    ),
    Text = ~append_all([
        "/* Generated by ciaoc -S (see nativelink__image.pl) */\n",
        "#include <ciao/eng.h>\n",
        "#include <ciao/eng_start.h>\n",
        "extern const unsigned char ", N, "_bc[], ", N, "_bc_end[];\n",
        Init,
        "int main(int argc, char *argv[]) {\n",
        SetInit,
        "  eng_set_boot_bytecode(", N, "_bc, (size_t)(", N, "_bc_end - ", N, "_bc));\n",
        "  engine_exit(engine_start(argc, argv));\n",
        "  return 0;\n",
        "}\n"]).

mod_inits([]) := [].
mod_inits([M|Ms]) := [~append_all(["  { void ", A, "_init(char *module); define_c_static_mod(\"", A, "\"); ",
                                   A, "_init(\"", A, "\"); }\n"])|~mod_inits(Ms)] :-
    atom_codes(M, A).

% Api: the text of ciao_prolog.h (inlined), or no (included)
header(Name, ExtraI, LinkLine, Api) := Text :-
    atom_codes(Name, N),
    atom_codes(ExtraI, EI),
    atom_codes(LinkLine, LL),
    ( Api = no -> ApiText = "#include <ciao_prolog.h>\n"
    ; ApiText = ~append_all(["\n/* ciao_prolog.h (the API of the engine in this library) */\n",
                             Api, "\n"])
    ),
    Text = ~append_all([
        "/* Generated by ciaoc --lib.  Compile a host with: -I<dir>", EI, "\n",
        "   and link it with: -L<dir> ", LL, "\n",
        "   (<dir>: where this library is; see lib", N, ".pc for pkg-config) */\n",
        "#ifndef LIB", N, "_H\n#define LIB", N, "_H\n",
        ApiText,
        "/* Initialize Ciao (if needed), load this library's program and run the\n",
        "   initialization of its modules; then use the API of ciao_prolog.h.\n",
        "   NULL if that start failed (e.g., a module loaded at run time, or its\n",
        "   foreign library, not found; reported on stderr): the engine must not\n",
        "   be used then */\n",
        "ciao_ctx ", N, "_open(int argc, char **argv);\n",
        "void ", N, "_close(ciao_ctx ctx);\n",
        "#endif\n"]).

% The libraries to link a host with (after -L<dir>): this one, the
% engine if it is not inside (-s, the default mode), and the libraries
% of the system
link_line(Kind, Name, WithEngine, EngA, EngLibs, SysLibs) := Line :-
    ( Kind = archive, WithEngine = no -> Eng = [EngA]
    ; Kind = shared, WithEngine = no -> Eng = [~eng_shared_opts(EngA)]
    ; Eng = []
    ),
    ( Kind = archive -> Sys = ~append(EngLibs, SysLibs) ; Sys = [] ),
    Line = ~join_atoms([~atom_concat('-l', Name)|~append(Eng, Sys)]).

% (relocatable: the paths are relative to the .pc file, ${pcfiledir})
pc_file(Name, ExtraI, LinkLine) := Text :-
    atom_codes(Name, N),
    atom_codes(ExtraI, EI),
    atom_codes(LinkLine, L),
    Text = ~append_all([
        "prefix=${pcfiledir}\n",
        "libdir=${prefix}\n",
        "includedir=${prefix}\n\n",
        "Name: lib", N, "\n",
        "Description: Ciao program ", N, " as a library (ciaoc --lib)\n",
        "Version: 0\n",
        "Cflags: -I${includedir}", EI, "\n",
        "Libs: -L${libdir} ", L, "\n"]).

% ciao_prolog.h, in an include directory of CFlags
api_header(CFlags) := P :-
    ( member(F, CFlags), atom_concat('-I', D, F),
      P = ~path_concat(D, 'ciao_prolog.h'), file_exists(P) -> true
    ; message(error, ['ciao_prolog.h not found in the flags of ciao-config']), fail
    ).

eng_shared_opts(EngA) := Opts :-
    path_split(EngA, Dir, _),
    Opts = ~atom_concat(['-L', Dir, ' -lciaoengine']).

% ---------------------------------------------------------------------------
% Archives and shared libraries

make_archive(Out, Objs, As, Tmp) :-
    ( file_exists(Out) -> delete_file(Out) ; true ),
    ( get_os('DARWIN') ->
        append(Objs, As, Ins),
        run(libtool, ['-static', '-no_warning_for_no_symbols', '-o', Out|Ins])
    ; % (an MRI script: objects and the members of the archives)
      Script = ~path_concat(Tmp, 'ar.mri'),
      atom_codes(Out, O),
      findall(L, ( member(A, As), atom_codes(A, AC), append("ADDLIB ", AC, L0), append(L0, "\n", L) ), Ls),
      findall(L, ( member(Ob, Objs), atom_codes(Ob, OC), append("ADDMOD ", OC, L0), append(L0, "\n", L) ), Ms),
      string_to_file(~append_all(["CREATE ", O, "\n", ~append_all(Ls), ~append_all(Ms), "SAVE\nEND\n"]), Script),
      run(sh, ['-c', ~atom_concat(['ar -M < ', Script])])
    ).

make_shared(Out, File, Name, Objs, ForeignAs, EngAs, WithEngine, EngA, EngLibs, SysLibs, CC, Tmp) :-
    atom_codes(Name, N),
    ( get_os('DARWIN') ->
        Exp = ~path_concat(Tmp, 'exports.txt'),
        string_to_file(~append_all(["_", N, "_open\n_", N, "_close\n_ciao_*\n"]), Exp),
        Shared = ['-dynamiclib', ~atom_concat('-Wl,-install_name,@rpath/', File),
                  ~atom_concat('-Wl,-exported_symbols_list,', Exp)],
        WholeA = ~force_load_darwin(EngAs)
    ; Ver = ~path_concat(Tmp, 'exports.map'),
      string_to_file(~append_all(["{ global: ", N, "_open; ", N, "_close; ciao_*; local: *; };\n"]), Ver),
      Shared = ['-shared', ~atom_concat('-Wl,-soname,', File), ~atom_concat('-Wl,--version-script,', Ver)],
      WholeA = ~whole_archive_gnu(EngAs)
    ),
    ( WithEngine = no -> EngLink = [~atom_concat('-L', ~dir_of(EngA)), '-lciaoengine'] ; EngLink = [] ),
    findall(L, ( member(L, EngLibs), \+ atom_concat(_, '.a', L) ), Sys0),
    append(Sys0, SysLibs, Sys),
    Args = ~append_all_l([Shared, ['-o', Out], Objs, ForeignAs, WholeA, EngLink, Sys]),
    run(CC, Args).

force_load_darwin([]) := [].
force_load_darwin([A|As]) := ['-Wl,-force_load', A|~force_load_darwin(As)].

whole_archive_gnu([]) := [].
whole_archive_gnu(As) := ~append(['-Wl,--whole-archive'|As], ['-Wl,--no-whole-archive']).

dir_of(F) := D :- path_split(F, D, _).

% ---------------------------------------------------------------------------
% The configuration of the engine, from ciao-config

% (Kind: the image, for the message if there is no C compiler)
ciao_config(Kind) := [cc(CC), cflags(CFlags), ldflags(LdFlags), engine_a(EngA), libs(Libs)] :-
    Tool = ~path_concat(~ciao_root, 'build/bin/ciao-config'),
    CC = ~config_word(Tool, '--cc'),
    check_cc(Kind, CC),
    CFlags = ~config_words(Tool, '--cflags'),
    LdFlags = ~config_words(Tool, '--ldflags'),
    Libs0 = ~config_words(Tool, '--libs'),
    ( member(EngA, Libs0), atom_concat(_, 'libciaoengine.a', EngA) -> true
    ; message(error, ['ciao-config --libs gives no libciaoengine.a']), fail
    ),
    findall(L, ( member(L, Libs0), L \== EngA ), Libs).

% The C compiler of the engine can be run
check_cc(Kind, CC) :-
    ( atom_concat('/', _, CC) -> P = CC ; P = path(CC) ),
    ( catch(process_call(P, ['--version'], [stdout(null), stderr(null), status(0)]), _, fail) -> true
    ; Kind = exec ->
        message(error, ['-S links the executable with the C toolchain (', CC,
                        ', from ciao-config), which is not available.  Install it, or use',
                        ' --po-embed tail (no compiler needed; foreign code in shared',
                        ' libraries next to the executable; not signable on macOS)']),
        fail
    ; message(error, ['A library is made with the C toolchain (', CC,
                      ', from ciao-config), which is not available']),
      fail
    ).

config_word(Tool, Opt) := W :-
    [W|_] = ~config_words(Tool, Opt).

config_words(Tool, Opt) := Ws :-
    process_call(Tool, [Opt], [stdout(string(Cs0)), status(0)]),
    findall(C, ( member(C, Cs0), C \== 0'\n ), Cs), % (one line)
    atom_codes(A, Cs),
    parse_shell_args(A, Ws).

% ---------------------------------------------------------------------------

run(Cmd, Args) :-
    ( atom_concat('/', _, Cmd) -> P = Cmd ; P = path(Cmd) ),
    process_call(P, Args, [status(St)]),
    ( St == 0 -> true
    ; message(error, ['Failed (status ', St, '): ', Cmd, ' ', Args]), fail
    ).

append_all([]) := [].
append_all([X|Xs]) := ~append(X, ~append_all(Xs)).

append_all_l(Ls) := ~append_all(Ls).

join_atoms([]) := ''.
join_atoms([X]) := X :- !.
join_atoms([X|Xs]) := ~atom_concat([X, ' ', ~join_atoms(Xs)]).
