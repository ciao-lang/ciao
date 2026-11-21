:- module(_, [], [assertions, fsyntax, hiord, dcg]).

:- doc(title,  "Build code using the Ciao compiler").
:- doc(author, "Jose F. Morales").
:- doc(author, "The Ciao Development Team").

:- doc(module, "This is a wrapper around @apl{ciaoc} (and other Ciao
   tools) that extends the functionality of the Ciao compiler:

   @begin{itemize}
   @item Invoke the compiler as a external processes
   @item Batch compilation of collection of modules
   @item Emulator generation and compilation
   @end{itemize}
").

% (improvements)
:- doc(bug, "Add interface to ciaopp").
:- doc(bug, "Add interface to optim_comp").
:- doc(bug, "Better build plans, start several jobs (workers)").

% TODO: With CIAOCCACHE (out-of-tree builds) enabled by default, the
%  bootstrap system could be simplified to a (reduced?) toplevel.

:- use_module(library(lists), [member/2, append/3]).
:- use_module(library(aggregates), [findall/3]).
%
:- use_module(library(system_extra), [
    mkpath/1,
    ignore_nosuccess/1,
    del_file_nofail/1,
    create_rel_link/2]).
%
:- use_module(library(pathnames), [path_concat/3, path_split/3, path_get_relative/3, path_basename/2]).
:- use_module(library(bundle/bundle_paths), [bundle_path/3, bundle_path/4]).
%
:- use_module(ciaobld(messages_aux),
    [normal_message/2, verbose_message/2]).
:- use_module(library(messages), [show_message/3]).
%
:- use_module(ciaobld(builder_aux),
    [ensure_builddir/2,
     remove_dir_nofail/1]).

% ===========================================================================
:- doc(section, "Interface to Compilers").

ciaoc := ~cmd_path(core, plexe, 'ciaoc').
bootstrap_ciaoc := ~bundle_path(core, 'bootstrap/ciaoc.car/ciaoc.sta'). % TODO: simplify, just copy like in optim_comp .car
ciaosh_exec := ~cmd_path(core, plexe, 'ciaosh').

:- use_module(ciaobld(config_common), [cmd_path/4, libcmd_path/4]).
:- use_module(ciaobld(cpx_process), [cpx_process_call/3]).

:- use_module(ciaobld(bundle_configure), [
    set_prolog_flags_from_bundle_flags/1
]).

:- export(invoke_boot_ciaoc/2).
invoke_boot_ciaoc(Args, Opts) :-
    cpx_process_call(~bootstrap_ciaoc, Args, [boot|Opts]).

bootstrap_builder := ~bundle_path(core, bootbuilddir, 'bin/ciao_builder.sta').

:- export(invoke_boot_builder/2).
% Run the bootstrap builder (with the environment of the bootstrap
% compiler, e.g., to see the files it produced)
invoke_boot_builder(Args, Opts) :-
    cpx_process_call(~bootstrap_builder, Args, [boot|Opts]).

:- use_module(engine(internals), [po_filename/2, itf_filename/2]).
:- use_module(engine(system_info), [ciao_c_headers_dir/1]).
:- use_module(ciaobld(config_common), [boot_eng_def/1]).
:- use_module(ciaobld(eng_defs), [eng_path/3]).

:- export(clean_mod_files/1).
% Delete the compiled files of module Base, as this process locates
% them (see also clean_boot_mod/1)
clean_mod_files(Base) :-
    del_file_nofail(~po_filename(Base)),
    del_file_nofail(~itf_filename(Base)).

:- export(clean_boot_mod/1).
% Delete the compiled files of module Base, as the bootstrap compiler
% locates them: here if this is the bootstrap builder, else in the
% bootstrap builder
clean_boot_mod(Base) :-
    ( running_boot ->
        clean_mod_files(Base)
    ; invoke_boot_builder([clean_mod, Base], [])
    ).

% This process runs with the bootstrap engine (whose C headers select
% build-boot/cache in internals:update_cache_dir/0)
running_boot :-
    ciao_c_headers_dir(HDir),
    HDir == ~eng_path(hdir, ~boot_eng_def).

:- export(invoke_ciaoc/1).
invoke_ciaoc(Args) :-
    cpx_process_call(~ciaoc, Args, []).

:- use_module(ciaobld(eng_defs), [eng_boot_main/2]).
:- export(build_eng_boot/1).
% Make the boot archive of Eng in its directory (shared by its
% configurations): what its boot program reaches (see eng_boot_main/2),
% packed by the ciaoc of this build, from the current .po
build_eng_boot(Eng) :-
    Archive = ~eng_path(boot_archive, Eng),
    normal_message("creating ~w (boot archive)", [~path_basename(Archive)]),
    invoke_ciaoc(['-x', '--archive', '-o', Archive, ~eng_boot_main(Eng)]).

:- export(invoke_ciaosh_batch/1).
% (fails if the batch does not exit with status 0)
invoke_ciaosh_batch(Cmds) :-
    invoke_ciaosh_batch(Cmds, [status(S)]),
    S = 0.

:- export(invoke_ciaosh_batch/2).
% Batch execution of queries using ciaosh and current config prolog
% flags.  ciaosh exits with status 1 at the first query that throws or
% fails (see ciaosh_batch.pl).
% TODO: Create a module instead? (remember to call clean_mods/1)
invoke_ciaosh_batch(Cmds, Opts) :-
    add_config_prolog_flags(Cmds, Cmds2),
    batch_queries(Cmds2, Cmds3),
    absolute_file_name(ciaobld(ciaosh_batch), Batch),
    Opts2 = [stdin(terms(Cmds3))|Opts],
    cpx_process_call(~ciaosh_exec, ['-q', '-f', '-u', Batch], Opts2).

:- use_module(engine(stream_basic), [absolute_file_name/2]).

add_config_prolog_flags(Cmds, CmdsR) :-
    set_prolog_flags_from_bundle_flags(SetPrologFlags),
    append(SetPrologFlags, Cmds, CmdsR).

batch_queries([], []).
batch_queries([Q|Qs], [batch_query(Q, Q)|Qs2]) :-
    batch_queries(Qs, Qs2).


% ===========================================================================
:- doc(section, "_Build of Executables").

% Build the executable for InDir/InFile, store in the build area for the
% specified Bundle and select the current version (add a symbolic link).
%
% @var{Opts} indicate the compilation options. The options indicate
% the compiler iteration that is used:
%
%  - 'bootstrap_ciaoc': initial bootstrap ciaoc
%  - 'final_ciaoc': (default)
%      final ciaoc compiler (fixpoint when self-compiling)
%  - 'libexec': command not run directly by humans
%
% Other options are:
%
%  - 'static': build a static executable (self-contained, so that
%     changes in the compiled system libraries does not affect it)
%  - 'standalone': standalone executable (self-contained, including
%     engine)
%
b_make_exec(Bundle, InFile, OutFile, Opts) :-
    ( member(libexec, Opts) ->
        ensure_builddir(Bundle, 'libexec'),
        FileBuild = ~libcmd_path(Bundle, plexe, OutFile)
    ; ensure_builddir(Bundle, 'bin'), % TODO: for 'bootstrap_ciaoc' it assumes that we want the output in build/ and not build-boot/!
      FileBuild = ~cmd_path(Bundle, plexe, OutFile)
    ),
    path_split(InFile, Dir, Base),
    In = ~atom_concat(Base, '.pl'),
    ciaoc_args(Opts, FileBuild, In, Args, []),
    ( member(final_ciaoc, Opts) ->
        ensure_builddir(Bundle, 'cache'), % (for out-of-tree builds) % TODO: create dir from ciaoc?
        % (the foreign libraries of the commands, in build/bin and
        % build/libexec, go to build/lib; not for the bootstrap ciaoc,
        % which has no such option)
        cpx_process_call(~ciaoc, ['--foreign-libdir', '../lib'|Args], [cwd(Dir)])
    ; member(bootstrap_ciaoc, Opts) ->
        cpx_process_call(~bootstrap_ciaoc, Args, [boot, cwd(Dir)])
    ; throw(bad_opts_in_b_make_exec(Opts))
    ).

ciaoc_args(Opts, FileBuild, In) -->
    ['-x'], % TODO: always?
    ( { member(static, Opts)} -> ['-s']
    ; { member(standalone, Opts) } -> ['-S']
    ; []
    ),
    ['-o', FileBuild],
    [In].

% ---------------------------------------------------------------------------
%% Create bundle archives

%% % TODO: This is currently disabled:
%% %  - we should ask the compiler instead of searching the whole bundle
%% %  - 
%% % TODO: Implement in a completely different way: ask the compiler for
%% %   that information (it is in the .itf file)
%% % :- use_module(library(source_tree), [current_file_find/3]).
%% 
%% % Find modules with platform specific compiled code
%% :- export(enum_platdep_mod/2).
%% enum_platdep_mod(FileName, FileA) :-
%%      % TODO: ad-hoc!
%%      ( BaseDir = ~bundle_path(core, 'lib')
%%      ; BaseDir = ~bundle_path(core, 'library')
%%      ; BaseDir = ~bundle_path(..., ...)
%%      ),
%%      current_platdep_module(BaseDir, FileName, FileA).
%% 
%% current_platdep_module(BaseDir, FileName, FileA) :-
%%      % TODO: coupled with the foreign interface...
%%      current_file_find(compilable_module, BaseDir, FileName),
%%      atom_concat(FileBase, '.pl', FileName),
%%      a_filename(FileBase, FileA),
%%      file_exists(FileA).

% ---------------------------------------------------------------------------
:- doc(section, "Bootstrap management").
% TODO: generalize as eng+noarch copy?

:- use_module(library(system), [copy_file/3]).
:- use_module(ciaobld(eng_defs), [emugen_code_dir/3]).

:- export(promote_bootstrap/1).
:- pred promote_bootstrap(Eng) # "Promote the current
   @tt{ciaoc} and products of @lib{emugen} as the next bootstrap
   compiler (@tt{ciaoc.sta} and absmach code)".

% TODO: Synchronize with CFILES in builder/src/tests_emugen.bash
% TODO: Synchronize with ':- native_export' in 'ciaoengine.pl'.
%
bootstrap_noarch(~ciaoc, 'ciaoc.sta'). % TODO: customize
% 
:- export(bootstrap_code_file/1).
% Files generated by emugen (in emugen_code_dir/3)
bootstrap_code_file('wamloop.c').
bootstrap_code_file('eng_info_mk').
bootstrap_code_file('eng_info_sh').
bootstrap_code_file('instrdefs.h').
bootstrap_code_file('absmachdef.h').

promote_bootstrap(Eng) :-
    check_bootstrap_engine_config, % (before anything is backed up or copied)
    date_token(Token), % date token for backups 
    % Path for saved bootstrap
    Target = ~bundle_path(core, 'bootstrap/ciaoc.car'),
    % Ensure that backup directory exists
    BackupDir = ~bundle_path(core, 'bootstrap/backup'),
    mkpath(BackupDir),
    % Path for ciaoc.car backup
    path_concat(BackupDir, ~atom_concat('ciaoc.car-', Token), Backup),
    mkpath(Backup),
    % Backup bootstrap and update
    promote_bootstrap_(Eng, Target, Backup).

promote_bootstrap_(Eng, Target, Backup) :-
    ( % (failure-driven loop)
      ( bootstrap_noarch(Orig, Dest0), Copy = noheader
      ; bootstrap_code_file(Orig0), Dest0 = Orig0, Copy = plain,
        emugen_code_dir(Eng, Orig0, Dir),
        path_concat(Dir, Orig0, Orig)
      ),
      path_concat(Backup, Dest0, DestBak),
      path_concat(Target, Dest0, Dest),
      copy_file(Dest, DestBak, [overwrite]),
      promote_copy(Copy, Orig, Dest),
      fail
    ; true
    ).

promote_copy(plain, Orig, Dest) :-
    copy_file(Orig, Dest, [overwrite]).
promote_copy(noheader, Orig, Dest) :-
    copy_without_exec_header(Orig, Dest).

:- use_module(library(process), [process_call/3]).
:- use_module(library(system), [file_property/2]).
:- use_module(library(stream_utils), [file_to_string/2]).

% The bootstrap compiler has no exec header: it is always run as
% `ciaoengine ARGS -C -b ciaoc.sta` (autoboot.sh, cpx_process_call/3),
% and the header of build/bin/ciaoc names the CIAOROOT of this machine.
% It is the exec header file (copied verbatim by exemaker), checked to be
% a prefix of Orig.
copy_without_exec_header(Orig, Dest) :-
    Header = ~eng_exec_header,
    file_property(Header, size(N)),
    file_to_string(Header, HeaderStr),
    process_call(path(head), ['-c', ~number_atom(N), Orig], [stdout(string(Prefix))]),
    ( Prefix == HeaderStr -> true
    ; throw(error_msg("~w does not start with the exec header ~w", [Orig, Header]))
    ),
    N1 is N + 1,
    process_call(path(tail), ['-c', ~atom_concat('+', ~number_atom(N1)), Orig],
                 [stdout(file(Dest))]).

number_atom(N) := A :- number_codes(N, Cs), atom_codes(A, Cs).

:- export(check_bootstrap_engine_config/0).
% The promoted emugen products (eng_info_mk lists the engine's sources) are
% what every build of the boot engine compiles, distributions included, so
% they are generated with one known engine configuration: the compilation
% facts in core/engine/ciaoengine_config_auto.pl must be those of the tracked
% reference core/engine/ciaoengine_config_bootstrap.pl.  Compared as sets of
% clauses, so the reference can list them in any order and say in a comment
% what it is for.
check_bootstrap_engine_config :-
    Auto = ~bundle_path(core, 'engine/ciaoengine_config_auto.pl'),
    Ref = ~bundle_path(core, 'engine/ciaoengine_config_bootstrap.pl'),
    ( file_exists(Auto) -> file_to_terms(Auto, AutoCs)
    ; throw(error_msg("Cannot promote: ~w does not exist (build the engine first).", [Auto]))
    ),
    file_to_terms(Ref, RefCs),
    ( sort(AutoCs, Cs), sort(RefCs, Cs) -> true
    ; throw(error_msg(
        "Cannot promote: the engine was not built with the reference~n"||
        "  configuration.~n"||
        "    ~w: ~q~n"||
        "    ~w: ~q~n"||
        "  Reconfigure and rebuild the engine, or update the reference.",
        [Auto, AutoCs, Ref, RefCs]))
    ).

:- use_module(library(terms_io), [file_to_terms/2]).
:- use_module(library(system), [file_exists/1]).
:- use_module(library(terms), [atom_concat/2]).
:- use_module(library(system), [datime/9]).

% Obtain a date token for backups (YmdHMS format)
date_token(DateAtm) :-
    datime(_T, Year, Month, Day, Hour, Min, Sec, _WeekDay, _YearDay),
    DateAtm = ~atom_concat([
        ~number_to_atm2(Year),
        ~number_to_atm2(Month),
        ~number_to_atm2(Day),
        ~number_to_atm2(Hour),
        ~number_to_atm2(Min),
        ~number_to_atm2(Sec)]).

% From natural number to atom, with at least 2 digits
number_to_atm2(X, Y) :-
    number_codes(X, Cs0),
    ( X < 10 -> Cs = "0"||Cs0 ; Cs = Cs0 ),
    atom_codes(Y, Cs).

% ---------------------------------------------------------------------------
:- doc(section, "Engine headers for bytecode executables").

:- use_module(engine(io_basic)).

% The header of bytecode executables (core/lib/compiler/header, a
% fixed file copied by exemaker before the bytecode; the engine skips
% it).  A shell script that runs the engine: CIAOENGINE, or the one
% under CIAOROOT, or else found without any absolute path (so that
% executables can be moved with the Ciao root): next to the executable
% (<dir>/../eng/..., as in the build/bin of a root or of a global
% installation, also through symlinks), or next to the `ciao' command
% in PATH (e.g., executables in a workspace, or made with `ciaoc -o').
% CIAOOS+CIAOARCH and CIAODBG select another engine of the same root.
% Only following a symlink starts another process (readlink).
% TODO: native .exe stubs for win32?
eng_exec_header := ~bundle_path(core, 'lib/compiler/header').

:- use_module(library(system_extra), [relpath/3]).
:- use_module(library(pathnames), [path_dirname/2]).
:- use_module(library(stream_utils), [open_output/2, close_output/1]).
:- use_module(ciaobld(eng_defs), [eng_path/3]).

% TODO: use .cmd (winnt) instead of .bat extension?

:- export(create_windows_bat/6).
% Create a .bat exec header for executing OrigCmd (for Windows)
%   Opts: extra arguments for OrigCmd
%   EngExecOpts: extra arguments for the engine executableitself
% The engine and OrigCmd are given relative to the directory of the
% .bat file (%~dp0, with a trailing \\), so that the tree can be moved.
create_windows_bat(Eng, BatCmd, Opts, EngExecOpts, OrigBundle, OrigCmd) :-
    EngBin = ~eng_path(exec, Eng),
    %
    BatFile = ~cmd_path(OrigBundle, ext('.bat'), BatCmd),
    OrigFile = ~cmd_path(OrigBundle, plexe, OrigCmd),
    path_dirname(BatFile, BatDir),
    %
    open_output(BatFile, Out),
    % TODO: missing quotation (e.g., of \")
    display('@"%~dp0'), display(~win_relpath(BatDir, EngBin)), display('"'),
    display(' %* '),
    ( Opts = '' -> true ; display(Opts), display(' ') ),
    display('-C '),
    ( EngExecOpts = '' -> true ; display(EngExecOpts), display(' ') ),
    display('-b \"%~dp0'),
    display(~win_relpath(BatDir, OrigFile)),
    display('\"'),
    nl,
    close_output(Out).

% Path of File relative to Dir, with \\ as separator
win_relpath(Dir, File) := Rel :-
    relpath(Dir, File, Rel0),
    atom_codes(Rel0, Cs0),
    win_seps(Cs0, Cs),
    atom_codes(Rel, Cs).

win_seps([], []).
win_seps([0'/|Cs0], [0'\\|Cs]) :- !, win_seps(Cs0, Cs).
win_seps([C|Cs0], [C|Cs]) :- win_seps(Cs0, Cs).

% ===========================================================================
:- doc(section, "Batch compilation of sets of modules").

:- use_module(library(source_tree), [current_file_find/3]).
:- use_module(library(system_extra), [istty/1]).

% TODO: cmd_build/1 can only build Prolog applications. Add plug-ins?
%   Or rewrite the special applications in some that that
%   'b_make_exec' understand?  (see 'Use packages to generate
%   script files' in my TODO list)

% TODO: show the same kind of messages that are used when compiling libraries
:- export(cmd_build/1).
cmd_build(cmd_def(Bundle, In, Output, Props)) :-
    prop_opts(Props, Opts, []),
    ( member(libexec, Opts) -> What = libexec ; What = command ),
    ( member(shscript, Props) ->
        true % TODO: invoke custom build predicate
    ; member(bootstrap_ciaoc, Props) ->
        % use bootstrap ciaoc
        % TODO: it should use 'build' configuration
        normal_message("compiling ~w (~w) [using bootstrap compiler]", [Output, What]),
        b_make_exec(Bundle, In, Output, [bootstrap_ciaoc|Opts])
    ; % member(final_ciaoc, Props) ->
      % use final_ciaoc (default)
      % TODO: it should use 'build' configuration
      % TODO: Add options for other ciaoc iterations
      normal_message("compiling ~w (~w)", [Output, What]),
      b_make_exec(Bundle, In, Output, [final_ciaoc|Opts])
    ).

% From cmd_build/1 Props to b_make_exec/4 Opts
prop_opts(Props) -->
    prop_opt(static, Props),
    prop_opt(standalone, Props),
    prop_opt(libexec, Props).

prop_opt(Opt, Props) -->
    ( { member(Opt, Props) } -> [Opt] ; [] ).

% TODO: REMOVE, add cmd options instead
:- export(cmd_build_copy/4).
% Copy a custom binary From at binary directory of builddir as Name
cmd_build_copy(Bundle, Kind, From, Name) :-
    File = ~cmd_path(Bundle, Kind, Name),
    copy_file(From, File, [overwrite]).

% TODO: REMOVE, add cmd options instead
:- export(cmd_build_link/4).
% 'Dest' will point to 'Src'
cmd_build_link(Bundle, Kind, Src, Dest) :-
    From = ~cmd_path(Bundle, Kind, Src),
    To = ~cmd_path(Bundle, Kind, Dest),
    ignore_nosuccess(create_rel_link(From, To)).

:- use_module(library(sort), [sort/2]).
        
:- export(build_libs/3).
% Compile the modules under BaseDir of Bundle, except those under the
% directories (absolute) in Skip
build_libs(Bundle, BaseDir, Skip) :-
    ensure_builddir(Bundle, 'cache'), % (for out-of-tree builds) % TODO: create dir from ciaoc?
    % Relative dir for messages
    BundleDir = ~bundle_path(Bundle, '.'),
    ( BaseDir = BundleDir ->
        RelDir = '.'
    ; ( path_get_relative(BundleDir, BaseDir, RelDir) -> true
      ; RelDir = BaseDir
      )
    ),
    compile_modules(BaseDir, Skip, RelDir).

:- use_module(library(bundle/bundle_flags), [get_bundle_flag/2]).

% TODO: is Filter needed now?
compile_modules(BaseDir, Skip, RelDir) :-
    findall(m(Dir, File, FileName),
      compilable_modules(BaseDir, Skip, Dir, File, FileName), ModulesU),
    sort(ModulesU, Modules),
    show_duplicates(Modules),
    compile_module_list(Modules, BaseDir, RelDir).

compilable_modules(BaseDir, Skip, Dir, File, FileName) :-
    current_file_find(compilable_module, BaseDir, FileName),
    \+ ( member(D, Skip), path_get_relative(D, FileName, _) ),
    path_split(FileName, Dir, File).

show_duplicates(Modules) :-
    sort_by_file(Modules, Modules2),
    dump_duplicates(Modules2).

% TODO: This can be improved!
dump_duplicates(Modules) :-
    dump_duplicates_(Modules, [_|Modules]).

dump_duplicates_([], _).
dump_duplicates_([m(PrevFile, _, PrevFileName)|PrevModules], [m(File, _, FileName)|Modules]) :-
    ( File == PrevFile ->
        show_message(error, "Module ~w already defined in ~w", [FileName, PrevFileName])
    ; true
    ),
    dump_duplicates_(PrevModules, Modules).

sort_by_file(Modules, Modules2) :-
    sort_by_file_(Modules, Modules1),
    sort(Modules1, Modules2).

sort_by_file_([], []).
sort_by_file_([m(Dir, File, FileName)|Modules],
        [m(File, Dir, FileName)|Modules2]) :-
    sort_by_file_(Modules, Modules2).

% ---------------------------------------------------------------------------

:- use_module(library(process), [process_join/1]).

%:- export(compile_module_list/3).
compile_module_list(Modules, BaseDir, RelDir) :- 
    build_workers(Workers),
    ( Modules = [] ->
        Groups = [] % (no worker process)
    ; Workers > 1 ->
        % Do static task allocation (naive approach)
        split_k(Workers, Modules, Groups)
    ; Groups = [Modules]
    ),
    report_mode(ReportMode),
    config_flag_opts(FlagOpts),
    create_build_workers(Groups, FlagOpts, Ws),
    join_build_workers(Ws, BaseDir, RelDir, ReportMode),
    display_summary(Modules, RelDir).

% A worker: `ciaoc -c --stdin`, which compiles the modules (in one
% compiler session) and writes the name of each one when it starts
% compiling it (not of those up to date); errors are shown by ciaoc and
% do not stop the build.  Its stdout is the only pipe (process_call/3
% then sends the file list through a temporary file, before the worker
% starts), so it cannot deadlock;
% with several workers, one whose pipe is full waits until it is read
% (see join_build_workers/4).
create_build_workers([], _FlagOpts, []).
create_build_workers([Modules|Groups], FlagOpts, [w(P, Out)|Ws]) :-
    module_files(Modules, Files),
    cpx_process_call(~ciaoc, ['-c', '--stdin'|FlagOpts],
        [stdin(atmlist(Files)), stdout(pipe(Out)), status(_), background(P)]),
    create_build_workers(Groups, FlagOpts, Ws).

module_files([], []).
module_files([m(_, _, FileName)|Ms], [FileName|Fs]) :-
    module_files(Ms, Fs).

join_build_workers([], _BaseDir, _RelDir, _ReportMode).
join_build_workers([w(P, Out)|Ws], BaseDir, RelDir, ReportMode) :-
    show_progress(Out, BaseDir, RelDir, ReportMode, first, Shown),
    close(Out),
    process_join(P),
    ( Shown = first -> true ; display_done(ReportMode) ),
    join_build_workers(Ws, BaseDir, RelDir, ReportMode).

:- use_module(library(stream_utils), [get_line/2]).

% (Shown0/Shown: first until a line is shown)
show_progress(Out, BaseDir, RelDir, ReportMode, Shown0, Shown) :-
    get_line(Out, Line),
    ( Line = end_of_file -> Shown = Shown0
    ; atom_codes(FileName, Line),
      ( path_get_relative(BaseDir, FileName, File0) -> File = File0
      ; File = FileName
      ),
      display_progress(ReportMode, RelDir, File, Shown0),
      show_progress(Out, BaseDir, RelDir, ReportMode, next, Shown)
    ).

% Options for ciaoc that set the prolog flags of the configuration (as
% the options of flag_based_option/4, see optparse_tr.pl)
config_flag_opts(Opts) :-
    set_prolog_flags_from_bundle_flags(Gs),
    findall(Opt, ( member(set_prolog_flag(Flag, Value), Gs),
                   flag_option(Flag, Value, Opt) ), Opts).

flag_option(Flag, Value, Opt) :-
    atom_codes(Flag, Cs0),
    underscore_to_minus(Cs0, Cs),
    ( ( Value = yes ; Value = on ) -> Suffix = ""
    ; atom_codes(Value, Vs), Suffix = "-"||Vs
    ),
    append("--"||Cs, Suffix, OptCs),
    atom_codes(Opt, OptCs).

underscore_to_minus([], []).
underscore_to_minus([C|Cs], [D|Ds]) :-
    ( C = 0'_ -> D = 0'- ; D = C ),
    underscore_to_minus(Cs, Ds).

:- use_module(library(system), [get_numcores/1]).

build_workers(X) :-
    ( yes = ~get_bundle_flag(builder:parallel) ->
        get_numcores(X)
    ; X = 1 % parallel builds disabled
    ).

% Report mode for the progress of the workers
report_mode(repmode(EraseLine)) :-
    % Erase lines when output is attached to a TTY
    ( istty(1) -> EraseLine = yes
    ; EraseLine = no
    ).

display_summary(Modules, RelDir) :-
    length(Modules, N),
    normal_message("compiled ~w/ (~w modules)", [RelDir, N]).

:- use_module(library(format), [format/3]).

% TODO: it must have same format as normal_message, share code?

display_progress(repmode(EraseLine), RelDir, File, Shown) :-
    ( Shown = first -> C = '' ; newline_code(EraseLine, C) ),
    format(user_error, "~w   compiling ~w/~w ", [C, RelDir, File]).

display_done(repmode(EraseLine)) :-
    newline_code(EraseLine, C),
    format(user_error, "~w", [C]).

% newline_code(EraseLine, Code)
newline_code(yes, '\33\[2K\r'). % erase line and carriage-return 
newline_code(no,  '\n').

% ---------------------------------------------------------------------------

:- use_module(library(lists), [length/2]).

%:- export(split_k/3).
% Split list Xs into K groups of approximatelly equal size.
% (Empty groups are omitted)
split_k(_K, [], Groups) :- !, Groups = [].
split_k(K, Xs, Groups) :-
    length(Xs, Len),
    Q is Len//K, % quotient
    R is Len-Q*K, % reminder
    % Take R times Q+1 and the rest Q
    split_k_(Xs, Q, R, Groups).

split_k_([], _Q, _R, []) :- !.
split_k_(Xs, Q, R, [Group|Groups]) :- !,
    ( R > 0 -> R1 is R-1, N is Q+1 ; R1=R, N=Q ),
    take_n(N, Xs, Group, Xs2),
    split_k_(Xs2, Q, R1, Groups).

% Split Xs into lists As of length N and rest Bs.
% If length of Xs is less than N, As=Xs and Bs=[].
take_n(0, Xs, As, Bs) :- !, As=[], Bs=Xs.
take_n(_, [], As, Bs) :- !, As=[], Bs=[].
take_n(I, [X|Xs], [X|As], Bs) :- I > 0,
    I1 is I - 1,
    take_n(I1, Xs, As, Bs).

% ===========================================================================
:- doc(section, "Testing").

:- export(runtests_dir/2).
% Call unittests on directory Dir (recursive) of bundle Bundle
% Fails whenever a test failure is detected after executing all tests
runtests_dir(Bundle, Dir) :-
    runtests_dir(Bundle, Dir, [rtc_entry]).

:- export(runtests_dir/3).
% Call unittests on directory Dir (recursive) of bundle Bundle
% Fails whenever a test failure is detected after executing all tests
runtests_dir(Bundle, Dir, Opts) :-
    AbsDir = ~bundle_path(Bundle, Dir),
    exists_and_compilable(AbsDir),
    !,
    normal_message("running tests at ~w/", [Dir]),
    invoke_ciaosh_batch([
      use_module(library(unittest), [run_tests_in_dir_rec/3]),
      (run_tests_in_dir_rec(AbsDir, Opts, St), halt(St))
    ], [status(S)]),
    S = 0.

:- use_module(library(system), [file_exists/1]).

:- export(exists_and_compilable/1).
exists_and_compilable(Dir) :-
    path_concat(Dir, 'NOCOMPILE', NCDir),
    ( file_exists(Dir), \+ file_exists(NCDir) -> true
    ; fail
    ).

% ===========================================================================
:- doc(section, "Managing compiler output for trees").

% NOTE: Most of these are "safe" implementations that are ensured to
% work even if ciaosh or the engine are not working properly.

:- use_module(ciaobld(builder_aux), [lookup_workspace/3]).
:- use_module(engine(internals), [ciao_root/1, dir_cache_name/2]).
:- use_module(library(sh_process), [sh_process_call/3]).
:- use_module(engine(stream_basic), [fixed_absolute_file_name/3, close/1]).
:- use_module(library(system), [directory_files/2]).

:- export(clean_tree/1).
% Clean (compilation files in) a directory tree (recursively).
clean_tree(Dir) :-
    fixed_absolute_file_name(Dir, '.', AbsDir),
    ( cachedir_prefix(AbsDir, Prefix) ->
        % out-of-tree build
        clean_cachedir_prefix(Prefix)
    ; bndls_catalog(AbsDir) ->
        % (no prefix for the whole catalog: one per bundle dir in it)
        ( directory_files(AbsDir, Fs),
          member(F, Fs), \+ F = '.', \+ F = '..',
          path_concat(AbsDir, F, Sub),
          file_property(Sub, type(directory)),
          cachedir_prefix(Sub, Prefix),
            clean_cachedir_prefix(Prefix),
            fail
        ; true
        )
    ; true
    ),
    % TODO: make it optional; it should not needed with out-of-tree builds
    clean_aux(clean_tree, [Dir]).

clean_cachedir_prefix(Prefix) :-
    path_split(Prefix, CacheDir, RelPrefix),
    clean_aux(clean_cachedir, [CacheDir, RelPrefix]).

% The bndls/ catalog of a workspace (see internals:wksp_bundle_dirs/3)
bndls_catalog(Dir) :-
    path_split(Dir, _, 'bndls'),
    path_concat(Dir, 'BUNDLE_CATALOG', Mark),
    file_exists(Mark).

clean_aux(Command, Args) :-
    % TODO: reimplement in Prolog
    ciao_root(CiaoRoot),
    path_concat(CiaoRoot, 'builder/sh_src/clean_aux.sh', Sh),
    sh_process_call(Sh, [Command|Args], []).

:- export(cachedir_prefix/2).
% Ask prefix for out-of-tree builds (safe version, in build/cache).
% Dir must be an absolute path name (fails if it has no prefix, see
% internals:dir_cache_name/2).
cachedir_prefix(Dir, Prefix) :-
    lookup_workspace(Dir, Wksp, _),
    path_concat(Wksp, 'build/cache', CacheDir),
    dir_cache_name(Dir, Name),
    path_concat(CacheDir, Name, Prefix).

:- export(clean_mods/1).
% TODO: make safe version?
clean_mods([]) :- !.
clean_mods(Bases) :-
    cpx_process_call(~ciaoc, ['--clean', '--stdin'], [stdin(atmlist(Bases))]).

