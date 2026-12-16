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
:- use_module(library(system), [copy_file/3, file_exists/1, file_property/2]).
:- use_module(library(system_extra), [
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
% (ciaoc of stage F, the final stage of the boot, a program of its car,
% see autoboot.sh)
stageF_ciaoc := ~path_concat(~eng_path(engdir, ~stageF_eng_def), 'ciaoc.sta').
ciaosh_exec := ~cmd_path(core, plexe, 'ciaosh').

:- use_module(ciaobld(config_common), [cmd_path/4, libcmd_path/4, stageF_eng_def/1]).
:- use_module(ciaobld(cpx_process), [cpx_process_call/3]).
:- use_module(engine(system_info), [ciao_c_headers_dir/1]).

:- use_module(ciaobld(bundle_configure), [
    set_prolog_flags_from_bundle_flags/1
]).

:- export(invoke_stageF_ciaoc/2).
% Run ciaoc of stage F, on its engine (made by the boot: when it is
% missing, e.g., build/tmpcomp was removed, the build stops); as every
% ciaoc of the boot, it refuses compilation modules that it does not
% link in (see scan_bootstrap_opts.sh)
invoke_stageF_ciaoc(Args, Opts) :-
    ( file_exists(~stageF_ciaoc) -> true
    ; throw(error_msg("stage F is missing (~w): run ./ciao-boot.sh boot-build", [~stageF_ciaoc]))
    ),
    cpx_process_call(~stageF_ciaoc, ['--static-comp-modules'|Args], [stageF|Opts]).

:- export(ciaobase_by_stageF/0).
% The ciaoc that makes core.ciaobase (the engine, ciaoc, the shell) is
% that of stage F: in the boot builder (it runs with the headers of
% stage F, see autoboot.sh), or when build/bin/ciaoc does not exist yet;
% otherwise build/bin/ciaoc
ciaobase_by_stageF :-
    ( ciao_c_headers_dir(~eng_path(hdir, ~stageF_eng_def)) -> true
    ; \+ file_exists(~ciaoc)
    ).

:- export(invoke_ciaobase_ciaoc/2).
% Run the ciaoc that makes core.ciaobase (see ciaobase_by_stageF/0);
% build/bin/ciaoc is dynamic: when it cannot be assembled (exit status
% 70, a module that it loads changed since it was compiled), the build
% stops (that ciaoc is remade by stage F after the boot checks it)
invoke_ciaobase_ciaoc(Args, Opts) :-
    ( ciaobase_by_stageF ->
        invoke_stageF_ciaoc(Args, Opts)
    ; cpx_process_call(~ciaoc, Args, [cfgdefault_eng, status(St)|Opts]),
      ( St = 0 -> true
      ; St = 70 ->
          throw(error_msg("~w cannot run (exit 70: a module it loads changed since it was compiled): run ./ciao-boot.sh boot-rebuild && ./ciao-boot.sh build --bin core.ciaobase", [~ciaoc]))
      ; throw(error_msg("~w failed (exit ~w)", [~ciaoc, St]))
      )
    ).

:- use_module(engine(internals), [po_filename/2, itf_filename/2]).
:- use_module(library(compiler/nativelink/eng_defs), [eng_path/3]).

:- export(clean_mod_files/1).
% Delete the compiled files of module Base, as this process locates
% them
clean_mod_files(Base) :-
    del_file_nofail(~po_filename(Base)),
    del_file_nofail(~itf_filename(Base)).

:- export(invoke_ciaoc/1).
invoke_ciaoc(Args) :-
    cpx_process_call(~ciaoc, Args, [cfgdefault_eng]).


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
    absolute_file_name(ciaobld(ciaosh_batch), Batch,
        [file_type(source), access(read)]),
    Opts2 = [cfgdefault_eng, stdin(terms(Cmds3))|Opts],
    cpx_process_call(~ciaosh_exec, ['-q', '-f', '-u', Batch], Opts2).

:- use_module(engine(stream_basic), [absolute_file_name/3]).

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
%  - 'ciaobase_ciaoc': the ciaoc that makes core.ciaobase (see
%    invoke_ciaobase_ciaoc/2)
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
    ; ensure_builddir(Bundle, 'bin'),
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
        cpx_process_call(~ciaoc, ['--foreign-libdir', '../lib'|Args], [cfgdefault_eng, cwd(Dir)])
    ; member(ciaobase_ciaoc, Opts) ->
        ensure_builddir(Bundle, 'cache'),
        invoke_ciaobase_ciaoc(Args, [cwd(Dir)])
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
:- doc(section, "Build of engines").

:- use_module(library(compiler/nativelink/eng_defs),
    [eng_mainbase/2, eng_target/2, eng_debug_level/2, eng_opts/2,
     active_eng_name/3]).
:- use_module(library(format_to_string), [format_to_string/3]).

:- export(eng_build/1).
% Build the engine Eng (an eng_def/3, see eng_defs): its car, made by the
% ciaoc that makes core.ciaobase (see invoke_ciaobase_ciaoc/2), which
% writes its configuration from the options of its engine module, and
% the absmach options of Eng (--absmach-opts, see carmaker)
eng_build(Eng) :-
    normal_message("compiling ~w (engine)", [~active_eng_name(exec, Eng)]),
    In = ~atom_concat(~eng_mainbase(Eng), '.pl'),
    path_split(In, Dir, _),
    ( member(absmach_opts(Ds), ~eng_opts(Eng)) ->
        format_to_string("~q", [Ds], DsS),
        atom_codes(DsA, DsS),
        AbsmachOpts = ['--absmach-opts', DsA]
    ; AbsmachOpts = []
    ),
    % (-x: the libraries that its boot archive packs are compiled if
    % needed, e.g., those of the runtime of the WebAssembly engine)
    invoke_ciaobase_ciaoc(['-x', '--car', '-o', ~eng_path(engdir, Eng),
                           '--target', ~eng_target(Eng),
                           '--debug-level', ~eng_debug_level(Eng)|
                           ~append(AbsmachOpts, [In])],
                          [cwd(Dir)]).

:- export(eng_clean/1).
% Clean the engine Eng (none if it was never built, e.g., the wasm
% engines without emscripten): ciaoc --car-clean (see carmaker)
eng_clean(Eng) :-
    EngDir = ~eng_path(engdir, Eng),
    ( file_exists(EngDir) ->
        invoke_ciaobase_ciaoc(['--car-clean', EngDir], [])
    ; true
    ).

% ===========================================================================
:- doc(section, "Engine headers for bytecode executables").

:- use_module(engine(io_basic)).

:- use_module(library(pathnames), [path_relative_to/3]).
:- use_module(library(pathnames), [path_dirname/2]).
:- use_module(library(stream_utils), [open_output/2, close_output/1]).
:- use_module(library(compiler/nativelink/eng_defs), [eng_path/3]).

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
    path_relative_to(Dir, File, Rel0),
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
    ; member(ciaobase_ciaoc, Props) ->
        % TODO: it should use 'build' configuration
        ( ciaobase_by_stageF ->
            normal_message("compiling ~w (~w) [using ciaoc (stage F)]", [Output, What])
        ; normal_message("compiling ~w (~w)", [Output, What])
        ),
        b_make_exec(Bundle, In, Output, [ciaobase_ciaoc|Opts])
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
        [cfgdefault_eng, stdin(atmlist(Files)), stdout(pipe(Out)), status(_), background(P)]),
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
:- use_module(engine(internals), [dir_cache_name/2]).
:- use_module(library(source_tree),
    [clean_compiler_output/1, clean_compiler_output_prefix/2]).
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
    clean_compiler_output(AbsDir).

clean_cachedir_prefix(Prefix) :-
    path_split(Prefix, CacheDir, RelPrefix),
    clean_compiler_output_prefix(CacheDir, RelPrefix).

% The bndls/ catalog of a workspace (see internals:wksp_bundle_dirs/3)
bndls_catalog(Dir) :-
    path_split(Dir, _, 'bndls'),
    path_concat(Dir, 'BUNDLE_CATALOG', Mark),
    file_exists(Mark).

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
    cpx_process_call(~ciaoc, ['--clean', '--stdin'], [cfgdefault_eng, stdin(atmlist(Bases))]).

