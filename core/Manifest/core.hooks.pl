:- module(_, [], [dcg, ciaobld(bundlehooks)]).

:- doc(title,  "Bundle Hooks for Ciao core").

% ---------------------------------------------------------------------------

% Command-line environment
dot_shell {}.
:- include(.('dot_shell.hooks')).

% ---------------------------------------------------------------------------
% Libraries and manuals

% (hook)
lib('engine').
% (hook)
lib('lib').
% WARNING: Ciao cannot compile 'clpq' and 'clpr' together.
%   We build each of 'clpq' and 'clpr' as separate processes. They
%   cannot be compiled together since the translation module uses the
%   constraint solver itself and the attributed variable hooks are
%   mixed.
%
% TODO: obtain a more recent version of clpq,clpr (this is not
%   the latest), adapt to Ciao and port to multiattributes (or
%   qualify each term).
% (hook)
lib_force_build('library/clpq'). % See WARNING note above
% (hook)
lib_force_build('library/clpr'). % See WARNING note above
% (hook)
lib('library').
% (hook)
src('examples').

% Conditional entry for internals manual (it may be absent)
:- use_module(library(system), [file_exists/1]).
:- use_module(library(bundle/bundle_paths), [bundle_path/3]).
% (hook)
manual('ciao_internals', [main='doc/internals/SETTINGS.pl']) :-
    file_exists(~bundle_path(core, 'doc/internals/SETTINGS.pl')).

% ---------------------------------------------------------------------------
% ciaobase: the minimum part needed for @apl{ciao_builder} to compile
% the rest of the system.
%
% NOTE: This target is invoked implicitly by the builder when needed.

% NOTE: each item contains 'item_dep's to enforce a precise build order:
%   engine < ciaoc < boot archive < toplevel

% (engine needs bootstrap ciaoc)
ciaobase {}. % (Enforced by the builder for any build_bin command)
ciaobase.item_dep(engine). % (needs bootstrap ciaoc)
ciaobase.item_dep(ciaoc_). % (depends on engine)
ciaobase.item_dep(boot_archive_). % (made by ciaoc)
ciaobase.item_dep(shell_).
%
ciaoc_ {}.
ciaoc_.explicit_only.
ciaoc_.item_alias(ciaoc).
ciaoc_.item_dep(engine).
%
boot_archive_ {}.
boot_archive_.explicit_only.
boot_archive_.item_alias(boot_archive).
boot_archive_.item_dep(ciaoc_).
%
shell_ {}.
shell_.explicit_only.
shell_.item_alias(shell).
shell_.item_dep(ciaoc_).
shell_.item_dep(boot_archive_).

% ---------------------------------------------------------------------------
% Enumeration of the standalone utilities in */cmds/

core_cmds {}.
core_cmds.cmd('cmds/ciaodump').
core_cmds.cmd('cmds/pldiff').
core_cmds.cmd('cmds/ciao-serve/ciao-serve').
% TODO: temporary, see rundaemon.pl TODOs
core_cmds.cmd(rundaemon, [main='library/actmod/rundaemon', libexec]).

% ---------------------------------------------------------------------------
% Standalone compiler

ciaoc {}.
:- include(.('ciaoc.hooks')).

% ---------------------------------------------------------------------------
% The boot archive: the modules that every executable needs to start
% (those of engine/ciaoengine_boot.pl), in the directory of the engine,
% shared by its configurations (debug, profile, ...); a default
% link includes it instead of embedding them (see exemaker).  Made by
% the ciaoc just built, every time (it packs the current .po, which the
% link of ciaoc has just compiled); installed with the engine (see
% install_aux).

:- use_module(ciaobld(ciaoc_aux), [invoke_ciaoc/1]).

boot_archive {}.
boot_archive.build_bin :- % (overrides build)
    Archive = ~eng_path(boot_archive, ~default_eng_def),
    normal_message("creating ~w (boot archive)", [~path_basename(Archive)]),
    invoke_ciaoc(['-x', '--archive', '-o', Archive,
                  ~bundle_path(core, 'engine/ciaoengine_boot.pl')]).

% ---------------------------------------------------------------------------
% Interactive toplevel (ciaosh) and ciao-script runtime (ciao-shell)

shell {}.
shell.cmd('ciaosh', [main='cmds/ciaosh']).
shell.cmd('ciao-shell', [main='cmds/ciao-shell', static]).

% ---------------------------------------------------------------------------
% The 'ciao' super-command

% Option for ciaocl
flag(install_prolog_name) {
    comment("Symbolic link from Ciao to 'prolog' executable").
    details(
      % .....................................................................
      "Set to \"yes\" if you wish to create a link that brings up Ciao \n"||
      "when you type \"prolog\". You may want to say no if there are other\n"||
      "systems that support the Prolog language in your machine and you\n"||
      "do not want to make Ciao the default.").
    valid_values(['yes', 'no']).
    %
    rule_default('yes').
    %
    interactive.
}.

:- use_module(ciaobld(eng_defs), [eng_path/3]).
:- use_module(ciaobld(config_common), [boot_eng_def/1]).
:- use_module(ciaobld(ciaoc_aux), [cmd_build_link/4]).
:- use_module(library(bundle/bundle_flags), [get_bundle_flag/2]).
:- use_module(library(bundle/bundle_paths), [bundle_path/3, bundle_path/4]).
:- use_module(engine(internals), [ciao_root/1]).
:- use_module(ciaobld(builder_aux), [wr_template/4]).

install_prolog_name := ~get_bundle_flag(core:install_prolog_name).

%
ciaocl {}.
% (definition for installation)
% (merge below?)
%ciaocl.cmd('ciao', [main='NONE_AUTOGEN', shscript]). % TODO: only for installation
ciaocl.cmd_raw(shscript, 'ciao', Opts) :- % TODO: only for installation
    ( install_prolog_name(yes) ->
        Opts = [link_as('prolog')]
    ; Opts = []
    ).
ciaocl.build_bin :- % (overrides build)
    BootEng = ~boot_eng_def,
    wr_template(as_cmd(core, shscript), ~bundle_path(core, 'cmds'), 'ciao', [
        'ExtraCommands' = ~ciao_extra_commands, % (for toplevel)
        %
        % Access to boot builder
        % TODO: only used in local-install, global installation uses the builder exec (is it OK?)
        % TODO: (MinGW) is cmd.exe enough? (at least for bootstrap) consider PowerShell scripts for Windows?
        'boot_bindir' = ~root_rel(~bundle_path(core, bootbuilddir, 'bin')),
        'boot_ciaohdir' = ~root_rel(~eng_path(hdir, BootEng)),
        'boot_ciaoengine' = ~root_rel(~eng_path(exec, BootEng))
    ]),
    ( install_prolog_name(yes) ->
        cmd_build_link(core, shscript, 'ciao', 'prolog')
    ; true
    ).

:- use_module(library(format), [sformat/3]).
:- use_module(ciaobld(bundle_configure), [
    set_prolog_flags_from_bundle_flags/1
]).

% Path relative to the Ciao root (Path is under it)
root_rel(Path) := Rel :-
    atom_concat(~ciao_root, '/', Root),
    atom_concat(Root, Rel, Path).

% TODO: store these flags during prepare_build_bin in a separate file, load them without need to rebuild the commands?
ciao_extra_commands(ExtraCommands) :-
    sformat(ExtraCommands, "-e '~w'",
        [~list_to_lits(~set_prolog_flags_from_bundle_flags)]).

% TODO: import from formulae
list_to_lits([],     true).
list_to_lits([X|Xs], Lits) :-
    list_to_lits2(Xs, X, Lits).

list_to_lits2([],     X,  X).
list_to_lits2([X|Xs], X0, (X0, Lits)) :-
    list_to_lits2(Xs, X, Lits).

% ---------------------------------------------------------------------------
% Command for detection of system configuration

% TODO: install a custom version for Win32? 'ciao_sysconf' is a sh script
% TODO: 'ciao_sysconf' needs to be installed for multiplatform installations
%   (sharing a .bashrc or .cshrc across multiple OS)

:- use_module(ciaobld(ciaoc_aux), [cmd_build_copy/4]).
:- use_module(library(bundle/bundle_paths), [bundle_path/3]).

ciao_sysconf_sh := ~bundle_path(builder, 'sh_src/config-sysdep/ciao_sysconf').

% TODO: strange target, only for installation, define in another way?
ciao_sysconf {}.
ciao_sysconf.cmd('ciao_sysconf', [main='NONE_AUTOGEN', shscript]).
ciao_sysconf.build_bin :- % (override build)
    % (we just copy the script from the builder)
    cmd_build_copy(core, shscript, ~ciao_sysconf_sh, 'ciao_sysconf').

% ---------------------------------------------------------------------------
% Command for the options of C code that embeds the engine

:- use_module(library(aggregates), [findall/3]).
:- use_module(library(pathnames), [path_concat/3, path_basename/2]).
:- use_module(library(terms), [atom_concat/2]).
:- use_module(ciaobld(eng_defs), [eng_srcdirs/2, eng_mainmod/2]).

ciao_config {}.
ciao_config.cmd_raw(shscript, 'ciao-config', []) :- !. % TODO: only for installation
ciao_config.build_bin :- % (overrides build)
    Eng = ~default_eng_def,
    wr_template(as_cmd(core, shscript), ~bundle_path(core, 'cmds'), 'ciao-config', [
        'EngMainMod' = ~eng_mainmod(Eng),
        'EngSrcInclude' = ~eng_src_include(Eng)
    ]).

% The source dirs of Eng with headers (in <dir>/ciao/), relative to the
% Ciao root and separated by blanks
eng_src_include(Eng) := ~atom_concat(~blank_sep(Rels)) :-
    Ds = ~eng_srcdirs(Eng),
    findall(Rel, ( member(D, Ds),
                   path_concat(D, 'ciao', H), file_exists(H),
                   root_rel(D, Rel) ), Rels).

blank_sep([]) := [].
blank_sep([X]) := [X] :- !.
blank_sep([X|Xs]) := [X, ' '|~blank_sep(Xs)].

% ---------------------------------------------------------------------------
% Engine (the item engine is at Manifest.pl)

:- include(.('engine.hooks')).

% ===========================================================================

:- doc(section, "Tests and Benchmarks").
% TODO: Add bundle defs for unit tests, integration tests, regression
%   tests, etc.

:- use_module(ciaobld(ciaoc_aux), [runtests_dir/2]).
:- use_module(library(bundle/bundle_paths), [bundle_path/3]).

% (hook)
test :- !,
    % Runtests_dir fails after executing all tests in a directory,
    % whenever one of the tests is detected to fail.
    % This allows the test hook to fail, and exit `ciao test core` with a non-zero errcode.
    Dirs = [~bundle_path(core, 'lib')|Dirs1], runtests_dir(core, 'lib'),
    Dirs1 = [~bundle_path(core, 'library')|Dirs0], runtests_dir(core, 'library'),
    CoreTestsDir = ~bundle_path(core, 'tests'),
    ( exists_and_compilable(CoreTestsDir) ->
        do_ciaotests(CoreTestsDir, St), Dirs0 = [CoreTestsDir]
    ; St = 0, Dirs0 = []
    ),
    show_test_stats(Dirs),
    % (fails, after the summary, if a test of core/tests did not pass)
    St = 0.

:- use_module(library(system), [working_directory/2]).
:- use_module(ciaobld(ciaoc_aux), [
    exists_and_compilable/1,
    invoke_ciaosh_batch/1,
    invoke_ciaosh_batch/2]).

% St is the exit status of core/tests/run_tests.pl (not 0 if a test did
% not pass)
do_ciaotests(CoreTestsDir, St) :-
    % TODO: missing cleaning code! (see below)
    working_directory(ThisDir, CoreTestsDir),
    invoke_ciaosh_batch([
      use_module(core_tests(run_tests), [run_tests/1]),
      (run_tests:run_tests(St0), halt(St0))
    ], [status(St)]),
    working_directory(_, ThisDir).

show_test_stats(Target) :-
    normal_message("summary of tests", []),
    invoke_ciaosh_batch([
      use_module(library(unittest), [run_tests/3]),
      run_tests(Target, [dir_rec, onlystats], [show_results])
    ]).

% TODO: Missing cleaning code! (incomplete)
%       find . -name '*.po' -exec rm {} \;
%       find . -name '*.itf' -exec rm {} \;
%       find . -name '*.a' -exec rm {} \;
%       find . -name '*.o' -exec rm {} \;
%       find . -name '*.so' -exec rm {} \;
%       find . -name '*.dll' -exec rm {} \;
%       find . -name '*_glue.c' -exec rm {} \;
%       find . -name 'tmpciao*' -exec rm {} \;
%       find . -name '*.log' -exec rm {} \;
%       -rm -f load_dynlibs/load_dynlibs
%       -rm -f object_test/object_test
%       -rm -f test_java/plserver
%       -rm -f test_java/j2pl_test.class
%       -rm -f persistentdb/persistentdb
%       -rm -f persistentdb/queue 
%       -rm -f persistentdb/example_static
%       -rm -f persistentdb/example_dynamic 
%       -rm -f remote_exec/client
%       -rm -f remote_exec/server
%       -rm -f run_tests
%       -rm -rf pers
%       -rm -rf pers_queue

% ===========================================================================

:- doc(section, "Windows-specific").

% TODO: This should be a postbuild or postinstall operation

:- use_module(ciaobld(config_common), [default_eng_def/1]).
:- use_module(ciaobld(ciaoc_aux), [create_windows_bat/6]).

:- use_module(library(emacs/emacs_batch),
    [set_emacs_type/1, unset_emacs_type/0,
     set_emacs_path/1, unset_emacs_path/0]).
:- use_module(engine(internals), ['$bundle_id'/1]).

:- use_module(ciaobld(messages_aux), [normal_message/2]).
:- use_module(ciaobld(builder_cmds), [builder_cmd/2]). % TODO: dangerous!

:- use_module(library(lists), [member/2]).

% TODO: do configure and install of just the emacs mode (this is too complex)
% 'environment_and_windows_bats' required by runwin32.bat, Ciao.iss.skel

% NOTE: Called from Ciao.iss.skel
% Accepts this parameter:
%   --emacs_path=EmacsDir (as a windows path)
% (hook)
custom_run(environment_and_windows_bats, Args) :-
    ( '$bundle_id'(ciao_emacs) -> % has ciao_emacs?
        ciao_emacs_reinstall_win32(Args)
    ; true
    ),
    windows_bats.

ciao_emacs_reinstall_win32(Args) :-
    ( member(Arg, Args),
        atom_concat('--emacs_path=', EmacsPath, Arg) ->
        set_emacs_path(EmacsPath)
    ; true
    ),
    set_emacs_type('Win32'), % TODO: patch config instead?
    builder_cmd(build_bin, 'ciao_emacs.emacs_mode'), % TODO: needed?
    builder_cmd(install, 'ciao_emacs.emacs_mode'), % TODO: needed?
    % (put ciao-mode-init.el in place)
    builder_cmd(install, 'ciao_emacs.dot_emacs'),
    unset_emacs_type,
    unset_emacs_path.

% TODO: make sure that 'ciao' is the same in Win32 and unix (currently it isn't)
% TODO: Add a build_cmds_fix_win action that just creates this
windows_bats :-
    normal_message("creating .bat files for commands", []),
    Eng = ~default_eng_def,
    ( % (failure-driven loop)
      win_cmd_and_opts(BatCmd, Opts, EngExecOpts, OrigCmd),
        create_windows_bat(Eng, BatCmd, Opts, EngExecOpts, core, OrigCmd),
        fail
    ; true
    ).

% TODO: Pass '-i' to the toplevel, not the engine, from the emacs mode
%   (not all ciaosh calls need interactive mode).
%
%   Alternatively, we could use fakecygpty.c (different versions
%   forked at https://github.com/jfmc/fakecygpty,
%   https://github.com/jfmc/fakecygpty-1,
%   https://github.com/jfmc/fakecygpty-2) to fix tty treatment in
%   emacs.

win_cmd_and_opts(ciaosh, '', '-i', ciaosh).
win_cmd_and_opts(ciaoc, '', '', ciaoc).
% TODO: move together with ciao (sh) generation (see ciaocl:build_bin)
win_cmd_and_opts(ciao, Atm, '-i', ciaosh) :- 
    atom_codes(Atm, ~ciao_extra_commands).

