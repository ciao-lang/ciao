:- module(_, [], [ciaobld(bundlehooks)]).

:- doc(title, "Bundle Hooks for Builder").

% ===========================================================================
:- doc(section, "General build/installation options").

flag(configuration_mode) {
    comment("Configuration mode").
    details(
      % .....................................................................
      "Entering the interactive configuration.\n"||
      "You will now be asked some questions related to the configuration.\n"||
      "Hit [Enter] to accept the default values shown in square brackets.\n"||
      "Press C-c to abort the interactive configuration.\n\n"||
      %
      "Please select the configuration mode:\n\n"||
      "    basic    --  Configure just a minimum set of options.\n"||
      "    advanced --  Configure an extended set of options.").
    valid_values(['basic', 'advanced']).
    %
    rule_default('basic').
    %
    interactive.
}.

flag(verbose_build) {
    comment("Verbose builder").
    details(
      % .....................................................................
      "More verbose builder messages.").
    valid_values(['yes', 'no']).
    %
    rule_default('no').
    %
    interactive([advanced]).
}.

flag(with_docs) {
    comment("Generate documentation").
    details(
      % .....................................................................
      "Generate documentation.").
    valid_values(['yes', 'no']).
    %
    rule_default('yes').
    %
    interactive([advanced]).
}.

flag(parallel) {
    comment("Enable parallel builds (experimental)").
    valid_values([yes, no]).
    %
    rule_default(no).
}.

flag(foreign_origin) {
    comment("How to get foreign dependencies (default)").
    details(
      % .....................................................................
      "The default of the flag L.origin of every foreign dependency\n"||
      "(a block foreign_dep(L) { ... } of a bundle): system_then_own,\n"||
      "the system's copy if found, else our own build; only_system; or\n"||
      "only_own.  Use only_own for a tree that is copied to other\n"||
      "machines (a binary distribution, ciaoc_sdyn executables): our\n"||
      "own copies are inside the tree and relocatable, while a system\n"||
      "copy is referred to by its location in this machine.").
    valid_values([system_then_own, only_system, only_own]).
    %
    rule_default(system_then_own).
    %
    interactive([advanced]).
}.

% ---------------------------------------------------------------------------

:- doc(section, "Registration").
% (the destination of an installation is not configured: it is the
% --prefix option of install, see install_aux:inst_prefix/1)

% TODO: include here other access methods like menus, and desktop icons 

flag(auto_register) {
    comment("Register on install").
    details(
      % .....................................................................
      "Whether install in place (also local-install and get) registers\n"||
      "the system in the user's shell and Emacs startup files (see\n"||
      "'register'); install --prefix does not register by default; the\n"||
      "install options --register and --no-register override both.").
    valid_values(['yes', 'no']).
    %
    rule_default('yes').
    %
    interactive.
}.

% ---------------------------------------------------------------------------

:- doc(section, "Permissions for installation").

% Permissions and groups

flag(execmode) {
    comment("Permissions for installed execs/dirs").
    rule_default('775').
    %
    interactive([advanced]).
}.

flag(datamode) {
    comment("Permissions for installed data files").
    rule_default('664').
    %
    interactive([advanced]).
}.

% TODO: Ignored by many of the installation code (thus, not working)
flag(installgroup) {
    comment("Custom group for installed files").
    details(
      % .....................................................................
      "Group for the installed files (empty means use default)").
    rule_default('').
    %
    interactive([advanced]).
}.

% ---------------------------------------------------------------------------

:- doc(section, "Detect optional external commands").
% Some custom non-configurable settings.

:- use_module(library(system), [find_executable/2]).
:- use_module(library(lists), [append/3]).
:- use_module(library(messages), [error_message/1]).

:- discontiguous cmd_op/2.

% Locate Cmd or any of its variants (defined in
% @pred{cmd_op/2}).
get_cmd_op(Cmd, CmdPath) :-
    ( cmd_op(Cmd, CmdName),
      find_executable(CmdName, Path0) ->
        CmdPath = Path0
    ; error_message("Cannot find any version of '" ||
                    (~append(~atom_codes(Cmd), "' command in the path."))),
      fail
    ).

% Detect GNU make
flag(gmake_cmd) {
    comment("Path of GNU make command").
    rule_set_value(Value) :- get_cmd_op(gmake, Value).
}.

cmd_op(gmake) := gmake|make.

% Detect GNU tar
flag(gtar_cmd) {
    comment("Path of GNU tar command").
    rule_set_value(Value) :- get_cmd_op(gtar, Value).
}.

cmd_op(gtar) := gnutar|gtar|tar.

% ===========================================================================
:- doc(section, "Tests").

:- use_module(ciaobld(ciaoc_aux), [runtests_dir/2]).

% (hook)
test :- !,
    runtests_dir(builder, 'tests').
