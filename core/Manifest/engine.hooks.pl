% (included file)

:- doc(section, "Engine").

% ===========================================================================
% Engine and C compilation options

% (next flags are needed by config-sysdep.sh)

flag(custom_cc) {
    comment("Custom C compiler").
    rule_default('').
    %
    interactive([advanced]).
}.
flag(custom_ld) {
    comment("Custom C linker").
    rule_default('').
    %
    interactive([advanced]).
}.
flag(extra_cflags) {
    comment("Additional C compiler flags").
    rule_default('').
    %
    interactive([advanced]).
}.
flag(extra_ldflags) {
    comment("Specify additional C linker flags").
    rule_default('').
    %
    interactive([advanced]).
}.

flag(os) {
    comment("Target OS").
    rule_default(Value) :- sysconf_os(Value).
    interactive([advanced]).
}.
flag(arch) {
    comment("Target architecture").
    rule_default(Value) :-
        flag(core:m32(M32)),
        flag(core:m64(M64)),
        sysconf_arch(M32, M64, Value).
    interactive([advanced]).
}.
flag(m32) {
    comment("Force 32-bit architecture").
    valid_values(['yes', 'no']).
    %
    rule_default('no').
    %
    interactive([advanced]).
}.
flag(m64) {
    comment("Force 64-bit architecture").
    valid_values(['yes', 'no']).
    %
    rule_default('no').
    %
    interactive([advanced]).
}.

:- use_module(library(compiler/nativelink/carmaker), [sysconf_os/1, sysconf_arch/3]).
:- use_module(ciaobld(builder_aux), [generate_config_auto/3]).
:- use_module(library(bundle/bundle_paths), [bundle_path/3]).
:- use_module(library(bundle/bundle_flags), [get_bundle_flag/2]).
:- use_module(library(system), [file_exists/1]).

% ---------------------------------------------------------------------------

% (also needed by config-sysdep.sh)
flag(use_threads) {
    comment("Enable threads in engine").
    details(
      % .....................................................................
      "If you wish to compile an engine with threads capability\n"||
      "(concurrency), set the following variable to \"yes\".  Otherwise, set\n"||
      "it to \"no\".  If the architecture does not support threads (or\n"||
      "thread support has not yet been added to Ciao for this\n"||
      "architecture), this will be automatically disabled at compile time.\n"||
      "Concurrency support does not cause any appreciable runtime overhead\n"||
      "for non-concurrent programs, so it is safe to leave it as \"yes\".").
    valid_values(['yes', 'no']).
    %
    rule_default('yes').
    %
    interactive([advanced]).
}.

% ---------------------------------------------------------------------------

% (also needed by config-sysdep.sh)
flag(and_parallel_execution) {
    comment("Enable and-parallel execution").
    details(
      % .....................................................................
      "Set the following variable to \"yes\" if you wish to compile an\n"||
      "engine with support for and-parallel execution of goals in\n"||
      "(Herbrand-)independent fashion or to \"visandor\" if you wish also\n"||
      "support for VisAndOr's events. Choose one of:\n\n"||
      "        yes             -- Support for and-parallel execution.\n"||
      "        visandor        -- Support for and-parallel execution and\n"||
      "                           VisAndOr's events.\n"||
      "        no              -- No support.").
    valid_values(['yes', 'visandor', 'no']).
    %
    rule_default('no').
    %
    interactive([advanced]).
}.

% ---------------------------------------------------------------------------

% (also needed by config-sysdep.sh)
flag(par_back) {
    comment("Enable parallel backtracking").
    details(
      % .....................................................................
      "Set the following variable to \"yes\" if you wish to compile an\n"||
      "engine with support for parallel backtracking execution of goals.\n"||
      "This feature is experimental and may not be available in all releases.").
    valid_values(['yes', 'no']).
    %
    rule_default('no').
    %
    interactive([advanced]).
}.

% ---------------------------------------------------------------------------

% NOTE: Support for tabled execution is both in the engine (thus in
%   'core' bundle) and in contributed libraryes ('contrib' bundle)

% TODO: should be: with-...?
% (also needed by config-sysdep.sh)
flag(tabled_execution) {
    comment("Tabled execution approach").
    details(
      % .....................................................................
      "How the engine suspends a tabled consumer.  The two approaches differ\n"||
      "in resumption cost and in what they cost programs that never table:\n"||
      "\n"||
      "   freezing -- the consumer's frames stay in place behind frozen\n"||
      "               segments (library(tabling)).  Suspension is O(1) in\n"||
      "               the depth of the suspended stack; resumption replays\n"||
      "               the bindings backtracking undid, O(trail).  The\n"||
      "               stack stays pinned until the SCC completes.  Costs\n"||
      "               6-7% on backtracking-heavy code that never tables\n"||
      "               (see frozen_segments).  The default.\n"||
      "   copying  -- copying based (experimental).\n"||
      "   no       -- neither.\n"||
      "\n"||
      "One approach at a time: a library whose support is not compiled in\n"||
      "still loads, and raises an existence error on its first tabled call.").
    valid_values(['freezing', 'copying', 'no']).
    %
    rule_default('freezing').
    %
    needs(freezing, [core:frozen_segments=yes, core:tries=yes, path('engine/tab_freeze')]).
    needs(copying, [core:continuations=yes, core:tries=yes, path('engine/tab_copy')]).
    %
    interactive([advanced]).
}.

flag(frozen_segments) {
    comment("Frozen-segment substrate").
    details(
      % .....................................................................
      "Engine support for FROZEN SEGMENTS: stack and heap segments that\n"||
      "backtracking must not reclaim, so a suspended computation's frames\n"||
      "survive in place.  The watermarks are the SLG-WAM's freeze\n"||
      "registers (Sagonas and Swift, TOPLAS 1998); the protected regions\n"||
      "are frozen segments.  It is unrelated to freeze/2, which suspends a\n"||
      "goal on a variable.\n"||
      "\n"||
      "Required by tabled_execution=freezing.  Defaults to follow\n"||
      "tabled_execution.\n"||
      "\n"||
      "It is not free when unused: a frozen-choicepoint test on every\n"||
      "choicepoint operation and every untrail costs 6-7% on\n"||
      "backtracking-heavy code that never freezes.").
    valid_values(['yes', 'no']).
    %
    rule_default(Value) :-
        flag(core:tabled_execution(TabledExec)),
        frozen_segments_default(TabledExec, Value).
    %
    interactive([advanced]).
}.

frozen_segments_default(freezing, yes) :- !.  % freezing tabling is built on them
frozen_segments_default(_, no).

% On when its sources are present: conts/ is NODISTRIBUTE.
continuations_default(Value) :-
    ( exists_bundle_path(core, 'engine/conts') -> Value = yes ; Value = no ).

exists_bundle_path(Bundle, Rel) :-
    file_exists(~bundle_path(Bundle, Rel)).

% ciaoengine_config_auto.pl: the engine flags, as compilation facts for
% ciaoengine_common.pl.  Written before any engine is built, and rewritten
% only when its contents change, so that a flag change recompiles the engine
% and nothing else.
engine {}.
static_engine {}.
engine.prepare_build_bin :-  % (the engine item: built first,
    create_engine_config,                     %  as its own target core.engine)
    create_version_info.
static_engine.prepare_build_bin :-
    create_engine_config,
    create_version_info.

% (and ciaoengine_config.auto.sh, the engine flags in sh format for the
% sysdep configuration of the engines built from these sources, named in
% their meta_sh; the cars of the boot have their own, see build_car.sh)
create_engine_config :-
    bundle_path(core, 'engine/ciaoengine_config_auto.pl', File),
    generate_config_auto(File, core, []),
    bundle_path(core, 'engine/ciaoengine_config.auto.sh', ShFile),
    bundle_flags_sh_text(ShText),
    update_file(ShText, ShFile).

:- use_module(ciaobld(bundle_configure), [bundle_flags_sh_text/1]).

% ---------------------------------------------------------------------------
% The version of the engines (of core, with the commit if known), next to
% ciaoengine_config_auto.pl: version.auto.c and ciao/version.auto.h, found
% by every engine built from these sources (make's VPATH and -I, after the
% files of the car: the cars of the boot have their own, see
% build_car.sh); written only if they change

:- use_module(library(bundle/bundle_info), [bundle_version/2]).
:- use_module(library(version_strings), [version_parse/4, version_split_patch/3]).
:- use_module(ciaobld(bundle_hash), [bundle_commit_info/3]).
:- use_module(library(stream_utils), [update_file/2]).

create_version_info :-
    bundle_path(core, 'engine/ciao/version.auto.h', H),
    version_h(core, TextH, []),
    update_file(TextH, H),
    bundle_path(core, 'engine/version.auto.c', C),
    version_c(core, TextC, []),
    update_file(TextC, C).

% (version.auto.h, included by most of the engine, changes only with the
% version; what changes with each commit is in version.auto.c)
version_h(Bundle) -->
    { bundle_version(Bundle, Version) },
    "#ifndef _CIAO_VERSION_H\n",
    "#define _CIAO_VERSION_H\n",
    "#define CIAO_VERSION_STRING \"Ciao ", atm(Version), "\"\n",
    { version_parse(Version, Major, Minor, Patch) },
    "#define CIAO_MAJOR_VERSION ", num(Major), "\n",
    "#define CIAO_MINOR_VERSION ", num(Minor), "\n",
    "#define CIAO_PATCH_NUMBER ", num(Patch), "\n",
    "#endif /* _CIAO_VERSION_H */\n".

% (the version shown by the engine, with the commit if known)
version_string(Bundle) -->
    { bundle_commit_info(Bundle, date, CommitDate) },
    { bundle_commit_info(Bundle, desc, CommitDesc) },
    { \+ CommitDesc = 'Unknown' },
    !,
    "Ciao ", atm(CommitDesc), " (", atm(CommitDate), ")".
version_string(Bundle) -->
    % No commit info
    { bundle_version(Bundle, Version) },
    "Ciao ", atm(Version).

version_c(Bundle) -->
    { bundle_version(Bundle, Version) },
    { version_split_patch(Version, VersionNopatch, Patch) },
    { bundle_commit_info(Bundle, branch, CommitBranch) },
    { bundle_commit_info(Bundle, id, CommitId) },
    { bundle_commit_info(Bundle, date, CommitDate) },
    { bundle_commit_info(Bundle, desc, CommitDesc) },
    % TODO: Use just version? (do not define ciao_patch, commit info, etc.)
    "char *ciao_version = \"", atm(VersionNopatch), "\";\n",
    "char *ciao_patch = \"", atm(Patch), "\";\n",
    "char *ciao_commit_branch = \"", atm(CommitBranch), "\";\n",
    "char *ciao_commit_id = \"", atm(CommitId), "\";\n",
    "char *ciao_commit_date = \"", atm(CommitDate), "\";\n",
    "char *ciao_commit_desc = \"", atm(CommitDesc), "\";\n",
    "char *ciao_version_string = \"", version_string(Bundle), "\";\n".

atm(X) --> { atom_codes(X, Cs) }, str(Cs).
num(X) --> { number_codes(X, Cs) }, str(Cs).
str([]) --> [].
str([C|Cs]) --> [C], str(Cs).

% cond_config_fact(Flag, Value, Fact): an engine built with Flag=Value
% has the compilation fact Fact (what such a value needs is in the
% needs/2 option of the flag)
% (hook)
cond_config_fact(core:frozen_segments, yes, has_frozen_segments).
% (hook)
cond_config_fact(core:tries, yes, has_tries).
% (hook)
cond_config_fact(core:tabled_execution, freezing, has_freezing_tabling).
% (hook)
cond_config_fact(core:continuations, yes, has_continuations).
% (hook)
cond_config_fact(core:tabled_execution, copying, has_copying_tabling).

flag(continuations) {
    comment("Delimited continuations").
    details(
      % .....................................................................
      "Engine support for delimited continuations (experimental).\n"||
      "Required by tabled_execution=copying.  Set to \"no\" for a smaller\n"||
      "engine.  Defaults to \"yes\" when its sources are present.").
    valid_values(['yes', 'no']).
    %
    rule_default(Value) :- continuations_default(Value).
    %
    needs(yes, [path('engine/conts')]).
    %
    interactive([advanced]).
}.

flag(tries) {
    comment("Term tries").
    details(
      % .....................................................................
      "Engine support for term tries: the trie substrate and the handle\n"||
      "layer behind library(tries).  Required by both tabling approaches,\n"||
      "whose tables live in tries.  Set to \"no\" for a smaller engine.").
    valid_values(['yes', 'no']).
    %
    rule_default('yes').
    %
    interactive([advanced]).
}.

% ---------------------------------------------------------------------------

% (also needed by config-sysdep.sh)
flag(optim_level) {
    comment("Optimization level").
    details(
      % .....................................................................
      "Optimization level used when compiling the bytecode emulator. Choose\n"||
      "one of:\n"||
      "\n"||
      "   optimized       -- Turn on optimization flags\n"||
      "   normal          -- Normal emulator (non-optimized code)\n"||
      "\n"||
      "For normal use, we recommend leaving it as \"optimized\".  But if you\n"||
      "suspect that your C compiler performs buggy optimizations (which\n"||
      "should not be the case), turn optimization off.  This may happen more\n"||
      "easily in concurrent applicacions: if you write any thread-based\n"||
      "program and unexpected results appear, try recompiling Ciao without\n"||
      "optimization options first.").
    valid_values(['optimized', 'normal']).
    %
    rule_default('optimized').
    %
    interactive([advanced]).
}.

% ---------------------------------------------------------------------------

flag(debug_level) {
    comment("Engine debug level").
    details(
      % .....................................................................
      "Level of debugging built into the engine (for developers):\n"||
      "\n"||
      "   nodebug         -- Do not include debug information or messages\n"||
      "   debug           -- Emulator with C level debugging info available\n"||
      "                      plus extended C compilation warnings\n"||
      "   profile         -- Include profiling options for the emulator\n"||
      "   profile-debug   -- Include profiling and debug options for the\n"||
      "                      emulator\n"||
      "   paranoid-debug  -- Emulator with C level debugging info available\n"||
      "                      plus paranoid C compilation warnings.").
    valid_values(['nodebug', 'debug', 'profile', 'profile-debug', 'paranoid-debug']).
    %
    rule_default('nodebug').
    %
    interactive([advanced]).
}.

% ===========================================================================
% Build

% NOTE: experimental (see options)
% DO NOT BUILD BY DEFAULT!
static_engine.explicit_only.
static_engine.eng('engine/ciaoengine', [
  % TODO: Uses bootstrap ciaoc (see car_maker.pl) -- allow configuration here
  add_stat_libs, % link statically against C system libraries
  static_mods([library(random),
           library(sockets),
           library(sha1),
           library(concurrency)]) % link statically against foreign code
]).
