% (included file)

:- doc(section, "Engine").

% ===========================================================================
% Engine and C compilation options

% (next flags are needed by config-sysdep.sh)

:- bundle_flag(custom_cc, [
    comment("Custom C compiler"),
    rule_default(''),
    %
    interactive([advanced])
]).
:- bundle_flag(custom_ld, [
    comment("Custom C linker"),
    rule_default(''),
    %
    interactive([advanced])
]).
:- bundle_flag(extra_cflags, [
    comment("Additional C compiler flags"),
    rule_default(''),
    %
    interactive([advanced])
]).
:- bundle_flag(extra_ldflags, [
    comment("Specify additional C linker flags"),
    rule_default(''),
    %
    interactive([advanced])
]).

:- bundle_flag(os, [
    comment("Target OS"),
    rule_default(Value, sysconf_os(Value)),
    interactive([advanced])
]).
:- bundle_flag(arch, [
    comment("Target architecture"),
    rule_default(Value, (
      flag(core:m32(M32)),
      flag(core:m64(M64)),
      sysconf_arch(M32, M64, Value))),
    interactive([advanced])
]).
:- bundle_flag(m32, [
    comment("Force 32-bit architecture"),
    valid_values(['yes', 'no']),
    %
    rule_default('no'),
    %
    interactive([advanced])
]).
:- bundle_flag(m64, [
    comment("Force 64-bit architecture"),
    valid_values(['yes', 'no']),
    %
    rule_default('no'),
    %
    interactive([advanced])
]).

:- use_module(ciaobld(car_maker), [sysconf_os/1, sysconf_arch/3]).
:- use_module(ciaobld(builder_aux), [update_file_from_clauses/3]).
:- use_module(library(bundle/bundle_paths), [bundle_path/3]).
:- use_module(library(bundle/bundle_flags), [get_bundle_flag/2]).
:- use_module(library(system), [file_exists/1]).
:- use_module(library(aggregates), [findall/3]).
:- use_module(library(lists), [member/2]).

% ---------------------------------------------------------------------------

% (also needed by config-sysdep.sh)
:- bundle_flag(use_threads, [
    comment("Enable threads in engine"),
    details(
      % .....................................................................
      "If you wish to compile an engine with threads capability\n"||
      "(concurrency), set the following variable to \"yes\".  Otherwise, set\n"||
      "it to \"no\".  If the architecture does not support threads (or\n"||
      "thread support has not yet been added to Ciao for this\n"||
      "architecture), this will be automatically disabled at compile time.\n"||
      "Concurrency support does not cause any appreciable runtime overhead\n"||
      "for non-concurrent programs, so it is safe to leave it as \"yes\"."),
    valid_values(['yes', 'no']),
    %
    rule_default('yes'),
    %
    interactive([advanced])
]).

% ---------------------------------------------------------------------------

% (also needed by config-sysdep.sh)
:- bundle_flag(and_parallel_execution, [
    comment("Enable and-parallel execution"),
    details(
      % .....................................................................
      "Set the following variable to \"yes\" if you wish to compile an\n"||
      "engine with support for and-parallel execution of goals in\n"||
      "(Herbrand-)independent fashion or to \"visandor\" if you wish also\n"||
      "support for VisAndOr's events. Choose one of:\n\n"||
      "        yes             -- Support for and-parallel execution.\n"||
      "        visandor        -- Support for and-parallel execution and\n"||
      "                           VisAndOr's events.\n"||
      "        no              -- No support."),
    valid_values(['yes', 'visandor', 'no']),
    %
    rule_default('no'),
    %
    interactive([advanced])
]).

% ---------------------------------------------------------------------------

% (also needed by config-sysdep.sh)
:- bundle_flag(par_back, [
    comment("Enable parallel backtracking"),
    details(
      % .....................................................................
      "Set the following variable to \"yes\" if you wish to compile an\n"||
      "engine with support for parallel backtracking execution of goals.\n"||
      "This feature is experimental and may not be available in all releases."),
    valid_values(['yes', 'no']),
    %
    rule_default('no'),
    %
    interactive([advanced])
]).

% ---------------------------------------------------------------------------

% NOTE: Support for tabled execution is both in the engine (thus in
%   'core' bundle) and in contributed libraryes ('contrib' bundle)

% TODO: should be: with-...?
% (also needed by config-sysdep.sh)
:- bundle_flag(tabled_execution, [
    comment("Tabled execution approach"),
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
      "still loads, and raises an existence error on its first tabled call."),
    valid_values(['freezing', 'copying', 'no']),
    %
    rule_default('freezing'),
    %
    interactive([advanced])
]).

:- bundle_flag(frozen_segments, [
    comment("Frozen-segment substrate"),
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
      "backtracking-heavy code that never freezes."),
    valid_values(['yes', 'no']),
    %
    rule_default(Value, (
      flag(core:tabled_execution(TabledExec)),
      frozen_segments_default(TabledExec, Value))),
    %
    interactive([advanced])
]).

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
'$builder_hook'(engine:prepare_build_bin) :-  % (the engine item: built first,
    create_engine_config.                     %  as its own target core.engine)
'$builder_hook'(static_engine:prepare_build_bin) :-
    create_engine_config.

create_engine_config :-
    check_engine_config, % (the tree may have changed since configure)
    engine_config_clauses(Clauses),
    bundle_path(core, 'engine/ciaoengine_config_auto.pl', File),
    update_file_from_clauses(Clauses, File, _).

% cond_config_fact(Flag, Value, Bundle, Dir, Fact): an engine built with
% Flag=Value needs the sources in Bundle's Dir and the compilation fact Fact
cond_config_fact(core:frozen_segments, yes,
                 core, 'engine', has_frozen_segments).
cond_config_fact(core:tries, yes,
                 core, 'engine', has_tries).
cond_config_fact(core:tabled_execution, freezing,
                 core, 'engine/tab_freeze', has_freezing_tabling).
cond_config_fact(core:continuations, yes,
                 core, 'engine/conts', has_continuations).
cond_config_fact(core:tabled_execution, copying,
                 core, 'engine/tab_copy', has_copying_tabling).

engine_config_clauses(Cs) :-
    findall((:- compilation_fact(Fact)),
            ( cond_config_fact(Flag, Value, _, _, Fact),
              get_bundle_flag(Flag, Value) ),
            Cs).

% eng_flag_needs(Flag, Value, Needs): an engine built with Flag=Value needs
% each Flag2=Value2 in Needs
eng_flag_needs(core:tabled_execution, freezing,
               [core:frozen_segments=yes, core:tries=yes]).
eng_flag_needs(core:tabled_execution, copying,
               [core:continuations=yes, core:tries=yes]).

% Refused by `ciao configure', before the configuration is saved
'$builder_hook'(check_config) :-
    check_engine_config.

check_engine_config :-
    ( eng_flag_needs(Flag, Value, Needs),
      get_bundle_flag(Flag, Value),
      member(Flag2=Value2, Needs),
      \+ get_bundle_flag(Flag2, Value2) ->
        throw(error_msg("~w=~w needs ~w=~w", [Flag, Value, Flag2, Value2]))
    ; cond_config_fact(Flag, Value, Bundle, Dir, _),
      get_bundle_flag(Flag, Value),
      \+ exists_bundle_path(Bundle, Dir) ->
        throw(error_msg("~w=~w needs ~w/~w/, which this source tree does not have",
                        [Flag, Value, Bundle, Dir]))
    ; true
    ).

:- bundle_flag(continuations, [
    comment("Delimited continuations"),
    details(
      % .....................................................................
      "Engine support for delimited continuations (experimental).\n"||
      "Required by tabled_execution=copying.  Set to \"no\" for a smaller\n"||
      "engine.  Defaults to \"yes\" when its sources are present."),
    valid_values(['yes', 'no']),
    %
    rule_default(Value, continuations_default(Value)),
    %
    interactive([advanced])
]).

:- bundle_flag(tries, [
    comment("Term tries"),
    details(
      % .....................................................................
      "Engine support for term tries: the trie substrate and the handle\n"||
      "layer behind library(tries).  Required by both tabling approaches,\n"||
      "whose tables live in tries.  Set to \"no\" for a smaller engine."),
    valid_values(['yes', 'no']),
    %
    rule_default('yes'),
    %
    interactive([advanced])
]).

% ---------------------------------------------------------------------------

% (also needed by config-sysdep.sh)
:- bundle_flag(optim_level, [
    comment("Optimization level"),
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
      "optimization options first."),
    valid_values(['optimized', 'normal']),
    %
    rule_default('optimized'),
    %
    interactive([advanced])
]).

% ---------------------------------------------------------------------------

:- bundle_flag(debug_level, [
    comment("Engine debug level"),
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
      "                      plus paranoid C compilation warnings."),
    valid_values(['nodebug', 'debug', 'profile', 'profile-debug', 'paranoid-debug']),
    %
    rule_default('nodebug'),
    %
    interactive([advanced])
]).

% ===========================================================================
% Build

'$builder_hook'(engine:eng('engine/ciaoengine', [])).

% NOTE: experimental (see options)
% DO NOT BUILD BY DEFAULT!
'$builder_hook'(static_engine:eng('engine/ciaoengine', [
  % TODO: Uses bootstrap ciaoc (see car_maker.pl) -- allow configuration here
  add_stat_libs, % link statically against C system libraries
  static_mods([library(random),
           library(sockets),
           library(sha1),
           library(concurrency)]), % link statically against foreign code
  % TODO: extract from static_mods
  static_cfgs([at_bundle(ciao_gsl, 'gsl')]) % see gsl.hooks.pl at 'ciao_gsl' bundle
])).
