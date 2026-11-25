% (included file)

% ---------------------------------------------------------------------------
% TODO: backport core/cmds/loader.pl (extracts some code from internals)

% TODO: collect most of those dependencies from engine/ modules (backport from optim_comp)

% Source C files
:- '$native_include_c_source'('basiccontrol.c').

:- '$native_include_c_source'('io_basic.c').

:- '$native_include_c_source'('rune.c').

:- '$native_include_c_source'('term_compare.c').

:- '$native_include_c_source'('debugger_support.c').

:- '$native_include_c_source'('rt_exp.c').

:- '$native_include_c_source'('runtime_control.c').

:- '$native_include_c_source'('dynamic_rt.c').

:- '$native_include_c_source'('stream_basic.c').

:- '$native_include_c_source'('timing.c').

:- '$native_include_c_source'('arithmetic.c').

:- '$native_include_c_source'('system.c').

:- '$native_include_c_source'('system_info.c').

:- '$native_include_c_source'('attributes.c').

:- '$native_include_c_source'('modload.c').

:- '$native_include_c_source'('internals.c').

:- '$native_include_c_source'('concurrency.c').

:- '$native_include_c_source'('own_malloc.c').

:- '$native_include_c_source'('own_mmap.c').
:- '$native_include_c_source'('win32_mman.c').

:- '$native_include_c_source'('eng_alloc.c').

:- '$native_include_c_source'('eng_gc.c').

% The engine flags, as compilation facts (written by
% core/Manifest/engine.hooks.pl before any engine is built).  The sources of
% a flag are listed below only when it is on; they still compile to nothing
% without its macro (see eng.h), since the boot engine compiles the
% bootstrap's list with none set.
:- include(engine(ciaoengine_config_auto)).

% frozen segments (the substrate of freezing tabling), whose trail cactus
% stack is the one user of mem_segstk
:- if(has_frozen_segments).
:- '$native_include_c_source'('mem_segstk.c').
:- '$native_include_c_source'('eng_frozen.c').
:- endif.

% term tries, over the gap-buffer and arena memory primitives (their only
% clients so far, with native tabling, which needs the tries)
:- if(has_tries).
:- '$native_include_c_source'('mem_gapbuf.c').
:- '$native_include_c_source'('mem_arena.c').
:- '$native_include_c_source'('eng_tries.c').
% the trie handle layer (library(tries)); needs eng_tries above
:- '$native_include_c_source'('eng_trie_store.c').
:- endif.

:- if(has_continuations).
:- include(engine('conts/eng_cont_decls')).
:- endif.
:- if(has_copying_tabling).
:- include(engine('tab_copy/eng_tab_copy_decls')).
:- endif.

% native (freezing) tabling; needs eng_frozen, eng_tries and eng_gc above
:- if(has_freezing_tabling).
:- include(engine('tab_freeze/eng_tab_freeze_decls')).
:- endif.

:- '$native_include_c_source'('eng_registry.c').

:- '$native_include_c_source'('terms_check.c').

:- '$native_include_c_source'('atomic_basic.c').

:- '$native_include_c_source'('term_typing.c').

:- '$native_include_c_source'('term_basic.c').

:- '$native_include_c_source'('qread.c').

:- '$native_include_c_source'('eng_debug.c').

:- '$native_include_c_source'('eng_profile.c').

:- '$native_include_c_source'('eng_interrupt.c').

:- '$native_include_c_source'('gauge.c').

:- '$native_include_c_source'('eng_bignum.c').

:- '$native_include_c_source'('dtoa_ryu.c').

% TODO: Add ciao_prolog as another library
:- '$native_include_c_source'('ciao_prolog.c').

:- '$native_include_c_source'('eng_start.c').

% Generated (see create_version_info in core/Manifest/engine.hooks.pl,
% and car_emit_version_info in build_car.sh for the cars of the boot)
:- '$native_include_c_source'('version.auto.c').

% Automatically generated in build_car.sh:create_eng_build_info
:- '$native_include_c_source'('eng_build_info.c').

% ---------------------------------------------------------------------------
% Definitions for the bytecode emulator

:- include(engine(absmach_def)). % TODO: This should be a compiler option
% Emulator instruction definitions
:- native_export(code(all_ins_op), 'instrdefs.h').
% WAM loop functions (containing instructions code)
:- native_export(code(wam_loop_defs), 'wamloop.c').
% Runtime information for the instruction set
:- native_export(code(absmachdef), 'absmachdef.h').
% Engine info (Makefile format)
:- native_export(code(eng_info_mk), 'eng_info_mk'). % TODO: use module name automatically
% Engine info (sh format)
:- native_export(code(eng_info_sh), 'eng_info_sh'). % TODO: use module name automatically

% ---------------------------------------------------------------------------
