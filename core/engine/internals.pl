:- module(internals, [], [noprelude, assertions, basicmodes, nortchecks, regtypes, datafacts]).

:- doc(title, "Internal runtime predicates").  

:- doc(module, "This module defines internal predicates necessary to
   boot and prepare the system for the execution of the user
   @tt{main/{0,1}} predicate, as well as support predicates required
   for other system libraries. Some of the predicates here are just
   declarations with the actual code being defined in C.

@begin{alert}
Users should not use the code in this module.
@end{alert}
   ").

:- use_module(engine(basiccontrol)).
:- use_module(engine(atomic_basic)).
:- use_module(engine(term_basic)).
:- use_module(engine(term_typing)).
:- use_module(engine(arithmetic)).
:- use_module(engine(exceptions)).
:- use_module(engine(term_compare)).
% TODO:[oc-merge] needed?
:- if(defined(optim_comp)).
:- use_module(engine(attributes)).
:- use_module(engine(io_basic)).
:- endif.

% ---------------------------------------------------------------------------
:- doc(section, "(common C code)").

:- if(defined(optim_comp)).
:- '$native_include_c_header'(engine(ciao_prolog)). % TODO: backport noalias for this case
:- '$native_include_c_header'(engine(ciao_gluecode)).
:- '$native_include_c_header'(engine(os_signal)).
:- '$native_include_c_header'(engine(os_threads)).
:- '$native_include_c_header'(engine(own_mmap)).
:- '$native_include_c_header'(engine(rune)).
:- '$native_include_c_header'(engine(unicode_tbl)).
:- endif.

% core definitions
:- if(defined(optim_comp)).
:- '$native_include_c_source'(engine(eng_alloc)).
:- '$native_include_c_source'(engine(eng_bignum)).
:- '$native_include_c_source'(engine(ciao_prolog)).
:- '$native_include_c_source'(engine(eng_debug)).
:- '$native_include_c_source'(engine(eng_interrupt)).
:- '$native_include_c_source'(engine(own_mmap)).
:- '$native_include_c_source'(engine(own_malloc)).
:- '$native_include_c_source'(engine(eng_profile)).
:- '$native_include_c_source'(engine(eng_threads)).
:- '$native_include_c_source'(engine(eng_start)).
:- '$native_include_c_source'(engine(eng_main)).
:- '$native_include_c_source'(engine(rune)).
:- '$native_include_c_source'(engine(dtoa_ryu)).
:- '$native_include_c_source'(engine(eng_registry)).
:- '$native_include_c_source'(engine(eng_gc)).
:- endif.

% ---------------------------------------------------------------------------

:- if(defined(optim_comp)).
:- '$native_include_c_header'(engine(incore_rt)).
:- endif.

:- if(defined(optim_comp)).
%:- '$native_include_c_header'(engine(dynamic_rt)).
:- '$native_include_c_source'(engine(dynamic_rt)).
:- endif.

:- if(defined(optim_comp)).
:- '$native_include_c_source'(.(internals)).
:- endif.

% ---------------------------------------------------------------------------
:- doc(section, "Engine version").

:- export('$bootversion'/0).
:- if(defined(optim_comp)).
:- '$props'('$bootversion'/0, [impnat=cbool(prolog_print_emulator_version)]).
:- else.
:- impl_defined('$bootversion'/0).
:- endif.

:- if(defined(optim_comp)).
:- export('$ciao_version'/1).
:- '$props'('$ciao_version'/1, [impnat=cbool(prolog_version)]).
:- else.
:- export('$ciao_version'/7).
:- trust pred '$ciao_version'(Major, Minor, Patch,
                              CommitBranch, CommitId, CommitDate, CommitDesc) =>
    (int(Major), int(Minor), int(Patch),
     atm(CommitBranch), atm(CommitId), atm(CommitDate), atm(CommitDesc)).
:- impl_defined('$ciao_version'/7).
:- endif.

% ---------------------------------------------------------------------------
:- doc(section, "Internal runtime flags").

% TODO:[JF] we need assertion shorthands for these simple cases but
%   very verbose cases.

:- export('$ferror_flag'/2).
:- if(defined(optim_comp)).
:- '$props'('$ferror_flag'/2, [impnat=cbool(ferror_flag)]).
:- else.
:- trust pred '$ferror_flag'(Old,+New) : on_off(New) => on_off(Old).
:- trust pred '$ferror_flag'(-Old,-New) : (Old == New) => (on_off(Old), on_off(New)). 
:- impl_defined('$ferror_flag'/2).

:- regtype on_off/1.
on_off(on).
on_off(off).
:- endif.

:- export('$quiet_flag'/2).
:- if(defined(optim_comp)).
:- '$props'('$quiet_flag'/2, [impnat=cbool(quiet_flag)]).
:- else.
:- trust pred '$quiet_flag'(Old,+New) : quiet_mode(New) => quiet_mode(Old).
:- trust pred '$quiet_flag'(-Old,-New) : (Old == New) => (quiet_mode(Old), quiet_mode(New)). 
:- impl_defined('$quiet_flag'/2).

:- regtype quiet_mode/1.
quiet_mode(on).
quiet_mode(error).
quiet_mode(warning).
quiet_mode(debug).
quiet_mode(off).
:- endif.

% :- export('$prolog_radix'/2).
% :- if(defined(optim_comp)).
% :- '$props'('$prolog_radix'/2, [impnat=cbool(prolog_radix)]).
% :- else.
% :- impl_defined('$prolog_radix'/2).
% :- endif.

:- export('$atom_mode'/2). % (for write.pl)
:- if(defined(optim_comp)).
:- '$props'('$atom_mode'/2, [impnat=cbool(prolog_atom_mode)]).
:- else.
:- trust pred '$atom_mode'(Atom, Context) : atm(Atom) => int(Context).
:- impl_defined('$atom_mode'/2). 
:- endif.

:- export('$atom_is_ascii'/1). % (for tokenize.pl)
:- if(defined(optim_comp)).
:- '$props'('$atom_is_ascii'/1, [impnat=cbool(prolog_atom_is_ascii)]).
:- else.
:- trust pred '$atom_is_ascii'(Atom) : atm(Atom).
:- impl_defined('$atom_is_ascii'/1).
:- endif.

:- export('$unknown'/2). % (for runtime mexpand)
:- if(defined(optim_comp)).
:- '$props'('$unknown'/2, [impnat=cbool(unknown)]).
:- else.
:- trust pred '$unknown'(Old,+New) : unknown_level(New) => unknown_level(Old).
:- trust pred '$unknown'(-Old,-New) : (Old == New) => (unknown_level(Old), unknown_level(New)). 
:- impl_defined('$unknown'/2).

:- regtype unknown_level/1.
unknown_level(error).
unknown_level(fail).
unknown_level(warning).
:- endif.

:- export('$gc_mode'/2).
:- if(defined(optim_comp)).
:- '$props'('$gc_mode'/2, [impnat=cbool(gc_mode)]).
:- else.
:- trust pred '$gc_mode'(Old,+New) : on_off(New) => on_off(Old).
:- trust pred '$gc_mode'(-Old,-New) : (Old == New) => (on_off(Old), on_off(New)). 
:- impl_defined('$gc_mode'/2).
:- endif.

:- export('$gc_trace'/2).
:- if(defined(optim_comp)).
:- '$props'('$gc_trace'/2, [impnat=cbool(gc_trace)]).
:- else.
:- trust pred '$gc_trace'(Old,+New) : gc_trace_modes(New) => gc_trace_modes(Old).
:- trust pred '$gc_trace'(-Old,-New) : (Old == New) => (gc_trace_modes(Old), gc_trace_modes(New)). 
:- impl_defined('$gc_trace'/2).

:- regtype gc_trace_modes/1.
gc_trace_modes(on).
gc_trace_modes(off).
gc_trace_modes(terse).
gc_trace_modes(verbose).
:- endif.

:- export('$gc_margin'/2).
:- if(defined(optim_comp)).
:- '$props'('$gc_margin'/2, [impnat=cbool(gc_margin)]).
:- else.
:- trust pred '$gc_margin'(Old,+New) : int(New) => int(Old).
:- trust pred '$gc_margin'(-Old,-New) : (Old == New) => (int(Old), int(New)). 
:- impl_defined('$gc_margin'/2).
:- endif.

:- export('$gc_usage'/1).
:- if(defined(optim_comp)).
:- '$props'('$gc_usage'/1, [impnat=cbool(gc_usage)]).
:- else.
:- trust pred '$gc_usage'(Usage) => gc_list3(Usage).
:- impl_defined('$gc_usage'/1).

:- regtype gc_list3/1.
gc_list3([F1,I2,I3]) :- flt(F1), int(I2), int(I3).
:- endif.

:- if(defined(optim_comp)).
:- else.
:- export('$compiling'/2). % TODO: remove
:- trust pred '$compiling'(Old,+New) : compiling_mode(New) => compiling_mode(Old).
:- trust pred '$compiling'(-Old,-New) : (Old == New) => (compiling_mode(Old), compiling_mode(New)). 
:- impl_defined('$compiling'/2).

:- regtype compiling_mode/1.
compiling_mode(profiled).   %jcf% Not used
compiling_mode(unprofiled).
:- endif.

% ---------------------------------------------------------------------------
:- doc(section, "Internal Debugging").

:- if(defined(optim_comp)).
:- else.
:- export('$show_nodes'/2).
:- impl_defined('$show_nodes'/2).

:- export('$show_all_nodes'/0).
:- impl_defined('$show_all_nodes'/0).

:- export('$start_node'/1).
:- impl_defined('$start_node'/1).
:- endif.

% ---------------------------------------------------------------------------
:- doc(section, "Profiler").

:- export('$ddt'/1).
:- if(defined(optim_comp)).
:- '$props'('$ddt'/1, [impnat=cbool(set_predtrace)]).
:- else.
:- trust pred '$ddt'(T) : int(T). %jcf% Check that int is the right type!. Not used in Prolog code.
:- impl_defined('$ddt'/1).
:- endif.

:- if(defined(optim_comp)).
% TODO:[oc-merge] port to OC
:- else.
:- export('$profile_flags_set'/1).
:- trust pred '$profile_flags_set'(T) : int(T).
:- impl_defined('$profile_flags_set'/1).

:- export('$profile_flags_get'/1).
:- trust pred '$profile_flags_get'(T) => int(T).
:- impl_defined('$profile_flags_get'/1).

:- export('$profile_dump'/0).
:- impl_defined('$profile_dump'/0).

:- export('$profile_reset'/0).
:- impl_defined('$profile_reset'/0).
:- endif.

% ---------------------------------------------------------------------------
:- doc(section, "Support for dynamic_rt.pl").

:- if(defined(optim_comp)).
% Force dependency % TODO: polish, some executables may not require them!
:- use_module(library(concurrency)).
:- endif.

:- export('$purge'/1). %jcf% Not used in Prolog code.
:- if(defined(optim_comp)).
:- '$props'('$purge'/1, [impnat=cbool(prolog_purge)]).
:- else.
:- trust pred '$purge'/1.
:- impl_defined('$purge'/1).
:- endif.

:- export('$current_clauses'/2).
:- if(defined(optim_comp)).
:- '$props'('$current_clauses'/2, [impnat=cbool(current_clauses)]).
:- else.
:- doc('$current_clauses'(Head, Root), "Unify @var{Root} with the
   internal clause-list root of the interpreted predicate
   @var{Head}.").
:- trust pred '$current_clauses'(Head,Root) : cgoal(Head) => int(Root).
:- impl_defined('$current_clauses'/2).
:- endif.

:- if(defined(optim_comp)).
:- else.
:- regtype ref/1.
ref('$ref'(A,B)):- int(A), int(B).
:- regtype blocking_mode/1.
blocking_mode(block).
blocking_mode(no_block).
:- regtype list_clause/1.
list_clause([Head|Body]):- cgoal(Head), body(Body).
:- regtype body/1.
body(X) :- cgoal(X).
body((X,Xs)) :- cgoal(X), body(Xs).
:- endif.

:- if(defined(optim_comp)).
% (new version)
:- export('$asserta_root'/3).
:- '$props'('$asserta_root'/3, [impnat=cbool(prolog_asserta_root)]).
:- export('$asserta'/2).
:- '$props'('$asserta'/2, [impnat=cbool(prolog_asserta)]).
:- export('$asserta_ref'/3).
:- '$props'('$asserta_ref'/3, [impnat=cbool(prolog_asserta_ref)]).
:- export('$assertz_root'/3).
:- '$props'('$assertz_root'/3, [impnat=cbool(prolog_assertz_root)]).
:- export('$assertz'/2).
:- '$props'('$assertz'/2, [impnat=cbool(prolog_assertz)]).
:- export('$assertz_ref'/3).
:- '$props'('$assertz_ref'/3, [impnat=cbool(prolog_assertz_ref)]).
%
:- export('$erase'/2).
:- '$props'('$erase'/2, [impnat=cinsnp(prolog_erase)]).
:- export('$erase_nb_root'/3).
:- '$props'('$erase_nb_root'/3, [impnat=cinsnp(prolog_erase_nb_root)]).
:- export('$erase_nb'/2).
:- '$props'('$erase_nb'/2, [impnat=cinsnp(prolog_erase_nb)]).
:- export('$erase_ref'/1).
:- '$props'('$erase_ref'/1, [impnat=cbool(prolog_erase_ref)]).
%
:- export('$current'/2).
:- '$props'('$current'/2, [impnat=cinsnp(prolog_current)]).
:- export('$current_nb_root'/3).
:- '$props'('$current_nb_root'/3, [impnat=cinsnp(prolog_current_nb_root)]).
:- export('$current_nb'/2).
:- '$props'('$current_nb'/2, [impnat=cinsnp(prolog_current_nb)]).
:- export('$current_nb_ref'/3).
:- '$props'('$current_nb_ref'/3, [impnat=cinsnp(prolog_current_nb_ref)]).
% (see '$unqualify_goal'/3 and '$unqualify_body'/3 below)
:- export('$unqualify_goal'/3).
:- '$props'('$unqualify_goal'/3, [impnat=cbool(unqualify_goal)]).
:- export('$unqualify_body'/3).
:- '$props'('$unqualify_body'/3, [impnat=cbool(unqualify_body)]).
:- else. % (not optim_comp)
% (old version)
:- export('$erase'/1).
:- trust pred '$erase'(+Ptr) : int(Ptr).
:- impl_defined('$erase'/1).
%
:- doc('$ptr_ref'(Ptr, Ref), "Convert between the internal instance
   pointer and the external clause reference form
   @tt{'$ref'(Ptr,Rank)}. @var{Rank} is the clause-order key of the
   instance and is used only as a consistency check when resolving the
   reference back to a live instance.").
:- export('$ptr_ref'/2).
:- trust pred '$ptr_ref'(Ptr,Ref) : int(Ptr) => ref(Ref).
:- trust pred '$ptr_ref'(Ptr,Ref) : ref(Ref) => int(Ptr).
:- impl_defined('$ptr_ref'/2).
%
:- export('$inserta'/2).
:- trust pred '$inserta'(Root,Ptr) : (int(Root), int(Ptr)).
:- impl_defined('$inserta'/2).
%
:- export('$insertz'/2).
:- trust pred '$insertz'(Root,Ptr) : (int(Root), int(Ptr)).
:- impl_defined('$insertz'/2).
%
:- export('$make_bytecode_object'/4).
:- doc('$make_bytecode_object'(Size, Counters, Tokens, Obj), "Build
   an internal bytecode object from the symbolic token list
   @var{Tokens}. @var{Size} is the physical bytecode size, and
   @var{Counters} is the number of profiling counters to reserve.").
:- trust pred '$make_bytecode_object'(Size,Counters,Tokens,Obj) 
    : (int(Size), int(Counters), list(Tokens)) => int(Obj).
:- impl_defined('$make_bytecode_object'/4).
%
:- export('$compile_term'/2).
:- doc('$compile_term'(LClause, Ptr), "Compile the clause represented
   as @tt{[Head|Body]} into a new internal clause instance and unify
   @var{Ptr} with its tagged pointer. Cyclic structures are not
   supported.").
:- trust pred '$compile_term'(LClause,Ptr) : list_clause(LClause) => int(Ptr).
:- impl_defined('$compile_term'/2).
%
:- export('$instance'/3).
:- trust pred '$instance'(Head,Body,Ptr) : int(Ptr) => (cgoal(Head), body(Body)).
:- impl_defined('$instance'/3).
%
:- export('$current_instance'/5).
:- trust pred '$current_instance'(Head, Body, Root, Ptr, Blocking) 
    : (cgoal(Head), body(Body), int(Root), blocking_mode(Blocking)) => int(Ptr).
:- impl_defined('$current_instance'/5).
%
:- export('$unlock_predicate'/1).
:- trust pred '$unlock_predicate'(Root) : int(Root).
:- impl_defined('$unlock_predicate'/1).
:- endif.

:- export('$first_instance'/2). % (only used in listing.pl)
:- if(defined(optim_comp)).
:- '$props'('$first_instance'/2, [impnat=cbool(first_instance)]).
:- else.
:- trust pred '$first_instance'(Root,Ptr) : int(Root) => int(Ptr).
:- impl_defined('$first_instance'/2).
:- endif.

:- if(defined(optim_comp)).
:- export('$open_pred'/1).
:- '$props'('$open_pred'/1, [impnat=cbool(prolog_open_pred)]).
:- export('$close_pred'/1).
:- '$props'('$close_pred'/1, [impnat=cbool(prolog_close_pred)]).
:- else.
:- export('$open_predicate'/1).
:- trust pred '$open_predicate'(Root) : int(Root).
:- impl_defined('$open_predicate'/1).
:- export('$close_predicate'/1).
:- trust pred '$close_predicate'(Root) : int(Root).
:- impl_defined('$close_predicate'/1).
:- endif.

:- export('$abolish'/1).
:- if(defined(optim_comp)).
:- '$props'('$abolish'/1, [impnat=cbool(prolog_abolish)]).
:- else.
:- trust pred '$abolish'(Head) : cgoal(Head).
:- impl_defined('$abolish'/1).
:- endif.

:- if(defined(optim_comp)).
:- else.
:- export('$abolish_multifile'/2).
:- trust pred '$abolish_multifile'(Head,Mod) : (cgoal(Head), atm(Mod)).
:- impl_defined('$abolish_multifile'/2).
:- endif.

:- export('$erase_clause'/1).
:- if(defined(optim_comp)).
:- '$props'('$erase_clause'/1, [impnat=cbool(erase_clause)]).
:- else.
:- trust pred '$erase_clause'/1. %jcf% Not used in Prolog code.
:- impl_defined('$erase_clause'/1).
:- endif.

:- if(defined(optim_comp)).
:- else.
:- export('$compiled_clause'/4).
:- trust pred '$compiled_clause'(Pred,Obj,Mode,Data) 
    : (predname(Pred), int(Obj), pred_mode(Mode)). %jcf% No info about Data.
:- impl_defined('$compiled_clause'/4).
:- endif.

:- export('$empty_gcdef_bin'/0).
:- if(defined(optim_comp)).
:- '$props'('$empty_gcdef_bin'/0, [impnat=cbool(empty_gcdef_bin)]).
:- else.
:- impl_defined('$empty_gcdef_bin'/0).
:- endif.

:- if(defined(optim_comp)).
:- else.
:- export('$interpreted_clause'/2).
:- trust pred '$interpreted_clause'(Pred,LClause) 
    : (predname(Pred), list_clause(LClause)). %jcf% Check that these are the right types!
:- impl_defined('$interpreted_clause'/2).
:- endif.

% ---------------------------------------------------------------------------
:- doc(section, "QL bytecode loader").
% (not in optim-comp)

:- if(defined(optim_comp)).
% Force dependency % TODO: polish, some executables may not require them!
:- use_module(engine(ql_inout)).
:- else.
:- doc('$qread'(Stream, Term), "Read the next term from the Qload stream
   @var{Stream}. On end of file, unify @var{Term} with @tt{-1}.").
:- export('$qread'/2).
:- trust pred '$qread'(Stream, Term) : stream(Stream).
:- impl_defined('$qread'/2).

:- export('$push_qlinfo'/0).
:- impl_defined('$push_qlinfo'/0).

:- export('$pop_qlinfo'/0).
:- impl_defined('$pop_qlinfo'/0).
:- endif.

% ---------------------------------------------------------------------------
:- doc(section, "Attributed variables").

:- include('.'(attributed_variables)).

% ---------------------------------------------------------------------------
:- doc(section, "Internal for setarg").

% TODO: move to terms_basic?
:- doc('$setarg'(I, Term, Arg, Mode), "Overwrite argument @var{I} of
   @var{Term} in place. With @tt{on}, the previous cell contents are
   saved on the trail as an internal @tt{'$setarg'(I,Term,Old,off)}
   undo action, and @var{Arg} is dereferenced before storing. Mode
   @tt{off} is that undo mode: it restores the saved cell contents
   without dereferencing @var{Arg}. Mode @tt{true} performs the write
   without trailing. It is safe only when the stored value is itself
   stable across the backtracking that the updated cell may survive
   (e.g., an immediate tagged value, or a reference to data in
   unconditional memory). A typical unsafe case is storing a younger
   conditional value into an older unconditional structure.").
:- export('$setarg'/4).
:- if(defined(optim_comp)).
:- '$props'('$setarg'/4, [impnat=cbool(setarg)]).
:- else.
:- trust pred '$setarg'(I, +Term, +Newarg, Mode) : (int(I), setarg_mode(Mode)).
:- impl_defined('$setarg'/4).

:- regtype setarg_mode/1.
setarg_mode(on).
setarg_mode(off).
setarg_mode(true).
:- endif.

% ---------------------------------------------------------------------------
:- doc(section, "Internal for control").

% TODO: move to basiccontrol?

:- export('$undo_goal'/1).
:- if(defined(optim_comp)).
:- '$props'('$undo_goal'/1, [impnat=cbool(undo)]).
:- else.
:- doc('$undo_goal'(Goal), "Arrange for the executable term
   @var{Goal} to be executed on backtracking by trailing it.").
:- trust pred '$undo_goal'(Goal) : cgoal(Goal).
:- impl_defined('$undo_goal'/1). 
:- endif.

:- if(defined(optim_comp)).
:- else.
:- export('$yield'/0). % (see ciao_query_resume())
:- impl_defined('$yield'/0). 
% (answers of the goal to its controller, and the reply to a yielded
% value; lists of bytes, see eng_query_begin() in ciao_prolog.c)
:- export('$eng_yield'/2).
:- trust pred '$eng_yield'(+list, -list).
:- impl_defined('$eng_yield'/2).
:- export('$eng_answer'/1).
:- trust pred '$eng_answer'(+list).
:- impl_defined('$eng_answer'/1).
:- export('$pipe_eof_mark'/1).
:- trust pred '$pipe_eof_mark'(+stream).
:- impl_defined('$pipe_eof_mark'/1).
:- endif.

:- if(defined(optim_comp)).
:- else.
:- export('$exit'/1).
:- trust pred '$exit'(A) => int(A).
:- impl_defined('$exit'/1).
:- endif.

% ---------------------------------------------------------------------------
:- doc(section, "Atom GC"). % (incomplete)

:- if(defined(optim_comp)).
% :- export('$erase_atom'/1).
% :- '$props'('$erase_atom'/1, [impnat=cbool(prolog_erase_atom)]).
:- else.
:- export('$erase_atom'/1).
:- trust pred '$erase_atom'/1. %jcf% Not used in Prolog code.
:- impl_defined('$erase_atom'/1).
:- endif.

% ---------------------------------------------------------------------------
:- doc(section, "(Outdated/unused)").

:- export('$frozen'/2).
:- if(defined(optim_comp)).
:- '$props'('$frozen'/2, [impnat=cbool(frozen)]).
:- else.
:- trust pred '$frozen'/2. %jcf% Not used in Prolog code.
:- impl_defined('$frozen'/2).
:- endif.

:- export('$defrost'/2).
:- if(defined(optim_comp)).
:- '$props'('$defrost'/2, [impnat=cbool(defrost)]).
:- else.
:- trust pred '$defrost'/2. %jcf% Not used in Prolog code.
:- impl_defined('$defrost'/2).
:- endif.

:- export('$constraint_list'/2).
:- if(defined(optim_comp)).
:- '$props'('$constraint_list'/2, [impnat=cbool(constraint_list)]).
:- else.
% Used by the commented call_residue/call_residue_top_list code in
% odd.pl: given a saved heap reference Ref, it recovers the newer CVAs
% so their suspended goals can be inspected.
:- doc('$constraint_list'(Ref, List), "Unify @var{List} with the CVAs
   more recent than the heap reference @var{Ref}.").
:- trust pred '$constraint_list'/2. %jcf% Not used in Prolog code.
:- impl_defined('$constraint_list'/2).
:- endif.

:- export('$eq'/2).
:- if(defined(optim_comp)).
:- '$props'('$eq'/2, [impnat=cbool(prolog_eq)]).
:- else.
:- trust pred '$eq'/2. %jcf% Not used in Prolog code.
:- impl_defined('$eq'/2).
:- endif.

% % (for gauge.pl profiler)
% :- export('$emulated_clause_counters'/4).
% :- trust pred '$emulated_clause_counters'/4.
% :- impl_defined('$emulated_clause_counters'/4).
% 
% % (for gauge.pl profiler)
% :- export('$counter_values'/3).
% :- trust pred '$counter_values'/3.
% :- impl_defined('$counter_values'/3).
% 
% % (for gauge.pl profiler)
% :- export('$reset_counters'/2).
% :- trust pred '$reset_counters'/2. %jcf% Not used in Prolog code.
% :- impl_defined('$reset_counters'/2).

%:- export('$blob_data'/3).
%:- '$props'('$blob_data'/3, [impnat=cbool(blob_data)]).

% ---------------------------------------------------------------------------
:- doc(section, "Internal for statistics").

:- if(defined(optim_comp)).
:- else.
:- regtype flt_list2/1.
flt_list2([F1,F2]) :- flt(F1), flt(F2).
:- regtype int_list2/1.
int_list2([I1,I2]) :- int(I1), int(I2).
:- regtype int_list3/1.
int_list3([I1,I2,I3]) :- int(I1), int(I2), int(I3).
:- endif.

:- if(defined(optim_comp)).
% TODO:[oc-merge] defined somewhere else
:- else.
:- export('$runtime'/1).
:- trust pred '$runtime'(Time) => flt_list2(Time).
:- impl_defined('$runtime'/1).
:- export('$runtick'/1).
:- trust pred '$runtick'(Tick) => flt_list2(Tick).
:- impl_defined('$runtick'/1).
:- export('$runclockfreq'/1).
:- trust pred '$runclockfreq'(Freq) => flt(Freq).
:- impl_defined('$runclockfreq'/1).
:- export('$usertime'/1).
:- trust pred '$usertime'(Time) => flt_list2(Time).
:- impl_defined('$usertime'/1).
:- export('$usertick'/1).
:- trust pred '$usertick'(Tick) => flt_list2(Tick).
:- impl_defined('$usertick'/1).
:- export('$userclockfreq'/1).
:- trust pred '$userclockfreq'(Freq) => flt(Freq).
:- impl_defined('$userclockfreq'/1).
:- export('$systemtime'/1).
:- trust pred '$systemtime'(Time) => flt_list2(Time).
:- impl_defined('$systemtime'/1).
:- export('$systemtick'/1).
:- trust pred '$systemtick'(Tick) => flt_list2(Tick).
:- impl_defined('$systemtick'/1).
:- export('$systemclockfreq'/1).
:- trust pred '$systemclockfreq'(Freq) => flt(Freq).
:- impl_defined('$systemclockfreq'/1).
:- export('$walltime'/1).
:- trust pred '$walltime'(Time) => flt_list2(Time).
:- impl_defined('$walltime'/1).
:- export('$walltick'/1).
:- trust pred '$walltick'(Tick) => flt_list2(Tick).
:- impl_defined('$walltick'/1).
:- export('$wallclockfreq'/1).
:- trust pred '$wallclockfreq'(Freq) => flt(Freq).
:- impl_defined('$wallclockfreq'/1).
:- endif.

:- export('$termheap_usage'/1).
:- if(defined(optim_comp)).
:- '$props'('$termheap_usage'/1, [impnat=cbool(termheap_usage)]).
:- else.
:- trust pred '$termheap_usage'(Usage) => int_list2(Usage).
:- impl_defined('$termheap_usage'/1).
:- endif.
:- export('$envstack_usage'/1).
:- if(defined(optim_comp)).
:- '$props'('$envstack_usage'/1, [impnat=cbool(envstack_usage)]).
:- else.
:- trust pred '$envstack_usage'(Usage) => int_list2(Usage).
:- impl_defined('$envstack_usage'/1).
:- endif.
:- export('$trail_usage'/1).
:- if(defined(optim_comp)).
:- '$props'('$trail_usage'/1, [impnat=cbool(trail_usage)]).
:- else.
:- trust pred '$trail_usage'(Usage) => int_list2(Usage).
:- impl_defined('$trail_usage'/1).
:- endif.
:- export('$choice_usage'/1).
:- if(defined(optim_comp)).
:- '$props'('$choice_usage'/1, [impnat=cbool(choice_usage)]).
:- else.
:- trust pred '$choice_usage'(Usage) => int_list2(Usage).
:- impl_defined('$choice_usage'/1).
:- endif.
:- export('$stack_shift_usage'/1).
:- if(defined(optim_comp)).
:- '$props'('$stack_shift_usage'/1, [impnat=cbool(stack_shift_usage)]).
:- else.
:- trust pred '$stack_shift_usage'(Usage) => int_list3(Usage).
:- impl_defined('$stack_shift_usage'/1).
:- endif.

:- export('$program_usage'/1).
:- if(defined(optim_comp)).
:- '$props'('$program_usage'/1, [impnat=cbool(program_usage)]).
:- else.
:- trust pred '$program_usage'(Usage) => int_list2(Usage).
:- impl_defined('$program_usage'/1).
:- endif.
:- export('$internal_symbol_usage'/1).
:- if(defined(optim_comp)).
:- '$props'('$internal_symbol_usage'/1, [impnat=cbool(internal_symbol_usage)]).
:- else.
:- trust pred '$internal_symbol_usage'(Usage) => int_list2(Usage).
:- impl_defined('$internal_symbol_usage'/1).
:- endif.
:- export('$total_usage'/1).
:- if(defined(optim_comp)).
:- '$props'('$total_usage'/1, [impnat=cbool(total_usage)]).
:- else.
:- trust pred '$total_usage'(Usage) => int_list2(Usage).
:- impl_defined('$total_usage'/1).
:- endif.

:- if(defined(optim_comp)).
% :- export('$max_arity'/1).
% :- '$props'('$max_arity'/1, [impnat=cbool(get_max_arity)]).
:- else.
:- export('$max_arity'/1).
:- impl_defined('$max_arity'/1).
:- export('$unicode_version'/1).
:- impl_defined('$unicode_version'/1).
:- endif.

% ---------------------------------------------------------------------------
:- doc(section, "Low level global variables").

:- include('.'(global_variables)).

% ---------------------------------------------------------------------------
:- doc(section, "Internal builtin errors").

% (decode_errcode/3)
:- include('.'(eng_errcodes_p)).

% NOTE: error/5 is called from basiccontrol.c:wam, used to decode the
%   C exception and throw an error
% TODO: too complicated? partially recode in C?

:- if(defined(optim_comp)).
:- export(error/5). % TODO:[oc-merge] internal entry, not an export
:- else.
:- entry error/5.
:- endif.

error(ErrCode, PredName, PredArity, Arg, Culprit) :-
    decode_errcode(ErrCode, Culprit, ErrorTerm),
    ( ErrorTerm = foreign_error(Term) -> throw(Term) % (no location)
    ; where_term(PredName, PredArity, Arg, WhereError),
      throw(error(ErrorTerm, WhereError))
    ).

:- multifile('$internal_error_where_term'/4).

where_term(PredName, PredArity, Arg, WhereError):-
    '$internal_error_where_term'(PredName, PredArity, Arg, WhereError), !.
where_term(PredName, PredArity, 0, WhereError) :- !,
    WhereError = PredName/PredArity.
where_term(PredName, PredArity, Arg, WhereError) :-
    WhereError = PredName/PredArity-Arg.

% ---------------------------------------------------------------------------
:- doc(section, "Internal for streams").

:- if(defined(optim_comp)).
:- else.
:- use_module(engine(stream_basic), [atm_or_int/1, stream/1]). % TODO: circular? move types somewhere else?
:- endif.

:- if(defined(optim_comp)).
:- else.
:- export('$open'/3).
:- trust pred '$open'(File,Mode,Stream) : (atm_or_int(File), atm(Mode)) => stream(Stream).
:- impl_defined('$open'/3).
:- endif.

:- export('$prompt'/2).
:- if(defined(optim_comp)).
:- '$props'('$prompt'/2, [impnat=cbool(prompt)]).
:- else.
:- trust pred '$prompt'(Old,New) : atm(New) => atm(Old).
:- trust pred '$prompt'(-Old,-New) : (Old == New) => (atm(Old), atm(New)). 
:- impl_defined('$prompt'/2).
:- endif.

:- export('$force_interactive'/0).
:- if(defined(optim_comp)).
:- '$props'('$force_interactive'/0, [impnat=cbool(prolog_force_interactive)]). % in stream_basic.c
:- else.
:- impl_defined('$force_interactive'/0).
:- endif.

% ---------------------------------------------------------------------------
:- doc(section, "Internal for system.pl").

% TODO:[oc-merge] in system.c, move here? keep there?

:- export('$unix_argv'/1).
:- if(defined(optim_comp)).
:- '$props'('$unix_argv'/1, [impnat=cbool(prolog_unix_argv)]).
:- else.
:- trust pred '$unix_argv'(Argv) : list(atm,Arg).
:- impl_defined('$unix_argv'/1).
:- endif.

:- if(defined(optim_comp)).
:- export('$unix_shift_arg'/0).
:- '$props'('$unix_shift_arg'/0, [impnat=cbool(prolog_unix_shift_arg)]).
:- else.
% TODO:[oc-merge] backport
:- endif.

:- export('$find_file'/8).
:- if(defined(optim_comp)).
:- '$props'('$find_file'/8, [impnat=cbool(prolog_find_file)]).
:- else.
:- trust pred '$find_file'(LibDir, Path, Opt, Suffix, Found, AbsFile, AbsBase, AbsDir)
    : (atm(LibDir), atm(Path), atm(Opt), atm(Suffix))
    => (true_fail(Found), atm(AbsFile), atm(AbsBase), atm(AbsDir)).
:- impl_defined('$find_file'/8).

:- regtype true_fail/1.
true_fail(true).
true_fail(fail).
:- endif.

% TODO: split in two versions? (concat cwd may be optional)
% TODO: not exported, only used in bundlereg_load.pl?
:- if(defined(optim_comp)).
:- '$props'('$expand_file_name'/3, [impnat=cbool(prolog_expand_file_name)]).
:- else.
:- trust pred '$expand_file_name'(Path,Abs,Path2) : atm(Path) => atm(Path2).
:- impl_defined('$expand_file_name'/3).
:- endif.

% Dir: the home directory of the current user (HOME, else the passwd
% entry); fails if there is none
:- if(defined(optim_comp)).
'$home_directory'(Dir) :- '$expand_file_name'('~', true, Dir).
:- else.
:- trust pred '$home_directory'(Dir) => atm(Dir).
:- impl_defined('$home_directory'/1).
:- endif.

% TODO: duplicated: same as path_is_absolute/1
:- export('$path_is_absolute'/1).
:- if(defined(optim_comp)).
:- '$props'('$path_is_absolute'/1, [impnat=cbool(prolog_path_is_absolute)]).
:- else.
:- trust pred '$path_is_absolute'(Path) : atm(Path).
:- impl_defined('$path_is_absolute'/1).
:- endif.

:- export('$exec'/9).
:- if(defined(optim_comp)).
:- '$props'('$exec'/9, [impnat=cbool(prolog_exec)]).
:- else.
:- trust pred '$exec'/9. % (see system.c for details)
:- impl_defined('$exec'/9).
:- endif.

% ---------------------------------------------------------------------------
:- doc(section, "Module initialization (both static and dynamic)").
% (as part the 'module' object operations)

:- if(defined(optim_comp)).
:- use_module(engine(rt_exp), [do_initialization/1]).
:- else.
:- export(initialized/1).
:- data initialized/1.

:- export(initialize_module/1).
initialize_module(M) :- current_fact(initialized(M)), !.
initialize_module(M) :- asserta_fact(initialized(M)),
    do_initialize_module(M).

do_initialize_module(M) :-
    '$u'(M, N),
    initialize_module(N),
    fail.
do_initialize_module(M) :-
    '$initialization'(M),
    fail.
do_initialize_module(_).

% warp internal predicate, as requested by Jose Manuel % TODO: needed now?
:- export(initialization/1).
initialization(M) :- '$initialization'(M). 
:- endif.

% ---------------------------------------------------------------------------
:- doc(section, "Runtime module expansions").
% (as part of the 'module' object operations)

:- if(defined(optim_comp)).
% TODO:[oc-merge] this is kept in rt_exp.pl
:- else.
:- use_module(engine(hiord_rt), ['$meta_call'/1]).
:- use_module(engine(messages_basic), [message/2]).

% Called from engine(mexpand)
uses_runtime_module_expansion.
ciaopp_expansion :- fail.

% TODO:[oc-merge] move somewhere else?
:- export(goal_trans/3).
:- data goal_trans/3.
:- export(clause_translations/3).
:- data clause_translations/3.

:- compilation_fact(mexpand_runtime_cache).
:- trust pred '$mexp_cached'(M, QM, A, NA, MF).
:- impl_defined('$mexp_cached'/5).
:- trust pred '$mexp_cache_put'(M, QM, A, MF).
:- impl_defined('$mexp_cache_put'/4).
:- trust pred '$mexp_import_cached'(M, F, N, EM).
:- impl_defined('$mexp_import_cached'/4).
:- trust pred '$mexp_import_put'(M, F, N, EM).
:- impl_defined('$mexp_import_put'/4).
:- include(library(compiler/mexpand)).
mexpand_meta_args(M, P) :-
    '$meta_args'(M, P).
mexpand_imports(M, IM, F, N, EM) :-
    '$imports'(M, IM, F, N, EM).
mexpand_defines(M, F, N) :-
    '$defines'(M, F, N).
mexpand_defines(M, F, N) :-
    functor(Meta, F, N),
    '$meta_args'(M, Meta),
    meta_inc_args(Meta, N, N1),
    '$defines'(M, F, N1).
mexpand_multifile(M, F, N) :-
    '$multifile'(M, F, N).

redefining(_,_,_). % Avoid imported_needs_qual warnings

module_warning(not_defined(F, N, M)) :- !,
    ( '$unknown'(fail,fail) -> true
    ; message(warning, ['Predicate ',~~(F/N),' undefined in module ',M])
    ).
module_warning(not_imported(F, N, M, QM)) :- !,
    message(error, ['Bad module qualification of ',~~(F/N),
                    ', module ',M,
                    ' does not import the predicate from module ',QM]).
%% TODO: add prolog flag?
% module_warning(imported_needs_qual(F, N, M0, M)) :- !,
%     message(warning, ['Unqualified predicate call to ',~~(F/N),
%                       ' assumed to module ',M,', calls to predicate imported from ',M0,
%                       ' must be qualified']).
module_warning(bad_pred_abs(PA)) :- !,
    message(error, ['Bad predicate abstraction ',~~(PA),
                      ' : head functor should be ''''']).
module_warning(big_pred_abs(PA, N)) :- !,
    message(error, ['Predicate abstraction ',~~(PA),
                      ' has too many arguments: should be ',N]).
module_warning(short_pred_abs(PA, N)) :- !,
    message(error, ['Predicate abstraction ',~~(PA),
                      ' has too few arguments: should be ',N]).

:- export(term_to_meta/2).
:- pred term_to_meta/2 # "Transforms a normal term to a meta-term.".

term_to_meta(X, '$:'(X)).

% These two backwards compatibility
:- export(last_module_exp/5).
last_module_exp(T, Type, M, QM, NT) :-
    rt_module_exp(T, Type, M, QM, true, NT).

:- export(mid_module_exp/5).
mid_module_exp(T, Type, M, QM, NT) :-
    rt_module_exp(T, Type, M, QM, fail, NT).


rt_module_exp(V, _Type, _M, _QM, _Pr, V) :- var(V), !.
rt_module_exp(T, _Type, _M, _QM,  Pr, NT) :-
    T = '$:'(Tx), !, % already expanded
    ( Pr = true -> NT = Tx ; NT = T).
rt_module_exp(QM:T, Type, M,_QM, Pr, NT) :- !,
    ( var(QM) ->
        meta_expansion_type(Type, T, M, _, Pr, NT, no, no)
    ; rt_module_exp(T, Type, M, QM, Pr, NT)
    ).
rt_module_exp(T, Type, M, QM, Pr, NT) :-
    QM == (-),
    rtexp_cached(Type, T, M, NX), !,
    term_to_meta_or_primitive(Pr, NX, NT).
rt_module_exp(T, Type, M, QM, Pr, NT) :-
    do_module_exp(QM, T, M, Pr, Type, NT), !,
    ( QM == (-) -> rtexp_cache_store(Type, T, M, NT) ; true ).
rt_module_exp(T,_Type,_M,_QM,_Pr, T).

% Cache of the run-time module expansion (see rt_exp.c): the name of
% the predicate of a goal of F/A called with no qualification from a
% module.  The goal (type goal) or the predicate abstraction (type
% pred(N), for call/N) is built from it as do_module_exp/6 does.

:- trust pred '$rtexp_cached_goal'(M, G, NG).
:- impl_defined('$rtexp_cached_goal'/3).
:- trust pred '$rtexp_cached_name'(M, G, N, MF).
:- impl_defined('$rtexp_cached_name'/4).
:- trust pred '$rtexp_cache_put'(M, G, N, MF).
:- impl_defined('$rtexp_cache_put'/4).
:- export('$rtexp_cache_empty'/1).
:- trust pred '$rtexp_cache_empty'(M) # "Empty the cache of the run-time
   module expansion of the module @var{M} (of every module if @var{M}
   is a variable): to be called when its imports, multifile or meta
   predicates, or goal translations change.".
:- impl_defined('$rtexp_cache_empty'/1).

rtexp_cached(goal, T, M, NX) :-
    '$rtexp_cached_goal'(M, T, NX).
rtexp_cached(pred(N), T, M, NX) :-
    integer(N), N > 0,
    '$rtexp_cached_name'(M, T, N, MF),
    rtexp_pred_abs(T, N, MF, NX).

% The predicate abstraction of P with N more arguments, for the
% predicate of name MF
rtexp_pred_abs(P, N, MF, 'PAEnv'(P, 'PA'(Sh, H, B))) :-
    copy_term_nat(P, Sh),
    functor(H, '', N),
    functor(Sh, _, A),
    A1 is A+N,
    functor(B, MF, A1),
    rtexp_args(1, A, Sh, 0, B),
    rtexp_args(1, N, H, A, B).

% The arguments I..N of T are those I+Off..N+Off of G
rtexp_args(I, N, _, _, _) :- I > N, !.
rtexp_args(I, N, T, Off, G) :-
    arg(I, T, X),
    J is I+Off,
    arg(J, G, X),
    I1 is I+1,
    rtexp_args(I1, N, T, Off, G).

% Keep the expansion NT of T (of type Type, from M) if it depends only
% on M and the functor of T: the name of a predicate that is defined
% (or imported, or multifile) and is not a meta predicate, in a module
% with no goal translations, and the arguments of T unchanged
rtexp_cache_store(Type, T, M, NT) :-
    \+ current_fact(goal_trans(M,_,_)),
    ( NT = '$:'(NX) -> true ; NX = NT ),
    rtexp_cacheable(Type, T, M, NX, N, MF), !,
    '$rtexp_cache_put'(M, T, N, MF).
rtexp_cache_store(_, _, _, _).

rtexp_cacheable(goal, T, M, NX, 0, MF) :-
    rtexp_callable(T), rtexp_callable(NX),
    functor(T, F, A),
    functor(NX, MF, A),
    rtexp_same_args(1, A, T, 0, NX),
    rtexp_resolved(MF, F, A, M).
rtexp_cacheable(pred(N), T, M, NX, N, MF) :-
    integer(N), N > 0,
    rtexp_callable(T),
    NX = 'PAEnv'(P, 'PA'(Sh, H, B)),
    P == T,
    functor(T, F, A),
    functor(Sh, F, A),
    functor(H, '', N),
    A1 is A+N,
    rtexp_callable(B),
    functor(B, MF, A1),
    rtexp_same_args(1, A, Sh, 0, B),
    rtexp_same_args(1, N, H, A, B),
    rtexp_resolved(MF, F, A1, M).

rtexp_callable(X) :- atom(X), !.
rtexp_callable(X) :- nonvar(X), functor(X, _, A), A > 0.

rtexp_same_args(I, N, _, _, _) :- I > N, !.
rtexp_same_args(I, N, T, Off, G) :-
    arg(I, T, X),
    J is I+Off,
    arg(J, G, Y),
    X == Y,
    I1 is I+1,
    rtexp_same_args(I1, N, T, Off, G).

% MF is EM:F, the predicate F/A of EM that F/A refers to from M (not an
% undefined one, which warns at each expansion) and not a meta predicate
rtexp_resolved(MF, F, A, M) :-
    atom(MF),
    '$module_split'(MF, EM, F),
    functor(Meta, F, A),
    \+ mexpand_meta_args(EM, Meta),
    ( EM \== M -> true
    ; mexpand_defines(M, F, A)
    ).

do_module_exp(QM, T, M, Primitive, Type, NT) :-
    nonvar(QM),
    functor(QM, XM, 1), !,
%        accessible_in(M, XM, mod_exp, 5),
    arg(1, QM, XQM),
    atom_concat(XM, ':mod_exp', PX), % XM:mod_exp/5 makes the expansion
    functor(GEXP, PX, 5),
    '$predicate_property'(GEXP, _, _),
    arg(1,GEXP,Type),
    arg(2,GEXP,T),
    arg(3,GEXP,M),
    arg(4,GEXP,XQM),
    arg(5,GEXP,XT),
    '$meta_call'(GEXP),
    term_to_meta_or_primitive(Primitive, XT, NT).
do_module_exp(QM, T, M, Primitive, Type, NT) :-
    meta_expansion_type(Type, T, M, QM, Primitive, NT, no, no).

meta_expansion_type(Type, X, M, QM, Primitive, NX, NG, NG_) :-
    % 'runtime' mode (force full expansion, avoid routing through
    % runtime_module_expansion when variables appear at goal position)
    meta_expansion_type_(Type, X, M, QM, runtime, Primitive, NX, NG, NG_).

% TODO: move together with runtime_control:module_split/3?
% TODO: inefficient, write in C or adopt a hash-table approach like in optim_comp
:- export(module_concat/3).
module_concat(user(_), X0, X) :- !,
    module_concat(user, X0, X).
module_concat(Module, X0, X) :-
    X0 =.. [F0|Args],
    atom(F0), !,
    atom_concat(Module, ':', Mc),
    atom_concat(Mc, F0, F),
    X =.. [F|Args].
module_concat(_, X, X). % If a number, do not change to complain later
:- endif.

% ---------------------------------------------------------------------------
:- doc(section, "Dynamic module changes").
% (as part of the 'module' object operations)

:- if(defined(optim_comp)).
% TODO:[oc-merge] this is kept in rt_exp.pl
:- else.
:- export('$define_predicate'/2).
:- trust pred '$define_predicate'(Pred,Mode) : (predname(Pred), pred_mode(Mode)).
:- impl_defined('$define_predicate'/2).

:- regtype pred_mode/1.
pred_mode(consult).
pred_mode(interpreted).
pred_mode(profiled).
pred_mode(unprofiled).
pred_mode(Bits) :- int(Bits). % (DEFBIT_* in ciao/eng.h)

:- export('$set_property'/2).
:- trust pred '$set_property'(Head,Prop) : (cgoal(Head), pred_property(Prop)).
:- impl_defined('$set_property'/2).

:- regtype pred_property/1.
pred_property(multifile).
pred_property(dynamic).
pred_property(concurrent).
pred_property(wait).
pred_property(exported).

:- export('$current_predicate'/2).
:- trust pred '$current_predicate'(V,Pred) : cgoal(Pred). %jcf% No info about V.
:- impl_defined('$current_predicate'/2).

:- export('$predicate_property'/3).
:- trust pred '$predicate_property'(Head,Entry,Bits) => cgoal * int * int.
:- impl_defined('$predicate_property'/3).

:- export('$module_split'/3).
:- doc('$module_split'(MF, M, F), "The atom @var{MF} is @tt{M:F}, split
   at its first @tt{:} (it fails if @var{MF} has none).").
:- trust pred '$module_split'(+MF, ?M, ?F) => atm * atm * atm.
:- impl_defined('$module_split'/3).

:- export('$unqualify_goal'/3).
:- doc('$unqualify_goal'(Goal, Head, G), "@var{G} is the source form of
   the goal @var{Goal} (with the functor @tt{M:p}) of a compiled clause
   of the predicate of @var{Head}: without @tt{M:} if @tt{M} is the
   module of @var{Head} or @lib{basiccontrol}, otherwise qualified with
   @tt{M}. It is @var{Goal} if it has no @tt{M:}.").
:- trust pred '$unqualify_goal'(+Goal, +Head, ?G).
:- impl_defined('$unqualify_goal'/3).

:- export('$unqualify_body'/3).
:- doc('$unqualify_body'(Body, Head, B), "@var{B} is the source form of
   the compiled body @var{Body} of a clause of the predicate of
   @var{Head}: each goal as in @pred{'$unqualify_goal'/3}, and the
   control constructs without the module @lib{basiccontrol}.  It fails
   if a goal of @var{Body} is a variable.").
:- trust pred '$unqualify_body'(+Body, +Head, ?B).
:- impl_defined('$unqualify_body'/3).

:- export('$module_is_static'/1).
:- trust pred '$module_is_static'(M) => atm(M).
:- impl_defined('$module_is_static'/1).

% (set context for module loading)
:- export('$set_currmod'/1).
:- impl_defined('$set_currmod'/1).
:- endif.

% ---------------------------------------------------------------------------
:- doc(section, "Source path resolver").

%! ## Bundle registry

% Database
:- include(library(bundle/bundlereg_db)).
% Loading code
:- include(library(bundle/bundlereg_load)).

:- export(ciao_root/1).
% The CIAOROOT directory
:- if(defined(optim_comp)).
:- use_module(engine(system_info), [ciao_lib_dir/1]).
ciao_root(Root) :- ciao_lib_dir(Root).
:- else.
:- impl_defined([ciao_root/1]).
:- endif.

%! ## Alias paths

:- if(defined(optim_comp)).
% TODO:[oc-merge] this is in compiler_oc/store.pl, split?; note that loader in optim-comp is a user program
:- multifile file_search_path/2.
:- dynamic(file_search_path/2).
:- else.
% TODO:[JF]: New absolute file name library. I need it to fix some pending issues
% of the foreign interface and future problems with the compilation to C

% A product is any output of a compilation 
% A source is the input of a compilation

:- trust success library_directory(X) => gnd(X).
:- multifile library_directory/1.
:- dynamic(library_directory/1).

:- trust success file_search_path(X,Y) => (gnd(X), gnd(Y)).
:- multifile file_search_path/2.
:- dynamic(file_search_path/2).

file_search_path(library, Lib) :- library_directory(Lib).
file_search_path(Alias, Path) :- '$bundle_alias_path'(Alias, _Bundle, Path).
file_search_path(.,.).
:- endif.

% TODO: engine(internals) should not import lib/ or library/ modules
%
%   This works because both predicates are impl_defined already in the
%   engine.
%:- use_module(library(system), [file_exists/2, file_properties/6]).
:- import(system, [file_exists/2, file_properties/6]).

:- data opt_suff/1.

:- export(opt_suff/1).
opt_suff('_opt').

% TODO: define a data types for module spec, slash paths, etc.

% TODO: move preds here and reexport/wrap from pathnames
% (copy of pathnames that can be used before modules are initialized)
:- include(library(pathnames_boot)).

% (called from stream_basic:absolute_file_name/3)
%
% The candidates of Spec come from a naming policy (none: Spec itself;
% file_type(source): the search of '$find_file'/8 with opt(_) and
% suffix(_)); checks run only if asked, with file_type(directory) or
% access(Mode).  Without checks, the first candidate is the result,
% even if no file exists.
:- export('$absolute_file_name_opts'/3).
'$absolute_file_name_opts'(Spec, Opts, AbsFile) :-
    afn_opts(Opts, o(Type, Opt0, Suffix0, Access, FileErrors, RelTo, Base)),
    afn_policy(Type, Opt0, Suffix0, Base, Opt, Suffix),
    ( Type == directory -> Check = yes
    ; Access \== none -> Check = yes
    ; Check = no
    ),
    afn_resolve(Spec, RelTo, Check, Opt, Suffix, Type, Access, FileErrors,
                absolute_file_name/3, AbsFile),
    afn_base(Base, Suffix, AbsFile).

% (called from stream_basic:absolute_file_name/2)
%
% absolute_file_name/3 with no options
:- export('$absolute_file_name_path'/2).
'$absolute_file_name_path'(Spec, AbsFile) :-
    afn_resolve(Spec, '.', no, '', '', none, none, default,
                absolute_file_name/2, AbsFile).

% (errors name PI)
afn_resolve(Spec, RelTo, Check, Opt, Suffix, Type, Access, FileErrors, PI, AbsFile) :-
    afn_spec(Spec, RelTo, RelTo, PI, Name, Where),
    ( ( Check == no ->
          afn_first(Where, Name, Opt, Suffix, AbsFile0)
      ; afn_checked(Where, Name, Opt, Suffix, Type, Access, AbsFile0)
      ) ->
        AbsFile = AbsFile0
    ; afn_not_found(FileErrors, Spec, PI)
    ).

% o(Type, Opt, Suffix, Access, FileErrors, RelTo, Base), unset fields are
% variables
afn_opts(Opts, _) :- var(Opts), !,
    throw(error(instantiation_error, absolute_file_name/3-3)).
afn_opts([], O) :- !,
    O = o(Type, _, _, Access, FileErrors, RelTo, _),
    ( var(Type) -> Type = none ; true ),
    ( var(Access) -> Access = none ; true ),
    ( var(FileErrors) -> FileErrors = default ; true ),
    ( var(RelTo) -> RelTo = '.' ; true ).
afn_opts([X|Xs], O) :- !,
    afn_opt(X, O),
    afn_opts(Xs, O).
afn_opts(Opts, _) :-
    throw(error(type_error(list, Opts), absolute_file_name/3-3)).

afn_opt(X, _) :- var(X), !,
    throw(error(instantiation_error, absolute_file_name/3-3)).
afn_opt(file_type(T), o(Type,_,_,_,_,_,_)) :- afn_file_type(T), !,
    afn_set(Type, T).
afn_opt(opt(X), o(_,Opt,_,_,_,_,_)) :- atom(X), !,
    afn_set(Opt, X).
afn_opt(suffix(X), o(_,_,Suffix,_,_,_,_)) :- atom(X), !,
    afn_set(Suffix, X).
afn_opt(access(M), o(_,_,_,Access,_,_,_)) :- afn_access_mode(M, _), !,
    afn_set(Access, M).
afn_opt(file_errors(E), o(_,_,_,_,FileErrors,_,_)) :- afn_file_errors(E), !,
    afn_set(FileErrors, E).
afn_opt(relative_to(D), o(_,_,_,_,_,RelTo,_)) :- atom(D), !,
    afn_set(RelTo, D).
afn_opt(base(B), o(_,_,_,_,_,_,Base)) :- !,
    afn_set(Base, b(B)).
afn_opt(X, _) :-
    throw(error(domain_error(absolute_file_name_option, X), absolute_file_name/3-3)).

% (the first occurrence of an option is the one used)
afn_set(X, V) :- ( var(X) -> X = V ; true ).

afn_file_type(T) :- atom(T), ( T = source -> true ; T = directory ).

afn_file_errors(E) :- atom(E), ( E = error -> true ; E = fail ).

% afn_access_mode(Mode, AccessMode): Mode for access(2)
afn_access_mode(M, _) :- \+ atom(M), !, fail.
afn_access_mode(none, -1).
afn_access_mode(exist, 0).
afn_access_mode(read, 4).
afn_access_mode(write, 2).
afn_access_mode(append, 2).
afn_access_mode(execute, 1).
afn_access_mode(search, 1).

% Opt, Suffix and Base: only with file_type(source)
afn_policy(source, Opt0, Suffix0, _, Opt, Suffix) :- !,
    ( var(Opt0) -> opt_suff(Opt) ; Opt = Opt0 ),
    ( var(Suffix0) -> Suffix = '.pl' ; Suffix = Suffix0 ).
afn_policy(_, Opt0, Suffix0, Base, '', '') :-
    ( var(Opt0), var(Suffix0), var(Base) -> true
    ; ( nonvar(Opt0) -> X = opt(Opt0)
      ; nonvar(Suffix0) -> X = suffix(Suffix0)
      ; Base = b(B), X = base(B)
      ),
      throw(error(domain_error(absolute_file_name_option, X), absolute_file_name/3-3))
    ).

% base(B): AbsFile without Suffix (if it ends with it)
afn_base(Base, _, _) :- var(Base), !.
afn_base(b(B), Suffix, AbsFile) :-
    ( atom_concat(B0, Suffix, AbsFile) -> true ; B0 = AbsFile ),
    B = B0.

% Where Name is looked up: dir(RelTo) for a plain path, alias(Alias,
% AliasDir) (a relative search path of the alias is relative to
% AliasDir) or bundle(Bundle); errors name PI
afn_spec(Spec, _, _, PI, _, _) :- var(Spec), !,
    throw(error(instantiation_error, PI-1)).
afn_spec(at_bundle(Bundle, Name0), _, _, _, Name, bundle(Bundle)) :-
    atom(Bundle),
    slash_to_path(Name0, Name),
    atom(Name), !.
afn_spec(Spec, _, AliasDir, _, Name, alias(Alias, AliasDir)) :-
    functor(Spec, Alias, 1),
    arg(1, Spec, Name0),
    slash_to_path(Name0, Name),
    atom(Name), !.
afn_spec(Name, RelTo, _, _, Name, dir(RelTo)) :-
    atom(Name), !.
afn_spec(X, _, _, PI, _, _) :-
    throw(error(domain_error(source_sink, X), PI-1)).

% (nondet) the directories, in order (none for an unknown bundle)
afn_dir(dir(Dir), Dir).
afn_dir(bundle(Bundle), Dir) :-
    '$bundle_srcdir'(Bundle, Dir).
afn_dir(alias(Alias, AliasDir), Dir) :-
    file_search_path(Alias, Dir0),
    atom(Dir0),
    ( AliasDir = '.' -> Dir = Dir0 ; path_concat(AliasDir, Dir0, Dir) ).

% No checks: the first directory where some candidate exists, else the
% first candidate in the first directory (fails if there is no
% directory: an alias with no search path)
afn_first(Where, Name, Opt, Suffix, AbsFile) :-
    ( afn_dir(Where, Dir),
      '$find_file'(Dir, Name, Opt, Suffix, true, AbsFile0, _, _) ->
        AbsFile = AbsFile0
    ; afn_dir(Where, Dir) ->
        '$find_file'(Dir, Name, Opt, Suffix, _, Path, _, _),
        ( atom_concat(_, Suffix, Path) -> AbsFile = Path % (also Suffix='')
        ; atom_concat(Path, Suffix, AbsFile)
        )
    ).

% With checks: the first existing candidate that passes them (a
% directory is a match only with file_type(directory)).  A candidate
% found by '$find_file'/8 exists, and with a Suffix it is not a
% directory, so neither is checked again.
afn_checked(Where, Name, Opt, Suffix, Type, Access, AbsFile) :-
    afn_dir(Where, Dir),
    '$find_file'(Dir, Name, Opt, Suffix, true, AbsFile, _, _),
    ( Suffix \== '' -> true
    ; file_properties(AbsFile, directory, [], [], [], []) ->
        Type == directory
    ; Type \== directory
    ),
    afn_access_mode(Access, Mode),
    ( Mode =< 0 -> true ; file_exists(AbsFile, Mode) ),
    !.

% (FileErrors: error, fail or default, as the fileerrors flag says)
afn_not_found(FileErrors, Spec, PI) :-
    ( FileErrors == fail -> fail
    ; FileErrors == error -> afn_existence_error(Spec, PI)
    ; '$ferror_flag'(on, on) -> afn_existence_error(Spec, PI)
    ; fail
    ).

afn_existence_error(Spec, PI) :-
    throw(error(existence_error(source_sink, Spec), PI-1)).

% Get (relative) pathname from term notation (e.g., a/b/c -> 'a/b/c').
% (see pathnames:pathname/1)
slash_to_path((SubName/Name), Flat) :- !,
    slash_to_path(SubName, SubFlat),
    atom_concat(SubFlat, '/', SubFlat1),
    atom_concat(SubFlat1, Name, Flat).
slash_to_path(Spec, Flat) :-
    atom(Spec),
    !,
    Flat = Spec.
slash_to_path(Spec, _Flat) :-
    % TODO: define a right type for Spec (module_spec does not exist) (perhaps sourcename/1)
    throw(error(domain_error(module_spec, Spec), slash_to_path/2-1)).

%! ## Path initialization

:- if(defined(optim_comp)).
% (the alias paths are set up in store:setup_paths, from the
% bundleregs loaded here)
:- export(reload_wksps/0).
% (Re)load the workspace data (when CIAOPATH or bundles changes)
reload_wksps :-
    get_ciaopath, % fill ciao_path/1 from CIAOPATH
    reload_bundleregs. % (re)load bundleregs
:- else.
setup_paths :-
    % Setup default path aliases (none if the root is unknown, '', e.g.,
    % an engine outside the tree without CIAOROOT)
    ciao_root(CiaoRoot),
    ( CiaoRoot == '' -> true
    ; path_concat(CiaoRoot, 'core/lib', LibPath),
      assertz_fact(library_directory(LibPath)),
      path_concat(CiaoRoot, 'core/library', LibraryPath),
      assertz_fact(library_directory(LibraryPath)),
      path_concat(CiaoRoot, 'core/engine', Engine),
      assertz_fact(file_search_path(engine, Engine))
    ),
    reload_wksps.

:- export(reload_wksps/0).
% (Re)load the workspace data (when CIAOPATH or bundles changes)
% TODO: make it incremental and fine-grained
reload_wksps :-
    get_ciaopath, % fill ciao_path/1 from CIAOPATH
    reload_bundleregs, % (re)load bundleregs
    update_cache_dir. % fill use_cache_dir

:- use_module(engine(system_info), [ciao_c_headers_dir/1]).

:- export(update_cache_dir/0).
% Update use_cache_dir/2 (use when ciao_path/1 or ciao_root/1 changes)
update_cache_dir :- c_get_env('CIAOCCACHE', '0'), !, % TODO: disabled; build/engine option instead?
    true.
update_cache_dir :- % cachedir relative to the workspace
    ( % The cache of the build directory of the engine, whose headers
      % are in <builddir>/eng/<eng>/include under the root
      % (build/tmpcomp/stageN/ for a stage of the boot, stage 1 for the
      % bootstrap compiler, build/ otherwise)
      ciao_root(Root),
      ciao_c_headers_dir(HDir),
      atom_concat(Root, RelHDir0, HDir),
      atom_concat('/', RelHDir, RelHDir0),
      atom_concat(RelEngDir, '/include', RelHDir),
      eng_builddir(RelEngDir, RelBuildDir) ->
        path_concat(RelBuildDir, 'cache', RelCacheDir)
    ; RelCacheDir = 'build/cache'
    ),
    retractall_fact(use_cache_dir(_,_)),
    ( % (failure-driven loop)
      ciao_wksp(Wksp, WkspBase),
        path_concat(Wksp, RelCacheDir, CacheDir),
        wksp_bundle_dirs(Wksp, WkspBase, search(Ds, Main)),
        atom_concat(CacheDir, '/', CacheBase0),
        ( % (an entry for each directory of the bundle search path, so
          % that the files of a bundle are named <bundle>.<path in
          % bundle> wherever it is; then the bundle at the base of an
          % implicit workspace, with its name)
          member(D, Ds),
            atom_concat(D, '/', Prefix),
            CacheBase = CacheBase0
        ; Main \== none,
            '$bundle_srcdir'(Bundle, Main),
            atom_concat(Main, '/', Prefix),
            atom_concat(CacheBase0, Bundle, CacheBase1),
            atom_concat(CacheBase1, '.', CacheBase)
        ),
        assertz_fact(use_cache_dir(CacheBase, Prefix)),
        fail
    ; true
    ).

% RelEngDir is <builddir>/eng/<eng> (no '/' in <eng>)
eng_builddir(RelEngDir, RelBuildDir) :-
    atom_concat(RelBuildDir, Rest, RelEngDir),
    atom_concat('/eng/', Eng, Rest),
    Eng \== '',
    atom_codes(Eng, Cs),
    \+ has_slash(Cs),
    !.

has_slash([0'/|_]) :- !.
has_slash([_|Cs]) :- has_slash(Cs).
:- endif.

%! ## Source (and compiled) file resolution

:- if(defined(optim_comp)).
:- else.
:- use_module(engine(system_info), [get_os/1, get_arch/1, get_a_ext/1, get_so_ext/1, eng_supports/1]).

%JF: filename for some type of files
:- export(po_filename/2).
po_filename(Base, Name) :- product_filename(prolog_object, Base, Name).
:- export(wam_filename/2).
wam_filename(Base, Name) :- product_filename(prolog_wam, Base, Name).
:- export(itf_filename/2).
itf_filename(Base, Name) :- product_filename(prolog_itf, Base, Name).
:- export(asr_filename/2).
asr_filename(Base, Name) :- product_filename(prolog_assertion, Base, Name).
:- export(ast_filename/2). % (like .asr, for CiaoPP)
ast_filename(Base, Name) :- product_filename(prolog_assertion2, Base, Name).
:- export(docdecl_filename/2). % (like .asr, for LPdoc)
docdecl_filename(Base, Name) :- product_filename(prolog_doc, Base, Name).
:- export(a_filename/2).
a_filename(Base, Name) :- product_filename(gluecode_a, Base, Name).
:- export(so_filename/2).
so_filename(Base, Name) :- product_filename(gluecode_so, Base, Name).
%
:- export(testout_filename/2). % (for unittests)
testout_filename(Base, Name) :- product_filename(prolog_testout, Base, Name).
:- export(testin_filename/2). % (for unittests)
testin_filename(Base, Name) :- product_filename(prolog_testin, Base, Name).

% JF: Name of a file
:- export(product_filename/3).
product_filename(Type, Base0, Name) :-
%       ( Type = prolog_object -> display(po_filename(Base0)), nl ; true ),
    filetype(Type, Ext, ArchDep),
    ( ArchDep = noarch ->
        Suffix = Ext
    ; get_os_arch_suffix(OsArchSuffix),
      glue_suffix(Type, GlueSuffix),
      atom_concat(OsArchSuffix, GlueSuffix, Suffix0),
      atom_concat(Suffix0, Ext, Suffix)
    ),
    translate_base(Base0, Base),
    atom_concat(Base, Suffix, Name),
%       ( Type = prolog_object -> display(po_filename_2(Name)), nl ; true ).
    true.

:- data use_cache_dir/2.
% use_cache_dir(CacheBase, Prefix): the source Prefix<path> is cached as
% CacheBase<path with / as .> (CacheBase is the cache directory, with a
% trailing /, and maybe a name prefix)

% %TO DEACTIVATE
% TODO: translate to C to avoid atom polution
%translate_base(Base, Base) :- display(user_error, trbase(Base)), nl(user_error), fail.
translate_base(Base0, Base2) :-
    use_cache_dir(CacheBase, Prefix),
    atom_concat(Prefix, Base, Base0),
    !,
    atom_codes(Base, Codes),
    translate_base_2(Codes, Codes1),
    atom_codes(Base1, Codes1),
    atom_concat(CacheBase, Base1, Base2).
%       display(user_error, Base), nl(user_error),
%       display(user_error, Base2), nl(user_error).
translate_base(Base, Base).

:- export(dir_cache_name/2).
% The cached files of the sources in directory Dir (an absolute path)
% are named <Name>.* in its cache directory; fails if Dir is not under
% a cache prefix or is a directory of a bundle search path (each
% bundle in it has its own)
dir_cache_name(Dir, Name) :-
    atom_concat(Dir, '/', Dir1),
    use_cache_dir(CacheBase, Prefix),
    atom_concat(Prefix, Rel, Dir1),
    !,
    cache_name_prefix(CacheBase, NamePrefix),
    ( Rel = '' ->
        atom_concat(Name, '.', NamePrefix) % (fails for '')
    ; atom_concat(Rel1, '/', Rel),
      atom_codes(Rel1, Codes),
      translate_base_2(Codes, Codes1),
      atom_codes(Name1, Codes1),
      atom_concat(NamePrefix, Name1, Name)
    ).

% NamePrefix is the name prefix of CacheBase (after its last /)
cache_name_prefix(CacheBase, NamePrefix) :-
    atom_concat(_, NamePrefix, CacheBase),
    atom_codes(NamePrefix, Codes),
    \+ member(0'/, Codes),
    !.

:- export(user_module_name/2).
% Name is the name of the module of a file without module declaration
% (user(Name)) with base Base: the name of its cached files (e.g.,
% core.library.toplevel.toplevel_scope, see translate_base/2) when it
% is under a cache prefix, so that the name has no path of the tree;
% Base otherwise
user_module_name(Base, Name) :-
    use_cache_dir(CacheBase, Prefix),
    atom_concat(Prefix, Rel, Base),
    !,
    cache_name_prefix(CacheBase, NamePrefix),
    atom_codes(Rel, Codes),
    translate_base_2(Codes, Codes1),
    atom_codes(Name1, Codes1),
    atom_concat(NamePrefix, Name1, Name).
user_module_name(Base, Base).

translate_base_2("."||Xs0, ".."||Xs) :- !, % (escape .)
    translate_base_2(Xs0, Xs).
translate_base_2("/"||Xs0, "."||Xs) :- !,
    translate_base_2(Xs0, Xs).
translate_base_2([X|Xs0], [X|Xs]) :- !,
    translate_base_2(Xs0, Xs).
translate_base_2([], []).

% The .so and .po of a module are found from its source: in the cache
% directory when the source is under a cache prefix (see
% translate_base/2), next to the source otherwise.  A module without
% source is not found.
%:- export(find_so_filename/2).
find_so_filename(File, Abs) :-
    find_pl_filename(File, _PlName, Base, _Dir),
    so_filename(Base, Abs).

get_os_arch_suffix(OsArchSuffix) :-
    get_os(Os),
    get_arch(Arch),
    atom_concat(Os, Arch, OsArch),
    atom_concat('_', OsArch, OsArchSuffix).

:- export(find_pl_filename/4).
find_pl_filename(File, PlName, Base, Dir) :-
    find_pl_filename(File, '.', PlName, Base, Dir).

:- export(find_pl_filename/5).
% Like find_pl_filename/4, as if CurrDir were the current directory
% (for a relative File and relative search paths of aliases).  As
% absolute_file_name(File, PlName, [file_type(source), access(exist),
% file_errors(fail), relative_to(CurrDir), base(Base)]), with Dir the
% directory of PlName: fails if no source is found.
find_pl_filename(File, CurrDir, PlName, Base, Dir) :-
    opt_suff(Opt),
    afn_resolve(File, CurrDir, yes, Opt, '.pl', source, none, fail,
                find_pl_filename/5, PlName),
    afn_base(b(Base), '.pl', PlName),
    atom_codes(PlName, Cs),
    dir_codes(Cs, DirCs),
    atom_codes(Dir, DirCs).

% :- export(find_c_filename/4).
% find_c_filename(File, CName, Base, Dir) :- 
%       absolute_file_name_(File, [], '.c', '.', CName, Base, Dir).

:- import(system, [c_get_env/2]).
:- use_module(engine(runtime_control), [prolog_flag/3, set_prolog_flag/2]).

is_dir(Path) :-
    prolog_flag(fileerrors, OldFE, off),
    file_properties(Path, directory, [], [], [], []),
    set_prolog_flag(fileerrors, OldFE).

% JF: Information about file types involved in compilation
% - THIS IS NOT A MIME-like LIST: 
% JF: will be moved to a different module when possible...
:- export(filetype/3).
filetype(prolog_object,     '.po',  noarch).
filetype(prolog_wam,        '.wam', noarch).
filetype(prolog_itf,        '.itf', noarch).
filetype(prolog_assertion,  '.asr', noarch).
filetype(prolog_assertion2, '.ast', noarch).
filetype(prolog_doc,        '.docdecl', noarch).
filetype(prolog_testout,    '.testout', noarch).
filetype(prolog_testin,     '.testin', noarch).
filetype(c_object,          '.o',   arch).
filetype(gluecode_c,        '.c',   arch).
filetype(gluecode_o,        '.o',   arch).
filetype(gluecode_a,        Ext,    arch) :- get_a_ext(Ext).
filetype(gluecode_so,       Ext,     arch) :- get_so_ext(Ext).

% MCL: not all arch-dep files need to have the '_glue' marker
glue_suffix(c_object,    '').
glue_suffix(gluecode_c,  '_glue').
glue_suffix(gluecode_o,  '_glue').
glue_suffix(gluecode_a,  '').
glue_suffix(gluecode_so, '').

:- endif.

% ---------------------------------------------------------------------------
:- doc(section, "Dynamic module loading").

:- if(defined(optim_comp)).
% Force dependency % TODO: polish, some executables may not require them!
:- use_module(engine(modload)).
:- else.

:- use_module(engine(stream_basic), [close/1]).
:- use_module(engine(messages_basic), [message/2]).
:- use_module(engine(runtime_control), [prolog_flag/3, set_prolog_flag/2]).

:- export('$load_lib'/4).
:- pred '$load_lib'(Module,File,Caller,Hash) : atm * term * atm * atm.
% Load Module (from File), if not loaded: its .po, the libraries it
% loads at run time ('$ldlibs'), then its .so if its .po says it has
% one ('$has_so', see c_itf:compile_ldlibs/3); then, loaded now or
% before, check that its interface is the one Caller (a module, or an
% executable) was compiled with, of hash Hash ('$itf_hash').  File is
% a file spec, or bundle(Bundle, Rel): Rel in the source directory of
% Bundle wherever it is.  Called only by the code that ciaoc generates
% ('$ldlibs' and the loads of executables, see exemaker)
'$load_lib'(Module, File, Caller, Hash) :-
    '$current_module'(Module), !,
    check_itf_hash(Module, File, Caller, Hash).
'$load_lib'(Module, File, Caller, Hash) :- % loads both .so and .po - JFMC
    prolog_flag(fileerrors, OldFE, off),
    ( lib_file(File, File1),
      find_pl_filename(File1, _, Base, _) ->
        ( po_filename(Base, PoName),
            poload(PoName),
            ldlibs(Module),
            fail
        ; true
        ),
        ( has_so(Module),
          so_filename(Base, SoName),
            start_dynlink(SoName, Module),
            fail
        ; true
        )
    ; true
    ),
    set_prolog_flag(fileerrors, OldFE),
    '$rtexp_cache_empty'(Module),
    check_module_loaded(Module, File),
    check_itf_hash(Module, File, Caller, Hash).

ldlibs(X) :- '$ldlibs'(X).
has_so(X) :- '$has_so'(X).

lib_file(bundle(Bundle, Rel), File) :- !,
    ( '$bundle_srcdir'(Bundle, Dir) -> true
    ; ( Bundle = core ; Bundle = builder ),
      ciao_root(Root), Root \== '' ->
        % (core and builder before the bundles are registered: at the
        % Ciao root, as exemaker's bundle_rel/3 names them then)
        path_concat(Root, Bundle, Dir)
    ; fail
    ),
    path_concat(Dir, Rel, File).
lib_file(File, File).

% Exit when the program cannot be assembled from its parts (a library
% not found, or of another version or interface than the program was
% compiled with, or its .so not loaded): status 70 (EX_SOFTWARE in
% sysexits.h), as the engine for bytecode of another version (see
% BYTECODE_VERSION_MIN), so that a caller can tell it from a failure
% of the program (e.g., ciao.skel rebuilds the builder)
:- export(exit_unassembled/0).
exit_unassembled :-
    halt(70).

check_itf_hash(Module, _File, _Caller, Hash) :-
    '$itf_hash'(Module, Hash0), Hash0 == Hash, !.
check_itf_hash(Module, File, Caller, Hash) :-
    ( '$itf_hash'(Module, Hash0) -> true ; Hash0 = none ),
    message(error, ['library ', File, ' has interface ', Hash0,
                    ', but ', Caller, ' was compiled with ', Hash,
                    ' (', Module, ' changed since), exiting...']),
    exit_unassembled.

check_module_loaded(Module,_File) :- '$current_module'(Module), !.
check_module_loaded(_Module,File) :-
    message(error,['library ',File,' not found, exiting...']),
    exit_unassembled.

% Low-level loading of objects (QL)
poload(AbsName) :-
    '$push_qlinfo',
    '$open'(AbsName, r, Stream),            % Gives errors
    '$qread'(Stream, Version),
    !,
    check_poversion(AbsName, Version),
    repeat,
      '$qread'(Stream, Goal),
      (   Goal= -1
      ;   'SYSCALL'(Goal), fail
      ), !,
    '$pop_qlinfo',
    close(Stream).
poload(AbsName) :-
    message(error, ['could not load ', AbsName,
                    ' (missing or corrupt), exiting...']),
    exit_unassembled.

check_poversion(_AbsName, Version) :-
    poversion(Version), !.
check_poversion(AbsName, Version) :-
    poversion(Version0),
    message(error, ['could not load ', AbsName, ': .po ', Version,
                    ', this engine loads ', Version0, ', exiting...']),
    exit_unassembled.

% dynlink/2 of the .so of a module of the program, when it starts;
% nothing if its foreign code is in the engine (e.g., a linked image; as
% c_itf:foreign_dynlink/2), if the .so is for another platform than
% this engine's (a static executable run elsewhere), or if the engine
% cannot load foreign code (the wasm engines): that foreign code cannot
% run here, the predicates it defines stay undefined
start_dynlink(_SoName, Module) :-
    '$module_is_static'(Module), !.
start_dynlink(SoName, _Module) :-
    \+ this_platform_so(SoName), !.
start_dynlink(_SoName, _Module) :-
    \+ eng_supports(dynlink), !.
start_dynlink(SoName, Module) :-
    dynlink(SoName, Module), !.
start_dynlink(SoName, _Module) :-
    message(error, ['could not load ', SoName, ', exiting...']),
    exit_unassembled.

% SoName is a .so for the platform of this engine (see product_filename/3)
this_platform_so(SoName) :-
    get_os_arch_suffix(OsArch),
    filetype(gluecode_so, Ext, _),
    glue_suffix(gluecode_so, Glue),
    atom_concat(OsArch, Glue, Tail0),
    atom_concat(Tail0, Ext, Tail),
    atom_concat(_, Tail, SoName).

:- export(load_so/2).
% (generated by exemaker: the .so of a module of the executable, when
% it starts)
load_so(Module, File) :-
    ( find_so_filename(File, SoName) -> true
    ; message(error, ['library ', File, ' not found, exiting...']),
      exit_unassembled
    ),
    start_dynlink(SoName, Module).

:- export(load_so_rel/2).
% Like load_so/2, for the file Rel relative to the directory of the
% running executable, with symbolic links resolved (its foreign
% libraries are copied there, see compiler/nativelink/nativelink__foreign)
load_so_rel(Module, Rel) :-
    '$current_executable'(Exec),
    atom_codes(Exec, Cs),
    dir_codes(Cs, DirCs),
    atom_codes(Dir, DirCs),
    path_concat(Dir, Rel, SoName),
    start_dynlink(SoName, Module).

:- impl_defined('$current_executable'/1).

:- export('$fast_write_hash'/2).
:- trust pred '$fast_write_hash'(Term, Hash) => atm(Hash)
   # "@var{Hash} is the 64-bit FNV-1a hash of the bytes that
      @pred{fast_write/1} writes for @var{Term}, an atom of 16
      hexadecimal digits.".
:- impl_defined('$fast_write_hash'/2).

% DirCs: Cs up to its last '/' (excluded), or "." if none
dir_codes(Cs, DirCs) :-
    ( last_slash(Cs, DirCs0) -> DirCs = DirCs0 ; DirCs = "." ).

last_slash([C|Cs], Dir) :-
    ( last_slash(Cs, Dir0) -> Dir = [C|Dir0]
    ; C == 0'/ -> Dir = []
    ).

:- export(poversion/1).
% The version of the .po and .itf files (also in the header of the .itf,
% see c_itf:itf_version/1: a bump recompiles every module).  Keep it
% equal to BYTECODE_VERSION_MAX in ciao/qread.h.
poversion(version(73)).

:- endif.

% --------------------------------------------------------------------------
:- doc(section, "Dynamic loading of native code (.so)").

:- if(defined(optim_comp)).
:- else.
:- export(dynlink/2).
:- trust pred dynlink(File,Module) : atm * atm.
:- impl_defined(dynlink/2).

:- export(dynunlink/1).
:- trust pred dynunlink(File) : atm.
:- impl_defined(dynunlink/1).
:- endif.

% ---------------------------------------------------------------------------
:- doc(section, "Signal handlers").

:- initialization(fail).
:- on_abort(fail).

:- if(defined(optim_comp)).
:- export(control_c_handler/0). % TODO:[oc-merge] internal entry, not an export
:- else.
:- entry control_c_handler/0.
:- endif.
control_c_handler :- send_signal(control_c).

% ---------------------------------------------------------------------------
:- doc(section, "Boot the machine").

:- use_module(engine(messages_basic), [message/2]).

:- if(defined(optim_comp)).
:- export(boot/0). % TODO:[oc-merge] internal entry, not an export
:- else.
:- entry boot/0.
:- endif.
boot :-
    init,
    run_main_entry.

:- if(defined(optim_comp)).
:- else.
:- entry boot_lib/0.
:- endif.
% Boot a library image (embedded in a host program, see ciao_boot_lib()
% in ciao_prolog.c): as boot/0, without a main entry; boot_lib_done/0
% tells a complete start from one stopped by halt/1 (both exit wam()
% with status 0 for halt(0))
:- data boot_lib_done/0.
boot_lib :-
    retractall_fact(boot_lib_done),
    init,
    asserta_fact(boot_lib_done).

% TODO: recode in C?
% High level part of the initialization
:- data init_ok/0.
init :-
    init_hooks, !,
    asserta_fact(init_ok).
init :-
    message(error, '{Internal initialization failed}'),
    halt(1).

:- if(defined(optim_comp)).
:- export(reboot/0). % TODO:[oc-merge] internal entry, not an export
:- else.
:- entry reboot/0.
:- endif.
:- if(defined(optim_comp)).
reboot :-
    init_ok, % stop if initialization did not succeed
    % note: global vars are not reinitialized since they are backtrackable
    abort_hooks, % TODO: reset debugger state?
    !.
:- else.
reboot :-
    init_ok, % stop if initialization did not succeed
    % note: global vars are not reinitialized since they are backtrackable
    initialize_debugger_state,
    abort_hooks,
    !.
:- endif.

:- if(defined(optim_comp)).
init_hooks :-
    ( '$main_module'(MainModule),
      rt_exp:do_initialization(MainModule),
      fail
    ; true
    ).
:- else.
% TODO: backport 'loader' from optim_comp (it will allow smaller executables)
init_hooks :-
    setup_paths,
    ( '$load_libs' ; true ), % load dyn linked libs (see exemaker.pl) % TODO: use loader.pl instead
    init_eng_modules,
    initialize_debugger_state,
    init_hooks_.

% '$eng_module'(M): M is a module of the engine's own (in its boot
% archive, which says so; e.g., the runtime of the WebAssembly engine,
% ciaowasm_rt.pl): it gets its libraries ('$ldlibs') and is
% initialized before the program, which does not import it
:- multifile('$eng_module'/1).
init_eng_modules :-
    ( '$eng_module'(M),
        ( ldlibs(M) -> true ; true ),
        initialize_module(M),
        fail
    ; true
    ).

init_hooks_ :-
    main_module(M),
    initialize_module(M),
    fail.
init_hooks_.

:- use_module(engine(hiord_rt), ['SYSCALL'/1]).
% hack: since '$debugger_state' loads a global variable with a reference
% to a heap term, once executed you should not fail...
initialize_debugger_state :-
    '$current_module'(debugger), !,
    'SYSCALL'('debugger:initialize_debugger_state').
initialize_debugger_state.
:- endif.

:- if(defined(optim_comp)).
:- import(user, [aborting/0]).
:- else.
:- use_module(user, [aborting/0]).
:- use_module(engine(hiord_rt), ['$nodebug_call'/1]).
:- endif.
abort_hooks :-
    '$on_abort'(_), % module's abort hook
    fail.
:- if(defined(optim_comp)).
abort_hooks :-
    % user's abort hook
    aborting.
:- else.
abort_hooks :-
    % user's abort hook
    ( '$predicate_property'('user:aborting',_,_) ->
        '$nodebug_call'(aborting)
    ; % Exit with error code 1 if no user:aborting/0 is defined
      % (for standalone executables)
      halt(1)
    ).
:- endif.

:- if(defined(optim_comp)).
:- import(internal_init, ['$main_module'/1]).
:- import(internal_init, ['$main_entry'/1]).
:- else.
:- trust pred main_module(M) => atm(M).
:- impl_defined(main_module/1).
:- use_module(user, [main/0, main/1, '$main'/1]).
:- use_module(engine(hiord_rt), ['$nodebug_call'/1]).
'$main_entry'(_Args) :-
    '$predicate_property'('user:main',_,_), !,
    '$nodebug_call'(main).
'$main_entry'(Args) :-
    '$predicate_property'('user:main'(_),_,_), !,
    '$nodebug_call'(main(Args)).
'$main_entry'(Args) :-
    '$predicate_property'('user:$main'(_),_,_), !, % TODO: use multifile instead?
    '$nodebug_call'('$main'(Args)).
'$main_entry'(_) :-
    message(error,'Predicates user:main/0 and user:main/1 undefined, exiting...'), % TODO: only for user modules! (it is a bug otherwise)
    halt(1).
:- endif.

% Run the main entry
run_main_entry :-
    ( '$unix_argv'(Args), '$main_entry'(Args) ->
        true
    ; message(error, '{Program ended with failure}'),
      halt(2)
    ).
