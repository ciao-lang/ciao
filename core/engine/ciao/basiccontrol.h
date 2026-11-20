/*
 *  basiccontrol.h
 *
 *  Basic definitions for the bytecode emulator.
 *
 *  Copyright (C) 1996-2002 UPM-CLIP
 *  Copyright (C) 2020 The Ciao Development Team
 */

#ifndef _CIAO_BASICCONTROL_H
#define _CIAO_BASICCONTROL_H

#include <ciao/eng_registry.h>

CVOID__PROTO(wam, goal_descriptor_t *);

/* ------------------------------------------------------------------------- */
/* Support bytecode */

extern bcp_t bootcode;
// #if defined(INTERNAL_CALLING)
// extern bcp_t internal_calling;
// #endif
extern bcp_t startgoalcode;

#define CONTCODE(Arity) BCoff(contcode, (Arity) * (FTYPE_size(f_e) + FTYPE_size(f_o)))
extern bcp_t contcode;

extern bcp_t failcode;
extern bcp_t exitcode;
extern try_node_t *termcode;
extern try_node_t *fail_alt;

void init_some_bytecode(void);

int p2_offset(uintmach_t insn);
try_node_t *def_retry_c(cbool0_t proc, int arity);

/* A C predicate (CBOOL__PROTO) can end with a last call to a Prolog
   predicate (as the WAM's execute): besides succeeding or failing, it
   continues into that predicate, which runs in its place, with its
   continuation, as if it were the last goal of a clause; the C
   predicate then has the solutions of the callee.

   lastcall_code(Def) is the code for a last call to Def (made once,
   e.g., on the first use, and kept: it does not depend on the call).
   CBOOL__EXECUTE(Code) returns (as CBOOL__PROCEED) and loads nothing:
   the arguments of Def must be in X(0)..X(n-1); bindings and terms
   made before stay.  lastcall_frame(Code) is its frame alone, which
   does not return (for code that goes on).  A goal term is
   called with Def = address_call (call/1) and the goal in X(0).

   It costs a frame with no Y slots (it keeps the continuation) and the
   call: no choicepoint, and the C frames are gone when the callee
   runs.  (Not CBOOL__LASTCALL, which is a C tail call.) */
bcp_t lastcall_code(definition_t *def);
CVOID__PROTO(lastcall_frame, bcp_t code);
#define CBOOL__EXECUTE(Code) do { \
  CVOID__CALL(lastcall_frame, (Code)); \
  CBOOL__PROCEED; \
} while (0)

/* CBOOL__RETRY_AFTER(Def, Code): a C predicate that cannot go on yet
   (e.g., its input is not there) ends with the last call Code (a
   lastcall_code()), and then Def is called with X(0)..X(n-1) as they
   are now, n the arity of Def; it returns (as CBOOL__PROCEED).  As if
   the C predicate were the clause body "Wait, Def(X(0),...,X(n-1))",
   Wait the predicate of Code: it fails if Wait fails, and Def runs
   with the continuation of the C predicate.  Code is what waits:
   e.g., a predicate that ends with internals:'$yield'/0 parks the
   query until the host resumes it (ciao_query_resume()).

   Def is usually the C predicate itself, with its arguments, and then
   it must not bind or consume anything before, so that the new call
   is like the first.  Otherwise, Def or its arguments carry what was
   done: the C predicate changes X(0)..X(n-1) before, or names another
   predicate that goes on from there.

   retry_frame(Def) is the frame that calls Def (as the pending calls
   of interrupts); it does not return, and after it the X registers
   are free for the arguments of Code (see CBOOL__RETRY_AFTER1).  It
   costs two frames, and nothing when the predicate does not wait. */
CVOID__PROTO(retry_frame, definition_t *def);
#define CBOOL__RETRY_AFTER(Def, Code) do { \
  CVOID__CALL(retry_frame, (Def)); \
  CBOOL__EXECUTE(Code); \
} while (0)

/* As CBOOL__RETRY_AFTER, with A the argument of Wait (Code is the
   lastcall_code() of a predicate of arity 1): A is evaluated once the
   arguments of Def are saved, so it may build on the heap. */
#define CBOOL__RETRY_AFTER1(Def, Code, A) do { \
  CVOID__CALL(retry_frame, (Def)); \
  X(0) = (A); \
  CBOOL__EXECUTE(Code); \
} while (0)

CBOOL__PROTO(run_determ_c, tagged_t goal);

/* ------------------------------------------------------------------------- */

#if defined(DEBUG_NODE)
#define AssignNodeFunctor(Y) { w->choice->functor = Y; }
#else
#define AssignNodeFunctor(Y)
#endif

#if defined(DEBUG_TRACE)
void wr_functor(char *s, definition_t *func);
CVOID__PROTO(wr_call, char *s, definition_t *func);
#endif

/* Predicate tracer */
#if defined(DEBUG_TRACE)
#define PRED_TRACE(X,Y) if (debug_predtrace) { wr_functor(X,Y); }
#else
#define PRED_TRACE(X,Y)
#endif

/* Predicate profiler */
#if defined(ABSMACH_OPT__profile_calls)
#define PRED_PROFILE(X,Y) if (profile_flags != 0) add_to_profiling(Y);
#elif defined(ABSMACH_OPT__profilecc)
#define PRED_PROFILE(X,Y) if (profile_flags != 0) { PROFILE__HOOK_CALL(Y); }
#else
#define PRED_PROFILE(X,Y)
#endif

#define PRED_HOOK(X,Y) { \
  AssignNodeFunctor(Y); \
  PRED_TRACE(X,Y); \
  PRED_PROFILE(X,Y); \
}

#if defined(DEBUG_TRACE)
#define TRACE_CHPT_CLEANUP(TopCChpt, TopNode) \
 if(debug_concchoicepoints) \
    fprintf(stderr, "cut: removing chains (%p to %p)\n", \
                    TopCChpt, TopNode);

#define TRACE_CHPT_CUT(NewNode) \
 if (debug_choicepoints)  \
   fprintf(stderr, "Cutting: new chpt = %p\n", NewNode);
#else
#define TRACE_CHPT_CUT(NewNode)
#define TRACE_CHPT_CLEANUP(TopCChpt, TopNode)
#endif

/* TODO: can we reuse this to implement actions on cuts? (JFMC) */
#if defined(USE_THREADS)
#define ConcChptCleanUp(TopCChpt, TopNode) \
    if (ChoiceYounger(TopCChpt, TopNode)) { \
       TRACE_CHPT_CLEANUP(TopCChpt, TopNode); \
       remove_link_chains(&TopCChpt, TopNode); \
    } 
#else
#define ConcChptCleanUp(TopCChpt, TopNode)
#endif

/* ------------------------------------------------------------------------- */
/* ConcChpt relocation (support for GC) */

/* Relocate the concurrent topmost choicepoint */
/* The chain of concurrent dynamic choicepoints has to be
   relocated as well.  The initial TopConcChpt was set to be
   the initial choice node.  MCL. */
#define RelocateConcChptChain(choice_reloc_factor) do { \
  choice_t *concchpt = TopConcChpt = RelocPtr(TopConcChpt, choice_reloc_factor); \
  while(concchpt != InitialChoice) { \
    DEBUG__TRACE(debug_concchoicepoints || debug_gc, \
                 "*** %" PRIdm "(%" PRIdm ") Changing dynamic chpt@%p\n", \
                 (intmach_t)Thread_Id, (intmach_t)GET_INC_COUNTER, \
                 concchpt); \
    /* TODO: wrong if it is Zero (null)? (JFMC) */ \
    choice_t *prev = TermToPointerOrNull(choice_t, concchpt->x[PrevDynChpt]); \
    AssignRelocPtr(prev, choice_reloc_factor); \
    concchpt->x[PrevDynChpt] = PointerToTermOrZero(prev); \
    concchpt = prev; \
  } \
} while(0);

/* ------------------------------------------------------------------------- */

#define P               p
#define B               b
#define E               e
#define SetE(X)         (e = (X))
#define H               cached_r_h
#define S               r_s
#define Func            ((definition_t *)P)

/* ------------------------------------------------------------------------- */

#define Setfunc(X)      { P = (bcp_t)(X); }

#define SETUP_PENDING_CALL(E, ADDR) { \
  intmach_t i; \
  CODE_ALLOC(E);                                      \
  Y(0) = PointerToTerm(Func);                         \
  for (i=0; i<Func->arity; i++) Y(i+1) = X(i);        \
  E->next_insn = w->next_insn;                        \
  E->frame = w->frame;                                \
  w->frame = E;                                       \
  w->next_insn = CONTCODE(i+1);                       \
  w->local_top = (frame_t *)Offset(E,EToY0+i+1);      \
  Setfunc(ADDR);                                      \
}

/* ------------------------------------------------------------------------- */

#if defined(__clang__)
/* NOTE: this seems to generate better code than ({ ... }) macros, at
   least for clang */
static C_AINLINE FTYPE_ctype(f_o) fetch_opcode(bcp_t *p) {
  FTYPE_ctype(f_o) op = BCOp(*p, FTYPE_ctype(f_o), 0);
  *p = BCoff(*p, FTYPE_size(f_o));
  return op;
}
#define BcFetchOPCODE_() fetch_opcode(&P)
#else
#define BcFetchOPCODE_() ({ \
  FTYPE_ctype(f_o) op = BCOp(P, FTYPE_ctype(f_o), 0); \
  P = BCoff(P, FTYPE_size(f_o)); \
  op; \
})
#endif

#if defined(DEBUG_TRACE)
#define TRACE_INSTR 1
#endif

#if defined(TRACE_INSTR)
CVOID__PROTO(dump_instr, bcp_t p);
#define BcFetchOPCODE() (({ if (debug_instrace) { dump_instr(Arg, P); } }), BcFetchOPCODE_())
#else
#define BcFetchOPCODE() BcFetchOPCODE_()
#endif

#endif /* _CIAO_BASICCONTROL_H */
