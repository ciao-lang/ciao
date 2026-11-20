/*
 *  ciao_gluecode.h
 *
 *  Extended Ciao/C API for gluecode generation (foreign interface).
 *
 *  See Copyright Notice in ciaoengine.pl
 */

#ifndef _CIAO_GLUECODE_H
#define _CIAO_GLUECODE_H

#include <ciao_prolog.h>
#include <ciao/eng.h>

#if defined(OPTIM_COMP)
#define CiaoDeclCtx(CTX) goal_descriptor_t sctx; ciao_ctx CTX;
#define CiaoInitCtx(CTX) CTX = &sctx; (CTX)->worker_registers = w;
#else
#define CiaoDeclCtx(CTX) ciao_ctx CTX;
#define CiaoInitCtx(CTX) CTX = w->misc->goal_desc_ptr;
#endif
#define CiaoSetImplicitCtx(CTX) ciao_implicit_ctx = (CTX);

#include <setjmp.h>

/* TODO: decide which exception should be raised when an exception happens in
   the C code */

extern jmp_buf ciao_gluecode_jmpbuf;
#define GLUECODE_TRY(Call) ({ \
  if (setjmp(ciao_gluecode_jmpbuf)) { \
    BUILTIN_ERROR(ERR_foreign_error, X(0), -1); \
  } else { \
    Call; \
  } \
})

ciao_term ciao_ref(ciao_ctx ctx, tagged_t x);

/* As ciao_commit_call_term(), with no exceptions:'$c_query'/1 around the
   goal: for the engine's own calls from C (e.g., the trail goals of the
   tabling engine, whose undo of global variables '$c_query'/1 would
   overwrite) */
ciao_bool ciao_commit_call_term_reentry(ciao_term goal);

#if !defined(OPTIM_COMP)
/* Queries controlled from C, whose data are bytes (see ciao_prolog.c) */
ciao_query *eng_query_begin(ciao_ctx ctx, const char *pred,
                             const char *bytes, size_t len);
const char *eng_answer_take(ciao_ctx ctx);
void eng_query_resume(ciao_query *query, const char *bytes, size_t len);

/* TODO: deprecate? */
/* tagged_t <-> ciao_term */
ciao_term ciao_refer(tagged_t x);
tagged_t ciao_unrefer(ciao_term term);
#endif

#endif /* _CIAO_GLUECODE_H */
