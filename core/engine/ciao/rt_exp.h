/*
 *  rt_exp.h
 *
 *  See Copyright Notice in ciaoengine.pl
 */

#ifndef _CIAO_RT_EXP_H
#define _CIAO_RT_EXP_H

#if defined(OPTIM_COMP)
CBOOL__PROTO(predicate_def, definition_t *f, intmach_t bits);
CBOOL__PROTO(define_predicate);
#endif

CBOOL__PROTO(current_predicate);
CBOOL__PROTO(nd_current_predicate);
CBOOL__PROTO(predicate_property);
CBOOL__PROTO(nd_predicate_property);

#if !defined(OPTIM_COMP)
extern SLOCK rtexp_cache_l;
CBOOL__PROTO(rtexp_cached_goal);
CBOOL__PROTO(rtexp_cached_name);
CBOOL__PROTO(rtexp_cache_put);
CBOOL__PROTO(rtexp_cache_empty);
CBOOL__PROTO(mexp_cached);
CBOOL__PROTO(mexp_cache_put);
CBOOL__PROTO(mexp_import_cached);
CBOOL__PROTO(mexp_import_put);
#endif

#endif /* _CIAO_RT_EXP_H */
