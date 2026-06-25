/*
 *  eng_cont.h
 *
 *  Engine support for delimited continuations: freezing a stack/heap segment so it
 *  survives backtracking (the mechanism behind native tabling's consumer suspension).
 *
 *  See Copyright Notice in ciaoengine.pl
 */

#ifndef _CIAO_ENG_CONT_H
#define _CIAO_ENG_CONT_H

#include <ciao/eng.h>

#if defined(TABLING)
/* Per-CP hook for freeze_segment's choicepoint walk: given the choicepoint `ind` that
   was just frozen, return the NEXT choicepoint to consider. The default is
   ChoiceCont(ind). Native tabling's SWAPPING build passes a hook that, across a not-
   yet-swapped generator's back-answer choicepoint, updates the generator's node_tr and
   redirects the walk past the generator's choice (it may also have side effects).
   NULL = plain ChoiceCont walk (default tabling + the linear continuation primitive). */
typedef choice_t *(*freeze_cp_next_fn)(choice_t *ind, frame_t *frozen_local_top);

/* Freeze the stack/heap segment between the current top and boundary_cp: advance the
   freeze registers (Heap/StackFReg), and stamp boundary_cp plus every choicepoint up
   to it as frozen (heap_top == &HeapFReg sentinel), recording frozen_local_top in
   their local_top. The caller decides what frozen_local_top means (native tabling
   passes its node_tr chain head, cast to frame_t*) and may inject a per-CP walk policy
   via next_cp (NULL = ChoiceCont). TABLING-gated because the freeze registers are
   #if defined(TABLING) in eng.h. */
CVOID__PROTO(freeze_segment, choice_t *boundary_cp, frame_t *frozen_local_top,
             freeze_cp_next_fn next_cp);
#endif

#endif /* _CIAO_ENG_CONT_H */
