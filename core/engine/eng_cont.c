/*
 *  eng_cont.c
 *
 *  Engine support for delimited continuations: freezing a stack/heap segment so it
 *  survives backtracking (the mechanism behind native tabling's consumer suspension).
 *
 *  See Copyright Notice in ciaoengine.pl
 */

#include <ciao/eng.h>
#include <ciao/eng_cont.h>

#if defined(TABLING)

/* Freeze the stack/heap segment between the current top and boundary_cp so it survives
   backtracking: advance the freeze registers (Heap/StackFReg) to the current tops, then
   mark boundary_cp and every younger choicepoint frozen -- heap_top := the &HeapFReg
   sentinel, local_top := frozen_local_top. next_cp overrides the per-CP walk step (given
   a just-frozen choicepoint, it returns the next one to freeze; NULL = ChoiceCont). */
CVOID__PROTO(freeze_segment, choice_t *boundary_cp, frame_t *frozen_local_top,
             freeze_cp_next_fn next_cp) {
  HeapFReg = Arg->heap_top;
  if (StackYounger(NodeLocalTop(Arg->choice),
                   StackCharOffset(Arg->frame,FrameSize(Arg->next_insn)))) {
    if (!StackYounger(StackFReg,NodeLocalTop(Arg->choice))) {
      StackFReg = NodeLocalTop(Arg->choice);
    }
  } else {
    if (!StackYounger(StackFReg,
                      StackCharOffset(Arg->frame,FrameSize(Arg->next_insn)))) {
      StackFReg = StackCharOffset(Arg->frame,FrameSize(Arg->next_insn));
    }
  }

  if (boundary_cp->heap_top != (tagged_t*)&(HeapFReg)) {
    boundary_cp->heap_top = (tagged_t*)&(HeapFReg);
    boundary_cp->local_top = frozen_local_top;
  }
  if (boundary_cp->local_top == NULL) {
    boundary_cp->local_top = frozen_local_top;
  }

  choice_t *ind = Arg->choice;
  while (ind->heap_top != (tagged_t *)&(HeapFReg)) {
    /* (disabled) per-CP trail-nullify pass, kept for provenance: its NullifyTrailEntry
       actions were already commented out in the original freeze_stacks, so it is a
       no-op. To revive, hoist `tagged_t *itrail = Arg->trail_top;` before the loop and
       run this here, BEFORE the freeze below (it reads ind->local_top pre-freeze):
         for (; !TrailYounger(ind->trail_top, itrail); itrail--) {
           if (TaggedIsHVA(*TaggedToPointer(itrail))) {
             if (!HeapYounger(ind->heap_top, *TaggedToPointer(itrail)))
               NullifyTrailEntry(itrail);
           } else if (TaggedIsSVA(*TaggedToPointer(itrail))) {
             if (!StackYounger(Tagp(SVA, ind->local_top), *TaggedToPointer(itrail)))
               NullifyTrailEntry(itrail);
           }
         } */
    ind->heap_top = (tagged_t *)&(HeapFReg);
    ind->local_top = frozen_local_top;
    ind = next_cp ? next_cp(ind, frozen_local_top) : ChoiceCont(ind);
  }

  if (ind->local_top == NULL) {
    ind->local_top = frozen_local_top;
  }

  /* w->local_uncond and w->global_uncond need update since the FReg globals
     changed (despite w->choice not changing) */
  UpdateUncond();
}

#endif
