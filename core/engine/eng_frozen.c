/*
 *  eng_frozen.c
 *
 *  freeze_segment, the frozen-segments primitive (see eng_frozen.h).
 *
 *  See Copyright Notice in ciaoengine.pl
 */

#include <ciao/eng.h>
#include <ciao/eng_frozen.h>

#if defined(FROZEN_SEGMENTS)

/* Freeze the stack and heap segment between the current tops and boundary_cp
   so that it survives backtracking: advance the freeze registers to the
   current tops, then mark boundary_cp and every younger choicepoint frozen
   (heap_top := FROZEN_MARK, local_top := frozen_local_top). */
CVOID__PROTO(freeze_segment, choice_t *boundary_cp, frame_t *frozen_local_top) {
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

  if (boundary_cp->heap_top != FROZEN_MARK) {
    boundary_cp->heap_top = FROZEN_MARK;
    boundary_cp->local_top = frozen_local_top;
  }
  if (boundary_cp->local_top == NULL) {
    boundary_cp->local_top = frozen_local_top;
  }

  choice_t *ind = Arg->choice;
  while (ind->heap_top != FROZEN_MARK) {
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
    ind->heap_top = FROZEN_MARK;
    ind->local_top = frozen_local_top;
    ind = ChoiceCont(ind);
  }

  if (ind->local_top == NULL) {
    ind->local_top = frozen_local_top;
  }

  /* w->local_uncond and w->global_uncond need update since the FReg globals
     changed (despite w->choice not changing) */
  UpdateUncond();
}

#endif
