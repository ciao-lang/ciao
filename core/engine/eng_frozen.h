/*
 *  eng_frozen.h
 *
 *  Frozen segments: stack and heap segments that backtracking must not
 *  reclaim, so that a suspended computation's frames survive in place
 *  (unrelated to freeze/2).  The freeze registers, FrozenChpt and FROZEN_MARK
 *  are in eng.h, since the emulator and the collector read them.
 *
 *  Copyright (C) 1996-2002 UPM-CLIP
 *  Copyright (C) 2020 The Ciao Development Team
 */

#ifndef _CIAO_ENG_FROZEN_H
#define _CIAO_ENG_FROZEN_H

#include <ciao/eng.h>

#if defined(FROZEN_SEGMENTS)

#include <ciao/mem_segstk.h>

/* Freeze the stack and heap segment between the current tops and
   boundary_cp: advance the freeze registers and stamp boundary_cp and every
   choicepoint above it frozen (heap_top := FROZEN_MARK), with frozen_local_top
   in their local_top: backtracking reads that slot as a node_tr chain head
   to extend (FirstNodeTR, MAKE_TRAIL_CACTUS_STACK), so pass one, or NULL. */
CVOID__PROTO(freeze_segment, choice_t *boundary_cp, frame_t *frozen_local_top);

extern tagged_t functor_forward_trail;
extern segstk_t tabling_stack;

#define TABLING_STK_TOP SEGSTK_TOP(&tabling_stack)

/* Idempotent: whoever needs the stack first initialises it, and nobody
   re-initialises it under the other.  Only one client may own it in a process
   (native tabling or the continuation engine): tabling pops it back to saved
   watermarks (DEALLOC_TABLING_STK) and would free the other's nodes.  The
   continuation engine freezes only if it did this initialisation itself. */
#define INIT_TABLING_STACK \
  do { if (tabling_stack.head == NULL) segstk_init(&tabling_stack); } while (0)
#define ALLOC_TABLING_STK(PTR,PTR_TYPE,SIZE)  SEGSTK_PUSH(&tabling_stack,PTR,PTR_TYPE,SIZE)
#define DEALLOC_TABLING_STK(PTR)  SEGSTK_POP(&tabling_stack,PTR)

#define INIT_NODE_TR(NodeTR)                                            \
  {                                                                     \
    ALLOC_TABLING_STK((NodeTR),node_tr_t*,sizeof(node_tr_t));           \
    NODE_TR_SIZE(NodeTR) = 0;                                           \
    NODE_TR_TRAIL_SG(NodeTR) = NULL;                                    \
    NODE_TR_NEXT(NodeTR) = NULL;                                        \
    NODE_TR_CHAIN(NodeTR) = NULL;                                       \
  }

#define INIT_REG_NODE_TR(NodeTR)                                        \
  {                                                                     \
    ALLOC_TABLING_STK((NodeTR), tagged_t, sizeof(node_tr_t));           \
    NODE_TR_NEXT(NodeTR) = NULL;                                        \
    NODE_TR_CHAIN(NodeTR) = NULL;                                       \
    NODE_TR_SIZE(NodeTR) = (w->trail_top - TrailTopUnmark(B->trail_top)) * 2; \
    ALLOC_TABLING_STK                                                   \
      (NODE_TR_TRAIL_SG(NodeTR), tagged_t*,                             \
       NODE_TR_SIZE(NodeTR) * sizeof(tagged_t));                        \
  }

#define MAKE_TRAIL_CACTUS_STACK                                         \
  {                                                                     \
    if (FrozenChpt(B) && (FirstNodeTR(B) != NULL))                      \
      {                                                                 \
        tagged_t t0; \
        tagged_t t1; \
        /* Create current node_trail */                                 \
        INIT_REG_NODE_TR(t0);                                           \
        /*printf("\nMAKING CACTUS STACK %p\n",t0);*/                    \
                                                                        \
        if (NODE_TR_SIZE(t0))                                           \
          {                                                             \
            tagged_t *pt3 = NODE_TR_TRAIL_SG(t0);               \
            for (tagged_t *pt2 = w->trail_top-1,                                  \
                   t2=(tagged_t)TrailTopUnmark(B->trail_top);             \
                 !TrailYounger(t2,pt2); pt2--)                          \
              {                                                         \
                tagged_t t3 = *pt2;                                     \
                if (IsVar(t3))                                          \
                  {                                                     \
                    *pt3 = t3; pt3++;                                   \
                    *pt3 = *TaggedToPointer(t3); pt3++;                    \
                  }                                                     \
                else                                                    \
                  {                                                     \
                    if (*TaggedToPointer(t3) == functor_forward_trail ||   \
                        (TaggedIsSTR(t3) &&                             \
                         TaggedToHeadfunctor(t3) == functor_Dsetarg))   \
                      { /* a setarg's undo is kept: its younger         \
                           "smashed location" entry replays the new     \
                           value like a binding, but resetting that one \
                           leaves the slot UNBOUND, so the undo must    \
                           run after it (see FORWARD_TRAIL, UNTRAILING) */ \
                        *pt3 = t3; pt3++;                               \
                        *pt3 = t3; pt3++;                               \
                      }                                                 \
                    else                                                \
                      NODE_TR_SIZE(t0) = NODE_TR_SIZE(t0) - 2;          \
                  }                                                     \
              }                                                         \
                                                                        \
            /*children trail segments point to the new node_trail*/     \
            for (t1 = (tagged_t)NODE_TR_CHAIN(FirstNodeTR(B));          \
                 t1 != (tagged_t)NULL;                                  \
                 t1 = (tagged_t)NODE_TR_CHAIN(t1))                      \
              {                                                         \
                NODE_TR_NEXT(t1) = (node_tr_t *)t0;                     \
                /*printf("\n%p parent of %p\n",t0,t1);*/                \
              }                                                         \
                                                                        \
            /*Link from first_node_tr*/                                 \
            NODE_TR_CHAIN(FirstNodeTR(B)) = (node_tr_t *)t0;            \
            /*printf("\nChain of %p = %p\n",FirstNodeTR(B),t0);*/       \
                                                                        \
            /*Update last_node_tr*/                                     \
            LastNodeTR = (node_tr_t *)t0;                               \
            /*printf("\nLastNodeTR %p\n",LastNodeTR);*/                 \
          }                                                             \
        /*Mark current choice_pt*/                                      \
        SetFirstNodeTR(B,NULL);                                         \
      }                                                                 \
  }

#endif

/* TRAIL CACTUS STACK IMPLEMENTATION
   =================================

   A - On consumer suspension, all the choices are marked as frozen
       (heap_top := FROZEN_MARK, eng.h) and the Last_Node_tr is saved
       (using local_top).

   B - On backtracking, from initial node_tr (local_top) until
       Last_Node_tr point to the save father.

   C - On consumer resumption, its node_tr is used as Last_Node_tr. */

#endif /* _CIAO_ENG_FROZEN_H */
