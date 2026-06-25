#if defined(TABLING)
#include <ciao/eng_cont.h>   /* freeze_segment (engine): freeze_stacks delegates to it */

#if defined(SWAPPING)
/* SWAPPING per-CP hook for freeze_segment's choicepoint walk: at a not-yet-swapped
   generator's back-answer choicepoint, update the generator's node_tr and redirect the
   walk past its choice. frozen_local_top is the node_tr chain head (a frame_t* at the
   boundary). */
static choice_t *freeze_swap_next(choice_t *ind, frame_t *frozen_local_top) {
  if (ind->next_alt == address_nd_back_answer_c)
    {
      printf("\nQue carajo\n");
      if (((struct gen*)ind->x[0])->answer_cp == PREV_CP(ind))
        {
          ((struct gen*)ind->x[0])->last_node_tr = (node_tr_t *)frozen_local_top;
          return ChoiceCont(((struct gen*)ind->x[0])->choice);
        }
    }
  return ChoiceCont(ind);
}
#endif

CVOID__PROTO(freeze_stacks, node_tr_t *orig_node_tr, node_tr_t *last_node_tr) {
  /* Freeze the consumer's segment down to the generator choicepoint via the engine's
     freeze_segment, then thread the node_tr chain. Under SWAPPING the per-CP walk takes
     freeze_swap_next (the back-answer redirect); otherwise a plain ChoiceCont walk. */
#if defined(SWAPPING)
  freeze_segment(Arg, PTCP->choice, (frame_t *)orig_node_tr, freeze_swap_next);
#else
  freeze_segment(Arg, PTCP->choice, (frame_t *)orig_node_tr, NULL);
#endif

  //Updating node_tr list
  LastNodeTR->chain = last_node_tr;
  LastNodeTR = last_node_tr;
}

#endif
