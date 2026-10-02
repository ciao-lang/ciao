#ifndef _CIAO_CHAT_TABLING_H
#define _CIAO_CHAT_TABLING_H

#if defined(TABLING)

CBOOL__PROTO(array_to_list, intmach_t size, tagged_t *array, tagged_t*list);
CFUN__PROTO(save_term, TrNode, tagged_t term);
CFUN__PROTO(load_term, tagged_t, TrNode copy);


/* --------------------------- */
/*           Defines           */
/* --------------------------- */

extern tagged_t functor_comma;
extern tagged_t functor_copy_term;
extern tagged_t functor_push_ptcp;
extern tagged_t atom_pop_ptcp;
extern tagged_t atom_gen_tree_backtracking;

#define TRUE            1
#define FALSE           0
#define ATTR            1
#define NO_ATTR         0
#define READY           0
#define EVALUATING      1
#define COMPLETE        2
#define MEMSIZE         512*2*2*2*4*4*4


#define MODE_CONSUMER   NULL

/* The stack of running generators (PTCP), one entry per generator nested in
   another's evaluation: as deep as the program nests tabled calls, so it
   grows (ptcp_stk_grow).  Its first size: */
#define PTCP_STKSIZE          2048

/* --------------------------- */
/*           Macros            */
/* --------------------------- */

extern struct gen **ptcp_stk;
extern intmach_t iptcp_stk, ptcp_stk_cap;
void ptcp_stk_grow(void);

#define EMPTY_PTCP (iptcp_stk == 1)
#define PTCP (ptcp_stk[iptcp_stk - 1])
/* the generator popped last: the slot above the top, which a push keeps in
   the array */
#define LAST_PTCP (ptcp_stk[iptcp_stk])
#define PUSH_PTCP(GEN) do { \
    if (iptcp_stk + 1 >= ptcp_stk_cap) ptcp_stk_grow(); \
    ptcp_stk[iptcp_stk++] = (GEN); \
  } while (0)
#define POP_PTCP (iptcp_stk--)
#define PREV_CP(NODE) ChoiceCont((NODE))

#define SETMIN(x, y) if (y < x) x = y;

#define TABLED_CALL(ARG, CALL, NODE, SF)                                \
  {                                                                     \
    if (trie_node_top == NULL) trie_node_top = open_trie();             \
    NODE = put_trie_entry((ARG), trie_node_top, (CALL), (SF));          \
  }

#define INIT_CALLID(ARG, CALLID, SF, ON_EXEC, SF_PRIV)                  \
  {                                                                     \
    TAB_POOL_ALLOC(*(CALLID), struct gen*, gen_freelist, post, sizeof(struct gen)); \
    (*(CALLID))->ptcp = PTCP;                                           \
    (*(CALLID))->on_exec = (ON_EXEC);                                   \
    (*(CALLID))->sf = (SF);                                             \
    (*(CALLID))->sf_priv = (SF_PRIV);                                   \
    (*(CALLID))->trie_ans = open_trie();                                \
    (*(CALLID))->first_ans = NULL;                                      \
    (*(CALLID))->last_ans = NULL;                                       \
    (*(CALLID))->first_cons = NULL;                                     \
    (*(CALLID))->last_cons = NULL;                                      \
    GetFrameTop(Arg->local_top,Arg->choice,G->frame);                   \
    (*(CALLID))->local_top = Arg->local_top;                            \
    (*(CALLID))->heap_top = Arg->heap_top;                              \
    (*(CALLID))->stack_freg = StackFReg;                                \
    (*(CALLID))->heap_freg = HeapFReg;                                  \
    (*(CALLID))->tabl_stk_top = TABLING_STK_TOP;                        \
    (*(CALLID))->last_node_tr = LastNodeTR;                             \
    (*(CALLID))->choice = Arg->choice;                                      \
    (*(CALLID))->cons = NULL;                                           \
    (*(CALLID))->answer_cp = NULL;                                      \
    (*(CALLID))->answer_tr = NULL;                                      \
    /* the GC/reloc hooks walk these WAM-referencing fields, so pre-init them: realcall, swap_sf, \
       cons_node_tr, answer_node_tr are set lazily and would otherwise be enumerated as garbage. */ \
    (*(CALLID))->realcall = atom_nil;                                   \
    (*(CALLID))->swap_sf = NULL;                                        \
    (*(CALLID))->cons_node_tr = NULL;                                   \
    (*(CALLID))->answer_node_tr = NULL;                                 \
                                                                        \
    if (last_gen_list == NULL) (*(CALLID))->id = 0;                     \
    else (*(CALLID))->id = ((struct gen *)last_gen_list)->id + 1;       \
                                                                        \
    (*(CALLID))->leader = *(CALLID);                                    \
    (*(CALLID))->is_zombie = 0;                                         \
    (*(CALLID))->call_functor = atom_nil; /* set by tabled_call once the leaf is known */ \
    (*(CALLID))->leaf = NULL;                                           \
    /* link into the persistent all-tables registry (survives completion) */ \
    (*(CALLID))->all_prev = NULL;                                       \
    (*(CALLID))->all_next = all_tables;                                 \
    if (all_tables != NULL) all_tables->all_prev = (*(CALLID));         \
    all_tables = (*(CALLID));                                           \
    (*(CALLID))->prev = last_gen_list;                                  \
    (*(CALLID))->post = NULL;                                           \
    if (last_gen_list != NULL) last_gen_list->post = (*(CALLID));       \
    last_gen_list = (*(CALLID));                                        \
    (*(CALLID))->state = READY;                                         \
  }

extern try_node_t *address_tabling_lastcall_alt;
void ensure_tabling_code_init(void);

#define EXECUTE_LASTCALL(ARG, CALL, CALLID) do { \
  ensure_tabling_code_init(); \
  (CALLID)->state = EVALUATING; \
  PRINT_REG("\n\n\t EXECUTE_LASTCALL (fastcall)\n"); \
  X(0) = (CALL); \
  push_choicept((ARG), address_tabling_lastcall_alt); \
  return FALSE; \
} while(0)

#define CONSUME_ANSWER(ARG, CALLID, SF, TYPE)                           \
  {                                                                     \
    struct gen *leader = get_leader(CALLID);                            \
    set_leader((CALLID),leader);                                        \
    if (!is_executing(leader))                                          \
      {                                                                 \
        if ((CALLID)->first_ans != NULL)                                \
          {                                                             \
            /* there is always an active answer at the end */           \
            /* - I should release memory here. */                       \
            /* Next line should be manage with constraints */           \
            /* while (!(CALLID)->first_answer->answer->active)*/        \
            /* (CALLID)->first_answer = (CALLID)->first_answer->sig; */ \
            if (TYPE)                                                   \
              {                                                         \
                push_choicept((ARG),address_nd_consume_answer_attr_c);  \
                (ARG)->choice->x[3] = X(2);                            \
                (ARG)->choice->x[4] = X(3);                            \
              }                                                         \
            else                                                        \
              push_choicept((ARG),address_nd_consume_answer_c);         \
            (ARG)->choice->x[0] = PointerToTerm(SF);                   \
            (ARG)->choice->x[1] = PointerToTermOrZero((CALLID)->first_ans); \
            (ARG)->choice->x[2] = PointerToTerm(CALLID);               \
            /*(ARG)->choice->x[2] = (tagged_t)clone_space(space);*/    \
            /*struct subs_factor *answer = get_trie_answer((ARG),*/     \
            /*(CALLID)->first_answer->answer,(SF)->attr_vars); */       \
            get_trie_answer((ARG),(CALLID)->first_ans, (SF));          \
                                                                        \
            if (TYPE)                                                   \
              {                                                         \
                struct attrs *attrs;                                    \
                GET_ATTRS_ANSW(X(2),(CALLID)->first_ans->attr,attrs,X(3)); \
              }                                                         \
            return TRUE;                                                \
          }                                                             \
        checkdealloc_sf((SF));                                          \
        return FALSE;                                                   \
      }                                                                 \
  }

/* vars and attrs are one block allocated in put_trie_entry, vars first. */
#define checkdealloc_sf(SF) do { \
  if ((SF)->vars != NULL) { \
    checkdealloc_ARRAY(tagged_t, (SF)->size + (SF)->attr_size, (SF)->vars); \
  } \
  checkdealloc_TYPE(struct sf, (SF)); \
} while(0)

#define INSERT_CONSUMER(GEN,CONS)                                       \
  {                                                                     \
    if ((GEN)->last_cons == NULL)                                       \
      {                                                                 \
        (GEN)->first_cons = (CONS);                                     \
        (GEN)->last_cons = (CONS);                                      \
      }                                                                 \
    else                                                                \
      {                                                                 \
        (GEN)->last_cons->next = (CONS);                                \
        (GEN)->last_cons = (CONS);                                      \
      }                                                                 \
  }


#define MAKE_CONSUMER(ARG, CONS, CALLID, SF, MODE)                      \
  {                                                                     \
    (CONS) = get_cons((ARG), (SF), (CALLID), (MODE));                   \
    INSERT_CONSUMER((PTCP),(CONS));                                     \
  }

#define SHOW_TRAIL(NodeTR)                                              \
  {                                                                     \
    printf("\nShowing trail\n");                                        \
    for ( ;                                                             \
          (NodeTR) != NULL;                                             \
          (NodeTR) = (NodeTR)->next)                                    \
      {                                                                 \
        for ((iTrail) = 0;                                              \
             (iTrail) < (NodeTR)->size;                                 \
             (iTrail) = (iTrail) + 2)                                   \
          {                                                             \
            printf("\nVar %lx Value %lx\n",                             \
                   (NodeTR)->trail_sg[(iTrail)],                        \
                   (NodeTR)->trail_sg[(iTrail+1)]);                     \
          }                                                             \
      }                                                                 \
  }

#define SHOW_VALUE(NodeTR)                                              \
  {                                                                     \
    printf("\nShowing value\n");                                        \
    for ( ;                                                             \
          (NodeTR) != NULL;                                             \
          (NodeTR) = (NodeTR)->next)                                    \
      {                                                                 \
        for ((iTrail) = 0;                                              \
             (iTrail) < (NodeTR)->size;                                 \
             (iTrail) = (iTrail) + 2)                                   \
          {                                                             \
            printf("\nState %lx\n",                                     \
                   *TaggedToPointer((NodeTR)->trail_sg[(iTrail)]));        \
          }                                                             \
      }                                                                 \
  }

#define SHOW_CHAIN(NodeTR)                                              \
  {                                                                     \
    printf("\nShowing chain: ");                                        \
    for ( ;                                                             \
          (NodeTR) != NULL;                                             \
          (NodeTR) = (NodeTR)->next)                                    \
      {                                                                 \
        printf("%p ",(NodeTR));                                         \
      }                                                                 \
  }

#define REVERSE_NODE_TR(NodeTR,Ini,Aux,Prev)                            \
  {                                                                     \
    (Prev) = NULL;                                                      \
    for ((NodeTR) = (Ini);                                              \
         (NodeTR) != NULL;                                              \
         (NodeTR) = (Aux))                                              \
      {                                                                 \
        (Aux) = (NodeTR)->next;                                         \
        (NodeTR)->next = (Prev);                                        \
        (Prev) = (NodeTR);                                              \
      }                                                                 \
    (NodeTR) = (Prev);                                                  \
  }                                                                     \

#define DO_COMMIT_CALL(ARG, TERM) do { \
  ciao_frame_re_begin((ARG)->misc->goal_desc_ptr); \
  ciao_commit_call_term(ciao_refer(TERM)); \
  ciao_frame_re_end(); \
} while(0);

/* As DO_COMMIT_CALL but captures the success/failure of the committed call
   into RES (exec_* read it to decide whether to commit the output arg). */
#define DO_COMMIT_CALL_R(ARG, TERM, RES) do { \
  ciao_frame_re_begin((ARG)->misc->goal_desc_ptr); \
  (RES) = ciao_commit_call_term(ciao_refer(TERM)); \
  ciao_frame_re_end(); \
} while(0)

#if defined(TABLING_PTCP_FASTPATH)
/* Fast path for running '$push_ptcp'(GEN) and '$pop_ptcp' trail goals
   without re-entering wam() (which is very slow) */
#define RUN_TRAIL_GOAL(ARG, TERM) do { \
  tagged_t g__ = (TERM); \
  if (g__ == atom_pop_ptcp) { \
    POP_PTCP; \
  } else if (TaggedIsSTR(g__) && TaggedToHeadfunctor(g__) == functor_push_ptcp) { \
    tagged_t a__ = ArgOfTerm(1, g__); \
    DEREF(a__, a__); \
    PUSH_PTCP(TermToPointerOrNull(struct gen, a__)); \
  } else { \
    DO_COMMIT_CALL((ARG), g__); \
  } \
} while(0)
#else
#define RUN_TRAIL_GOAL(ARG, TERM) DO_COMMIT_CALL((ARG), (TERM))
#endif


#define FORWARD_TRAIL(ARG,C,NodeTR,iTrail,Aux,Prev)                     \
  {                                                                     \
    REVERSE_NODE_TR((NodeTR),(C)->node_tr,(Aux),(Prev));                \
    (Aux) = (NodeTR);                                                   \
    /* NodeTr is initialized by REVERSE_NODE_TR */                      \
    for ( ;                                                             \
          (NodeTR) != NULL;                                             \
          (NodeTR) = (NodeTR)->next)                                    \
      {                                                                 \
        for ((iTrail) = (NodeTR)->size - 2;                             \
             (iTrail) >= 0 ;                                            \
             (iTrail) = (iTrail) - 2)                                   \
          {                                                             \
            if (IsVar((NodeTR)->trail_sg[(iTrail)]))                    \
              {                                                         \
                *TaggedToPointer((NodeTR)->trail_sg[(iTrail)]) =           \
                  (NodeTR)->trail_sg[(iTrail) + 1];                     \
              }                                                         \
            else                                                        \
              {                                                         \
                /*Execute forward trail*/                               \
                PRINT_REG("\n\t FORWARD_TRAIL - A -\n");                \
                tagged_t term = ArgOfTerm(1, (NodeTR)->trail_sg[(iTrail)]); \
                RUN_TRAIL_GOAL((ARG), term);                            \
                PRINT_REG("\n\t FORWARD_TRAIL - C -\n");                \
              }                                                         \
          }                                                             \
      }                                                                 \
    REVERSE_NODE_TR((NodeTR),(Aux),(Aux),(Prev));                       \
  }

#define UNTRAILING(ARG,NodeTR,Ini)                                      \
  {                                                                     \
    for ((NodeTR)=(Ini); (NodeTR) != NULL; (NodeTR)=(NodeTR)->next)     \
      {                                                                 \
        for ((iTrail) = 0;                                              \
             (iTrail) < (NodeTR)->size;                                 \
             (iTrail) = (iTrail) + 2)                                   \
          {                                                             \
            if (IsVar((NodeTR)->trail_sg[(iTrail)]))                    \
              {                                                         \
                *TaggedToPointer((NodeTR)->trail_sg[(iTrail)]) =           \
                  (NodeTR)->trail_sg[(iTrail)];                         \
              }                                                         \
            else                                                        \
              {                                                         \
                /*Execute forward trail*/                               \
                PRINT_REG("\n\t UNTRAILING - A -\n");                   \
                tagged_t term = ArgOfTerm(2, (NodeTR)->trail_sg[(iTrail)]); \
                RUN_TRAIL_GOAL((ARG), term);                            \
                PRINT_REG("\n\t UNTRAILING - C -\n");                   \
              }                                                         \
          }                                                             \
      }                                                                 \
  }

#define CHECK_NEXT_ANSWER                                               \
  {                                                                     \
    l_ans = icons_l->cons->last_ans;                                    \
                                                                        \
    if (l_ans != icons_l->cons->gen->last_ans)                          \
      {                                                                 \
        l_ans = l_ans->next;                                            \
        /* there is always an active answer at the end.*/               \
        /* while (!l_ans->answer->active) l_ans = l_ans->sig;*/         \
        goto consume_answer;                                            \
      }                                                                 \
  }

#define CHECK_FIRST_ANSWER                                              \
  {                                                                     \
    l_ans = icons_l->cons->last_ans;                                    \
                                                                        \
    if (l_ans != icons_l->cons->gen->last_ans)                          \
      {                                                                 \
        if (l_ans == NULL) l_ans = icons_l->cons->gen->first_ans;       \
        else l_ans = l_ans->next;                                       \
        goto consume_answer;                                            \
      }                                                                 \
  }

//Before calling CHECK_CONSUMERS, prev_GEN has to be updated!
#if defined(SWAPPING)
#define CHECK_CONSUMERS(INIT,END)                                       \
  {                                                                     \
    for (icons_l = (INIT); ; )                                          \
      {                                                                 \
        if ((icons_l == (END)) || (icons_l == NULL))                    \
          {                                                             \
            if ((END) != NULL) break;                                   \
            else                                                        \
              {                                                         \
                if (prev_gen == NULL) break;                            \
                icons_l = prev_gen->next;                               \
                prev_gen = prev_gen->cons->ptcp->cons;                  \
                continue;                                               \
              }                                                         \
          }                                                             \
        if (icons_l->type == GENERATOR)                                 \
          {                                                             \
            prev_gen = icons_l;                                         \
            icons_l = prev_gen->cons->gen->first_cons;                  \
            continue;                                                   \
          }                                                             \
        CHECK_FIRST_ANSWER;                                             \
        icons_l = icons_l->next;                                        \
      }                                                                 \
  }
#else
#define CHECK_CONSUMERS(INIT,END)                                       \
  {                                                                     \
    for (icons_l = (INIT); ; )                                          \
      {                                                                 \
        if ((icons_l == (END)) || (icons_l == NULL))                    \
          {                                                             \
            if ((END) != NULL) break;                                   \
            else                                                        \
              {                                                         \
                if (prev_gen == NULL) break;                            \
                icons_l = prev_gen->next;                               \
                prev_gen = prev_gen->cons->ptcp->cons;                  \
                continue;                                               \
              }                                                         \
          }                                                             \
        CHECK_FIRST_ANSWER;                                             \
        if (icons_l->type == GENERATOR)                                 \
          {                                                             \
            prev_gen = icons_l;                                         \
            icons_l = prev_gen->cons->gen->first_cons;                  \
            continue;                                                   \
          }                                                             \
        icons_l = icons_l->next;                                        \
      }                                                                 \
  }
#endif

/* Reads the residual attr scratch left by the preceding get_trie_answer, now per-worker:
   ts__ (distinct from the tries.c-local `ts`) reaches it via trie_ts(Arg). */
#define GET_ATTRS_ANSW(SPACE,ANSW_SPACE,ATTRS,ATTR_VARS)                \
  {                                                                     \
    struct trie_scratch *ts__ = trie_ts(Arg);                          \
    cunify(Arg,(SPACE),PointerToTermOrZero((ANSW_SPACE)));                  \
    (ATTRS) = (struct attrs*) checkalloc (sizeof(struct attrs));        \
    (ATTRS)->size = (ts__->attrs.cur - ts__->attrs.base);      \
    if ((ATTRS)->size > 0)  {                                           \
      (ATTRS)->attrs = (tagged_t*) checkalloc                           \
        ((ATTRS)->size * sizeof(tagged_t));                             \
      intmach_t i;                                                              \
      for (i = 0; i < (ATTRS)->size; i++)                               \
        {                                                               \
          (ATTRS)->attrs[i] = ts__->attrs.base[i];               \
        }                                                               \
    }                                                                   \
    cunify(Arg,(ATTR_VARS),PointerToTermOrZero((ATTRS)));                           \
  }

#define GET_ATTRS_ANSW_ANS(SPACE,ANSW_SPACE,ATTRS,ATTR_VARS)            \
  {                                                                     \
    PRINT_DEREF(Arg, " SPACE ", SPACE);                                 \
    printf(" Unify with ANSW_SPACE = %d\n", (intmach_t)ANSW_SPACE);             \
    if (TagOf(*(TaggedToPointer(SPACE))) != NUM && *(TaggedToPointer(SPACE)) != SPACE) \
      { printf("ERROR\n");                                              \
        *(TaggedToPointer(SPACE)) = (SPACE);       }                       \
    PRINT_DEREF(Arg, " SPACE ", SPACE);                                 \
    cunify(Arg,(SPACE),PointerToTermOrZero((ANSW_SPACE)));                  \
    PRINT_DEREF(Arg, " SPACE ", SPACE);                                 \
    struct trie_scratch *ts__ = trie_ts(Arg);                          \
    (ATTRS) = (struct attrs*) checkalloc (sizeof(struct attrs));        \
    (ATTRS)->size = (ts__->attrs.cur - ts__->attrs.base);      \
    if ((ATTRS)->size > 0)  {                                           \
      (ATTRS)->attrs = (tagged_t*) checkalloc                           \
        ((ATTRS)->size * sizeof(tagged_t));                             \
      intmach_t i;                                                              \
      for (i = 0; i < (ATTRS)->size; i++)                               \
        {                                                               \
          (ATTRS)->attrs[i] = ts__->attrs.base[i];               \
        }                                                               \
    }                                                                   \
    PRINT_DEREF(Arg, " ATTR_VARS ", ATTR_VARS);                         \
    printf(" Unify with ATTRS = %d\n", (intmach_t)ATTRS);                       \
    cunify(Arg,(ATTR_VARS),PointerToTermOrZero((ATTRS)));                           \
    PRINT_DEREF(Arg, " ATTR_VARS ", ATTR_VARS);                         \
  }

#define MAKE_UNDO_PUSH_PTCP(ARG,GEN)                                    \
  {                                                                     \
    tagged_t *h;                                                        \
    args[0] = PointerToTermOrZero(GEN);                                 \
    h = Arg->heap_top;                                                  \
    HeapPush(h, functor_push_ptcp);                                     \
    HeapPush(h, args[0]);                                               \
    Arg->heap_top = h;                                                  \
    tmp_term = Tagp(STR, h-2);                                          \
    args[1] = atom_pop_ptcp;                                            \
    args[0] = tmp_term;                                                 \
    h = Arg->heap_top;                                                  \
    HeapPush(h, functor_forward_trail);                                 \
    HeapPush(h, args[0]);                                               \
    HeapPush(h, args[1]);                                               \
    Arg->heap_top = h;                                                  \
    tmp_term = Tagp(STR, h-3);                                          \
    TrailPush((ARG)->trail_top,tmp_term);                               \
  }

#define MAKE_UNDO_POP_PTCP(ARG,GEN)                                     \
  {                                                                     \
    tagged_t *h;                                                        \
    args[0] = PointerToTermOrZero(GEN);                                 \
    h = Arg->heap_top;                                                  \
    HeapPush(h, functor_push_ptcp);                                     \
    HeapPush(h, args[0]);                                               \
    Arg->heap_top = h;                                                  \
    args[1] = Tagp(STR, h-2);                                           \
    args[0] = atom_pop_ptcp;                                            \
    h = Arg->heap_top;                                                  \
    HeapPush(h, functor_forward_trail);                                 \
    HeapPush(h, args[0]);                                               \
    HeapPush(h, args[1]);                                               \
    Arg->heap_top = h;                                                  \
    tmp_term = Tagp(STR, h-3);                                          \
    TrailPush((ARG)->trail_top,tmp_term);                               \
  }

#define MAKE_UNDO_GEN_TREE_BACKTRACKING(ARG)                            \
  {                                                                     \
    TrailPush((ARG)->trail_top,atom_gen_tree_backtracking);             \
  }

/* TODO: weak/slow mechanism that introduces roots unseen by GC (JF) */
#define REG_TO_SAVE 8

#if defined(TRACE_REG)
#define SAVE_REG                                \
  tagged_t save_args[REG_TO_SAVE];              \
  printf("Before \n");                          \
  for (intmach_t i = 0; i < REG_TO_SAVE; i++)           \
    {                                           \
      save_args[i] =  X(i);                     \
      printf("X(%d) ",i);                       \
      PRINT_DEREF(Arg, " ", X(i));              \
    }

#define RESTORE_REG                             \
  printf("After \n");                           \
  for (intmach_t i = 0; i < REG_TO_SAVE; i++)           \
    {                                           \
      printf("X(%d) ",i);                       \
      PRINT_DEREF(Arg, " ", X(i));              \
      X(i) = save_args[i];                      \
      printf("X(%d) ",i);                       \
      PRINT_DEREF(Arg, " ", X(i));              \
    }
  
#define PRINT_REG(TEXT)                         \
  printf(TEXT);                                 \
  for (intmach_t i = 0; i < REG_TO_SAVE; i++)           \
    {                                           \
      printf("X(%d) ",i);                       \
      PRINT_DEREF(Arg, " ", X(i));              \
    }

#define PRINT_TERM(ARG, TEXT, TERM)                   \
  {                                                   \
    printf(TEXT);                                     \
    display_term(ARG,TERM,Output_Stream_Ptr, TRUE);   \
    printf("\n");                                     \
  }                                                   

#define PRINT_DEREF(ARG, TEXT, TERM)                    \
  {                                                     \
    printf(TEXT);                                       \
    printf(" (%p)", &(TERM));                           \
    tagged_t m_i, m_j;                                  \
    m_i = TERM;                                         \
    if (IsVar(m_i))                                     \
      {                                                 \
        do                                                      \
          {                                                     \
            printf("\t");                                       \
            display_term(ARG,m_i,Output_Stream_Ptr, TRUE);      \
            printf(" (%p)", TaggedToPointer(m_i));                 \
            if (m_i == (m_j = *TaggedToPointer(m_i)))              \
              {                                                 \
                printf(" <var> ");                              \
                break;                                          \
              }                                                 \
          }                                                     \
        while (IsVar(m_i = m_j));                               \
            printf("\t");                                       \
        display_term(ARG,m_i,Output_Stream_Ptr, TRUE);          \
      }                                                         \
    else                                                        \
      display_term(ARG,m_i,Output_Stream_Ptr, TRUE);            \
    printf(" (end DEREF)\n");                                   \
  }                                                   
#else
#define SAVE_REG                                \
  tagged_t save_args[REG_TO_SAVE];              \
  for (intmach_t i = 0; i < REG_TO_SAVE; i++)           \
    {                                           \
      save_args[i] =  X(i);                     \
    }

#define RESTORE_REG                             \
  for (intmach_t i = 0; i < REG_TO_SAVE; i++)           \
    {                                           \
      X(i) = save_args[i];                      \
    }
  
#define PRINT_REG(TEXT) {}
#define PRINT_TERM(ARG, TEXT, TERM)                   \
  {                                                   \
    printf(TEXT);                                     \
    display_term(ARG,TERM,Output_Stream_Ptr, TRUE);   \
    printf("\n");                                     \
  }
#define PRINT_DEREF(ARG, TEXT, TERM) {}
#endif


#endif

#endif /* _CIAO_CHAT_TABLING_H */
