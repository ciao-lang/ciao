

#if defined(DEBUG_EXEC)
#define TRACE_EXEC 1
#else
#define TRACE_EXEC 0
#endif

/* Each exec_* builds its call structure on the heap with the engine's
   grab-heap-pointer idiom (cf. make_integer / make_structure, internals.c):
   cache heap_top in a local h, HeapPush the functor and input args, LoadHVA
   each fresh OUTPUT arg in place -- a self-referential HVA living in the
   structure's own slot, captured into a local to read back after the call --
   then write h back to heap_top and tag the term as Tagp(STR, h - ncells)
   (functor + args).  DO_COMMIT_CALL_R runs it via ciao_commit_call_term.
   load_term (which allocates heap) is called before h is cached, so the
   structure stays contiguous. */


CBOOL__PROTO(exec_call_domain_projection, tagged_t list_of_attrs, tagged_t *attributes)
{
  int result;
  tagged_t exec_functor, out;

  tagged_t *h = Arg->heap_top;
  HeapPush(h, functor_call_domain_projection);
  HeapPush(h, list_of_attrs);
  LoadHVA(out, h);
  Arg->heap_top = h;
  exec_functor = Tagp(STR, h-3);

  if (TRACE_EXEC) PRINT_TERM(Arg, "\t\t exec_call_domain_projection = ", exec_functor);

  SAVE_REG; DO_COMMIT_CALL_R(Arg, exec_functor, result); RESTORE_REG;

  if (result) {
    *attributes = out;
    if (TRACE_EXEC) PRINT_TERM(Arg, "\t\t EXIT - exec_call_domain_projection = ", exec_functor);
  } else {
    printf("ERROR in exec_call_domain_projection[ \n");
  }
  return result;
}

CBOOL__PROTO(exec_answer_domain_projection, tagged_t list_of_attrs, tagged_t *attributes)
{
  int result;
  tagged_t exec_functor, out;

  tagged_t *h = Arg->heap_top;
  HeapPush(h, functor_answer_domain_projection);
  HeapPush(h, list_of_attrs);
  LoadHVA(out, h);
  Arg->heap_top = h;
  exec_functor = Tagp(STR, h-3);

  if (TRACE_EXEC) PRINT_TERM(Arg, "\t\t exec_answer_domain_projection = ", exec_functor);

  SAVE_REG; DO_COMMIT_CALL_R(Arg, exec_functor, result); RESTORE_REG;

  if (result) {
    *attributes = out;
    if (TRACE_EXEC) PRINT_TERM(Arg, "\t\t EXIT - exec_answer_domain_projection = ", exec_functor);
  } else {
    printf("ERROR in exec_answer_domain_projection[ \n");
  }
  return out;
}


CBOOL__PROTO(exec_call_store_projection, tagged_t list_of_attrs, tagged_t attributes, TrNode *project)
{
  int result;
  tagged_t exec_functor, out;

  tagged_t *h = Arg->heap_top;
  HeapPush(h, functor_call_store_projection);
  HeapPush(h, list_of_attrs);
  HeapPush(h, attributes);
  LoadHVA(out, h);
  Arg->heap_top = h;
  exec_functor = Tagp(STR, h-4);

  if (TRACE_EXEC) PRINT_TERM(Arg, "\t\t exec_call_store_projection = ", exec_functor);

  SAVE_REG; DO_COMMIT_CALL_R(Arg, exec_functor, result); RESTORE_REG;

  if (result) {
    if (TRACE_EXEC || tabling_trace == atom_on) PRINT_TERM(Arg, "\t\t ", exec_functor);
    *project = save_term(Arg, out);
  } else {
    printf("ERROR in exec_call_store_projection \n");
  }

  return TRUE;
}


CBOOL__PROTO(exec_answer_store_projection, tagged_t list_of_attrs, tagged_t attributes, TrNode* ans_store)
{
  int result;
  tagged_t exec_functor, out;

  tagged_t *h = Arg->heap_top;
  HeapPush(h, functor_answer_store_projection);
  HeapPush(h, list_of_attrs);
  HeapPush(h, attributes);
  LoadHVA(out, h);
  Arg->heap_top = h;
  exec_functor = Tagp(STR, h-4);

  if (TRACE_EXEC) PRINT_TERM(Arg, "\t\t exec_answer_store_projection = ", exec_functor);

  SAVE_REG; DO_COMMIT_CALL_R(Arg, exec_functor, result); RESTORE_REG;

  if (result) {
    if (TRACE_EXEC || tabling_trace == atom_on) PRINT_TERM(Arg, "\t\t ", exec_functor);
    *ans_store = save_term(Arg, out);
  } else {
    printf("ERROR in exec_answer_store_projection\n");
  }

  return TRUE;
}


CBOOL__PROTO(exec_call_entail, tagged_t list_of_attrs, tagged_t attributesA, TrNode attributesB, TrNode storeB)
{
  int result;
  tagged_t exec_functor;

  /* load_term allocates: call it before caching h (as before) */
  tagged_t attrB = load_term(Arg, attributesB);
  tagged_t strB  = load_term(Arg, storeB);

  tagged_t *h = Arg->heap_top;
  HeapPush(h, functor_call_entail);
  HeapPush(h, list_of_attrs);
  HeapPush(h, attributesA);
  HeapPush(h, attrB);
  HeapPush(h, strB);
  Arg->heap_top = h;
  exec_functor = Tagp(STR, h-5);

  if (TRACE_EXEC) PRINT_TERM(Arg, "\t\t exec_call_entail = ", exec_functor);

  SAVE_REG; DO_COMMIT_CALL_R(Arg, exec_functor, result); RESTORE_REG;

  return result;
}


CBOOL__PROTO(exec_answer_check_entail, tagged_t list_of_attrs, tagged_t attributesA, TrNode attributesB, TrNode storeB, tagged_t *newattributes)
{
  int result;
  tagged_t exec_functor, out_result, out_attrs;

  tagged_t attrB = load_term(Arg, attributesB);
  tagged_t strB  = load_term(Arg, storeB);

  tagged_t *h = Arg->heap_top;
  HeapPush(h, functor_answer_check_entail);
  HeapPush(h, list_of_attrs);
  HeapPush(h, attributesA);
  HeapPush(h, attrB);
  HeapPush(h, strB);
  LoadHVA(out_result, h);
  LoadHVA(out_attrs, h);
  Arg->heap_top = h;
  exec_functor = Tagp(STR, h-7);

  if (TRACE_EXEC) PRINT_TERM(Arg, "\t\t exec_answer_check_entail = ", exec_functor) ;

  SAVE_REG; DO_COMMIT_CALL_R(Arg, exec_functor, result); RESTORE_REG;

  if (result != 0) {
    DEREF(out_result, out_result);
    result = IntOfTerm(out_result);
    if (result == 2)
      *newattributes = out_attrs;
  }

  return result;
}



CBOOL__PROTO(exec_apply_answer, tagged_t list_of_attrs, TrNode ans_attrs, TrNode ans_store)
{
  int result;
  tagged_t exec_functor;

  tagged_t ansA = load_term(Arg, ans_attrs);
  tagged_t ansS = load_term(Arg, ans_store);

  tagged_t *h = Arg->heap_top;
  HeapPush(h, functor_apply_answer);
  HeapPush(h, list_of_attrs);
  HeapPush(h, ansA);
  HeapPush(h, ansS);
  Arg->heap_top = h;
  exec_functor = Tagp(STR, h-4);

  if (TRACE_EXEC) PRINT_TERM(Arg, "\t\t exec_apply_answer = ", exec_functor);

  SAVE_REG; DO_COMMIT_CALL_R(Arg, exec_functor, result); RESTORE_REG;

  if (TRACE_EXEC) printf("\t\t result = %d\n", result);

  return result;
}


CBOOL__PROTO(exec_current_store, TrNode *orig)
{
  int result;
  tagged_t exec_functor, out;

  tagged_t *h = Arg->heap_top;
  HeapPush(h, functor_current_store);
  LoadHVA(out, h);
  Arg->heap_top = h;
  exec_functor = Tagp(STR, h-2);

  if (TRACE_EXEC) PRINT_TERM(Arg, "\t\t exec_current_store = ", exec_functor);

  SAVE_REG; DO_COMMIT_CALL_R(Arg, exec_functor, result); RESTORE_REG;

  if (result) {
    *orig = save_term(Arg, out);
  } else {
    printf("ERROR in exec_current_store \n");
  }

  return TRUE;
}



CBOOL__PROTO(exec_reinstall_store, tagged_t list_of_attrs, TrNode attributes, TrNode store)
{
  int result;
  tagged_t exec_functor;

  tagged_t attrs = load_term(Arg, attributes);
  tagged_t str   = load_term(Arg, store);

  tagged_t *h = Arg->heap_top;
  HeapPush(h, functor_reinstall_store);
  HeapPush(h, list_of_attrs);
  HeapPush(h, attrs);
  HeapPush(h, str);
  Arg->heap_top = h;
  exec_functor = Tagp(STR, h-4);

  if (TRACE_EXEC) PRINT_TERM(Arg, "\t\t exec_reinstall_store = ", exec_functor);

  SAVE_REG; DO_COMMIT_CALL_R(Arg, exec_functor, result); RESTORE_REG;

  if (!result) {
    printf("ERROR in exec_reinstall_store \n");
  }

  return TRUE;
}
