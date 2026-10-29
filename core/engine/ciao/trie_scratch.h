/*
 *  trie_scratch.h
 *
 *  Per-worker term-traversal scratch for the trie code.
 *
 *  See Copyright Notice in ciaoengine.pl
 */

#ifndef _CIAO_TRIE_SCRATCH_H
#define _CIAO_TRIE_SCRATCH_H

#include <ciao/mem_gapbuf.h>

/* The numbervars-style scratch of find_trie, put_trie and get_trie, one per
   worker (w->misc->trie_scratch, allocated by whoever touches it first).
   Native tabling and library(tries) share it: each operation resets the ends
   it uses on entry. */
struct trie_scratch {
  gapbuf_t term;          /* the double-ended term region */
  gapend_t args, vars;    /*   its two ends                */
  gapbuf_t attr;          /* the single-ended attr region  */
  gapend_t attrs;         /*   its one end                 */
  intmach_t max_index, max_index_attr;
};

#endif /* _CIAO_TRIE_SCRATCH_H */
