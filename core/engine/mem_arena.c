/*
 *  mem_arena.c
 *
 *  Growable bump arena of tagged_t cells (see mem_arena.h).
 *
 *  See Copyright Notice in ciaoengine.pl
 */

#include <ciao/eng.h>
#include <ciao/eng_alloc.h>
#include <ciao/mem_arena.h>

#if defined(USE_MEM_ARENA)


void arena_new_block(arena_t *a, intmach_t min_cells) {
  intmach_t cells = GEOM_CELLS(min_cells, a->next_cells, ARENA_BLOCK_MAX);
  arena_block_t *b =
    (arena_block_t *) checkalloc(sizeof(arena_block_t) + cells * sizeof(tagged_t*));
  b->next = a->blocks;
  b->cells = cells;
  a->blocks = b;
  a->base = (tagged_t *)(b + 1);      /* payload starts right after the header */
  a->free = a->base;
  a->end = a->base + cells;
}

void arena_init(arena_t *a) {
  a->blocks = NULL;
  a->next_cells = ARENA_BLOCK_MIN;
  arena_new_block(a, 0);              /* first (geometric) block */
}

void arena_reset(arena_t *a) {   /* keep one block, free the rest */
  arena_block_t *keep = a->blocks;
  if (keep == NULL) return;
  arena_block_t *b = keep->next, *nx;
  while (b != NULL) {
    nx = b->next;
    checkdealloc((char *)b, sizeof(arena_block_t) + b->cells * sizeof(tagged_t*));
    b = nx;
  }
  keep->next = NULL;
  a->base = (tagged_t *)(keep + 1);
  a->free = a->base;
  a->end = a->base + keep->cells;
  a->next_cells = ARENA_BLOCK_MIN;    /* restart the geometric sequence */
}

#endif /* USE_MEM_ARENA */

