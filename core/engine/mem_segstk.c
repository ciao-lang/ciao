/*
 *  mem_segstk.c
 *
 *  Segmented, non-relocating LIFO stack of tagged_t cells (see mem_segstk.h).
 *
 *  See Copyright Notice in ciaoengine.pl
 */

#include <ciao/eng.h>
#include <ciao/eng_alloc.h>
#include <ciao/mem_segstk.h>

#if defined(USE_MEM_SEGSTK)

static segstk_seg_t *segstk_alloc_seg(intmach_t cells, segstk_seg_t *prev) {
  segstk_seg_t *s = (segstk_seg_t *)
    checkalloc(sizeof(segstk_seg_t) + cells * sizeof(tagged_t*));
  s->cells = cells; s->prev = prev; s->next = NULL;
  return s;
}
static void segstk_point_at(segstk_t *st, segstk_seg_t *s) {   /* make s current, empty (free=base) */
  st->current = s;
  st->base = (tagged_t *)(s + 1);
  st->free = st->base;
  st->end = st->base + s->cells;
}
void segstk_init(segstk_t *st) {
  st->head = NULL;
  st->next_cells = SEGSTK_SEG_MIN;
  st->head = segstk_alloc_seg(GEOM_CELLS(0, st->next_cells, SEGSTK_SEG_MAX), NULL); /* 64 KB */
  segstk_point_at(st, st->head);
}
void segstk_advance(segstk_t *st, intmach_t min_cells) {   /* overflow: cross to the next segment */
  segstk_seg_t *nx = st->current->next;
  if (nx == NULL || nx->cells < min_cells) {   /* none kept, or too small -> splice a new one */
    intmach_t cells = GEOM_CELLS(min_cells, st->next_cells, SEGSTK_SEG_MAX);
    segstk_seg_t *s = segstk_alloc_seg(cells, st->current);
    s->next = nx;
    if (nx != NULL) nx->prev = s;
    st->current->next = s;
    nx = s;
  }
  segstk_point_at(st, nx);                     /* new segment starts empty */
}
void segstk_seek(segstk_t *st, tagged_t *ptr) {   /* pop back to ptr's segment (older) */
  segstk_seg_t *s = st->current;
  while (s != NULL &&
         !(ptr >= (tagged_t *)(s + 1) && ptr <= (tagged_t *)(s + 1) + s->cells))
    s = s->prev;
  if (s == NULL) s = st->head;                 /* out-of-range watermark: be safe */
  st->current = s;
  st->base = (tagged_t *)(s + 1);
  st->end = st->base + s->cells;
  st->free = ptr;                              /* keep the exact watermark */
}

#endif /* USE_MEM_SEGSTK */
