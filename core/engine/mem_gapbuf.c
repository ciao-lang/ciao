/*
 *  mem_gapbuf.c
 *
 *  Grow a gap buffer of tagged_t cells (see mem_gapbuf.h).
 *
 *  See Copyright Notice in ciaoengine.pl
 */

#include <string.h>   /* memmove */
#include <ciao/eng.h>
#include <ciao/eng_alloc.h>
#include <ciao/mem_gapbuf.h>

#if defined(USE_MEM_GAPBUF)

void gapbuf_grow(gapbuf_t *gb, intmach_t new_sz, gapend_t *lo, gapend_t *hi) {
  intmach_t old_sz = gb->size;
  /* offsets must be read BEFORE the realloc (it may free/move gb->buf) */
  intmach_t lo_off  = (lo != NULL) ? (lo->cur - gb->buf) : 0;
  intmach_t hi_offe = (hi != NULL) ? ((gb->buf + old_sz - 1) - hi->cur) : 0;
  tagged_t *nbuf = (tagged_t *) checkrealloc((char *) gb->buf,
                     old_sz * sizeof(tagged_t), new_sz * sizeof(tagged_t));
  gb->buf = nbuf; gb->size = new_sz;
  if (lo != NULL) {                      /* prefix: checkrealloc kept it -- just rebase */
    lo->base = nbuf; lo->cur = nbuf + lo_off;
  }
  if (hi != NULL) {                      /* suffix: shift the top block to the new end */
    tagged_t *old_top = nbuf + old_sz - 1 - hi_offe;   /* where checkrealloc left it */
    tagged_t *new_top = nbuf + new_sz - 1 - hi_offe;
    memmove(new_top + 1, old_top + 1, hi_offe * sizeof(tagged_t));
    hi->base = nbuf + new_sz - 1; hi->cur = new_top;
  }
}

#endif /* USE_MEM_GAPBUF */
