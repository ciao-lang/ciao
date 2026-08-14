/*
 *  mem_gapbuf.h
 *
 *  Gap buffer of tagged_t cells, grown by a special realloc.
 *
 *  See Copyright Notice in ciaoengine.pl
 */

#ifndef _CIAO_MEM_GAPBUF_H
#define _CIAO_MEM_GAPBUF_H

#if defined(USE_MEM_GAPBUF)

/* One array [ prefix | gap | suffix ]: a stack packed at the LOW end (prefix, grows
   up) and one at the HIGH end (suffix, grows down), gap between; either may be empty.
   gapbuf_grow is a special realloc -- checkrealloc keeps the prefix, the suffix is
   memmove'd to the new top -- it moves bytes, NOT pointers (unlike WAM relocation). */

typedef struct gapbuf_ { tagged_t *buf; intmach_t size; } gapbuf_t;   /* the backing array */

/* one end: a stack growing into the gap from a fixed edge. base = that edge
   (low: gb.buf; high: gb.buf+gb.size-1); cur = next-free cursor. */
typedef struct gapend_ { tagged_t *cur, *base; } gapend_t;

/* allocate the backing array (CELLS tagged_t cells) */
#define GAPBUF_ALLOC(GB, CELLS) \
  ((GB).buf = (tagged_t *) checkalloc((CELLS) * sizeof(tagged_t)), (GB).size = (CELLS))

/* anchor an end (empty) at the low / high edge of GB */
#define GAPEND_LO(E, GB)  ((E).base = (E).cur = (GB).buf)
#define GAPEND_HI(E, GB)  ((E).base = (E).cur = (GB).buf + (GB).size - 1)

/* grow GB to new_sz cells (checkrealloc + shift the suffix), rebasing low end lo
   (prefix) and high end hi (suffix); either may be NULL. */
void gapbuf_grow(gapbuf_t *gb, intmach_t new_sz, gapend_t *lo, gapend_t *hi);

/* TODO(retire): the only client is the trie scratch; drop this module when that
   scratch moves onto the trail. */

#endif /* USE_MEM_GAPBUF */

#endif /* _CIAO_MEM_GAPBUF_H */
