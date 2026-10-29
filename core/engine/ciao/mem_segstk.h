/*
 *  mem_segstk.h
 *
 *  Segmented, non-relocating LIFO stack of tagged_t cells.
 *
 *  See Copyright Notice in ciaoengine.pl
 */

#ifndef _CIAO_MEM_SEGSTK_H
#define _CIAO_MEM_SEGSTK_H

#if defined(USE_MEM_SEGSTK)

/* A chain of fixed segments that never move (clients hold raw interior pointers, so
   the WAM realloc+relocate model can't apply): a push bumps within the current
   segment and crosses on overflow (segstk_advance); a pop returns to a saved
   watermark, maybe in an older segment (segstk_seek). Segments are retained and
   sized geometrically. State is a caller-owned segstk_t (global or per-worker). */

#define SEGSTK_SEG_MIN   (8*kCells)     /* 64 KB first segment  */
#define SEGSTK_SEG_MAX   (256*kCells)   /* 2 MB cap per segment */

/* Segment header; `cells` payload follows immediately ((tagged_t *)(s+1)). */
typedef struct segstk_seg_ segstk_seg_t;
struct segstk_seg_ { segstk_seg_t *next; segstk_seg_t *prev; intmach_t cells; };

typedef struct segstk_ {
  tagged_t *base;              /* base of the current segment            */
  tagged_t *free;              /* bump pointer (next free cell)          */
  tagged_t *end;               /* end of the current segment             */
  segstk_seg_t *head;          /* first segment                          */
  segstk_seg_t *current;       /* segment the bump pointer is in         */
  intmach_t next_cells;        /* size of the next NEW segment (geometric) */
} segstk_t;

void segstk_init(segstk_t *s);                          /* alloc the first segment */
void segstk_advance(segstk_t *s, intmach_t min_cells);  /* cross to the next segment (reuse or grow) */
void segstk_seek(segstk_t *s, tagged_t *ptr);           /* pop: point at ptr's segment, free=ptr */

/* GEOM_CELLS (geometric sizing, shared with mem_arena) lives in eng_alloc.h */

#define SEGSTK_TOP(S) ((S)->free)

/* push SIZE bytes (rounded to cells): bump within the current segment, cross on overflow */
#define SEGSTK_PUSH(S,PTR,PTR_TYPE,SIZE)                                \
  {                                                                     \
    intmach_t __segstk_cells = (SIZE) / sizeof(tagged_t*);             \
    if ((S)->free + __segstk_cells > (S)->end)                          \
      segstk_advance((S), __segstk_cells);                              \
    (PTR) = (PTR_TYPE)(S)->free;                                        \
    (S)->free += __segstk_cells;                                        \
  }

/* pop to a saved watermark: fast path when it is in the current segment, else segstk_seek */
#define SEGSTK_POP(S,PTR)                                               \
  {                                                                     \
    tagged_t *__segstk_p = (tagged_t *)(PTR);                          \
    if (__segstk_p >= (S)->base && __segstk_p <= (S)->end)              \
      (S)->free = __segstk_p;                                           \
    else segstk_seek((S), __segstk_p);                                  \
  }

#endif /* USE_MEM_SEGSTK */

#endif /* _CIAO_MEM_SEGSTK_H */
