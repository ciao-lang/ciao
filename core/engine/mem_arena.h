/*
 *  mem_arena.h
 *
 *  Growable bump arena of tagged_t cells, with a typed free-list pool over it.
 *
 *  See Copyright Notice in ciaoengine.pl
 */

#ifndef _CIAO_MEM_ARENA_H
#define _CIAO_MEM_ARENA_H

#if defined(USE_MEM_ARENA)

/* A chain of geometrically-sized blocks, never moved (clients hold absolute
   pointers) and never individually freed; arena_reset frees all but one. State is
   a caller-owned arena_t (global or per-worker). Not LIFO (cf. mem_segstk): no
   per-object free, only bump + wholesale reset. */

#define ARENA_BLOCK_MIN   (8*kCells)     /* 64 KB first block  */
#define ARENA_BLOCK_MAX   (256*kCells)   /* 2 MB cap per block */

/* Block header; `cells` payload follows immediately ((tagged_t *)(b+1)). */
typedef struct arena_block_ arena_block_t;
struct arena_block_ { arena_block_t *next; intmach_t cells; };

typedef struct arena_ {
  tagged_t *base;              /* current block base                    */
  tagged_t *free;              /* bump pointer (next free cell)         */
  tagged_t *end;               /* current block end                     */
  arena_block_t *blocks;       /* chain head (most-recent first)        */
  intmach_t next_cells;        /* size of the next normal block (geometric) */
} arena_t;

void arena_init(arena_t *a);                            /* alloc the first block */
void arena_new_block(arena_t *a, intmach_t min_cells);  /* add a block, repoint base/free/end */
void arena_reset(arena_t *a);                           /* free all but one block, reset */

/* bump SIZE bytes (rounded to cells) off arena A, growing on demand */
#define ARENA_ALLOC(A,PTR,PTR_TYPE,SIZE)                                \
  {                                                                     \
    intmach_t __arena_cells = (SIZE) / sizeof(tagged_t*);              \
    if ((A)->free + __arena_cells > (A)->end)                           \
      arena_new_block((A), __arena_cells);                              \
    (PTR) = (PTR_TYPE)(A)->free;                                        \
    (A)->free += __arena_cells;                                        \
  }

/* Typed reuse pool over arena A: pop free-list FL (freed structs chained through
   their LINK field), else bump a fresh one. POOL_FREE pushes onto FL. */
#define POOL_ALLOC(A,PTR,PTR_TYPE,FL,LINK,SIZE)                         \
  { if ((FL) != NULL) { (PTR) = (FL); (FL) = (FL)->LINK; }              \
    else ARENA_ALLOC((A), (PTR), PTR_TYPE, SIZE); }
#define POOL_FREE(PTR,FL,LINK)  { (PTR)->LINK = (FL); (FL) = (PTR); }

/* TODO(reuse): arena <- eng_registry.c new_atom_check (a hand-rolled bump arena);
   POOL_ <- stream_node_t, try_node_t, instance_handle_t. A checkalloc-backed POOL_
   path would let arena-less clients reuse too. */

#endif /* USE_MEM_ARENA */

#endif /* _CIAO_MEM_ARENA_H */
