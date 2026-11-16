/*
 *  qread.h
 *
 *  Reader of quickload objects.
 *
 *  Copyright (C) 1996-2002 UPM-CLIP
 *  Copyright (C) 2020 The Ciao Development Team
 */

#ifndef _CIAO_QREAD_H
#define _CIAO_QREAD_H

CBOOL__PROTO(pop_qlinfo);
CBOOL__PROTO(prolog_qread);
CBOOL__PROTO(push_qlinfo);
CBOOL__PROTO(qread1, FILE *qfile, tagged_t *rungoal);
void qread_set_source(intmach_t file_len, const unsigned char *mem, size_t mem_len);

/* The bytecode versions (version(N), the first term of each .po, see
   internals:poversion/1) that this engine runs: MAX is the current one
   (keep it equal to poversion/1); MIN goes up only when bytecode older
   than it cannot run here (e.g., an instruction or the format of the
   reader changed); 67: the bootstrap compiler */
#define BYTECODE_VERSION_MIN 67
#define BYTECODE_VERSION_MAX 69

/* Exit status when the program cannot be assembled from its parts
   (bytecode of another version here; see internals:exit_unassembled/0
   for the others): EX_SOFTWARE in sysexits.h */
#define EXIT_UNASSEMBLED 70

#endif /* _CIAO_QREAD_H */
