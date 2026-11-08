/*
 *  eng_main.c
 *
 *  Main file for an executable. It just calls the entry point, which
 *  can as well be called by any other executable to load and start a
 *  Ciao engine.
 *
 *  Copyright (C) 1996-2002 UPM-CLIP
 *  Copyright (C) 2020 The Ciao Development Team
 */

#include <ciao/eng.h>

/* Generated per engine (empty, or init_everything() for the modules
   whose foreign code is linked into it, with ENG_HAS_INIT_EVERYTHING;
   see car_maker.pl) */
#include "eng_static_mod.c"
#if !defined(OPTIM_COMP)
#include <ciao/eng_start.h>
#endif

#if !defined(OPTIM_COMP)
#include <stdlib.h> /* atoi() */

/* String that holds the size of the engine executable stub. The last
   characters are patched by fix_size.c */
char eng_stub_length_holder[] = "This emulator executable has a size of        ";

void eng_stub_set_length(int length);
#endif

int main(int argc, char *argv[]) {
#if !defined(OPTIM_COMP)
  int len = atoi(&eng_stub_length_holder[38]);
  eng_stub_set_length(len);
#endif
#if defined(ENG_HAS_INIT_EVERYTHING)
  eng_set_init_everything(init_everything);
#endif
  engine_exit(engine_start(argc, argv));
  return 0;
}
