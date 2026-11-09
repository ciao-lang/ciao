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

#if !defined(OPTIM_COMP)
/* Generated per engine (empty, or init_everything() for the modules
   whose foreign code is linked into it, with ENG_HAS_INIT_EVERYTHING;
   see car_maker.pl; optim_comp's linker emits its own) */
#include "eng_static_mod.c"
#include <ciao/eng_start.h>
#endif

int main(int argc, char *argv[]) {
#if defined(ENG_HAS_INIT_EVERYTHING)
  eng_set_init_everything(init_everything);
#endif
  engine_exit(engine_start(argc, argv));
  return 0;
}
