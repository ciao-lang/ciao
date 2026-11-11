/*
 *  configure.h
 *
 *  Engine configuration: includes <ciao/configure.<CIAO_CFG>.h>,
 *  written by the build (see car_emit_osarch_info in build_car.sh),
 *  for the configuration given by -DCIAO_CFG (see ciao-config
 *  --cflags).  Engine configurations may share the directory of those
 *  files (e.g., the wasm engines, the debug levels).
 *
 *  Copyright (C) 2026 The Ciao Development Team
 */

#ifndef _CIAO_CONFIGURE_H
#define _CIAO_CONFIGURE_H

#if !defined(CIAO_CFG)
#error "CIAO_CFG undefined: compile with the flags of the engine (see ciao-config --cflags)"
#endif

#define CIAO_CFG_STR_(X) #X
#define CIAO_CFG_STR(X) CIAO_CFG_STR_(X)
#include CIAO_CFG_STR(ciao/configure.CIAO_CFG.h)
#undef CIAO_CFG_STR_
#undef CIAO_CFG_STR

#endif /* _CIAO_CONFIGURE_H */
