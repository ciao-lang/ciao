# -*- mode: Makefile; -*-
# ---------------------------------------------------------------------------
# A generic Makefile for build_car.sh
#
# External parameters:
#   BLD_CDIR
#   BLD_OBJDIR
#   ENG_SRC_VPATH
#   ENG_INCLUDE (-I options for the engine headers)
#   ENG_CFG_MK
#   ENG_DEPLIBS, ENG_ADDOBJ
# (build_car.sh passes the paths relative to the objects directory, so
# that the .P dependency files remain valid if the tree is moved)
# ---------------------------------------------------------------------------

# Load the engine config_mk file
ifndef ENG_CFG_MK
$(error "INTERNAL ERROR: ENG_CFG_MK is not set")
endif
include $(ENG_CFG_MK)

# ---------------------------------------------------------------------------

# (the .c files of the engine sources are found in ENG_SRC_VPATH)
VPATH=$(BLD_CDIR):$(BLD_OBJDIR):$(ENG_SRC_VPATH)

# (generated .c files included by sources, e.g., wamloop.c)
INCLUDE = -iquote $(BLD_CDIR) $(ENG_INCLUDE)

# Engine info (ENG_CFILES, ENG_SRCDIRS, etc.)
include $(BLD_CDIR)/eng_info_mk

# ---------------------------------------------------------------------------

##MAKEDEPEND = $(CC) -M $(CFLAGS) $(INCLUDE) -o $*.d $<
MAKEDEPEND = $(CC) -MM $(CFLAGS) $(INCLUDE) -o $*.d $<

OBJFILES = $(ENG_CFILES:.c=.o)

# (ENG_STUBMAIN includes the generated eng_static_mod.c, see
# car_maker.pl: its dependencies are tracked as those of ENG_CFILES)
ENG_STUBMAIN_OBJ = $(ENG_STUBMAIN:.c=.o)

# ---------------------------------------------------------------------------
# Using advanced autodependency generation (like automake)
# (see http://mad-scientist.net/make/autodep.html)

# (objects depend on the C compiler configuration too)
%.o : %.c $(ENG_CFG_MK)
	$(MAKEDEPEND); \
	cp $*.d $*.P; \
	sed -e 's/#.*//' -e 's/^[^:]*: *//' -e 's/ *\\$$//' \
	    -e '/^$$/ d' -e 's/$$/ :/' < $*.d >> $*.P; \
	rm -f $*.d
	# $(CC) -S -emit-llvm $(CFLAGS) $(INCLUDE) $<
	# $(CC) -c $(CFLAGS) -Rpass=.* -Rpass-missed=.* -Rpass-analysis=.* $(INCLUDE) -o $@ $< > $*.cclog 2>&1
	$(CC) -c $(CFLAGS) $(INCLUDE) -o $@ $<

-include $(addprefix $(BLD_OBJDIR)/, $(ENG_CFILES:.c=.P) $(ENG_STUBMAIN:.c=.P))

# ---------------------------------------------------------------------------
# Rules for building ENG

# Name of the executable, shared, and static libraries
ENG_EXEC = $(ENG_NAME)$(EXECSUFFIX)
ENG_SO := lib$(ENG_NAME)$(SOSUFFIX)
ENG_A := lib$(ENG_NAME).a

LIBTOOL := libtool

# Fixes for macOS (not using llvm-ranlib)
ifeq ($(shell uname -s),Darwin)
    # Make rpath work
    ENG_SO_INSTALL_NAME := -install_name '@rpath/'$(ENG_SO)
    # Make uninitialized global variables in .a work (another option
    # is using -fno-common during compilation, but it somehow produced
    # slower executables)
    LIBTOOL_OPTS := -no_warning_for_no_symbols -c
endif

# Windows: the import library of the DLL, which -l$(ENG_NAME) selects
# before ENG_A (so that what links with the engine uses the DLL, e.g.,
# the DLLs of foreign code)
ifeq ($(SOSUFFIX),.dll)
    ENG_SO_IMPLIB := -Wl,--out-implib,$(ENG_SO).a
endif

# Force including all symbols from static library (needed for linking
# dynamic libraries)
ifeq ($(CC),clang)
    ADD_ENG_A := -Wl,-force_load $(ENG_A)
else
    ADD_ENG_A := -Wl,--whole-archive $(ENG_A) -Wl,--no-whole-archive
endif

.PHONY: engexec englib

# Target for engine as an executable
engexec: $(ENG_EXEC) ;

# Target for engine as libs (shared and static)
englib: $(ENG_SO) $(ENG_A) ;

# Engine as an executable using ENG_STUBMAIN. Each link leaves
# $(ENG_EXEC).relinked, so that build_car.sh signs the new executable
# (on macOS arm64) and removes it.
ifeq ($(ENG_STUBMAIN_DYNAMIC),1)
# (dynamically linked against the engine library)
$(ENG_EXEC): $(ENG_STUBMAIN_OBJ) $(ENG_ADDOBJ) $(ENG_SO)
	$(LD) $(LIBENG_LDFLAGS) \
	      $(ENG_STUBMAIN_OBJ) $(ENG_ADDOBJ) \
	      $(ENG_DEPLIBS) \
	      -L./ -l$(ENG_NAME) \
	      -o $(ENG_EXEC)
	@touch $(ENG_EXEC).relinked
else
# (statically linked against the engine library)
$(ENG_EXEC): $(ENG_STUBMAIN_OBJ) $(ENG_ADDOBJ) $(ENG_A)
	$(LD) $(LDFLAGS) \
	      $(ENG_STUBMAIN_OBJ) $(ENG_ADDOBJ) \
	      $(ADD_ENG_A) \
	      $(ENG_DEPLIBS) \
	      -o $(ENG_EXEC)
	@touch $(ENG_EXEC).relinked
endif

# Engine as a shared library
$(ENG_SO): $(OBJFILES)
	$(LD) $(LDSHARED) $(OBJFILES) \
	      $(ENG_DEPLIBS) \
	      -o $(ENG_SO) $(ENG_SO_INSTALL_NAME) $(ENG_SO_IMPLIB)

# Engine as a static library
# TODO: how deal with ENG_DEPLIBS?
$(ENG_A): $(OBJFILES)
ifeq ($(CC),emcc) # Mimick libtool for emcc
	@emar cr $(ENG_A) $(OBJFILES) && emranlib $(ENG_A)
else ifeq ($(shell uname -s),Darwin)
	@$(LIBTOOL) -static $(LIBTOOL_OPTS) -o $(ENG_A) $(OBJFILES)
else
	@ar -c -r $(ENG_A) $(OBJFILES) && ranlib $(ENG_A)
endif

# TODO: partial-link all OBJFILES in a single .o (useful?)
#       where LDCOMBINE=-r
# $(LD) $(LDCOMBINE) $(OBJFILES) -o $(ENG_NAME).o

# ---------------------------------------------------------------------------
# Configuration (a simpler version of ENG which checks the system)

# NOTE: To get a correct MallocBase the configuration executable
#   follows the same linkage than the engine (ENG_STUBMAIN_DYNAMIC), in an
#   attempt to get a similar map of addresses.

CONFIG_BASE = configure
CONFIG_STUBMAIN = configure_main.c
CONFIG_CFILES = configure.c own_mmap.c win32_mman.c

CONFIG_STUBMAIN_OBJ = $(CONFIG_STUBMAIN:.c=.o)

# Name of the executable and shared library
CONFIG_EXEC = $(CONFIG_BASE)$(EXECSUFFIX)
CONFIG_SO = lib$(CONFIG_BASE)$(SOSUFFIX)

CONFIG_OBJFILES = $(CONFIG_CFILES:.c=.o)

LIBCONFIG_CFLAGS = $(CFLAGS)
LIBCONFIG_LDFLAGS = $(LDFLAGS)

# (the configure program writes configure.<CIAO_CFG>.h: its sources get
# the engine options as -D flags)
$(CONFIG_OBJFILES) $(CONFIG_STUBMAIN_OBJ): CFLAGS += $(CDEFS)

.PHONY: configexec

# Target for configure executable
configexec: $(CONFIG_EXEC) ;

# Executable
ifeq ($(ENG_STUBMAIN_DYNAMIC),1)
$(CONFIG_EXEC): $(CONFIG_STUBMAIN_OBJ) $(CONFIG_SO)
	$(LD) $(LIBCONFIG_LDFLAGS) \
	      $(CONFIG_STUBMAIN_OBJ) \
	      -L./ -l$(CONFIG_BASE) \
	      -o $(CONFIG_EXEC)
else
$(CONFIG_EXEC): $(CONFIG_STUBMAIN_OBJ) $(CONFIG_OBJFILES)
	$(LD) $(LDFLAGS) \
	      $(CONFIG_STUBMAIN_OBJ) \
	      $(CONFIG_OBJFILES) \
	      -o $(CONFIG_EXEC)
endif

# Shared library
$(CONFIG_SO): $(CONFIG_OBJFILES)
	$(LD) $(LDSHARED) $(CONFIG_OBJFILES) \
	      -o $(CONFIG_SO)

# ---------------------------------------------------------------------------

