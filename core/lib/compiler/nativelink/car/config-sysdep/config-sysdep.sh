#!/bin/sh
#
#  config-sysdep.sh
#
#  Generation of platform specific settings (compiler flags, C
#  libraries, etc.) from the selection of 'ciao configure'.
#
#  Copyright (C) 2015 Ciao Developer team
#
# ---------------------------------------------------------------------------
#
# Input (arguments):
#   cardir:  path of .car file
#   eng_cfg: configuration name
# Input (other):
#   $cardir/cfg/$eng_cfg/meta_sh
#
# Output: $cardir/cfg/$eng_cfg/config_sh
#         $cardir/cfg/$eng_cfg/config_mk

# ----------------------------------------------------------------------------

# Physical directory where the script is located
_base=$(e=$0;while test -L "$e";do d=$(dirname "$e");e=$(readlink "$e");\
        cd "$d";done;cd "$(dirname "$e")";pwd -P)

# ----------------------------------------------------------------------------

if [ $# -ne 2 ]; then
    echo "ERROR: Specify cardir and eng_cfg as arguments" >& 2
    exit 1
fi
cardir=$1
eng_cfg=$2

bld_cfgdir="$cardir/cfg/$eng_cfg"
bld_hdir="$cardir/include"
bld_objdir="$cardir/objs/$eng_cfg"

# Load meta_sh (defines variables: eng_name, eng_core_config, etc.)
. "$bld_cfgdir/meta_sh" # (paths relative to $bld_cfgdir)

# Load configuration parameters
. "$eng_core_config"

# Select target architecture: the target of the car (eng_cross_os,
# eng_cross_arch, written when it is not that of the engine that made
# the car, see nativelink__car), else the configured one
if [ x"$eng_cross_os$eng_cross_arch" != x"" ]; then
    CIAOOS=$eng_cross_os
    CIAOARCH=$eng_cross_arch # (e.g., uname() in Emscripten)
else
    CIAOOS=$core__OS
    CIAOARCH=$core__ARCH
fi

# Number of processors (for compilation): use the real number for the
# current OS and ARCH
PROCESSORS=`"$_base"/available_processors $core__OS$core__ARCH`

# Override core__OPTIM_LEVEL if needed
# TODO: If really needed, move to the Prolog part?
case "$core__DEBUG_LEVEL" in
    debug)
        core__OPTIM_LEVEL=normal # TODO: why?
        ;;
    profile)
        core__OPTIM_LEVEL=optimized # TODO: it was 'debug', why?
        ;;
    profile-debug)
        core__OPTIM_LEVEL=debug # TODO: why?
        ;;
esac

# ===========================================================================
# Basic platform-dependent configuration options (architecture, OS,
# compiler, C flags for threads, sockets, etc.)

# Check if CC admits the given option (compiling a dummy file)
cc_test_option() { # Options
    local temp_base temp_c temp_exec temp_err ret
    if [ ! -z $CC ] && type $CC > /dev/null ; then 
	temp_base=${TMPDIR:-/tmp}/cc_option_test_$$
	temp_c=$temp_base.c
	temp_exec=$temp_base.exe
	temp_err=$temp_base.err
	echo 'int main() { return 0; }' > "$temp_c"
	"$CC" "$@" "$temp_c" -o "$temp_exec" 2> "$temp_err"
	if test -s "$temp_err" ; then
	    ret=1 # false
	else
	    ret=0 # true
	fi
        # Get rid of the now unneeded intermediate files
	rm -f "$temp_c" "$temp_exec" "$temp_err"
    else
	ret=1
    fi
    return $ret
}

# Set CC (C compiler) and LD (linker)
if [ x"$core__CUSTOM_CC" != x"" ]; then
    # Use custom values for CC and LD
    CC="$core__CUSTOM_CC"
    if [ x"$core__CUSTOM_LD" != x"" ]; then
        LD="$core__CUSTOM_LD"
    else
        LD="$core__CUSTOM_CC"
    fi
elif [ x"$core__CUSTOM_LD" != x"" ]; then
    echo "Custom LD not valid without a custom CC" 1>&2
    exit 1
else
    # Detect based on OS and architecture
    case "$CIAOOS$CIAOARCH" in
        Solaris*)         CC=gcc; LD=ld ;;
        LINUXarmv5tel)    CC=arm-linux-gcc; LD=arm-linux-gcc ;; # TODO: Recover cross compilation
#       crossWin32i686)   CC=i386-mingw32-gcc; LD=i386-mingw32-gcc ;; # TODO: Recover cross compilation
        DARWIN*)          CC=clang; LD=clang ;;
        EMSCRIPTEN*)      CC=emcc; LD=emcc ;; # Emscripten
        *)
            # The rest of the systems just use plain 'gcc'
            CC=gcc; LD=gcc ;;
    esac
fi

if ! command -v "$CC" > /dev/null 2>&1; then
    echo "\`$CC' does not seem a valid C compiler" 1>&2
    exit 1
fi
if ! command -v "$LD" > /dev/null 2>&1; then
    echo "\`$LD' does not seem a valid C linker" 1>&2
    exit 1
fi

# Nothing to do if the inputs did not change since the last run (the
# outputs are kept, with their modification times). The key contains
# all the inputs: this script, the configuration files, the system, the
# C compiler and linker, and the variables taken from the environment.
sysdep_key="$bld_cfgdir/sysdep_key"
sysdep_newkey="$sysdep_key""-tmp-$$"
{
    cat "$_base/config-sysdep.sh" "$bld_cfgdir/meta_sh" "$eng_core_config"
    for f in $eng_addcfg; do
        if test -r "$f/config_sh"; then cat "$f/config_sh"; fi
    done
    uname -sr
    echo "PROCESSORS=$PROCESSORS"
    echo "DEBUG_LIBS=$DEBUG_LIBS LDRPATH=$LDRPATH LIBS0=$LIBS0 PROFILE_LD_FLAGS=$PROFILE_LD_FLAGS"
    command -v "$CC"; command -v "$LD"
    "$CC" --version 2>&1
} > "$sysdep_newkey"
if test -f "$bld_cfgdir/config_sh" && test -f "$bld_cfgdir/config_mk" && \
   cmp -s "$sysdep_key" "$sysdep_newkey"; then
    rm -f "$sysdep_newkey"
    exit 0
fi

# TODO: _REENTRANT is obsolete, remove?

# Override core__USE_THREADS if needed
case "$CIAOOS$CIAOARCH" in
    EMSCRIPTEN*) core__USE_THREADS=no ;;
esac

# Libraries and flags to use threads
LD_THREAD_LIB=
THREAD_FLAGS=
if test x"$core__USE_THREADS" = x"yes"; then
    THREAD_FLAGS="-D_REENTRANT"
    case "$CIAOOS$CIAOARCH" in
        SolarisSparc*)
            case "`/bin/uname -r`" in
                5.[123456]* ) SOLARIS_VERSION=pre_7 ;;
                5.* )         SOLARIS_VERSION=equal_post_7 ;;
            esac
            if test x"$SOLARIS_VERSION" = x"pre_7"; then
                LD_THREAD_LIB="-lpthread"
            else
                LD_THREAD_LIB="-lpthread -lrt"
            fi
            ;;
        Solaris*) LD_THREAD_LIB="-lpthread" ;;
        BSD*)     LD_THREAD_LIB="-lpthread" ;;
        LINUX*)   LD_THREAD_LIB="-lpthread" ;;
        EMSCRIPTEN*) LD_THREAD_LIB="-lpthread" ;;
    esac
fi

# Architecture options
# TODO: use host arch?
ARCHFLAGS=
LDARCHFLAGS=
case "$CIAOARCH" in
    i686)   ARCHFLAGS="-m32" ; LDARCHFLAGS="-m32" ;;
    ppc)    ARCHFLAGS="-m32" ; LDARCHFLAGS="-m32" ;;
    Sparc)  ARCHFLAGS="-m32" ; LDARCHFLAGS="-m32" ;;
    wasm32) ARCHFLAGS="-m32" ; LDARCHFLAGS="-m32" ;;
    wasm64) ARCHFLAGS="-m64" ; LDARCHFLAGS="-m64" ;; # (emcc >= 6.0.0)
esac
case "$CIAOOS$CIAOARCH" in
    # TODO: WHY??
    Solarisi686) ARCHFLAGS="-fPIC $ARCHFLAGS" ;;
    *) ;;
esac

# C compiler options for generating shared libraries code
# Linker options for shared objects
case "$CIAOOS$CIAOARCH" in
    BSD*)      CCSHARED="-fPIC" ; LDSHARED="-shared" ;;
    DARWINppc) CCSHARED="-fPIC" ; LDSHARED="-flat_namespace -dynamiclib -undefined suppress" ;;
    DARWIN*)   CCSHARED="-fPIC" ; LDSHARED="-dynamiclib -undefined dynamic_lookup" ;;
    LINUX*)    CCSHARED="-fPIC" ; LDSHARED="-shared" ;;
    EMSCRIPTEN*) CCSHARED="-fPIC" ; LDSHARED="-shared" ;;
    Solaris*)  CCSHARED= ; LDSHARED="-G" ;;
    # note: -fPIC and -rdynamic are unused in Windows
    Win32*)    CCSHARED= ; LDSHARED="-shared" ;;
esac

# Extension of executables
EXECSUFFIX=
case "$CIAOOS$CIAOARCH" in
    EMSCRIPTEN*) EXECSUFFIX=".js" ;;
    Win32*) EXECSUFFIX=".exe" ;;
esac

# Extension of shared libraries
case "$CIAOOS$CIAOARCH" in
    DARWIN*)        SOSUFFIX=".dylib" ;;
    Win32*)         SOSUFFIX=".dll" ;;
    # Assume .so for anything else
    *)              SOSUFFIX=".so" ;;
esac

# Debugging and profiling
# Note: core__OPTIM_LEVEL is switched to 'debug' in profiling mode
# TODO: define different levels of debug/profile (wam level, C level, etc.)

DEBUG_FLAGS=
# Raise warning levels for questionable C code
case "$core__DEBUG_LEVEL" in
    paranoid-debug)
        DEBUG_FLAGS="$DEBUG_FLAGS -Wall -W -Wtraditional -Wshadow -Wpointer-arith -Wbad-function-cast -Wcast-qual -Wcast-align -Wconversion -Waggregate-return -Wstrict-prototypes -Wmissing-prototypes -Wmissing-declarations -Wredundant-decls -Wnested-externs -Winline"
        ;;
    debug|profile-debug)
        DEBUG_FLAGS="$DEBUG_FLAGS -Wall"
        ;;
    *) ;;
esac
# C level debugging information
# TODO: EMSCRIPTEN: add ASSERTIONS=2 for debugging
case "$core__DEBUG_LEVEL" in
    paranoid-debug|debug|profile-debug)
        DEBUG_FLAGS="$DEBUG_FLAGS -g"
        ;;
    *) ;;
esac
# # TODO: only for C engine profiling; enable with a different flag
# # Instrument for gprof profiling
# case "$core__DEBUG_LEVEL" in
#     profile|profile-debug)
#         DEBUG_FLAGS="$DEBUG_FLAGS -pg"
#         PROFILE_LD_FLAGS="-pg"
#         ;;
#     *) ;;
# esac

# C optimization flags

# TODO: review if this is needed now and what are the best options
ALIGN_FLAGS=""
# if cc_test_option "-falign-functions=2"; then # TODO: needed now? (only GCC)
#     ALIGN_FLAGS="-falign-functions=2 -falign-loops=2 -falign-jumps=2 $ALIGN_FLAGS"
# fi

# Code generation options
OPTIM_FLAGS0="-fomit-frame-pointer $ALIGN_FLAGS"
if test x"$core__OPTIM_LEVEL" = x"optimized"; then
    case "$CIAOOS$CIAOARCH" in
        EMSCRIPTEN*) OPTIM_FLAGS="-fno-strict-aliasing -Oz -O3 $OPTIM_FLAGS0" ;;
        *) OPTIM_FLAGS="-fno-strict-aliasing -O2 $OPTIM_FLAGS0"
    esac
else
    # TODO: Why not "-O2" as in OptimComp? which one is wrong?
    OPTIM_FLAGS=""
fi
# Special cases where -fPIC is needed to allow compilation as shared library
case "$CIAOOS$CIAOARCH" in
    LINUXx86_64)  OPTIM_FLAGS="-fPIC $OPTIM_FLAGS" ;;
    LINUXaarch64) OPTIM_FLAGS="-fPIC $OPTIM_FLAGS" ;;
    BSDx86_64)    OPTIM_FLAGS="-fPIC $OPTIM_FLAGS" ;;
    EMSCRIPTEN*)  OPTIM_FLAGS="-fPIC $OPTIM_FLAGS" ;;
esac
# Workaround bug in Darwin19/Xcode 11 (Catalina) # TODO: remove when they fix it
OPTIM_FLAGS="-fno-stack-check $OPTIM_FLAGS"
# Disable -Wcompound-token-split-by-macro flag (clang 12) -- see optim-comp
# (tested by its positive form: GCC accepts any -Wno-X, then notes it
# as unrecognized in every file with warnings)
if cc_test_option "-Wcompound-token-split-by-macro"; then
    OPTIM_FLAGS="-Wno-compound-token-split-by-macro $OPTIM_FLAGS"
fi
OPTIM_FLAGS="-Wall $OPTIM_FLAGS"
# The C standard of our sources, and warnings that only C accepts (for
# C compiles only, never C++)
C_ONLY_FLAGS="-Wstrict-prototypes -std=gnu11"

# Linker specific options
# Note: LINUX linker specific options
#   "-rdynamic" allows the dynamic libraries symbols to be resolved
#   against
LDFLAGS0=
case "$CIAOOS$CIAOARCH" in
    BSD*)        LDFLAGS0="-rdynamic" ;;
    LINUX*)      LDFLAGS0="-rdynamic" ;;
    EMSCRIPTEN*) LDFLAGS0="-rdynamic" ;;
    *) ;;
esac
# 
# Libs for sockets
SOCKETS_FLAG=
LD_SOCKETS_LIB=
case "$CIAOOS$CIAOARCH" in
    Win32*)
        case "`uname -s`" in
            MINGW*)
                LD_SOCKETS_LIB="-lws2_32" ; 
                SOCKETS_FLAG="-D__USE_W32_SOCKETS" ; # needed for windows.h
                ;;
        esac
        ;;
esac

STAT_SOCKETS_LIB=
case "$CIAOOS$CIAOARCH" in
    Solaris*)     STAT_SOCKETS_LIB="-lsocket" ;;
    *) ;;
esac

# Other libs
case "$CIAOOS$CIAOARCH" in
    BSD*)         LIBS0="-lm" ;;
    Win32*)
        case "`uname -s`" in
            MINGW*) LIBS0="-lws2_32" ;;
            *) LIBS0= ;;
        esac
        ;;
    # LIBS=-ldl
    DARWIN*)      LIBS0= ;;
    Solaris*)     LIBS0="-ldl -lm -lnsl" ;;
    EMSCRIPTEN*)  LIBS0="-lnodefs.js" ;; # add NODEFS support
    *) LIBS0="-ldl -lm" ;;
esac

# ===========================================================================

# TODO: Recover? (add NOCONSOLEFLAG to LDFLAGS)

# # Hack to not show a default console in Windows (used by the engine
# # Makefile when compiling a static engine)
# case "$CIAOOS" in
#     Win32)
#         #NOCONSOLEFLAG=-mwindows
#         # Hack not to use Cygwin's but Microsoft libraries
#       NOCONSOLEFLAG="-mno-cygwin" ;;
#     *) true
# esac

# In Windows we need an executable built without console support 
# ifeq ($CIAOOS,Win32)
#       cd $bld_objdir &&       do_gmake clean
#       do_gmake CONSOLEFLAG="$NOCONSOLEFLAG" dostateng
#       /bin/mv $bld_objdir/$ENGINAME.sta $bld_objdir/$ENGINAME_nc.sta
#       cd $bld_objdir &&       do_gmake clean
# endif

# ===========================================================================
# Custom engine configuration flags (-D preprocessor and configure.h)

emit_cdef() {
    printf " -D%s" "$1"
}

emit_cdefs() {
    # The OS as a macro, only for those that the compiler does not name:
    # the sources test __linux__, __APPLE__, __EMSCRIPTEN__ and, for BSD,
    # __FreeBSD__ etc. (emscripten.h defines EMSCRIPTEN itself, as
    # deprecated, and <sys/param.h> defines BSD, also on macOS)
    case "$CIAOOS" in
        LINUX|DARWIN|EMSCRIPTEN|BSD) true ;;
        *) emit_cdef "$CIAOOS" ;;
    esac
    emit_cdef "$CIAOARCH"
    # Threads
    if test x"$core__USE_THREADS" = x"yes"; then emit_cdef "USE_THREADS"; fi
    # (optim-comp)
    if test x"$core__LOWRTCHECKS" = x"yes"; then emit_cdef "USE_LOWRTCHECKS"; fi
    if test x"$core__DEBUG_TRACE" = x"yes"; then emit_cdef "DEBUG_TRACE"; fi
    if test x"$core__PROFILE_INSFREQ" = x"yes"; then emit_cdef "PROFILE_INSFREQ"; fi
    if test x"$core__PROFILE_INS2FREQ" = x"yes"; then emit_cdef "PROFILE_INS2FREQ"; fi
    if test x"$core__PROFILE_BLOCKFREQ" = x"yes"; then emit_cdef "PROFILE_BLOCKFREQ"; fi
    if test x"$core__PROFILE_STATS" = x"yes"; then emit_cdef "PROFILE_STATS"; fi
    # Enable dynamic linking
    case "$CIAOOS$CIAOARCH" in
        EMSCRIPTEN*) true ;;
        *) emit_cdef "FOREIGN_FILES" ;;
    esac
    # WAM level debugging
    case "$core__DEBUG_LEVEL" in
        paranoid-debug|debug|profile-debug) emit_cdef "DEBUG" ;;
    esac
    # WAM level profiling
    case "$core__DEBUG_LEVEL" in
        profile|profile-debug) emit_cdef "PROFILE" ;;
    esac
    # Memory management primitives (own_malloc)
    # See engine/configure.c: USE_MMAP includes USE_OWN_MALLOC
    case "$CIAOOS$CIAOARCH" in
        # TODO: why?
        LINUXSparc)      emit_cdef "USE_OWN_MALLOC" ;;
        LINUXSparc64)    emit_cdef "USE_OWN_MALLOC" ;;
        # Do not use USE_MMAP for own_malloc in 64-bit architectures
        *Sparc64)        emit_cdef "USE_OWN_MALLOC" ;;
        *x86_64)         emit_cdef "USE_OWN_MALLOC" ;;
        *wasm32)         true ;;
        *wasm64)         true ;;
        *wasm32p64)      true ;;
        *ppc64)          emit_cdef "USE_OWN_MALLOC" ;;
        *ppc64le)        emit_cdef "USE_OWN_MALLOC" ;;
        *aarch64)        emit_cdef "USE_OWN_MALLOC" ;;
        # (assume 32-bit)
        *) emit_cdef "USE_MMAP"; emit_cdef "ANONYMOUS_MMAP" ;;
    esac
    #
    case "$core__AND_PARALLEL_EXECUTION" in
        yes) emit_cdef "ANDPARALLEL" ;;
        visandor) emit_cdef "ANDPARALLEL"; emit_cdef "VISANDOR" ;;
    esac
    #
    if test x"$core__PAR_BACK" = x"yes"; then emit_cdef "PARBACK"; fi
    if test x"$core__FROZEN_SEGMENTS" = x"yes"; then emit_cdef "FROZEN_SEGMENTS"; fi
    case "$core__TABLED_EXECUTION" in
        freezing) emit_cdef "FREEZING_TABLING" ;;
        copying)  emit_cdef "COPYING_TABLING" ;;
    esac
    if test x"$core__CONTINUATIONS" = x"yes"; then emit_cdef "CONTINUATIONS"; fi
    if test x"$core__TRIES" = x"yes"; then emit_cdef "TERM_TRIES"; fi
    # The absmach options of this engine (absmach_opts/1 in eng/2)
    for d in $eng_cdefs; do emit_cdef "$d"; done
}    
CDEFS=`emit_cdefs`
# The engine configuration as an identifier: it names the header
# include/ciao/configure.<CIAO_CFG>.h (see core/engine/ciao/configure.h)
CIAO_CFG=`printf '%s' "$eng_cfg" | tr -- '-' '_'`

# ---------------------------------------------------------------------------

# (the engine options CDEFS are defined in configure.<CIAO_CFG>.h; only
# the configure program gets them as -D flags, see engine.mk)
CFLAGS="$OPTIM_FLAGS $DEBUG_FLAGS $THREAD_FLAGS $SOCKETS_FLAG $ARCHFLAGS -DCIAO_CFG=$CIAO_CFG"
LDFLAGS="$LDARCHFLAGS $LDFLAGS0 $LDRPATH $PROFILE_LD_FLAGS"
# Foreign sources (use_foreign_source) compile with CCSHARED (C) or
# CXXSHARED (C++), which only lacks C_ONLY_FLAGS.
# (gcc/clang use last-win rule: extra_compiler_opts will overwrite anything here)
CCSHARED="$OPTIM_FLAGS $ARCHFLAGS $CCSHARED"
CXXSHARED="$CCSHARED"
CCSHARED="$C_ONLY_FLAGS $CCSHARED"
LDSHARED="$LDARCHFLAGS $LDSHARED"
LIBS="$LIBS0 $LD_THREAD_LIB $LD_SOCKETS_LIB $DEBUG_LIBS"
STAT_LIBS="$STAT_SOCKETS_LIB"

# Add extra CFLAGS and LDFLAGS
CFLAGS="$CFLAGS $core__EXTRA_CFLAGS"
LDFLAGS="$LDFLAGS $core__EXTRA_LDFLAGS"
CCSHARED="$CCSHARED $core__EXTRA_CFLAGS"
CXXSHARED="$CXXSHARED $core__EXTRA_CFLAGS"
LDSHARED="$LDSHARED $core__EXTRA_LDFLAGS"

# ===========================================================================
# [Extend basic configuration]
# TODO: complete, add socket cfg here?

for f in $eng_addcfg; do
    if test -r "$f/config_sh"; then
        ADD_STAT_LIBS=
        . "$f/config_sh"
        STAT_LIBS="$STAT_LIBS $ADD_STAT_LIBS"
    fi
done

# ===========================================================================

# Create an engine executable stub (using ENG_STUBMAIN) that links
# statically or dynamically against the engine code.
#
# TODO: It should be configurable by the user
case "$CIAOOS" in
    Win32) ENG_STUBMAIN_DYNAMIC=1 ;;
    *)     ENG_STUBMAIN_DYNAMIC=0 ;;
esac
#ENG_STUBMAIN_DYNAMIC=1

# Compile as dynamic library
case "$CIAOOS$CIAOARCH" in
    EMSCRIPTEN*) ENG_DYNLIB=0 ;;
    *)           ENG_DYNLIB=1 ;;
esac

# ===========================================================================

# (no include dirs here: build_car.sh passes them to engine.mk relative
# to the objects directory, and ciao-config computes them, so that this
# configuration does not depend on where the tree is)

# ===========================================================================

# Patch configuration for Emscripten (EMSCRIPTEN)

case "$CIAOOS$CIAOARCH" in
    EMSCRIPTEN*)
        # TODO: Debug flags: -g -gsource-map
        # Optimization flags must be included during link
        LDFLAGS="$LDFLAGS $OPTIM_FLAGS"
        # Other hardwired options (see ciaowasm)
        # TODO: customize
        # TODO: Debug flags: -sSAFE_HEAP=1 -sASSERTIONS=2 -gsource-map -g
        #   (with assertions the engine is not faster, and it checks the
        #   browser version in the user agent, which some embedded views,
        #   e.g., Emacs xwidgets, give as an old Safari, preventing Ciao load)
        # TODO: future flags: -sJSPI (node requires --experimental-wasm-jspi, performance seems OK)
        LDFLAGS="$LDFLAGS \
-s MODULARIZE=1 \
-s EXPORT_ES6=1 \
-s EXPORT_NAME='CIAOENG' \
-s ASSERTIONS=0 \
-s SAFE_HEAP=0 \
-s MAIN_MODULE=2 \
-s DEFAULT_LIBRARY_FUNCS_TO_INCLUDE=['\$Browser'] \
-s FORCE_FILESYSTEM=1 \
-s INITIAL_MEMORY=20971520 \
-s ALLOW_MEMORY_GROWTH=1 \
-s NODEJS_CATCH_EXIT=0 \
-s NODEJS_CATCH_REJECTION=0 \
-s EXPORTED_FUNCTIONS='[\
  \"_free\",\"_setenv\",\"_unsetenv\"]' \
-s EXPORTED_RUNTIME_METHODS='[\
  \"FS\",\
  \"NODEFS\",\
  \"FS_createPath\",\
  \"addRunDependency\",\
  \"removeRunDependency\",\
  \"POINTER_SIZE\",\
  \"stringToNewUTF8\",\
  \"ccall\",\
  \"cwrap\"]'"
        ;;
esac

case "$CIAOOS$CIAOARCH" in
    *wasm32p64) # hybrid, LP64 compiled to wasm32
        CFLAGS="$CFLAGS -sMEMORY64=2"
        LDFLAGS="$LDFLAGS -sMEMORY64=2" # -sMODULARIZE=1
        ;;
esac

# ===========================================================================

# Flags for using the engine as a library (LIBENG_CFLAGS, LIBENG_LDFLAGS)
# (the engine executable is linked against libciaoengine only on Windows,
# where the library is found next to it: no rpath)
# (without C_ONLY_FLAGS: a program that includes ciao_prolog.h may be
# C++, and picks its own standard)
LIBENG_CFLAGS="$CFLAGS"
LIBENG_LDFLAGS="$LDFLAGS"
CFLAGS="$C_ONLY_FLAGS $CFLAGS"

# ===========================================================================

# The first argument defines the string quoting character for the
# specified output kind. That ensures that values consisting on
# several words are correctly assigned (i.e., V="foo bar" or V=foo
# bar).

# (more complete quoting, used only for some flags)
qflag() { # q str
    if [ "$1" = "" ]; then # (Make)
        # escape $ as $$
        printf "%s" "$2" | sed -e "s/\\\$/\$\$/g"
    else # (sh)
        # escape ' as '"'"', $ as \$
        printf "$1"
        printf "%s" "$2" | sed -e "s/'/'\"'\"'/g;s/\\\$/\\\\\$/g"
        printf "$1"
    fi
}

# Settings for C compiler (used in engine/Makefile)
dump_config_ccomp() { # $1 is the quotation char
    local q=$1
    cat <<EOF
# Exec and shared lib extensions
EXECSUFFIX=$q$EXECSUFFIX$q
SOSUFFIX=$q$SOSUFFIX$q
# C compiler, linker, and flags
CC=$q$CC$q
LD=$q$LD$q
CCSHARED=$q$CCSHARED$q
CXXSHARED=$q$CXXSHARED$q
LDSHARED=$q$LDSHARED$q
CFLAGS=$q$CFLAGS$q
CDEFS=$q$CDEFS$q
CIAO_CFG=$q$CIAO_CFG$q
LDFLAGS=$(qflag "$q" "$LDFLAGS")
LIBENG_CFLAGS=$q$LIBENG_CFLAGS$q
LIBENG_LDFLAGS=$(qflag "$q" "$LIBENG_LDFLAGS")
ENG_STUBMAIN_DYNAMIC=$q$ENG_STUBMAIN_DYNAMIC$q
EOF
}

# All platform settings (used in build_car.sh)
dump_config_platform() { # $1 is the quotation char
    local q=$1
    cat <<EOF
# Platform
CIAOOS=$q$CIAOOS$q
CIAOARCH=$q$CIAOARCH$q
PROCESSORS=$q$PROCESSORS$q
# C libraries
STAT_LIBS=$q$STAT_LIBS$q
LIBS=$q$LIBS$q
#
CIAODEBUG=$q$CIAODEBUG$q
#
ENG_DYNLIB=$q$ENG_DYNLIB$q
EOF
    dump_config_ccomp "$q"
}

# Writes the input to FILE, only if contents are different (preserves
# timestamps, e.g., the engine objects depend on config_mk)
# (same as update_file in build_car.sh)
update_file() { # FILE
    local t="$1""-tmp-$$"
    cat > "$t"
    if cmp -s "$1" "$t"; then # same, keep original
        rm "$t"
    else # different or new
        mv "$t" "$1" # atomically replace "$1"
    fi
}

mkdir -p "$bld_cfgdir"
dump_config_platform "'" | update_file "$bld_cfgdir/config_sh"
dump_config_ccomp "" | update_file "$bld_cfgdir/config_mk"
# (only after both outputs are written)
mv "$sysdep_newkey" "$sysdep_key"


