#
#  autoboot.sh
#
#  Automatic build of bootstrappable executables
#
#  Copyright (C) 2015-2017 Jose F. Morales, Ciao Developer team
#
# ===========================================================================
#
# Usage: include this code in your script ('.' or 'source')
#
# Required input variables:
#   $car_sh_dir: directory of build_car.sh
#   $ciaoroot: environment variable pointing to the root of Ciao sources
#
#   $target_name: target name for cmd_message
#
#   $eng_name: engine name
#   $eng_cfg: engine configuration name (e.g., platform+debug/release)
#   $boot_ciaoc: location of static ciaoc.sta for bootstrap
#
#   + output of scan_bootstrap_opts.sh (boot__*, etc.)
#
# Required functions:
#   no_bootstrap_error: function invoked when bootstrap is missing
#   failed_bootstrap_error: invoked when bootstrap is could not be built 
#
# Exports:
#   autoboot_autobuild
#   autoboot_build
#   autoboot_exec
#   autoboot_clean_stages
# ---------------------------------------------------------------------------

boot_cmd_message() {
    echo "=> $target_name: $*" 1>&2
}
boot_dmc_message() {
    true
}
boot_normal_message() {
    echo "   $*" 1>&2
}

# ---------------------------------------------------------------------------

build_car() { # [ARGS]
    ENG_CFG="$eng_cfg" "$car_sh_dir"/build_car.sh "$@"
}

# Execute $engdir+$cpxexec for boot
run_exec_boot() { # engdir cpxexec [ARGS] (and env)
    local engdir="$1"
    local cpxexec="$2"
    shift
    shift
    build_car run_exec_boot "$engdir" "$@" -C -b "$cpxexec" $engopts
}

# ---------------------------------------------------------------------------

# Stages: stage 1 is the seed, the bootstrap 'ciaoc' on the boot engine
# (in 'bootbuilddir'); stage N+1 is what ciaoc of stage N makes from
# the sources (the car of the engine module and its ciaoc), in
# 'builddir'/tmpcomp (the temporary compilers of the boot), each stage
# in a build directory of its own (stageN, with the car in eng/, where
# its engine finds its boot archive, see eng_start.c).  The boot makes
# stage 2, and copies the stage where the stages end to stage F (see
# get_stageFdir).

# Location of the executable for 'mainmod' in 'builddir': a program of
# the car of stage F
get_mainexec() { # builddir mainmod
    echo "`get_stageFdir "$1"`/`basename "$2"`.sta"
}

# Location of the temporary compilers of the boot in 'builddir'
get_tmpcompdir() { # builddir
    printf "$1/tmpcomp"
}

# Location of the car of stage 2 in 'builddir' (see
# autoboot_build_stage2)
get_stage2dir() { # builddir
    check_eng_name get_stage2dir
    printf "`get_tmpcompdir "$1"`/stage2/eng/$eng_name"
}

# Location of the car of stage F in 'builddir', the final stage: a copy
# of the stage where the stages end (see autoboot_copy_stageF), the
# engine that runs 'mainmod', and its ciaoc
get_stageFdir() { # builddir
    check_eng_name get_stageFdir
    printf "$1/eng/${eng_name}_stageF"
}

# Location of the boot engine in 'bootbuilddir': the engine of the
# bootstrap 'ciaoc', the only program that runs on it
get_bootengdir() { # bootbuilddir
    check_eng_name get_bootengdir
    printf "$1/eng/$eng_name"
}

check_eng_name() { # caller
    if [ x"$eng_name" = x"" ] ; then
        cat >&2 <<EOF
INTERNAL_ERROR: missing eng_name in $1
EOF
        exit 1
    fi
}

# Build or check if 'mainmod' is already compiled, and depending on
# the value of $autobuild:
#
#  - $autobuild==no:      prompt an error if it does not exists
#  - $autobuild==yes:     build if it does not exists
#  - $autobuild==rebuild: rebuild (incrementally), even if it exists
#
autoboot_autobuild() { # bootbuilddir builddir mainmod (requires: $autobuild)
    local mainexec=`get_mainexec "$2" "$3"`

    if [ ! x"$autobuild" = x"rebuild" ] && \
       [ -f "$mainexec" ] && \
       build_car exists_exec "`get_stageFdir "$2"`" && \
       build_car exists_exec "`get_bootengdir "$1"`"; then
        return # Bootstrap is ready
    fi

    if [ x"$autobuild" = x"no" ]; then
        # TODO: detect (mark) in builddir if bootstrap
        #   compilation failed or it is just missing
        no_bootstrap_error
        exit 1
    fi
    # $autobuild==yes or $autobuild==rebuild

    if autoboot_build "$1" "$2" "$3"; then
        true
    else
        failed_bootstrap_error
    fi
}

# Build 'mainmod': the boot engine in 'bootbuilddir', then stage 2 and
# stage F in 'builddir', and 'mainmod'
autoboot_build() { # bootbuilddir builddir mainmod
    local bootbuilddir="$1"
    local builddir="$2"
    local mainname=`basename "$3"`
    boot_cmd_message "building [boot]"
    local bootengdir=`get_bootengdir "$bootbuilddir"`
    boot_normal_message "compiling $eng_name (stage 1)"
    build_car clone_boot "`dirname "$boot_ciaoc"`" "$bootengdir"
    build_boot_engine "$bootengdir" || return 1
    mkdir -p "$bootbuilddir/cache" # (for out-of-tree builds)
    #
    autoboot_build_stage2 "$bootengdir" "$builddir" || return 1
    local stageFdir=`get_stageFdir "$builddir"`
    autoboot_copy_stageF "`get_stage2dir "$builddir"`" "$stageFdir" || return 1
    #
    # mainmod, a program of the car of stage F (static, with no exec
    # header, against the boot archive of that car), made by its ciaoc:
    # static, so that it does not depend on the libraries that it
    # compiles; only the bootstrap 'ciaoc' runs on the boot engine
    boot_normal_message "compiling $mainname (command) [using ciaoc (stage F)]"
    run_exec_boot "$stageFdir" "$stageFdir/ciaoc.sta" $boot__CIAOC_OPTS -x --car -o "$stageFdir" --engine "$stageFdir" "$3" || return 1
    #
    boot_dmc_message "built [boot]"
}

# Compile the car of an engine with the boot options (its C and boot
# archive are already there)
build_boot_engine() { # cardir
    build_car prebuild_boot_version_info "$1"
    build_car clean_config "$1" # force reconfigure
    build_car build "$1" \
              --optim-level="$boot__OPTIM_LEVEL" \
              --debug-level="$boot__DEBUG_LEVEL" \
              --os="$boot__OS" \
              --arch="$boot__ARCH" \
              --m32="$boot__M32" \
              --m64="$boot__M64" \
              --custom-cc="$boot__CUSTOM_CC" \
              --custom-ld="$boot__CUSTOM_LD" \
              --extra-cflags="$boot__EXTRA_CFLAGS" \
              --extra-ldflags="$boot__EXTRA_LDFLAGS"
}

# Stage 2 in 'builddir' (see get_stage2dir): the car of the engine
# module of the sources, made by the bootstrap 'ciaoc' on the boot
# engine (its C and boot archive, with the engine flags of the
# bootstrap, ciaoengine_config_bootstrap.pl, see stage2_eng_car),
# compiled with the boot options as the boot engine is (cfg BOOT), a
# car of its own, apart from the configured engine
# ($builddir/eng/$eng_name); and then ciaoc compiled by the bootstrap
# 'ciaoc', a program of that car (as the bootstrap car, ciaoc.sta
# against its boot archive)
autoboot_build_stage2() { # bootengdir builddir
    local bootengdir="$1"
    local builddir="$2"
    local engcar=`get_stage2dir "$builddir"`
    boot_normal_message "compiling $eng_name (stage 2) [using ciaoc (stage 1)]"
    mkdir -p "$builddir/cache" # (for out-of-tree builds)
    stage2_eng_car "$bootengdir" "$engcar" || return 1
    build_car boot_init "$engcar"
    build_boot_engine "$engcar" || return 1
    boot_normal_message "compiling ciaoc (stage 2) [using ciaoc (stage 1)]"
    run_exec_boot "$bootengdir" "$boot_ciaoc" $boot__CIAOC_OPTS -x --car -o "$engcar" --engine "$engcar" "$ciaoroot/core/cmds/ciaoc.pl"
}

# The C and boot archive of the engine of stage 2 in its car 'engcar',
# made by the bootstrap 'ciaoc': the engine module is compiled with the
# engine flags of the bootstrap (ciaoengine_config_bootstrap.pl, those
# of its C) in ciaoengine_config_auto.pl, which is then left as it was
# (with its time; none if there was none), as configure wrote it for
# the build (the bootstrap 'ciaoc' compiles into its own cache, so
# nothing of the build is compiled with the bootstrap flags)
stage2_eng_car() { # bootengdir engcar
    local engdir="$ciaoroot/core/engine"
    local auto="$engdir/ciaoengine_config_auto.pl"
    local ref="$engdir/ciaoengine_config_bootstrap.pl"
    local saved=""
    local st=0
    if [ -f "$auto" ]; then
        saved=`mktemp "${TMPDIR:-/tmp}/ciao_config_auto.XXXXXX"` || return 1
        cp -p "$auto" "$saved"
    fi
    if ! cmp -s "$ref" "$auto"; then cp "$ref" "$auto"; fi
    run_exec_boot "$1" "$boot_ciaoc" $boot__CIAOC_OPTS -x --car -o "$2" "$engdir/$eng_name.pl" || st=1
    if [ x"$saved" = x"" ]; then
        rm -f "$auto"
    else
        if ! cmp -s "$saved" "$auto"; then cp -p "$saved" "$auto"; fi
        rm -f "$saved"
    fi
    return $st
}

# Stage F 'fcar': a copy of the car 'stagecar' of the stage where the
# stages end, replaced only when that car differs from it (the
# programs of stage F, e.g., the boot builder, are not part of the
# stage: they are left, and compiled again by its ciaoc)
autoboot_copy_stageF() { # stagecar fcar
    if [ x"$1" = x"" ] || [ x"$2" = x"" ]; then
        echo "INTERNAL ERROR: missing argument in autoboot_copy_stageF" 1>&2
        exit 1
    fi
    if [ -d "$2" ]; then
        if diff -rq "$1" "$2" 2>&1 | grep -v "^Only in $2: [^/]*\.sta\$" | grep . > /dev/null; then
            build_car delete "$2" || return 1
        else
            return 0 # (the same stage)
        fi
    fi
    build_car copy "$1" "$2"
}

# Remove the cars of the stages and stage F in 'builddir' (made by the
# boot, see autoboot_build)
autoboot_clean_stages() { # builddir
    if [ x"$1" = x"" ]; then
        echo "INTERNAL ERROR: missing argument in autoboot_clean_stages" 1>&2
        exit 1
    fi
    local tmpcomp=`get_tmpcompdir "$1"`
    local d
    if [ -d "$tmpcomp" ]; then
        for d in "$tmpcomp"/stage*; do
            [ -d "$d" ] || continue
            build_car delete "$d/eng/$eng_name" || return 1
            # (fails if something else is left there)
            rmdir "$d/eng" "$d" || return 1
        done
        rmdir "$tmpcomp" || return 1
    fi
    build_car delete "`get_stageFdir "$1"`"
}

# Do autobuild and execute the compiled 'mainmod'
autoboot_exec() { # bootbuilddir builddir mainmod [ARGS]
    local bootbuilddir="$1"
    local builddir="$2"
    local mainmod="$3"
    local mainexec=`get_mainexec "$builddir" "$mainmod"`
    shift 3
    autoboot_autobuild "$bootbuilddir" "$builddir" "$mainmod"
    run_exec_boot "`get_stageFdir "$builddir"`" "$mainexec" "$@"
}

