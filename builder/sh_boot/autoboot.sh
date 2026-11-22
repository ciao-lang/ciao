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

# Location of the executable for 'mainmod' in 'builddir': a program of
# the car of the engine (see get_mainengdir)
get_mainexec() { # builddir mainmod
    echo "`get_mainengdir "$1"`/`basename "$2"`.sta"
}

# Location of engdir for eng_name
get_mainengdir() { # builddir
    # (requires: $eng_name)
    local builddir="$1"
    shift
    if [ x"$eng_name" = x"" ] ; then
        cat >&2 <<EOF
INTERNAL_ERROR: missing eng_name in get_mainengdir
EOF
        exit 1
    fi
    printf "$builddir/eng/$eng_name"
}

# Build or check if 'mainmod' is already compiled, and depending on
# the value of $autobuild:
#
#  - $autobuild==no:      prompt an error if it does not exists
#  - $autobuild==yes:     build if it does not exists
#  - $autobuild==rebuild: rebuild (incrementally), even if it exists
#
autoboot_autobuild() { # builddir mainmod (requires: $autobuild)
    local mainexec=`get_mainexec "$1" "$2"`
    mainengdir=`get_mainengdir "$1"`

    if [ ! x"$autobuild" = x"rebuild" ] && \
       [ -f "$mainexec" ] && \
       build_car exists_exec "$mainengdir"; then
        return # Bootstrap is ready
    fi

    if [ x"$autobuild" = x"no" ]; then
        # TODO: detect (mark) in builddir if bootstrap
        #   compilation failed or it is just missing
        no_bootstrap_error
        exit 1
    fi
    # $autobuild==yes or $autobuild==rebuild

    if autoboot_build "$1" "$2"; then
        true
    else
        failed_bootstrap_error
    fi
}

# Build 'mainmod'
autoboot_build() { # builddir mainmod
    local builddir="$1"
    local mainexec=`get_mainexec "$1" "$2"`
    local mainname=`basename "$2"`
    boot_cmd_message "building [boot]"
#    boot_normal_message "compiling native code for `basename "$boot_ciaoc"` $boot__OS$boot__ARCH (engine)"
    mainengdir=`get_mainengdir "$builddir"`
    boot_normal_message "compiling $eng_name (engine for `basename $boot_ciaoc`)"
    build_car clone_boot "`dirname "$boot_ciaoc"`" "$mainengdir"
    build_boot_engine "$mainengdir" || return 1
    boot_normal_message "compiling $mainname (command) [using `basename "$boot_ciaoc"`]"
    #
    # A program of the car of the boot engine (static, with no exec
    # header, against the boot archive of that car), made by the
    # bootstrap 'ciaoc': static to avoid bootstrapping problems (the
    # compiler compiling its own libraries).
    #
    # TODO: CIAOCCACHE may allow non-static exec here
    #
    mkdir -p "$builddir/cache" # (for out-of-tree builds)
    # TODO: the bootstrap compiler's --car DIR --engine-car DIR; after
    #   the next promote, --car -o DIR --engine DIR
    run_exec_boot "$mainengdir" "$boot_ciaoc" $boot__CIAOC_OPTS -x --car "$mainengdir" --engine-car "$mainengdir" "$2"
    #
    boot_normal_message "reusing $eng_name (engine for $mainname)"
    #
    autoboot_build_first_eng || return 1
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

# The first engine of this build: the car of the engine module of the
# sources, made by the bootstrap 'ciaoc' (its C and boot archive, with
# the engine flags of the bootstrap, ciaoengine_config_bootstrap.pl;
# configure writes those of the build later), compiled with the boot
# options as the boot engine is (cfg BOOT); a car of its own, apart from
# the configured engine (build/eng/$eng_name); and then ciaoc compiled
# by the bootstrap 'ciaoc' (stage 1), a program of that car (as the
# bootstrap car, ciaoc.sta against its boot archive)
autoboot_build_first_eng() {
    local engdir="$ciaoroot/core/engine"
    local engcar="$ciaoroot/build/eng/${eng_name}_boot"
    boot_normal_message "compiling ${eng_name}_boot (first engine of this build) [using `basename "$boot_ciaoc"`]"
    if ! cmp -s "$engdir/ciaoengine_config_bootstrap.pl" "$engdir/ciaoengine_config_auto.pl"; then
        cp "$engdir/ciaoengine_config_bootstrap.pl" "$engdir/ciaoengine_config_auto.pl"
    fi
    mkdir -p "$ciaoroot/build/cache" # (for out-of-tree builds)
    # TODO: the bootstrap compiler's --car DIR; after the next promote,
    #   --static-comp-modules --car -o DIR
    run_exec_boot "$mainengdir" "$boot_ciaoc" $boot__CIAOC_OPTS -x --car "$engcar" "$engdir/$eng_name.pl" || return 1
    build_car boot_init "$engcar"
    build_boot_engine "$engcar" || return 1
    boot_normal_message "compiling ciaoc (stage 1, for ${eng_name}_boot) [using `basename "$boot_ciaoc"`]"
    # TODO: the bootstrap compiler's --car DIR --engine-car DIR; after
    #   the next promote, --static-comp-modules --car -o DIR --engine DIR
    run_exec_boot "$mainengdir" "$boot_ciaoc" $boot__CIAOC_OPTS -x --car "$engcar" --engine-car "$engcar" "$ciaoroot/core/cmds/ciaoc.pl"
}

# Do autobuild and execute the compiled 'mainmod'
autoboot_exec() { # builddir mainmod [ARGS]
    local builddir="$1"
    local mainmod="$2"
    local mainexec=`get_mainexec "$1" "$2"`
    shift
    shift
    autoboot_autobuild "$builddir" "$mainmod"
    mainengdir=`get_mainengdir "$builddir"`
    run_exec_boot "$mainengdir" "$mainexec" "$@"
}

