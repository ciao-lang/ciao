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
#   autoboot_clean_main_eng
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
# the car of its engine (see get_mainengdir)
get_mainexec() { # builddir mainmod
    echo "`get_mainengdir "$1"`/`basename "$2"`.sta"
}

# Location of the car of the engine that runs 'mainmod' in 'builddir':
# the first engine of the build (see autoboot_build_main_eng)
get_mainengdir() { # builddir
    check_eng_name get_mainengdir
    printf "$1/eng/${eng_name}_boot"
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
       build_car exists_exec "`get_mainengdir "$2"`" && \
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

# Build 'mainmod': the boot engine in 'bootbuilddir', then the engine
# of 'mainmod' in 'builddir', and 'mainmod'
autoboot_build() { # bootbuilddir builddir mainmod
    local bootbuilddir="$1"
    local builddir="$2"
    local mainname=`basename "$3"`
    boot_cmd_message "building [boot]"
    local bootengdir=`get_bootengdir "$bootbuilddir"`
    boot_normal_message "compiling $eng_name (engine for `basename $boot_ciaoc`)"
    build_car clone_boot "`dirname "$boot_ciaoc"`" "$bootengdir"
    build_boot_engine "$bootengdir" || return 1
    mkdir -p "$bootbuilddir/cache" # (for out-of-tree builds)
    #
    autoboot_build_main_eng "$bootengdir" "$builddir" || return 1
    #
    # mainmod, a program of the car of its engine (static, with no exec
    # header, against the boot archive of that car), made by its ciaoc
    # (stage 1): static, so that it does not depend on the libraries
    # that it compiles; only the bootstrap 'ciaoc' runs on the boot
    # engine
    local mainengdir=`get_mainengdir "$builddir"`
    boot_normal_message "compiling $mainname (command) [using ciaoc (stage 1)]"
    run_exec_boot "$mainengdir" "$mainengdir/ciaoc.sta" $boot__CIAOC_OPTS -x --car -o "$mainengdir" --engine "$mainengdir" "$3" || return 1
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

# The engine of 'mainmod' in 'builddir' (see get_mainengdir), the first
# engine of the build: the car of the engine module of the sources,
# made by the bootstrap 'ciaoc' on the boot engine (its C and boot
# archive, with the engine flags of the bootstrap,
# ciaoengine_config_bootstrap.pl; configure writes those of the build
# later), compiled with the boot options as the boot engine is (cfg
# BOOT); a car of its own, apart from the configured engine
# ($builddir/eng/$eng_name); and then ciaoc compiled by the bootstrap
# 'ciaoc' (stage 1), a program of that car (as the bootstrap car,
# ciaoc.sta against its boot archive)
autoboot_build_main_eng() { # bootengdir builddir
    local bootengdir="$1"
    local builddir="$2"
    local engdir="$ciaoroot/core/engine"
    local engcar=`get_mainengdir "$builddir"`
    boot_normal_message "compiling ${eng_name}_boot (first engine of this build) [using `basename "$boot_ciaoc"`]"
    if ! cmp -s "$engdir/ciaoengine_config_bootstrap.pl" "$engdir/ciaoengine_config_auto.pl"; then
        cp "$engdir/ciaoengine_config_bootstrap.pl" "$engdir/ciaoengine_config_auto.pl"
    fi
    mkdir -p "$builddir/cache" # (for out-of-tree builds)
    run_exec_boot "$bootengdir" "$boot_ciaoc" $boot__CIAOC_OPTS -x --car -o "$engcar" "$engdir/$eng_name.pl" || return 1
    build_car boot_init "$engcar"
    build_boot_engine "$engcar" || return 1
    boot_normal_message "compiling ciaoc (stage 1, for ${eng_name}_boot) [using `basename "$boot_ciaoc"`]"
    run_exec_boot "$bootengdir" "$boot_ciaoc" $boot__CIAOC_OPTS -x --car -o "$engcar" --engine "$engcar" "$ciaoroot/core/cmds/ciaoc.pl"
}

# Remove the car of the engine of 'mainmod' in 'builddir' (made by the
# boot, see autoboot_build_main_eng)
autoboot_clean_main_eng() { # builddir
    if [ x"$1" = x"" ]; then
        echo "INTERNAL ERROR: missing argument in autoboot_clean_main_eng" 1>&2
        exit 1
    fi
    local engcar=`get_mainengdir "$1"`
    if [ -d "$engcar" ]; then rm -rf "$engcar"; fi
}

# Do autobuild and execute the compiled 'mainmod'
autoboot_exec() { # bootbuilddir builddir mainmod [ARGS]
    local bootbuilddir="$1"
    local builddir="$2"
    local mainmod="$3"
    local mainexec=`get_mainexec "$builddir" "$mainmod"`
    shift 3
    autoboot_autobuild "$bootbuilddir" "$builddir" "$mainmod"
    run_exec_boot "`get_mainengdir "$builddir"`" "$mainexec" "$@"
}

