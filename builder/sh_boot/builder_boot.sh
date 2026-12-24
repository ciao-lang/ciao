#!/bin/sh
#
#  builder_boot.sh
#
#  A (sh) portable wrapper for ciao_builder that can self-compile and boot.
#
#  Copyright (C) 2015-2017 Jose F. Morales, Ciao Developer team
#

# Exit immediately if a simple command exits with a non-zero status
set -e

# Physical directory where the script is located
_base=$(e=$0;while test -L "$e";do d=$(dirname "$e");e=$(readlink "$e");\
        cd "$d";done;cd "$(dirname "$e")";pwd -P)

# ---------------------------------------------------------------------------
# Imports

old_dir=`pwd`; cd "$_base/../.."; ciaoroot=`pwd`; cd "$old_dir"; old_dir=
sh_boot_dir="$ciaoroot/builder/sh_boot"
car_sh_dir="$ciaoroot/core/lib/compiler/nativelink/car"

. "$sh_boot_dir/autoboot.sh"
. "$sh_boot_dir/scan_bootstrap_opts.sh"

# ---------------------------------------------------------------------------
# Some paths for source code locations and build directories

# Build configuration name for bootstrap
boot_eng_cfg() { printf "BOOT"; }

# Target name (for autoboot messages)
target_name="builder"

# The pre-compiled bootstrap ciaoc
boot_ciaoc="$ciaoroot/core/bootstrap/ciaoc.car/ciaoc.sta"
# Default engine
eng_name="ciaoengine" # TODO: allow a different one for bootstrap?

# Builddir of the tree (where the stages, stage F and the boot builder
# are, see get_stageFdir in autoboot.sh)
builddir="$ciaoroot/build" # TODO: hardwired here -- duplicated on the Prolog side
# Builddir of stage 1 (the boot engine and the cache of the bootstrap
# ciaoc, see get_stagebuilddir in autoboot.sh)
boot_builddir="$builddir/tmpcomp/stage1"
# The ciao_builder command-line module
builder_mod="$ciaoroot/builder/cmds/ciao_builder"

# ---------------------------------------------------------------------------
# Error message when there is no bootstrap (needed for autoboot.sh)

# Email where bugs must be sent
bugs_mail="ciao-bugs@cliplab.org"

no_bootstrap_error() { # ARGS
    cat <<EOF
ERROR: Bootstrap is missing (stage F, in build/tmpcomp/stageF): run
./ciao-boot.sh boot-build

Please use 'help' (or 'help-all') for usage information.
EOF
    exit 1
}

failed_bootstrap_error() { # ARGS
    cat <<EOF
ERROR: Bootstrap could not be compiled!

If needed, use 'emergency-clean' to recover from inconsistent build
states and try 'boot-rebuild' to build the bootstrap manually.

If bootstrap compilation failed for your system, please consult online
documentation or report the bug to <$bugs_mail>.

EOF
    exit 1
}

# ---------------------------------------------------------------------------
# Message formatting
# NOTE: Synchronize with builder/src/messages_aux.pl

cmd_message() { # target [rest...]
    local target=$1
    shift
    echo "=> $target: $*" 1>&2
}

dmc_message() { # target [rest...]
    true
}

normal_message() {
    echo "   $*" 1>&2
}

# ---------------------------------------------------------------------------

# Clean the compilation output for all files, recursively
# NOTE: keep synchronized with the compiler_output filter of
#   core/library/source_tree/source_tree.pl
# TODO: Use *.glue.c, *.inline.c, *.co.pl, *.auto.pl, etc.
clean_tree() {
    # NOTE: this code has been optimized (usually it should take less
    #   than 10 seconds)
    #
    # We cannot use -print0 | xargs -0 because -print0 is not compatible
    # with Solaris, nor -print | xargs because it is buggy
    test x"$1" = x"" && return
    find "$1"/. -name ".svn" -prune -o \( \
        -name "*.po" -o -name "*.itf" -o -name "*.wam" \
        -o -name "*.asr" -o -name "*.ast" \
        -o -name "*.docdecl" \
        -o -name "*.testout" -o -name "*.testin" \
        \
        -o -name "*.cpx" \
        -o -name "*_glue.c" -o -name "*_inline.c" \
        -o -name "*.o" -o -name "*.a" \
        -o -name "*.so" -o -name "*.dll" -o -name "*.dylib" \
        -o -name "*.class" \
        \
        -o -name "*.log" -o -name "*.err" \
        -o -name "tmpciao*" \
        \
        -o -name "*_auto.pl" -o -name "*.auto.c" -o -name "*.auto.h" -o -name "*.auto.sh" \
        -o -name "*_co.pl" \
        -o -name "*_co.java" \
        \) \
        -exec rm -f {} \;
}

# Clean a whole builddir
clean_builddir() { # DIR
    local dir=$1
    shift

    # Safety check (clean operations are dangerous)
    if [ x"$dir" = x"" ]; then
        cat >&2 <<EOF
INTERNAL ERROR: missing argument in clean_builddir
EOF
        exit 1
    elif [ -x "$dir" -a '(' ! -r "$dir/eng/ciaoengine/cfg" ')' ]; then # Was: "$dir/bundlereg/core.bundlecfg_sh"
        for i in "$dir/*"; do
            cat >&2 <<EOF
INTERNAL ERROR: suspicious directory in clean_builddir:

The directory "$dir" is not empty and does not look like a valid build
directory. For safety, this script is aborted.

If correct, please clean manually the contents of the specified directory.
EOF
            exit 1
        done
    fi

    rm -rf "$dir"
}

# ---------------------------------------------------------------------------
# Commands that are directly implemented in this script (not in Prolog)
# (as cmd_* functions)

# Direct manipulation of the bootstrap (for developers)
# (up to date: the stages again, each with the cache it kept, see
# stage_update_cache)
cmd_boot_build() {
    eng_name=$eng_name eng_cfg=`boot_eng_cfg` \
        autoboot_build_or_fail "$boot_builddir" "$builddir" "$builder_mod"
}
# (from scratch: boot-clean, then boot-build)
cmd_boot_rebuild() {
    cmd_boot_clean || exit 1
    cmd_boot_build
}
# (stage F, only right after a boot from scratch, see autoboot_promote)
cmd_boot_promote() {
    if [ $# -gt 0 ]; then
        echo "ERROR: boot-promote takes no arguments" 1>&2
        exit 1
    fi
    local st=0
    eng_name=$eng_name autoboot_promote_ready "$builddir" || st=$?
    if [ $st -eq 2 ]; then exit 0; fi
    if [ $st -ne 0 ]; then exit $st; fi
    if eng_name=$eng_name autoboot_eng_config_changes "$builddir"; then
        if ! ask_yesno "Promote with these engine flags?"; then
            normal_message "Promotion canceled"
            exit 1
        fi
        echo
    fi
    cat <<EOF
The compiler of stage F (build/tmpcomp/stageF), with the generated C of
its engine, will become the bootstrap (core/bootstrap/ciaoc.car); the
previous one is backed up in core/bootstrap/backup/.
(Warning: do not promote unless you are completely sure)

EOF
    if ask_yesno "Are you sure?" && ask_yesno "Really?"; then
        eng_name=$eng_name autoboot_promote "$builddir" || exit 1
    else
        normal_message "Promotion canceled"
    fi
}
# Ask 'question' until the answer is y (true) or n (false)
ask_yesno() { # question
    local a
    while true; do
        printf "%s (y/n) " "$1"
        read a || return 1
        case "$a" in
            y) return 0 ;;
            n) return 1 ;;
            *) echo "Unrecognized answer. Please type 'y' for 'yes' or 'n' for 'no'." ;;
        esac
    done
}
cmd_boot_clean() {
    normal_message "Cleaning the bootstrap"
    # (the stages, stage 1 and stage F with the boot builder, see
    # get_stageFdir)
    eng_name=$eng_name autoboot_clean_stages "$builddir"
}

# Emergency clean
cmd_emergency_clean() {
    local d
    # TODO: Another option is to provide an explicit timestamp for
    #   recompilation in ciaoc.sta for @apl{ciao_builder} (so that it
    #   will always recompile itself).
    cat 1>&2 <<EOF
WARNING: Emergency clean WILL NOT 100% clean your sources!

This is an auxiliary command to recover from inconsistent build
states. If build still does not work, BACKUP all important untracked
files and use 'git clean -d -x ...'.

EOF
    # Cleaning the system builddir (includes bundlereg/, cache/, the
    # stages of the boot in tmpcomp/, etc.)
    clean_builddir "$builddir"
    # Try to clean leftovers (mostly .po and .itf) of any previous
    # compilation in the whole source tree.
    # TODO: simplify when out-of-tree compilation is enabled
    for d in "$ciaoroot/"*; do
        if [ -d "$d" ] && \
           [ x"`basename "$d"`" != x"third-party" ]; then
            clean_tree "$d"
        fi
    done
}

# Update Ciao itself (a git clone), then the fetched bundles
cmd_update() {
    if [ x"$1" = x"--after-switch" ]; then
        cmd_update_after_switch
        exit $?
    fi
    if ! git -C "$ciaoroot" rev-parse --git-dir > /dev/null 2>&1; then
        echo "ERROR: updating needs a git clone of Ciao ($ciaoroot is not one)" 1>&2
        exit 1
    fi
    if [ -n "`git -C "$ciaoroot" status --porcelain --untracked-files=no`" ]; then
        echo "ERROR: the git clone of Ciao at $ciaoroot has local changes" 1>&2
        exit 1
    fi
    if [ $# -gt 0 ]; then
        # Switch to REF: a branch (e.g., master), or a tag (a snapshot
        # or a release, whose ciao.lock pins the other bundles)
        ref="$1"
        normal_message "switching Ciao to $ref"
        if ! git -C "$ciaoroot" fetch -q --tags origin; then
            echo "ERROR: cannot fetch the updates of Ciao (git fetch in $ciaoroot)" 1>&2
            exit 1
        fi
        if git -C "$ciaoroot" show-ref -q --verify "refs/remotes/origin/$ref"; then
            git -C "$ciaoroot" checkout -q "$ref" && \
                git -C "$ciaoroot" pull -q --ff-only
        elif git -C "$ciaoroot" show-ref -q --verify "refs/tags/$ref"; then
            git -C "$ciaoroot" checkout -q --detach "$ref"
        else
            echo "ERROR: $ref is neither a branch nor a tag of the origin of Ciao" 1>&2
            exit 1
        fi || {
            echo "ERROR: cannot switch the git clone of Ciao at $ciaoroot to $ref (local commits?)" 1>&2
            exit 1
        }
    elif ! git -C "$ciaoroot" symbolic-ref -q HEAD > /dev/null; then
        at=`git -C "$ciaoroot" describe --tags --exact-match 2>/dev/null || git -C "$ciaoroot" rev-parse --short HEAD`
        echo "ERROR: Ciao is at $at, not on a branch: use 'ciao-boot.sh update REF' (e.g., master, or a snapshot/NAME or vX.Y.Z tag)" 1>&2
        exit 1
    else
        normal_message "updating Ciao (git pull --ff-only)"
        if ! git -C "$ciaoroot" pull -q --ff-only; then
            echo "ERROR: cannot update the git clone of Ciao at $ciaoroot (local commits?)" 1>&2
            exit 1
        fi
    fi
    # The rest is done by the new version of this script (the steps of
    # an update may change from one version to the next): every later
    # version must accept 'update --after-switch'.  Exit before reading
    # more of this file, which git may have just replaced.
    "$ciaoroot"/ciao-boot.sh update --after-switch
    exit $?
}

# 'update --after-switch' (internal, run by the 'update' of the
# previous version): the rest of 'update', once Ciao itself is at its
# new commit.  The downloaded bundles ('ciao-boot.sh fetch') are moved
# to their new commits before anything is built: the new Ciao may not
# compile their old versions.
cmd_update_after_switch() {
    # Rebuild the bootstrap (the builder) from the new sources
    "$ciaoroot"/ciao-boot.sh boot-build || exit 1
    # Move the downloaded bundles to the commits in ciao.lock (or to
    # their master branch), without building them
    boot_builder_update --no-build || exit 1
    # Build and install everything
    "$ciaoroot"/ciao-boot.sh local-install || exit 1
    # Record that the bundles are up to date with this commit of Ciao
    # (else the next 'ciao update' builds them all again)
    boot_builder_update --record-only
}

# 'ciao update' with the boot builder, for the bundles downloaded into
# the root (the top workspace of the boot builder, see build_car.sh)
boot_builder_update() { # OPTS
    local ciaopath="$ciaoroot"
    case "`uname -s`" in
        MINGW*) ciaopath=`cygpath -w "$ciaoroot"` ;;
    esac
    CIAOPATH="$ciaopath" eng_name=$eng_name eng_cfg=`boot_eng_cfg` \
        autoboot_exec "$boot_builddir" "$builddir" "$builder_mod" update "$@"
}

# ---------------------------------------------------------------------------
# Main

# Parse the first argument as $cmd. It replaces '-' by '_' in the
# name of the command.  Selects 'help' for '-h', '--help', or if no
# command is specified.
cmd="$1"
if [ -z "$cmd" ]; then
    # (no command, use 'help')
    cmd="help"
elif [ x"$cmd" = x"-h" -o \
       x"$cmd" = x"--help" ]; then
    cmd="help"
    shift
else
    shift
fi
cmd=`echo "$cmd" | sed -e s:-:_:g`

# Select $boot_if_missing for the given $cmd: whether it builds the
# bootstrap when it is missing (else it stops, see autoboot_autobuild);
# boot-build and boot-rebuild always build it
case "$cmd" in
    help|help_all|configure|full_install|local_install|global_install|get|boot_build|boot_rebuild)
        boot_if_missing=yes
        ;;
    *)
        boot_if_missing=no
        ;;
esac
# Replace help->help_boot
case "$cmd" in
    help|help_all)
        cmd="$cmd"_boot
        ;;
esac

# If the command may build the bootstrap, pre-fetch configuration
# options for bootstrap compilation from the command line arguments.
if [ x"$boot_if_missing" = x"no" ]; then
    true
else
    scan_bootstrap_opts "$@"
fi

# Execute the command
case "$cmd" in
    # Special commands implemented in this script
    boot_build|boot_rebuild|boot_clean|emergency_clean)
        eval cmd_"$cmd"
        ;;
    boot_promote)
        cmd_boot_promote "$@"
        ;;
    update)
        cmd_update "$@"
        ;;
    # Actions implemented in ciao_builder; it exits with status 70 when
    # it cannot be assembled from its parts (see
    # internals:exit_unassembled/0), e.g., hooks compiled against
    # another interface of one of its modules: then the bootstrap is
    # brought up to date (boot-build) and it is run again (once)
    *)
        st=0
        eng_name=$eng_name eng_cfg=`boot_eng_cfg` \
            autoboot_exec "$boot_builddir" "$builddir" "$builder_mod" "$cmd" "$@" || st=$?
        if [ $st -eq 70 ]; then
            echo "Note: the bootstrap ciao_builder was compiled against other libraries, rebuilding it" 1>&2
            "$ciaoroot"/ciao-boot.sh boot-build
            eng_name=$eng_name eng_cfg=`boot_eng_cfg` \
                autoboot_exec "$boot_builddir" "$builddir" "$builder_mod" "$cmd" "$@"
        else
            exit $st
        fi
esac

