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
#   autoboot_build_or_fail
#   autoboot_promote_ready
#   autoboot_promote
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
# stage 2, and copies the stage where the stages end to stage F, also
# in 'builddir'/tmpcomp (see get_stageFdir).

# Location of the executable for 'mainmod' in 'builddir': a program of
# the car of stage F
get_mainexec() { # builddir mainmod
    echo "`get_stageFdir "$1"`/`basename "$2"`.sta"
}

# Location of the temporary compilers of the boot in 'builddir'
get_tmpcompdir() { # builddir
    printf "$1/tmpcomp"
}

# The mark of a checked stage F in 'builddir': written by a boot that
# started with no stages and reached a fixpoint, removed by any other
# boot (see autoboot_build); boot-promote needs it
get_okfile() { # builddir
    printf "%s/ok" "`get_tmpcompdir "$1"`"
}

# Location of the build directory of stage N (N >= 1, or F) in
# 'builddir'
get_stagebuilddir() { # builddir N
    printf "`get_tmpcompdir "$1"`/stage$2"
}

# Location of the car of stage N (N >= 2, or F) in 'builddir' (see
# autoboot_build_stages)
get_stagedir() { # builddir N
    check_eng_name get_stagedir
    printf "`get_stagebuilddir "$1" "$2"`/eng/$eng_name"
}

# Location of the car of stage 2 in 'builddir'
get_stage2dir() { # builddir
    get_stagedir "$1" 2
}

# Location of the car of stage F in 'builddir', the final stage: a copy
# of the stage where the stages end (see autoboot_copy_stageF), the
# engine that runs 'mainmod', and its ciaoc (its cache, that of its own
# build directory, holds what the boot and the boot builder compile
# with it, see stage_update_cache; the builder runs that ciaoc with the
# headers of the configured engine, so it compiles into the cache of
# the build, see cpx_process.pl)
get_stageFdir() { # builddir
    get_stagedir "$1" F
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

# Check that the bootstrap ('mainmod', stage F and the boot engine)
# exists; if it does not, build it when $boot_if_missing is yes, else
# stop with no_bootstrap_error
autoboot_autobuild() { # bootbuilddir builddir mainmod (requires: $boot_if_missing)
    local mainexec=`get_mainexec "$2" "$3"`

    if [ -f "$mainexec" ] && \
       build_car exists_exec "`get_stageFdir "$2"`" && \
       build_car exists_exec "`get_bootengdir "$1"`"; then
        return # Bootstrap is ready
    fi

    if [ x"$boot_if_missing" = x"no" ]; then
        # TODO: detect (mark) in builddir if bootstrap
        #   compilation failed or it is just missing
        no_bootstrap_error
        exit 1
    fi
    autoboot_build_or_fail "$1" "$2" "$3"
}

# Build the bootstrap (see autoboot_build), or stop with
# failed_bootstrap_error
autoboot_build_or_fail() { # bootbuilddir builddir mainmod
    if autoboot_build "$1" "$2" "$3"; then
        true
    else
        failed_bootstrap_error
    fi
}

# Build 'mainmod': the boot engine in 'bootbuilddir', then the stages
# and stage F in 'builddir', and 'mainmod'
autoboot_build() { # bootbuilddir builddir mainmod
    local bootbuilddir="$1"
    local builddir="$2"
    local mainname=`basename "$3"`
    local okfile=`get_okfile "$builddir"`
    local scratch=yes
    local d
    for d in "`get_tmpcompdir "$builddir"`"/stage*; do
        if [ -d "$d" ]; then scratch=no; fi
    done
    rm -f "$okfile"
    boot_cmd_message "building [boot]"
    local bootengdir=`get_bootengdir "$bootbuilddir"`
    boot_normal_message "compiling $eng_name (stage 1)"
    build_car clone_boot "`dirname "$boot_ciaoc"`" "$bootengdir"
    # (and the engine flags and options of the seed, for a stage F that
    # is stage 1, see autoboot_eng_config_changes and nativelink__car)
    local f
    for f in src/eng_config.pl src/eng_opts.pl; do
        if [ -f "`dirname "$boot_ciaoc"`/$f" ]; then
            cp "`dirname "$boot_ciaoc"`/$f" "$bootengdir/$f" || return 1
        fi
    done
    build_boot_engine "$bootengdir" || return 1
    stage_update_cache "$builddir" 1 "$bootengdir" "$boot_ciaoc" || return 1
    #
    autoboot_build_stages "$bootengdir" "$builddir" || return 1
    local stageFdir=`get_stageFdir "$builddir"`
    #
    # mainmod, a program of the car of stage F (static, with no exec
    # header, against the boot archive of that car), made by its ciaoc:
    # static, so that it does not depend on the libraries that it
    # compiles; only the bootstrap 'ciaoc' runs on the boot engine
    boot_normal_message "compiling $mainname (command) [using ciaoc (stage F)]"
    run_exec_boot "$stageFdir" "$stageFdir/ciaoc.sta" $boot__CIAOC_OPTS -x --car -o "$stageFdir" --absmach "$stageFdir" "$3" || return 1
    #
    if [ x"$scratch" = x"yes" ]; then : > "$okfile"; fi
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
# bootstrap, ciaoengine_config_bootstrap.pl, see stage_eng_car), a car
# of its own, apart from the configured engine
# ($builddir/eng/$eng_name); and then ciaoc compiled by the bootstrap
# 'ciaoc', a program of that car (as the bootstrap car, ciaoc.sta
# against its boot archive); not compiled natively here (only when it
# differs from stage 1, see autoboot_build_stages)
autoboot_build_stage2() { # bootengdir builddir
    local bootengdir="$1"
    local builddir="$2"
    local engcar=`get_stage2dir "$builddir"`
    mkdir -p "$builddir/cache" # (for out-of-tree builds)
    stage_car 2 "$bootengdir" "$boot_ciaoc" "$engcar"
}

# The stages in 'builddir', each compiled by the ciaoc of the stage
# before into the cache of that stage's build directory (see
# internals:update_cache_dir/0), kept while that ciaoc is the same (see
# stage_update_cache), until the cars of two consecutive stages are
# equal (see car_compare), at most 3 steps: step 1
# compares stage 2 with stage 1 (the seed's car; equal when
# nothing changed since it was promoted), step 2 stage 3 with stage 2
# (equal when the compiler emits the same code as the seed), step 3
# stage 4 with stage 3 (it must be equal: else the compiler does not
# reach a fixpoint and the boot fails); the earlier stage of the equal
# pair is copied to stage F; a stage is compiled natively (with the
# boot options, cfg BOOT) only when it runs: at step 1, stage F is stage
# 1, the boot engine (the seed's C, already compiled) with the
# bootstrap 'ciaoc'; stage 2 is compiled natively only when it differs
# from stage 1
autoboot_build_stages() { # bootengdir builddir
    local bootengdir="$1"
    local builddir="$2"
    local prev
    local cur
    local n
    local next
    autoboot_build_stage2 "$bootengdir" "$builddir" || return 1
    if car_compare "`dirname "$boot_ciaoc"`" "`get_stage2dir "$builddir"`"; then
        boot_normal_message "stage 2 is equal to stage 1 (stage F: stage 1)"
        autoboot_copy_stageF "$builddir" 1 "$bootengdir" "$boot_ciaoc"
        return
    fi
    stage_native "`get_stage2dir "$builddir"`" || return 1
    n=2
    while [ $n -le 3 ]; do
        next=`expr $n + 1`
        prev=`get_stagedir "$builddir" $n`
        cur=`get_stagedir "$builddir" $next`
        stage_update_cache "$builddir" $n "$prev" "$prev/ciaoc.sta" || return 1
        stage_car $next "$prev" "$prev/ciaoc.sta" "$cur" || return 1
        if car_compare "$prev" "$cur"; then
            boot_normal_message "stage $next is equal to stage $n (stage F: stage $n)"
            autoboot_copy_stageF "$builddir" $n "$prev"
            return
        fi
        if [ $n -eq 3 ]; then
            cat >&2 <<EOF
ERROR: the compiler does not reach a fixpoint: stage 4 differs from
stage 3 (see diff -r of their cars in `get_tmpcompdir "$builddir"`)
EOF
            return 1
        fi
        stage_native "$cur" || return 1
        n=$next
    done
}

# The car 'engcar' of stage N (the engine module and ciaoc, without the
# native build), made by the ciaoc 'compciaoc' of the stage before, on
# its engine 'compengdir'
stage_car() { # N compengdir compciaoc engcar
    local prevn=`expr $1 - 1`
    boot_normal_message "compiling $eng_name (stage $1) [using ciaoc (stage $prevn)]"
    stage_eng_car "$2" "$3" "$4" || return 1
    boot_normal_message "compiling ciaoc (stage $1) [using ciaoc (stage $prevn)]"
    run_exec_boot "$2" "$3" $boot__CIAOC_OPTS -x --car -o "$4" --absmach "$4" "$ciaoroot/core/cmds/ciaoc.pl"
}

# The native build of the car of a stage 'engcar' (cfg BOOT)
stage_native() { # engcar
    build_car boot_init "$1"
    build_boot_engine "$1"
}

# Compare the cars of two stages (succeeds if equal): what ciaoc --car
# writes in them (for the engine, its C and headers and its boot
# archive, and ciaoc), the files of the bootstrap (autoboot_seed_files),
# not what the native build adds (missing in either: not equal)
car_compare() { # car1 car2
    local f
    for f in $autoboot_seed_files; do
        cmp -s "$1/$f" "$2/$f" || return 1
    done
}

# The cache of stage N in 'builddir', into which the ciaoc 'ciaoc' on
# the engine car 'engcar' compiles: kept when its stamp is that of this
# ciaoc (the same compiler, engine included, see stage_stamp), else made
# empty, and the stamp written
stage_update_cache() { # builddir N engcar ciaoc
    local d=`get_stagebuilddir "$1" "$2"`
    local stamp
    stamp=`stage_stamp "$3" "$4"` || return 1
    if [ -d "$d/cache" ] && [ -f "$d/cache.stamp" ] && \
       [ x"`cat "$d/cache.stamp"`" = x"$stamp" ]; then
        return 0
    fi
    rm -f "$d/cache.stamp"
    stage_reset_cache "$1" "$2" || return 1
    printf "%s\n" "$stamp" > "$d/cache.stamp"
}

# The stamp of the ciaoc 'ciaoc' on the engine car 'engcar': checksums
# of 'ciaoc' and of the files that the stage made in the car
# (autoboot_seed_files), except its programs (.sta)
stage_stamp() { # engcar ciaoc
    local f
    local files=
    [ -f "$2" ] || return 1
    for f in $autoboot_seed_files; do
        case "$f" in *.sta) ;; *) files="$files $f" ;; esac
    done
    ( cd "$1" && cksum $files ) | cksum || return 1
    cksum < "$2"
}

# Make empty the cache of stage N in 'builddir' (the files that its
# ciaoc compiled: .po, .itf, .asr, and the objects and glue of foreign
# code), creating it if needed; it fails if a directory is there
stage_reset_cache() { # builddir N
    local c="`get_stagebuilddir "$1" "$2"`/cache"
    if [ -d "$c" ]; then
        rm -f "$c"/*
        rmdir "$c" || return 1
    fi
    mkdir -p "$c"
}

# The C and boot archive of the engine of a stage in its car 'engcar',
# made by the ciaoc 'compciaoc' of the stage before (on its engine
# 'compengdir'): the engine module is compiled with the engine flags of
# the bootstrap (ciaoengine_config_bootstrap.pl, those of its C) in
# ciaoengine_config_auto.pl, copied with its time (so the engine module
# is compiled again in a stage's cache only when that file changes),
# and then left as it was (with its time; none if there was none), as
# configure wrote it for the build; the flags it was compiled with are
# kept in the car, src/eng_config.pl (see autoboot_eng_config_changes)
# (the ciaoc of a stage compiles into the cache of its own build
# directory, so nothing of the build is compiled with the bootstrap
# flags)
stage_eng_car() { # compengdir compciaoc engcar
    local engdir="$ciaoroot/core/engine"
    local auto="$engdir/ciaoengine_config_auto.pl"
    local ref="$engdir/ciaoengine_config_bootstrap.pl"
    local saved=""
    local st=0
    if [ -f "$auto" ]; then
        saved=`mktemp "${TMPDIR:-/tmp}/ciao_config_auto.XXXXXX"` || return 1
        if ! cp -p "$auto" "$saved"; then
            rm -f "$saved"
            return 1
        fi
    fi
    if cmp -s "$ref" "$auto" || cp -p "$ref" "$auto"; then
        run_exec_boot "$1" "$2" $boot__CIAOC_OPTS -x --car --emit c -o "$3" "$engdir/$eng_name.pl" && \
            cp "$auto" "$3/src/eng_config.pl" || st=1
    else
        echo "ERROR: cannot copy $ref to $auto (the engine module of a stage must be compiled with it)" 1>&2
        st=1
    fi
    if [ x"$saved" = x"" ]; then
        rm -f "$auto"
    else
        if cmp -s "$saved" "$auto" || cp -p "$saved" "$auto"; then
            rm -f "$saved"
        else
            echo "ERROR: cannot restore $auto (saved in $saved)" 1>&2
            st=1
        fi
    fi
    return $st
}

# Stage F in 'builddir': a copy of the car 'stagecar' of the stage
# where the stages end, with its ciaoc 'ciaoc' (by default the one in
# that car; for stage 1, the bootstrap 'ciaoc', which is not in its car),
# replaced only when that car or that ciaoc differs from it (the
# programs of stage F, e.g., the boot builder, are not part of the
# stage: they are left, and compiled again by its ciaoc); its cache is
# kept while its ciaoc is the same (see stage_update_cache), and when
# made empty it starts as a copy of the cache of that stage N (the same
# ciaoc and engine: the same stamp)
autoboot_copy_stageF() { # builddir N stagecar [ciaoc]
    if [ x"$1" = x"" ] || [ x"$2" = x"" ] || [ x"$3" = x"" ]; then
        echo "INTERNAL ERROR: missing argument in autoboot_copy_stageF" 1>&2
        exit 1
    fi
    local fcar=`get_stageFdir "$1"`
    local ciaoc="${4:-$3/ciaoc.sta}"
    if [ -d "$fcar" ]; then
        if ! stage_copy_same "$1" "$2"; then
            build_car delete "$fcar" || return 1
        fi
    fi
    if [ ! -d "$fcar" ]; then
        mkdir -p "`get_stagebuilddir "$1" F`/eng"
        build_car copy "$3" "$fcar" || return 1
        if [ ! -f "$fcar/ciaoc.sta" ]; then cp "$ciaoc" "$fcar/ciaoc.sta" || return 1; fi
    fi
    stage_update_cache "$1" F "$fcar" "$fcar/ciaoc.sta" || return 1
    stage_seed_cache "$1" "$2" F
}

# The cache of stage M in 'builddir', when empty, filled with a copy (with
# times) of the cache of stage N if their stamps are the same
stage_seed_cache() { # builddir N M
    local from=`get_stagebuilddir "$1" "$2"`
    local to=`get_stagebuilddir "$1" "$3"`
    [ -f "$from/cache.stamp" ] && cmp -s "$from/cache.stamp" "$to/cache.stamp" || return 0
    [ x"`ls -A "$to/cache"`" = x"" ] || return 0
    [ x"`ls -A "$from/cache"`" = x"" ] && return 0
    cp -p "$from/cache"/* "$to/cache/"
}

# Whether stage F in 'builddir' is a copy of stage N (see
# autoboot_copy_stageF): their stamps are the same (the files of the
# bootstrap and the ciaoc, see stage_stamp; that of stage N is of this
# boot, and that of stage F of when it was copied, as only its programs,
# which are not stamped, are added to it); what the C compiler makes
# from those files is taken to be the same
stage_copy_same() { # builddir N
    cmp -s "`get_stagebuilddir "$1" "$2"`/cache.stamp" "`get_stagebuilddir "$1" F`/cache.stamp"
}

# Remove stage N (N >= 1, or F) in 'builddir': its car, its cache, and
# then its directories (they must be empty)
autoboot_clean_stage() { # builddir N
    local d=`get_stagebuilddir "$1" "$2"`
    [ -d "$d" ] || return 0
    build_car delete "$d/eng/$eng_name" || return 1
    if [ -d "$d/cache" ]; then
        rm -f "$d/cache"/* # (see stage_reset_cache)
        rmdir "$d/cache" || return 1
    fi
    rm -f "$d/cache.stamp"
    if [ -d "$d/eng" ]; then rmdir "$d/eng" || return 1; fi
    rmdir "$d"
}

# Remove the cars of the stages (stage 1 too) and stage F in 'builddir'
# (made by the boot, see autoboot_build)
autoboot_clean_stages() { # builddir
    if [ x"$1" = x"" ]; then
        echo "INTERNAL ERROR: missing argument in autoboot_clean_stages" 1>&2
        exit 1
    fi
    local tmpcomp=`get_tmpcompdir "$1"`
    local d
    local n
    if [ -d "$tmpcomp" ]; then
        for d in "$tmpcomp"/stage*; do
            [ -d "$d" ] || continue
            n=`basename "$d" | sed 's/^stage//'`
            autoboot_clean_stage "$1" "$n" || return 1
        done
        rm -f "`get_okfile "$1"`"
        rmdir "$tmpcomp" || return 1
    fi
}

# ---------------------------------------------------------------------------
# Promotion

# The files of the bootstrap car (relative to it), as a stage makes
# them (see stage_car)
autoboot_seed_files="ciaoc.sta ciaoengine.boot src/wamloop.c src/eng_info_mk src/eng_info_sh src/eng_config.pl src/eng_opts.pl include/ciao/instrdefs.h include/ciao/absmachdef.h"

# Whether stage F in 'builddir' can be promoted: 0 if so; 2 (with a
# message) if it is the bootstrap already (then the mark is removed);
# 1 (with an error) if there is no mark (see get_okfile) or a file is
# missing
autoboot_promote_ready() { # builddir
    local okfile=`get_okfile "$1"`
    local fcar=`get_stageFdir "$1"`
    local seed=`dirname "$boot_ciaoc"`
    local f
    local same=yes
    if [ ! -f "$okfile" ]; then
        cat >&2 <<EOF
ERROR: no checked stage F to promote: run ./ciao-boot.sh boot-rebuild
(a boot from scratch that reaches a fixpoint), then boot-promote
EOF
        return 1
    fi
    for f in $autoboot_seed_files; do
        if [ ! -f "$fcar/$f" ]; then
            echo "ERROR: missing $fcar/$f" 1>&2
            return 1
        fi
        cmp -s "$fcar/$f" "$seed/$f" || same=no
    done
    if [ x"$same" = x"yes" ]; then
        boot_normal_message "stage F is the bootstrap: nothing to promote"
        rm -f "$okfile"
        return 2
    fi
    return 0
}

# Whether the engine flags of stage F in 'builddir' (src/eng_config.pl,
# those its engine module was compiled with, see stage_eng_car) are not
# those of the bootstrap (or it does not say them): 0 (and they are
# shown) if so
autoboot_eng_config_changes() { # builddir
    local new="`get_stageFdir "$1"`/src/eng_config.pl"
    local old="`dirname "$boot_ciaoc"`/src/eng_config.pl"
    [ -f "$old" ] && cmp -s "$old" "$new" && return 1
    echo "The engine flags of stage F change:"
    grep -v '^%' "$new" | sed 's/^/  /'
    return 0
}


# Promote stage F in 'builddir' (see autoboot_promote_ready): the files
# of the bootstrap car backed up to core/bootstrap/backup/ciaoc.car-DATE,
# replaced by those of stage F; then the stages (and the mark) removed
autoboot_promote() { # builddir
    local fcar=`get_stageFdir "$1"`
    local seed=`dirname "$boot_ciaoc"`
    local backup="`dirname "$seed"`/backup/ciaoc.car-`date +%Y%m%d%H%M%S`"
    local f
    for f in $autoboot_seed_files; do
        if [ -f "$seed/$f" ]; then
            mkdir -p "`dirname "$backup/$f"`" || return 1
            cp -p "$seed/$f" "$backup/$f" || return 1
        fi
    done
    for f in $autoboot_seed_files; do
        cp "$fcar/$f" "$seed/$f" || return 1
    done
    autoboot_clean_stages "$1" || return 1
    boot_normal_message "bootstrap promoted (the previous one in $backup)"
}

# Check the bootstrap (see autoboot_autobuild) and execute the compiled
# 'mainmod'
autoboot_exec() { # bootbuilddir builddir mainmod [ARGS]
    local bootbuilddir="$1"
    local builddir="$2"
    local mainmod="$3"
    local mainexec=`get_mainexec "$builddir" "$mainmod"`
    shift 3
    autoboot_autobuild "$bootbuilddir" "$builddir" "$mainmod"
    run_exec_boot "`get_stageFdir "$builddir"`" "$mainexec" "$@"
}

