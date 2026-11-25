#!/bin/bash
# Automated Tests (for Ciao developers)
# Author: Jose F. Morales

# Physical directory where the script is located
_base=$(e=$0;while test -L "$e";do d=$(dirname "$e");e=$(readlink "$e");\
        cd "$d";done;cd "$(dirname "$e")";pwd -P)

# ---------------------------------------------------------------------------
# Imports

old_dir=`pwd`; cd "$_base/../.."; ciaoroot=`pwd`; cd "$old_dir"; old_dir=
builder_src=$ciaoroot/builder/src
source "$builder_src"/compat.bash
source "$builder_src"/config.bash
source "$builder_src"/archdump.bash

# ---------------------------------------------------------------------------

trap 'exit -1' SIGINT

# ---------------------------------------------------------------------------

# (a failure of a build is a failure of the tests; the tests after the
# build run all, and fail if any fails)
fulltests() {
    testcomp || return 1
    postbuildtests
}

# The tests that need a built system (oc:build)
postbuildtests() {
    local rc=0
    "$bin_dir"/ciao oc:bench briefcompareemu || rc=1
    testinccomp || rc=1
    "$bin_dir"/ciao oc:build-comp-js || rc=1 # for testing JS backend
    do_tests runexec runexec || rc=1
    do_common check || rc=1
    return $rc
}

testinccomp() {
    "$bin_dir"/ciao --stats oc:inc
}

testcomp() {
    "$bin_dir"/ciao --stats oc:build-comp || return 1
    # Next is for ciaodump-oc, required in oc:bench
    "$bin_dir"/ciao oc:build-loader || return 1
    "$bin_dir"/ciao oc:build-cmds || return 1
}

do_common() {
    local ACTION=$1
    local rc=0
    case ${ACTION} in
        check) ;;
        eval) ;;
        *) "$bin_dir"/ciao oc:bench ${ACTION}emu || rc=1 ;;
    esac
    do_tests checkexec ${ACTION}exec || rc=1
    do_tests checkmod ${ACTION}mod || rc=1
    do_tests mtsys mtsys-${ACTION}mod-ciao2 || rc=1
    do_tests mtsys mtsys-${ACTION}mod-ciao3 || rc=1
    do_tests_improlog ${ACTION}-all || rc=1
    do_tests_js_backend ${ACTION}-all || rc=1
    return $rc
}

# ---------------------------------------------------------------------------
# Miscellaneous routines
# TODO: share with oc_builder.bash

# Dump emulator loop size for ciaoloader_testing

VERNAME="testing"
versuf="_${VERNAME}"

loader_testing="${cache_dir}/bin/ciaoloader${versuf}"

emusize() {
    objdump -d ${loader_testing}.car/objs/arch | funcsize${versuf} | grep wam__2
}

# Dump native code and emulator loop size for a given executable
exe_info() {
    echo all native code size: `stat ${1}.car/objs/arch -c "%s"` bytes
    echo emulator loop size: `objdump -d ${1}.car/objs/arch | funcsize${versuf} | grep wam__2`
}

# Rewrite input using Prolog comments 
comment() {
    while read x; do echo "% ${x}"; done
}

# ---------------------------------------------------------------------------
# Perform a set of tests

# test ${1} has property ${2}
has_prop() {
    local i
    local what
    local props
    what=${1}
    props=${2}
    test -r ${props} || return 1
    for i in `cat ${props}`; do
        if [ ${i} == ${what} ]; then
            return 0
        fi
    done
    return 1
}

# for each test in the tests directory:
#     do action ${2} if the tests has property ${1}
do_tests() {
    local i
    local what
    local action
    local rc=0
    what=$1
    action=$2
    pushd "$ciaoroot"/bndls/testsuite/suite > /dev/null
    for i in *; do
        test -d $i || continue
        has_prop ${what} ${i}/PROPS || continue
        pushd ${i} > /dev/null
        "$bin_dir"/ciao oc:bench ${action} ${i} || rc=1
        popd > /dev/null
    done
    popd > /dev/null
    return $rc
}

# ImProlog tests/benchmarks (based on the shoot-out game)
do_tests_improlog() { # [Args]
    pushd "$ciaoroot"/bndls/testsuite/shootout-c > /dev/null
    ${builder_src}/tests_improlog.bash "$@"
    popd > /dev/null
}

# emugen (non optim_comp version)
do_tests_emugen() { # [Args]
    pushd "$ciaoroot"/core/engine > /dev/null
    ${builder_src}/tests_emugen.bash "$@"
    popd > /dev/null
}

# mtypes
do_tests_mtypes() { # [Args]
    pushd "$ciaoroot"/bndls/testsuite/mtypes > /dev/null
    ${builder_src}/tests_mtypes.bash "$@"
    popd > /dev/null
}

# lpdoc
do_tests_lpdoc() { # [Args]
    pushd "$ciaoroot"/bndls/testsuite/lpdoc > /dev/null
    ${builder_src}/tests_lpdoc.bash "$@"
    popd > /dev/null
}

# Javascript backend tests/benchmarks
do_tests_js_backend() { # [Args]
    ${builder_src}/tests_js_backend.bash "$@"
}

# multisystem tests
do_tests_mtsys() { # [Args]
    ${builder_src}/tests_mtsys.bash "$@"
}

# ---------------------------------------------------------------------------
# Abstract machine minimization tests

sabsmach_min_test() {
    local prg
    prg=$1
    [ -z ${prg} ] && return 1
    cache_dir=$ciaoroot/bndls/testsuite/sabsmach_min/cache
    mkdir -p ${cache_dir}

    echo "Compiling under alternative cache using dead info (static exec)"
    "$bin_dir"/ciao oc:comp-testing --bootstrap ${prg}-stat ${prg}
    "$bin_dir"/ciao oc:car-clean ${prg}-stat.car
    "$bin_dir"/ciao oc:car-build ${prg}-stat.car
    exe_info ${prg}-stat
    "$bin_dir"/ciaodump-oc --file dectok ${prg}-stat.car/noarch > ${prg}-stat.dead
    head -1 ${prg}-stat.dead # Print bytecode size
#
    "$bin_dir"/ciao --cache-dir ${cache_dir} oc:clean-cache
    "$bin_dir"/ciao --cache-dir ${cache_dir} oc:comp-testing --dead ${prg}-stat.dead --bootstrap ${prg}-small ${prg}
    "$bin_dir"/ciao oc:car-clean ${prg}-small.car
    "$bin_dir"/ciao oc:car-build ${prg}-small.car
    exe_info ${prg}-small
    echo "Compiling under alternative cache using dead info (dynamic exec)"
    echo "(note: will not run unless a full absmach executes the external modules)"
    "$bin_dir"/ciao oc:comp-testing --dynexec ${prg}-dyn ${prg}
    "$bin_dir"/ciaodump-oc --file dectok ${prg}-dyn > ${prg}-dyn.dead
    head -1 ${prg}-dyn.dead # Print bytecode size
#
    "$bin_dir"/ciao --cache-dir ${cache_dir} oc:clean-cache
    "$bin_dir"/ciao --cache-dir ${cache_dir} oc:comp-testing --dead ${prg}-dyn.dead --bootstrap ${prg}-tiny ${prg}
    "$bin_dir"/ciao oc:car-clean ${prg}-tiny.car
    "$bin_dir"/ciao oc:car-build ${prg}-tiny.car
    exe_info ${prg}-tiny
}

# ---------------------------------------------------------------------------

sabsmach_min_clean() {
    [ -r ${1}-dyn ] && rm -f ${1}-dyn
    "$car_sh_dir"/build_car.sh delete "${1}-stat.car"
    "$car_sh_dir"/build_car.sh delete "${1}-small.car"
    "$car_sh_dir"/build_car.sh delete "${1}-tiny.car"
    rm -f ${1}-stat.dead
    rm -f ${1}-dyn.dead
}

# ---------------------------------------------------------------------------

sabsmach_min__all_compile() {
    for i in ${all}; do
        echo "======= COMPILING $i ======="
        sabsmach_min_test "$ciaoroot"/bndls/testsuite/sabsmach_min/${i}
    done
}

sabsmach_min__all_compile_and_clean() {
#all="hello/hello comp/comp"
    all="hello/hello comp/comp stream2/stream_dynamic_prolog stream2/stream_layered_prolog stream2/stream_naive_prolog"
#all=$(for i in oc/*.pl; do echo oc/$(basename $i .pl); done)
    for i in ${all}; do
        echo "======= COMPILING $i ======="
        sabsmach_min_test "$ciaoroot"/bndls/testsuite/sabsmach_min/${i}
        echo "======= CLEANING $i ======="
        sabsmach_min_clean "$ciaoroot"/bndls/testsuite/sabsmach_min/${i}
    done
}

sabsmach_min__all_clean() {
    rm -rf cache
    for i in ${all}; do
        echo "======= CLEANING $i ======="
        sabsmach_min_clean "$ciaoroot"/bndls/testsuite/sabsmach_min/${i}
    done
}

sabsmach_min__help() {
cat <<EOF
Usage: $(basename $0) [all-clean|all-compile|all-compile-and-clean]
EOF
}

sabsmach_min() {
    case $1 in
        all-clean) sabsmach_min__all_clean ;;
        all-compile) sabsmach_min__all_compile ;;
        all-compile-and-clean) sabsmach_min__all_compile_and_clean ;;
        *) sabsmach_min__help
    esac
}

# ---------------------------------------------------------------------------
# Abstract machine versions tests

sabsmach_vers__prepare_test() {
    OPTGRP=${1}
    OPTS=${2}

    echo "optgrp: ${OPTGRP}" >> ${outfile}
    echo "opt: ${OPTS}" >> ${outfile}

    cat <<EOF
---------------------------------------------------------------------------
Preparing test (options group: ${OPTGRP}, options: ${OPTS}) (date: `date`)
---------------------------------------------------------------------------
EOF
    cat "BUG: testing compiler and engine are not being used in evalmod, etc.! Add a flag to do eval with the testing system."
    # Regenerate the compiler and tools
    ABSMACH_OPTGRP=${OPTGRP} ABSMACH_OPTS=${OPTS} "$bin_dir"/ciao oc:clean-cache
    ABSMACH_OPTGRP=${OPTGRP} ABSMACH_OPTS=${OPTS} "$bin_dir"/ciao oc:build-comp-testing
    # Compile ciaodump-oc for testing
    # Compile ciaoloader for testing
    ABSMACH_OPTGRP=${OPTGRP} ABSMACH_OPTS=${OPTS} "$bin_dir"/ciao --stats oc:build-loader-testing && \
    ABSMACH_OPTGRP=${OPTGRP} ABSMACH_OPTS=${OPTS} "$bin_dir"/ciao oc:build-cmds-testing
}

sabsmach_vers__do_test() {
    OPTGRP=${1}
    OPTS=${2}
    cat <<EOF
---------------------------------------------------------------------------
Running test:  (options group: ${OPTGRP}, options: ${OPTS}) (date: `date`)
---------------------------------------------------------------------------
EOF
    ABSMACH_OPTGRP=${OPTGRP} ABSMACH_OPTS=${OPTS} emusize >> ${outfile}
    for t in 1 2 3; do
        echo "Try ${t}"
        echo "try: ${t}" >> ${outfile}
        ABSMACH_OPTGRP=${OPTGRP} ABSMACH_OPTS=${OPTS} do_tests evalexec evalexec >> ${outfile}
    done
}

GENERALOPTS=63
TAGOPTS=48

sabsmach_vers__help() {
    cat <<EOF
Usage: `basename $0` ACTION

Where ACTION is one of:

  clean                 Clean the results file
  summary [...]         Show summary of the results file
  all OPTGRP            Test all options for the option group OPTGRP
  single OPTGRP OPTS    Test the options OPTS for the option group OPTGRP

Values for OPTGRP:
   
  general               General absmach generation options (0-${GENERALOPTS})
  tags                  Tag scheme options (1-${TAGOPTS})
EOF
}

# Enumerate all options for a given option group
sabsmach_vers__opts() {
    OPTGRP=${1}
    case ${OPTGRP} in
        general)
            n=0
            while [ ${n} -le ${GENERALOPTS} ]; do
                echo ${n}
                n=$((${n}+1))
            done
            ;;
        tags)
            n=1
            while [ ${n} -le ${TAGOPTS} ]; do
                echo "tagscheme${n}"
                n=$((${n}+1))
            done
            ;;
    esac
}

sabsmach_vers__all() {
    OPTGRP=${1}
    for i in `sabsmach_vers__opts ${OPTGRP}`; do
        OPT="${i}"
        sabsmach_vers__prepare_test ${OPTGRP} ${OPT} && sabsmach_vers__do_test ${OPTGRP} ${OPT}
    done
}

sabsmach_vers__header() {
    system_info | comment >> ${outfile}
}

sabsmach_vers__summary() {
    # TODO: port python prototype to Prolog
    python2.4 "$_base"/summary.py $*
}

sabsmach_vers() {
    ensure_regression_dir
    outdir="${regression_dir}/sabsmach_vers/out"
    outfile="${outdir}/rep.txt"
    mkdir -p ${outdir}

    cmd=${1}
    shift
    case ${cmd} in
        clean) rm ${outfile} ;;
        summary) sabsmach_vers__summary $* ;;
        all) sabsmach_vers__header && sabsmach_vers__all $* ;;
        single) sabsmach_vers__header && sabsmach_vers__prepare_test $* && sabsmach_vers__do_test $* ;;
        *) sabsmach_vers__help
    esac
}

# ---------------------------------------------------------------------------

action=$1
shift

do_help() {
    cat <<EOF
Usage: tests.bash ACTION ...

Where ACTION is one of:

    full
    comp
    postbuild
    inccomp
    runexecs
    check
    eval
    briefcompare
    compare
    save

Or other specific testing sub-framework:
    mtsys [...]
    improlog [...]
    emugen [...]
    mtypes [...]
    js-backend [...]
    lpdoc [...]
    sabsmach-min [...]
    sabsmach-vers [...]
    (there may be more under each bundle .hooks.pl files)

See $0 code or builder documentation for details.
EOF
}

case ${action} in
    full) fulltests ;;
    comp) testcomp ;;
    postbuild) postbuildtests ;;
    inccomp) testinccomp ;;
#
    runexecs) do_tests runexec runexec ;;
    check) do_common check "$@" ;;
#
    eval) do_common eval "$@" ;;
#
    briefcompare) do_common briefcompare "$@" ;;
    compare) do_common compare "$@" ;;
    save) do_common save "$@" ;;
# Other specific tests
# TODO: add a TESTKIND property for each test so that the interface can be shared
    mtsys) do_tests_mtsys "$@" ;;
    improlog) do_tests_improlog "$@" ;;
    emugen) do_tests_emugen "$@" ;;
    mtypes) do_tests_mtypes "$@" ;;
    js-backend) do_tests_js_backend "$@" ;;
    lpdoc) do_tests_lpdoc "$@" ;;
#
    sabsmach-min)      sabsmach_min "$@" ;;
    sabsmach-vers)     sabsmach_vers "$@" ;;
    *)                 do_help; exit -1 ;;
esac

