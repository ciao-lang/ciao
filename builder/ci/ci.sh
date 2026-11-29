#!/bin/bash
# The CI jobs that build a distribution, as named steps (run from the
# root of a Ciao source tree)

usage() {
    cat <<'EOF'
Usage: builder/ci/ci.sh JOB [STEP | --steps]

Run the steps of JOB in order, or only STEP, or list the steps.

Jobs:
  dist-minciao        the core system
  dist-devenv         the development environment, with its manuals
                      and the wasm bundles (needs emcc on the PATH)
  dist-devenv-nodocs  the development environment, without manuals

Environment:
  CIAO_CI_ARCH        i686: a 32-bit build (default: the host's)
EOF
}

set -e

# The steps of each job
steps_of() {
    case "$1" in
        dist-minciao)       echo "boot-build configure build install" ;;
        dist-devenv)        echo "boot-build fetch configure build install wasm-install" ;;
        dist-devenv-nodocs) echo "boot-build fetch configure build install" ;;
        *) return 1 ;;
    esac
}

# The configure options of each job
config_of() {
    case "$1" in
        dist-minciao)       echo "" ;;
        dist-devenv)        echo "--ciaopp:lite=yes" ;;
        dist-devenv-nodocs) echo "--with-docs=no --ciaopp:lite=yes" ;;
    esac
}

archopts() {
    if [ "$CIAO_CI_ARCH" = i686 ]; then echo "--core:m32=yes"; fi
}

run_step() { # job step
    case "$2" in
        boot-build)
            ./ciao-boot.sh boot-build $(archopts) ;;
        fetch)
            ./ciao-boot.sh fetch devenv
            if [ "$1" = dist-devenv ]; then
                ./ciao-boot.sh fetch ciaowasm ciao_playground exfilter website
            fi ;;
        configure)
            ./ciao-boot.sh configure $(archopts) $(config_of "$1") ;;
        build)
            ./ciao-boot.sh build ;;
        install)
            ./ciao-boot.sh install ;;
        wasm-install)
            eval "$(build/bin/ciao-env --sh)" # (PATH, etc.)
            ciao wasm:install --all ;; # (ciao_playground, website, and other bundles)
    esac
}

JOB=$1
STEPS=$(steps_of "$JOB") || { usage; exit 1; }
case "$2" in
    "")
        for s in $STEPS; do
            echo "== $JOB: $s"
            run_step "$JOB" "$s"
        done ;;
    --steps)
        echo "$STEPS" ;;
    *)
        case " $STEPS " in
            *" $2 "*) run_step "$JOB" "$2" ;;
            *) echo "ERROR: $JOB has no step $2 (steps: $STEPS)" >&2; exit 1 ;;
        esac ;;
esac
