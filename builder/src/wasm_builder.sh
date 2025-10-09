#!/bin/sh

# Helper build script for ciaowasm-enabled bundles (wasm:install)

# ---------------------------------------------------------------------------

# Physical directory where the script is located
_base=$(e=$0;while test -L "$e";do d=$(dirname "$e");e=$(readlink "$e");\
      cd "$d";done;cd "$(dirname "$e")";pwd -P)

set -e

# ---------------------------------------------------------------------------

ciaoroot=$_base/../.. # TODO: only works for monorepo!

has_bundle() {
    ciao info "$1" > /dev/null 2>&1
}

# # TODO: unused
# bundle_dir() {
#     ciao info "$1" | sed -n '/src:/s/^[[:space:]]*src:[[:space:]]*//p' 
# }
# Resolve bundles' name
resolve_bundles() {
    for i in "$@"; do
        ciao info "$i" | sed -n '1s/^\([^:]*\):.*$/\1/p'
    done
}

# (Note: Use builder/etc/publish-bundle.sh to publish directly to ciao-lang.org)
# This will install all the bundles that contains a playground/ directory
get_extra_bundles() {
    if has_bundle "ciao_playground"; then
        extra_bundles=`ciao custom_run ciao_playground list_playgrounds`
    else
        extra_bundles=""
    fi
}

get_root_bundles() {
    # TODO: ad-hoc
    root_bundles="ciao_playground builder website lpdoc exfilter ciaopp typeslib"
    root_bundles="ciaowasm core $(filter_available $root_bundles)"
}

# Filter available bundles
filter_available() {
    for x in "$@"; do
        if has_bundle "$x"; then
            printf "%s\n" "$x"
        fi
    done
}

check_bundle() { # bundle
    if ! has_bundle "$1"; then
        cat <<EOF
ERROR: Cannot locate the '$1' bundle.

Make sure that Ciao is installed and this bundle enabled and
activated.

EOF
        exit 1
    fi
}

# ---------------------------------------------------------------------------
# Check 3rd party tools

# From Major.Minor.Patch version to integer (for numeric checking)
version_to_int() {
    IFS=. read -r major minor patch <<EOF
$1
EOF
    printf "%03d%03d%03d\n" "$major" "$minor" "$patch"
}

check_version() { # tool current required
    if [ $(version_to_int "$2") -lt $(version_to_int "$3") ]; then
        echo "ERROR: required $1 version $3 (found $2)"
        exit 1
    fi
}

node_required() {
    echo "24.1.0"
}
node_get_version() {
    node -v 2>/dev/null | sed 's/^v//'
}
node_missing() {
    cat <<EOF
Please install node (https://nodejs.org).
EOF
}

emcc_required() {
    echo "4.0.9"
}
emcc_get_version() {
    printf '%s\n' "$(emcc --version 2>/dev/null)" | awk 'match($0, /[0-9]+(\.[0-9]+)*/) { print substr($0, RSTART, RLENGTH); exit }'
}
emcc_missing() {
    cat <<EOF
Please install and activate emscripten:

  https://emscripten.org/docs/getting_started/downloads.html

Make sure that your installation is enabled in your current shell with:

  # (from your emsdk directory)
  source ./emsdk_env.sh
EOF
}

check_tool() { # tool_cmd_name
    cmd=$1
    required_version=$("$1"_required)
    if ! [ -x "$(command -v $1)" ]; then
        cat <<EOF
ERROR: Could not find '$1' (version >= $required_version) in the path. 

EOF
        "$1"_missing
        exit 1
    fi
    current_version=$("$1"_get_version)
    check_version "$1" "$current_version" "$required_version"
}

check_req() {
    check_tool "emcc"
    check_tool "node"
}

# ---------------------------------------------------------------------------
# Custom rules for ciaowasm

preconf_ciaowasm() {
    check_req
    # (fetch externals)
    if [ x"$NO_FETCH" = x"yes" ]; then # make sure engine is rebuilt
        true # TODO: allow npm '--prefer-offline' option
    else
        ciao custom_run ciaowasm fetch_externals
    fi
    # (clean if needed)
    if [ x"$FORCE_ENG_REBUILD" = x"yes" ]; then # make sure engine is rebuilt
        if [ -r "$ciaoroot"/core/engine/ciaoengine_common.pl ]; then
            touch "$ciaoroot"/core/engine/ciaoengine_common.pl
            rm -rf "$ciaoroot"/build/eng/ciaoengwasm/
        else
            cat <<EOF
Cannot locate ciaoengine_common.pl
EOF
            exit 1
        fi
    fi
}

dist_ciaowasm() {
    true # nothing
}

# ---------------------------------------------------------------------------
# Custom rules for website

dist_website() {
    # rm -rf "$ciaoroot"/build/site/index.cachedoc; ciao custom_run website dist
    ciao custom_run website dist
}

# ---------------------------------------------------------------------------
# Custom rules for ciao_playground

preconf_ciao_playground() {
    check_req
    # (fetch externals)
    if [ x"$NO_FETCH" = x"yes" ]; then # make sure engine is rebuilt
        true # TODO: allow npm '--prefer-offline' option
    else
        ciao custom_run ciao_playground fetch_externals
    fi
}

postbuild_ciao_playground() {
    # TODO: also for other bundles? only for html? option to rebuild?
    #
    # rm -rf "$ciaoroot"/build/doc/ciao_playground.*
    ciao build --docs ciao_playground
    ciao install ciao_playground # TODO: needed? maybe for docs?
}

dist_ciao_playground() {
    ciao custom_run ciao_playground dist
}

# ---------------------------------------------------------------------------
# Custom rules for CiaoPP

# (special case for ciaopp)
preconf_ciaopp() {
    ciaopp_lite=`ciao configure --get-flag ciaopp:lite`
    if [ x"$ciaopp_lite" = x"no" ]; then
        echo ":: Temporarily switch to ciaopp lite version"
        ciao clean --bin ciaopp
        ciao configure ciaopp --ciaopp:lite=yes
    fi
}
postbuild_ciaopp() {
    ciaopp --gen-lib-cache # update lib cache
}
postconf_ciaopp() {
    # (switch back to non-lite if needed)
    if [ x"$ciaopp_lite" = x"no" ]; then
        echo ":: Going back to non-lite ciaopp version"
        ciao clean --bin ciaopp
        ciao configure ciaopp --ciaopp:lite=no
        ciao build --bin ciaopp # recompile
        ciaopp --gen-lib-cache # update lib cache
    fi
}

# ---------------------------------------------------------------------------
# Generic wasm:install command

maybe() { # step bundle
    if command -v "$1"_"$2" >/dev/null 2>&1; then "$1"_"$2"; fi
}

do_install() {
    check_bundle "$1"
    #
    maybe preconf "$1"
    if [ "$1" = "core" ]; then
        true # Do not build core (assume up-to-date)
    else
        ciao build --bin "$1"
        ciao build --grade=wasm "$1"
    fi
    maybe postbuild "$1"
    ciao install --grade=wasm "$1"
    maybe postconf "$1"
    #
    if command -v dist_"$1" >/dev/null 2>&1; then
        dist_"$1"
    else # default
        # TODO: better way? this installs html files into the playground/ directory
        # TODO: both in builder/etc/publish-bundle.sh and bndls/ciao_playground/build.sh
        ciao custom_run ciao_playground dist_playground "$1"
    fi
}

# ---------------------------------------------------------------------------

help_message() {
    cat <<EOF
wasm_builder.sh: [--all|--extra] [Targets]

Helper script to build and install the Wasm grade of Ciao bundles.

Options:

 --all       Select all (Wasm compatible) bundles
 --extra     Select only extra bundles with playgrounds

Actions:

 wasm:install    Build and install a target

The Targets argument must be one or more valid build targets that
resolves to a bundle (i.e. bundle name or bundle path). If omitted,
the script looks at the bundle at the current directory unless other
bundle section options are specified.

Advanced options:
 - Use "FORCE_ENG_REBUILD=yes ciao ..." to force engine rebuild.
 - Use "NO_FETCH=yes ciao ..." to disable fetching 3rd party code.

EOF
}

get_targets() {
    case $1 in
        '--all') # all wasm compatible code and playgrounds
            shift
            get_root_bundles
            get_extra_bundles
            targets="$root_bundles $extra_bundles"
            ;;
        '--extra') # extra bundles with playgrounds
            shift
            get_extra_bundles
            targets="$extra_bundles"
            ;;
        '')
            targets=$(resolve_bundles ".")
            ;;
        *)
            targets=$(resolve_bundles "$@")
            shift
            ;;
    esac
}

# action=
case $1 in
    "wasm:help") 
        help_message
        exit 1
        ;;
    'wasm:install')
        # action=install
        shift
        get_targets "$@"
        ;;
    *)
        cat <<EOF
ERROR: invalid action, see wasm:help
EOF
esac

if [ -z "$targets" ]; then
    exit 1 # no valid target (assume that resolve_bundle already reported an error)
fi

for b in $targets; do
    do_install "$b"
done

