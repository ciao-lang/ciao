#!/bin/sh

# Helper build script for ciaowasm-enabled bundles (wasm:install)

# ---------------------------------------------------------------------------

# Physical directory where the script is located
_base=$(e=$0;while test -L "$e";do d=$(dirname "$e");e=$(readlink "$e");\
      cd "$d";done;cd "$(dirname "$e")";pwd -P)

set -e

# ---------------------------------------------------------------------------

ciaoroot=$_base/../.. # TODO: assume we are at builder/src

sitedir="$ciaoroot"/build/site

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

# (Note: Use builder/etc/deploy-bundle.sh to deploy directly to ciao-lang.org)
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
    echo "22.20.0"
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

ensure_dir_no_symlink() { # path
    [ -L "$1" ] && rm "$1" # remove if symlink
    mkdir -p "$1" # create path (if needed)
}

# If TEMPDEPLOY=yes we must produce self-contained site/ directory (no
# symlinks to node_module or docs).

# TODO: integrate better with grade_wasm.pl

# (only for TEMPDEPLOY)
copy_dist_docs() { # manuals...
    if [ "$TEMPDEPLOY" = yes ]; then
        ensure_dir_no_symlink "$sitedir"/ciao/build/doc
        for m in "$@"; do
            p="$ciaoroot"/build/doc/"$m".html
            [ -e "$p" ] || continue # silent skip if missing
            cp -R "$p" "$sitedir"/ciao/build/doc
        done
    fi
}

# (only for TEMPDEPLOY)
# for bundles that call site_link_npm_node_modules/0
copy_dist_node_modules() {
    if [ "$TEMPDEPLOY" = yes ]; then
        ensure_dir_no_symlink "$sitedir"/node_modules
        for m in "$@"; do
            base=$(dirname "$m")
            p="$ciaoroot"/third-party/3rd-npm/node_modules/"$m"
            [ -e "$p" ] || continue # silent skip if missing
            mkdir -p "$sitedir"/node_modules/"$base" # create base
            cp -R "$p" "$sitedir"/node_modules/"$base" # copy
        done
    fi
}

# ---------------------------------------------------------------------------
# Custom rules for ciaowasm

preconf__ciaowasm() {
    check_req
    # (fetch externals)
    if [ "$NO_FETCH" = "yes" ]; then # make sure engine is rebuilt
        true # TODO: allow npm '--prefer-offline' option
    else
        ciao custom_run ciaowasm fetch_externals
    fi
    # (clean if needed)
    if [ "$FORCE_ENG_REBUILD" = "yes" ]; then # make sure engine is rebuilt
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

dist__ciaowasm() {
    true # nothing (all node_modules statically linked)
}

# ---------------------------------------------------------------------------
# Custom rules for website

dist__website() {
    # TODO: allow force rebuild?
    # rm -rf "$sitedir"/index.cachedoc; ciao custom_run website dist
    ciao custom_run website dist
    if [ "$TEMPDEPLOY" = yes ]; then
        # (Remove doc build cache)
        rm -rf "$sitedir"/*.cachedoc
    fi
}

# ---------------------------------------------------------------------------
# Custom rules for ciao_playground

preconf__ciao_playground() {
    check_req
    # (fetch externals)
    if [ "$NO_FETCH" = "yes" ]; then # make sure engine is rebuilt
        true # TODO: allow npm '--prefer-offline' option
    else
        ciao custom_run ciao_playground fetch_externals
    fi
}

postbuild__ciao_playground() {
    # TODO: option to rebuild docs?
    #   rm -rf "$ciaoroot"/build/doc/ciao_playground.*
    if [ "$NO_BUILD" != "yes" ]; then
        ciao build --docs ciao_playground
    fi
    ciao install ciao_playground # TODO: needed? maybe for docs?
}

dist__ciao_playground() {
    ciao custom_run ciao_playground dist
    # TODO: add to 'dist' hook in Prolog
    copy_dist_docs "ciao_playground" # install manual
    copy_dist_node_modules "monaco-editor/min" "mathjax"
}

# ---------------------------------------------------------------------------
# Custom rules for CiaoPP

# (special case for ciaopp)
preconf__ciaopp() {
    ciaopp_lite=`ciao configure --get-flag ciaopp:lite`
    if [ "$ciaopp_lite" = "no" ]; then
        echo ":: Temporarily switch to ciaopp lite version"
        ciao clean --bin ciaopp
        ciao configure ciaopp --ciaopp:lite=yes
        must_rebuild="yes" # force build
    fi
}
postbuild__ciaopp() {
    ciaopp --gen-lib-cache # update lib cache
}
postconf__ciaopp() {
    # (switch back to non-lite if needed)
    if [ "$ciaopp_lite" = "no" ]; then
        echo ":: Going back to non-lite ciaopp version"
        ciao clean --bin ciaopp
        ciao configure ciaopp --ciaopp:lite=no
        ciao build --bin ciaopp # recompile
        ciaopp --gen-lib-cache # update lib cache
    fi
}

dist__ciaopp() {
    ciao build --docs ciaopp
    # TODO: add to 'dist' hook in Prolog
    copy_dist_docs "ciaopp" # install manual
    copy_dist_docs "ciaopp_tutorials" # install manual
}

# ---------------------------------------------------------------------------
# Generic wasm:install command

maybe() { # step bundle
    if command -v "$1"__"$2" >/dev/null 2>&1; then "$1"__"$2"; fi
}

do_install() {
    check_bundle "$1"
    #
    must_rebuild=no
    maybe preconf "$1"
    # Build
    if [ "$1" = "core" ]; then
        true # Do not build core (assume up-to-date)
    elif [ "$NO_BUILD" = "yes" ] && [ "$must_rebuild" = "no" ]; then
        true # build was disabled (and it is not mandatory)
    else
        ciao build --bin "$1"
        ciao build --grade=wasm "$1"
    fi
    maybe postbuild "$1"
    # Copy to dist
    ciao install --grade=wasm "$1"
    if command -v dist__"$1" >/dev/null 2>&1; then
        dist__"$1"
    elif has_bundle "ciao_playground"; then # default
        # TODO: better way? this installs html files into the playground/ directory
        # TODO: both in builder/etc/deploy-bundle.sh and bndls/ciao_playground/build.sh
        ciao custom_run ciao_playground dist_playground "$1"
    fi
    #
    maybe postconf "$1"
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

