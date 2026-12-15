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
    root_bundles="ciao_playground builder website lpdoc exfilter ciaopp typeslib alldocs"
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

# (as version/1 of foreign_dep(node) in ciaowasm.hooks.pl)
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

# (as version/1 of foreign_dep(emcc) in ciaowasm.hooks.pl)
emcc_required() {
    echo "6.0.0" # (-m64 for wasm64)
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
copy_dist_docs() { # docdir manuals...
    local docdir=$1; shift
    if [ "$TEMPDEPLOY" = yes ]; then
        ensure_dir_no_symlink "$sitedir"/ciao/build/doc
        for m in "$@"; do
            p="$docdir"/"$m".html
            if ! [ -e "$p" ]; then
                echo "WARNING: manual '$m' not deployed (not built: $p missing)"
                continue
            fi
            cp -R "$p" "$sitedir"/ciao/build/doc
        done
    fi
}

# The workspace of a bundle: this Ciao tree or one of CIAOPATH (the
# one that holds its sources, from 'ciao info')
bundle_wksp() { # bundle
    local src w
    src=$(ciao info "$1" | sed -n 's/^  src: //p')
    case "$src" in "$(cd "$ciaoroot" && pwd -P)"/*) echo "$ciaoroot"; return 0 ;; esac
    for w in $(printf '%s' "$CIAOPATH" | tr : ' '); do
        case "$src" in "$w"/*) echo "$w"; return 0 ;; esac
    done
    echo "$ciaoroot"
}

# Manuals of a bundle (base names in build/doc, from 'ciao info')
bundle_manuals() { # bundle
    ciao info "$1" | sed -n '/^  manuals:$/,/^  [^-]/s/^  - //p'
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
        ciao foreign:install ciaowasm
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
        ciao foreign:install ciao_playground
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
    copy_dist_node_modules "monaco-editor/min" "mathjax" "@mathjax/mathjax-fira-font"
}

# ---------------------------------------------------------------------------
# Custom rules for CiaoPP

# (special case for ciaopp)
# (the lite version, and no tr_parallel: it is not distributed, so not packed)
preconf__ciaopp() {
    ciaopp_lite=`ciao configure --get-flag ciaopp:lite`
    ciaopp_par=`ciao configure --get-flag ciaopp:tr_parallel`
    ciaopp_switch="no"
    if [ "$ciaopp_lite" = "no" ] || [ "$ciaopp_par" = "yes" ]; then
        ciaopp_switch="yes"
        echo ":: Temporarily switch to ciaopp lite version"
        ciao clean --bin ciaopp
        ciao configure ciaopp --ciaopp:lite=yes --ciaopp:tr_parallel=no
        must_rebuild="yes" # force build
    fi
}
postbuild__ciaopp() {
    ciaopp --gen-lib-cache # update lib cache
}
postconf__ciaopp() {
    # (switch back if needed)
    if [ "$ciaopp_switch" = "yes" ]; then
        echo ":: Going back to the previous ciaopp version"
        ciao clean --bin ciaopp
        ciao configure ciaopp --ciaopp:lite="$ciaopp_lite" --ciaopp:tr_parallel="$ciaopp_par"
        ciao build --bin ciaopp # recompile
        ciaopp --gen-lib-cache # update lib cache
    fi
}

dist__ciaopp() {
    ciao build --docs ciaopp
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
        ciao custom_run ciao_playground dist_playground "$1"
    fi
    if [ "$TEMPDEPLOY" = yes ]; then # its manuals
        wksp=$(bundle_wksp "$1")
        # (those of a bundle outside this tree, e.g., of CIAOPATH, are
        # not built by the build of the tree)
        if [ "$wksp" != "$ciaoroot" ]; then
            ciao build --docs "$1"
        fi
        copy_dist_docs "$wksp"/build/doc $(bundle_manuals "$1")
    fi
    #
    maybe postconf "$1"
}

# Set urlVERS in the lpdoc.js files of the site to the time of this
# build, so that each build of the site loads the playground (its JS,
# engine and bundles) under new URLs, which may then be cached for
# long (symlinked docs are not followed: only the copies of TEMPDEPLOY)
stamp_urlvers() {
    v=`date +%s`
    find "$sitedir" -name lpdoc.js -print0 |
        xargs -0 perl -pi -e 's/^var urlVERS = "\?v=[0-9]+";/var urlVERS = "?v='"$v"'";/'
    echo "{playground loaded as ?v=$v}"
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
 - Use "NO_FETCH=yes ciao ..." to disable fetching 3rd party code.

To rebuild the wasm engines (e.g., after an emcc upgrade), clean them
first: ciao clean ciaowasm.engwasm32 ciaowasm.engwasm64 ciaowasm.engwasm32p64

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
stamp_urlvers

