#!/bin/sh

# Deploy a bundle (or bundles) at ciao-lang.org (for playground, docs, etc.)
#
# Usage: deploy.sh [--make-site DIR | --send DIR] Targets
#
#   (none)            make the site of Targets and send it (DEST)
#   --make-site DIR   only make it, into DIR (which must not exist)
#   --send DIR        only send DIR, a site made with --make-site for
#                     the same Targets (DEST); DIR is kept
#
# The site has, at its root, this tree's ciao-boot.sh as boot (the
# network installer: curl <site>/boot -sSfL | sh -s -- ...); sending
# adds DEPLOYED (what was deployed).
#
# NOTE: If Targets is 'website' then this will update the HTML files of the
#   website. Use update-site.sh for full website updates.
#
# ---------------------------------------------------------------------------

# TODO: make doc/bin update optional
# TODO: use in .github/workflows/build.yml (may be outdated now)

# Physical directory where the script is located
_base=$(e=$0;while test -L "$e";do d=$(dirname "$e");e=$(readlink "$e");\
      cd "$d";done;cd "$(dirname "$e")";pwd -P)

set -e

# ---------------------------------------------------------------------------

ciaoroot=$_base/../..

# The site of the targets, into directory dir (wasm:install into
# build/site, with the previous build/site moved aside and restored),
# and the network installer as boot
make_site() { # dir targets
    local dir st
    dir=$1; shift
    if [ -e "$dir" ]; then
        echo "ERROR: $dir already exists (remove it and try again)" >&2
        exit 1
    fi
    cd "$ciaoroot"/build
    if [ -e site-prev ]; then
        echo "ERROR: $ciaoroot/build/site-prev exists (an interrupted deploy?)" >&2
        exit 1
    fi
    mv site site-prev
    mkdir -p site
    st=0
    TEMPDEPLOY=yes ciao wasm:install "$@" || st=$?
    cd "$ciaoroot"/build
    mv site "$dir"
    mv site-prev site
    [ $st -eq 0 ] || exit $st
    cp "$ciaoroot/ciao-boot.sh" "$dir/boot"
}

# Write a DEPLOYED file at the root of "$tempsite": what this deployment
# is (the last one at the site), for status tools
write_stamp() { # targets
    local commit
    commit=`git -C "$ciaoroot" rev-parse HEAD 2>/dev/null || echo unknown`
    if [ -n "`git -C "$ciaoroot" status --porcelain --untracked-files=no 2>/dev/null`" ]; then
        commit="$commit (modified)"
    fi
    cat > "$ciaoroot/build/$tempsite/DEPLOYED" <<EOF
commit $commit
targets $*
date `date -u +%Y-%m-%dT%H:%M:%SZ`
EOF
}

# Deploy "$tempsite" to remote and remove it
tempsite_deploy() {
    cd "$ciaoroot"/build
    # Compress into a 'tar' (no extended attributes: macOS adds some,
    # e.g., com.apple.provenance, and GNU tar warns for each file)
    rm -f "$tempsite".tgz
    tar --no-xattrs -czf "$tempsite".tgz "$tempsite"
    rm -rf "$tempsite"
    # Send files
    cat "$tempsite".tgz | ssh "$remote" "sudo mkdir -p $destdir; sudo tar -xz --strip-components=1 -C $destdir"
    # Remove tar
    rm -f "$tempsite".tgz
}

mode=all
case "$1" in
    --make-site) mode=make; sitedir=$2; shift 2 ;;
    --send) mode=send; sitedir=$2; shift 2 ;;
esac
if [ "$mode" != all ]; then
    case "$sitedir" in
        "") echo "ERROR: --make-site and --send need a directory" >&2; exit 1 ;;
        /*) ;;
        *) sitedir=$PWD/$sitedir ;;
    esac
fi

if [ "$#" -ne 1 ]; then
    cat <<EOF
ERROR: wrong usage, missing bundle(s)
EOF
    exit 1
fi

# Double confirmation for production
double_check_prod() {
    if [ "$DEST" = "prod" ]; then
        echo "⚠️ You are about to deploy to PRODUCTION!"
        printf "Are you sure? (yes/no): "
        read x
        [ "$x" = "yes" ] || { echo "Aborted."; exit 1; }
        printf "Really? (yes/no): "
        read x
        [ "$x" = "yes" ] || { echo "Aborted."; exit 1; }
    fi
}

tempsite=site-temp
remote=ciao-lang.org

if [ "$mode" = make ]; then
    make_site "$sitedir" "$@"
    echo "{site made in $sitedir}"
    exit 0
fi

# ---------------------------------------------------------------------------
# Configuration

case "$DEST" in
    staging)
        destdir=/home/ciao/public_html-staging
        url=https://staging.ciao-lang.org # (just for message)
        ;;
    prod)
        destdir=/home/ciao/public_html
        url=https://ciao-lang.org # (just for message)
        double_check_prod
        ;;
    *)
        cat <<EOF
ERROR: Specify deployment destination with DEST environment variable. Valid values are 'staging' or 'prod'.
EOF
        exit 1
esac

# ---------------------------------------------------------------------------

# Make the site (or copy the one given), stamp and send it
if [ "$mode" = send ]; then
    [ -d "$sitedir" ] || { echo "ERROR: no site $sitedir" >&2; exit 1; }
    [ ! -e "$ciaoroot/build/$tempsite" ] ||
        { echo "ERROR: $ciaoroot/build/$tempsite already exists (remove it and try again)" >&2; exit 1; }
    cp -R "$sitedir" "$ciaoroot/build/$tempsite"
else
    make_site "$ciaoroot/build/$tempsite" "$@"
fi
write_stamp "$@"
tempsite_deploy

cat <<EOF
{deployed at $url}
EOF
