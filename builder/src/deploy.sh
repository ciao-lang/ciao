#!/bin/sh

# Deploy a bundle (or bundles) at ciao-lang.org (for playground, docs, etc.)
#
# Usage: deploy.sh Targets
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

push_tempsite() {
    cd "$ciaoroot"/build
    if [ -x "$tempsite" ]; then
        cat <<EOF
ERROR: "$tempsite" already exists in "$ciaoroot"/build
Please remove and try again.
EOF
        exit 1
    fi
    mv site site-prev # hack, move prev site, restore later
    mkdir -p site
}

pop_tempsite() {
    cd "$ciaoroot"/build
    mv site "$tempsite"
    mv site-prev site
}

# Install into its own site directory
tempsite_install() { # targets
    push_tempsite
    TEMPDEPLOY=yes ciao wasm:install "$@"
    pop_tempsite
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

tempsite=site-temp
remote=ciao-lang.org

# ---------------------------------------------------------------------------

# Build and deploy the bundle
tempsite_install "$@"
write_stamp "$@"
# TODO: add option to keep .tgz, do not send, etc.
tempsite_deploy

cat <<EOF
{deployed at $url}
EOF
