#!/bin/sh
#
#  prebuilt_boot.sh
#
#  Boot from prebuilt sources (temporary! merge with other code)
#
#  Copyright (C) 2017 Jose F. Morales
#

# TODO: allow more valid commands (only local-install and install are supported)
# TODO: check that re-configuration is consistent w.r.t. prebuilt sources
# TODO: touch all po,itf so that no recompilation happens
# TODO: mingw version?
# TODO: create exec stub (turn into static + lib)
# TODO: create small ciaoengine (dynlink to so)

# Exit immediately if a simple command exits with a non-zero status
set -e

# Physical directory where the script is located
_base=$(e=$0;while test -L "$e";do d=$(dirname "$e");e=$(readlink "$e");\
        cd "$d";done;cd "$(dirname "$e")";pwd -P)

# Detect ciaoroot
old_dir=`pwd`; cd "$_base/../.."; ciaoroot=`pwd`; cd "$old_dir"; old_dir=

cfg=$CIAO_PREBUILT_CFG # (must be passed)
if [ x"$cfg" = x"" ]; then
    cat <<EOF
ERROR: CIAO_PREBUILT_CFG not defined!

EOF
    exit 1
fi

# Check that this is a valid command for a prebuilt distribution
case $1 in
    local-install) shift; cmd=install ;;
    install) shift; cmd=install ;;
    *) cat <<EOF
ERROR: Command '$1' not allowed when using a prebuilt distribution.

If this is what you really need, please consider '--no-prebuilt' to
build from sources.

EOF
       exit 1
       ;;
esac

# (the prebuilt tree works wherever it is: no paths to fix)
cd "$ciaoroot" # (needed for installation)
"$ciaoroot"/builder/sh_boot/builder_boot.sh configure "$@"
exec "$ciaoroot"/builder/sh_boot/builder_boot.sh "$cmd"
