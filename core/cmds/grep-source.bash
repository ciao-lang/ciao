#!/bin/bash
# Grep on Ciao sources
#
# Author: Jose F. Morales
#
#   This command performs a `grep` on Ciao source files (using `find`
#   to locate all relevant source files, avoiding .svn and .git files
#   and automatically generated files like .po, .itf, files under
#   build/).
#
#   When available, it will use `rg` command (`ripgrep`), which is
#   around one order of magnitude faster than the `find+grep`
#   combination. See `.rgignore` at the top of the Ciao repository.
#
# Usage:
#   grep-source.bash -e REGEXP [PATHS]
#
# TODO: 
#   - Nothing is cached or precomputed (so search is really slow)
#   - Merge with modgraph_grep.pl
# ---------------------------------------------------------------------------

# Physical directory where the script is located
_base=$(e=$0;while test -L "$e";do d=$(dirname "$e");e=$(readlink "$e");\
        cd "$d";done;cd "$(dirname "$e")";pwd -P)

# Exit immediately if a simple command exits with a non-zero status
set -e

# ---------------------------------------------------------------------------

. "$_base"/source-enum.bash # TODO: not needed in ripgrep

if [ x"$1" == x"-e" ]; then
    shift
    regexp=$1
    shift
else
    cat <<EOF
ERROR: Expected regexp (-e REGEXP)
EOF
    exit 1 # error
fi

if command -v rg >/dev/null 2>&1; then
    has_ripgrep=yes
else
    has_ripgrep=no
fi

if [ "$has_ripgrep" = yes ]; then
    rg -n --no-heading -e "$regexp" "$@" --glob '!build/**'
else
    find_source0 "$@" | xargs -0 grep -I -nH -e "$regexp"
fi

