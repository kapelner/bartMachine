#!/bin/sh
# export_package.sh <commit> <directory>: writes the R package of a commit there as <directory>/bartMachine, wherever the commit has it: in R/, or in
# bartMachine/, its folder before 2.3.1. Nothing is left out (see copy_package.sh for that). <directory> is created if needed.
set -eu
commit="$1"
mkdir -p "$2"; to="$(cd "$2" && pwd)"
cd "$(dirname "$0")/.."
folder=R
git cat-file -e "$commit:R/DESCRIPTION" 2>/dev/null || folder=bartMachine
git archive --prefix=bartMachine/ "$commit:$folder" > "$to/package.tar"   # a file, so that a failure is not lost in a pipe
tar -xf "$to/package.tar" -C "$to"
rm "$to/package.tar"
