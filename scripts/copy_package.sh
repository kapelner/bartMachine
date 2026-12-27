#!/bin/sh
# copy_package.sh <directory> [source]: copies the R package's sources (R/, or the folder <source>) there as <directory>/bartMachine, without the
# build products and the vignettes (so that the copy installs without R.rsp). The directory must be new, as made by mktemp -d: nothing is deleted.
set -eu
from="${2:-$(cd "$(dirname "$0")/.." && pwd)/R}"
mkdir "$1/bartMachine"
tar -C "$from" --exclude='./vignettes' --exclude='./docs' --exclude='*.o' --exclude='*.so' --exclude='unity_*' \
  --exclude='Makevars' --exclude='Makevars.win' --exclude='bartmachine_build_flags.h' -cf - . | tar -C "$1/bartMachine" -xf -
sed -i.bak '/^VignetteBuilder/d' "$1/bartMachine/DESCRIPTION"
