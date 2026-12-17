#!/bin/sh
# copy_package.sh <directory>: copies the package's sources there as <directory>/bartMachine, without the build products and
# the vignettes (so that the copy installs without R.rsp). The directory must be new, as made by mktemp -d: nothing is deleted.
set -eu
from="$(cd "$(dirname "$0")/.." && pwd)"
tar -C "$from" --exclude='bartMachine/vignettes' --exclude='bartMachine/docs' --exclude='*.o' --exclude='*.so' --exclude='unity_*' \
  --exclude='Makevars' --exclude='Makevars.win' --exclude='bartmachine_build_flags.h' -cf - bartMachine | tar -C "$1" -xf -
sed -i.bak '/^VignetteBuilder/d' "$1/bartMachine/DESCRIPTION"
