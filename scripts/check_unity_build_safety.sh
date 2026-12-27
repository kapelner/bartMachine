#!/bin/sh
# The unity build (bartMachine/configure) compiles several .cpp files as one, which breaks if two of them define the same
# name in an anonymous namespace. Runs configure in temporary copies with 1 to 5 groups, so that files meet that the current
# number of groups keeps apart, and checks the syntax of every wrapper.
set -eu
here="$(cd "$(dirname "$0")" && pwd)"
includes="$(Rscript -e 'cat(paste0("-isystem ", c(R.home("include"), vapply(c("Rcpp", "RcppEigen", "dqrng", "BH"), function(p) system.file("include", package = p), "")), collapse = " "))')"
for groups in 1 2 3 4 5; do
  copy="$(mktemp -d)"
  "$here/copy_package.sh" "$copy"
  sed -i.bak "s/^num_groups=.*/num_groups=$groups/" "$copy/bartMachine/configure"
  (cd "$copy/bartMachine" && R_HOME="$(R RHOME)" BARTMACHINE_UNITY=1 sh ./configure)
  for wrapper in "$copy"/bartMachine/src/unity_*.cpp; do
    # shellcheck disable=SC2086
    "${CXX:-g++}" -std=gnu++17 -fsyntax-only -Wall -Wextra -Wno-ignored-attributes -fopenmp $includes "$wrapper" ||
      { echo "check_unity_build_safety: FAILED with $groups groups: $(basename "$wrapper")"; exit 1; }
  done
done
echo "check_unity_build_safety: ok"
