#!/usr/bin/env bash
# Builds the package in several ways into new temporary libraries and times the same fits and predictions with each:
#   portable (the CRAN build), native (BARTMACHINE_PORTABLE=0), native-lto
# Usage: scripts/benchmark_build_modes.sh [mode ...]; further modes: novec (no vectorisation), commit:<git revision>,
# source:<directory holding another bartMachine source tree>, lib:<library with an installed bartMachine>
# The flags in ~/.R/Makevars are not used, so that "portable" is what CRAN builds (-g -O2).
set -euo pipefail
cd "$(dirname "$0")/.."
modes=("$@")
[ ${#modes[@]} -eq 0 ] && modes=(portable native native-lto)
work="$(mktemp -d)"
echo "building in $work"
printf 'CXXFLAGS=-g -O2 -Wno-ignored-attributes\nCXX17FLAGS=$(CXXFLAGS)\nCXX20FLAGS=$(CXXFLAGS)\nMAKEFLAGS=-j4\n' > "$work/Makevars"
libs=()
number=0
for mode in "${modes[@]}"; do
  if [[ "$mode" == lib:* ]]; then
    libs+=("installed=${mode#lib:}")
    continue
  fi
  number=$((number + 1))
  dir="$work/build$number"
  mkdir -p "$dir/lib"
  case "$mode" in
    commit:*) git archive "${mode#commit:}" bartMachine | tar -x -C "$dir" --exclude='bartMachine/vignettes' && sed -i '/^VignetteBuilder/d' "$dir/bartMachine/DESCRIPTION" ;;
    source:*) "${mode#source:}/scripts/copy_package.sh" "$dir" ;;
    *) scripts/copy_package.sh "$dir" ;;
  esac
  env=()
  case "$mode" in
    native) env=(BARTMACHINE_PORTABLE=0) ;;
    native-lto) env=(BARTMACHINE_PORTABLE=0 BARTMACHINE_NATIVE_LTO=1) ;;
    novec) env=(BARTMACHINE_DISABLE_VECTORIZATION=1) ;;
  esac
  env R_MAKEVARS_USER="$work/Makevars" ${env[@]+"${env[@]}"} R CMD INSTALL --no-docs --no-test-load -l "$dir/lib" "$dir/bartMachine" > "$dir/log" 2>&1 ||
    { tail -30 "$dir/log"; exit 1; }
  libs+=("$mode=$dir/lib")
done
Rscript scripts/benchmark_kernels.R "${libs[@]}"
