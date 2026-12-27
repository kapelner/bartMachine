#!/usr/bin/env bash
# What vectorisation buys: the portable build with and without it, against the last commit if that has the C++ engine.
set -euo pipefail
cd "$(dirname "$0")/.."
modes=(novec portable)
git cat-file -e HEAD:bartMachine/src/rcpp_bart.cpp 2>/dev/null && modes+=(commit:HEAD)
exec scripts/benchmark_build_modes.sh "${modes[@]}"
