#!/usr/bin/env bash
# Fuzzes every harness for some seconds, starting from its corpus. A finding stops with the input in crash-*.
# Usage: cpp_tests/fuzz/run.sh <build directory, configured with -DBART_FUZZ=ON> [seconds per harness, 60]
set -euo pipefail
build="$(cd "$1" && pwd)"
seconds="${2:-60}"
here="$(cd "$(dirname "$0")" && pwd)"
cd "$build"
for harness in forest sampler kernels model_file; do
  mkdir -p "found/$harness"
  echo "== $harness"
  status=0
  "./fuzz_$harness" -max_total_time="$seconds" -max_len=2048 -print_final_stats=1 "found/$harness" "$here/corpus/$harness" \
    > "$harness.log" 2>&1 || status=$?
  grep -E "violated|ERROR|runtime error|SUMMARY|stat::number_of_executed|DONE|Test unit|crash-" "$harness.log" || true
  [ "$status" -eq 0 ] || exit "$status"
done
