#!/usr/bin/env bash
# Times two installed copies of bartMachine against each other on the same machine, alternating between them.
# Run by .github/workflows/speed-benchmark.yaml; also works locally.
#
# Usage: scripts/speed/run_ab.sh <base library> <head library> <timings.csv> [rounds]
#   Each round runs scripts/speed/run_bench.R once per library, each in a fresh R process (fresh JVM). The order flips every
#   round (base-head, head-base, base-head, ...) so a runner that slows down or speeds up during the job affects both
#   commits alike. BART_SPEED_REPS (default 2) is the number of timings of each operation per process, so every
#   operation gets rounds x reps timings per commit. Extra arguments for run_bench.R (e.g. --quick) can be passed in
#   BART_SPEED_BENCH_ARGS.
#   Every round then times predict() for 1 to 1,000,000 rows and measures its memory in the same way (run_predict_bench.R), into <timings>-predict.csv.
set -euo pipefail
here="$(cd "$(dirname "$0")" && pwd)"

base_lib="$1"
head_lib="$2"
out="$3"
rounds="${4:-5}"
reps="${BART_SPEED_REPS:-2}"

predict_out="${out%.csv}-predict.csv"
rm -f "$out" "$predict_out"
run() {
  # shellcheck disable=SC2086
  Rscript "$here/run_bench.R" --lib "$2" --label "$1" --round "$3" --reps "$reps" --out "$out" ${BART_SPEED_BENCH_ARGS:-}
  # shellcheck disable=SC2086
  Rscript "$here/run_predict_bench.R" --lib "$2" --label "$1" --round "$3" --reps "$reps" --out "$predict_out" ${BART_SPEED_BENCH_ARGS:-}
  # shellcheck disable=SC2086
  Rscript "$here/run_predict_bench.R" --measure memory --lib "$2" --label "$1" --round "$3" --out "$predict_out" ${BART_SPEED_BENCH_ARGS:-}
}
for r in $(seq 1 "$rounds"); do
  if [ $((r % 2)) -eq 1 ]; then
    run base "$base_lib" "$r"
    run head "$head_lib" "$r"
  else
    run head "$head_lib" "$r"
    run base "$base_lib" "$r"
  fi
done
echo "Wrote $(($(wc -l < "$out") - 1)) timings to $out"
if [ -f "$predict_out" ]; then echo "Wrote $(($(wc -l < "$predict_out") - 1)) measurements of predict() to $predict_out"; fi
