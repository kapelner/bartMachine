#!/usr/bin/env bash
# The whole study; every step holds one compute slot and is resumable. Usage: R_LIBS=<library> [STUDY_DATASETS=<folder with the csv files>] run_all.sh <raw dir> <units of auto_burn_in/study.R>
set -eu
here="$(cd "$(dirname "$0")" && pwd)"; root="$(cd "$here/../.." && pwd)"; raw="$1"; saved="$2"; run() { "$root/scripts/dev/run_copy.sh" "$raw/runs" "$@"; }
run "$here/chains.R" "$raw/sim" "$root" sim "$saved"
run "$here/analyze_chains.R" "$raw/sim" "$saved" "$root" "$raw/sim_out"
run "$here/chains.R" "$raw/real" "$root" real 3 32 8 100000
run "$here/analyze_chains.R" "$raw/real" "$raw/real" "$root" "$raw/real_out"
for k in sim real; do "$root/scripts/dev/compute_slot.sh" bash -c "Rscript $here/summarize.R $raw/${k}_out > $raw/${k}_out/summary.txt; Rscript $here/compare.R $raw/${k}_out > $raw/${k}_out/compare.txt"; done
