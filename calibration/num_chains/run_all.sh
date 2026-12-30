#!/usr/bin/env bash
# The whole study. Every step holds one compute slot and can be repeated: finished units are kept. Usage: R_LIBS=<library> run_all.sh <raw results dir> <data dir of ../stationary_prior/fetch_data.R>
set -eu
here="$(cd "$(dirname "$0")" && pwd)"; root="$(cd "$here/../.." && pwd)"; raw="$1"; data="$2"
run() { s="$1"; o="$2"; shift 2; "$root/scripts/dev/run_copy.sh" "$raw/runs" "$here/$s" "$raw/$o" "$root" "$data" "$@"; }
run study.R sim sim 1 10
run study.R real real 1 4
run study.R sim sim 11 20
run study.R real real 5 8
run study.R kinds kinds 1 8
run seeds.R seeds 20
"$root/scripts/dev/compute_slot.sh" --threads 8 Rscript "$here/timing.R" "$raw/timing" "$root" "$data"
"$root/scripts/dev/compute_slot.sh" Rscript "$here/analyze.R" "$raw" "$here/results" > "$raw/analysis.txt"
# added after the results were seen: the two data sets with the largest losses on 16 new splits, and the tables of extra.R
run study.R confirm real 101 116 ctr23_361236,pmlb_irish
"$root/scripts/dev/compute_slot.sh" Rscript "$here/extra.R" "$raw" "$here/results" > "$raw/extra.txt"
