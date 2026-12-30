#!/usr/bin/env bash
# The main run: chains, rules, tables. Resumable. Usage: R_LIBS=<library> run_main.sh <raw dir> <data dir of ../stationary_prior/fetch_data.R>
set -eu
here="$(cd "$(dirname "$0")" && pwd)"; root="$(cd "$here/../.." && pwd)"; raw="$1"; slot="$root/scripts/dev/compute_slot.sh"
"$root/scripts/dev/run_copy.sh" "$raw/runs" "$here/chains.R" "$raw/units" "$root" "$2" "$here/plan_main.csv"
keys=$(tail -n +2 "$here/plan_main.csv" | awk -F, '{print $1"_"$2}' | sort -u | paste -sd,)
"$slot" Rscript "$here/analyze.R" "$raw/units" "$raw/main_out" "$root" "$2" warm60 "$keys"
"$slot" Rscript "$here/summarize.R" "$raw/main_out" "$here/results" "" > "$here/results/main.txt"
