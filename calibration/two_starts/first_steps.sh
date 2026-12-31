#!/usr/bin/env bash
# The synthetic check and the first check. Usage: R_LIBS=<library> first_steps.sh <raw dir> <data dir of ../stationary_prior/fetch_data.R>
set -eu
here="$(cd "$(dirname "$0")" && pwd)"; root="$(cd "$here/../.." && pwd)"; raw="$1"; slot="$root/scripts/dev/compute_slot.sh"
WRITE="$here/results" "$slot" Rscript "$here/check_synthetic.R" 2000 > "$here/results/synthetic.txt"
"$root/scripts/dev/run_copy.sh" "$raw/runs" "$here/chains.R" "$raw/units" "$root" "$2" "$here/plan_first.csv"
"$slot" Rscript "$here/first_check.R" "$raw/units" "$here/results/first_check" friedman_91,friedman_92,step_91,step_92,auction_91 > "$here/results/first_check.txt"
