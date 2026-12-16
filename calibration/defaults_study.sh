#!/usr/bin/env bash
# bartMachine defaults study: evidence for choosing the package defaults of num_trees, num_burn_in, dispersed_starts,
# num_chains and thin, on the calibration study's simulations and real datasets (run_study.R), judged on accuracy,
# calibration and convergence (time is reported, not used to choose). Run by .github/workflows/defaults-study.yml;
# analysed by calibration/analyze_defaults.R.
#
# One call = one run_study.R component at one num_trees value, looping over the other settings:
#   num_burn_in {250, 1000} x dispersed_starts {FALSE, TRUE} x num_chains {1, 4, 8} x thin {1, 4}  (24 configurations)
# Every fit keeps 1000 draws in total, shared among the chains (run_study.R's ITER); with thin = k each chain runs k
# sweeps after burn-in per kept draw. Each configuration is one run_study.R call with --competitors none and the
# BART_STUDY_NUM_TREES / _BURN_IN / _DISPERSED_STARTS / _NUM_CHAINS / _THIN variables, and writes its own CSV, labelled
# with BART_STUDY_CONFIG = t<trees>_b<burn-in>_d<TRUE|FALSE>_c<chains>_h<thin> (an extra "config" column). Seeds are
# fixed, so every configuration sees the same data, replicates and folds.
#
# Usage: calibration/defaults_study.sh --component <name> --num-trees <m> [--burn-in "250 1000"]
#          [--dispersed "FALSE TRUE"] [--chains "1 4 8"] [--thin "1 4"] [--reps 20] [--cores <n>]
#          [--out-dir defaults-results] [-- <more run_study.R arguments, e.g. --datasets path>]
#   --burn-in / --dispersed / --chains / --thin take space-separated lists, to split one component over several jobs
#   or for smoke tests. Real-data components keep run_study.R's 10 folds (BART_STUDY_FOLDS lowers it for smoke tests).
# A configuration that fails is reported and the others still run; the script then exits with status 1.
set -u

component=""; num_trees=""; burn_ins="250 1000"; dispersed="FALSE TRUE"; chains="1 4 8"; thins="1 4"; reps=20
cores="$(nproc)"; out_dir="defaults-results"; extra=()
while [ $# -gt 0 ]; do
  case "$1" in
    --component) component="$2"; shift 2 ;;
    --num-trees) num_trees="$2"; shift 2 ;;
    --burn-in) burn_ins="$2"; shift 2 ;;
    --dispersed) dispersed="$2"; shift 2 ;;
    --chains) chains="$2"; shift 2 ;;
    --thin) thins="$2"; shift 2 ;;
    --reps) reps="$2"; shift 2 ;;
    --cores) cores="$2"; shift 2 ;;
    --out-dir) out_dir="$2"; shift 2 ;;
    --) shift; extra=("$@"); break ;;
    *) echo "unknown argument: $1" >&2; exit 2 ;;
  esac
done
if [ -z "$component" ] || [ -z "$num_trees" ]; then
  echo "usage: $0 --component <name> --num-trees <m> [options]" >&2; exit 2
fi

script_dir="$(cd "$(dirname "$0")" && pwd)"
mkdir -p "$out_dir"
failed=0
for b in $burn_ins; do for d in $dispersed; do for c in $chains; do for h in $thins; do
  config="t${num_trees}_b${b}_d${d}_c${c}_h${h}"
  out="$out_dir/defaults-${component}-${config}.csv"
  echo "=== $component $config ($(date -u +%H:%M:%S) UTC)"
  if ! BART_STUDY_NUM_TREES="$num_trees" BART_STUDY_BURN_IN="$b" BART_STUDY_DISPERSED_STARTS="$d" \
       BART_STUDY_NUM_CHAINS="$c" BART_STUDY_THIN="$h" BART_STUDY_CONFIG="$config" \
       Rscript "$script_dir/run_study.R" --component "$component" --reps "$reps" --cores "$cores" \
         --competitors none --out "$out" "${extra[@]}"; then
    echo "FAILED: $component $config" >&2
    failed=1
  fi
done; done; done; done
exit $failed
