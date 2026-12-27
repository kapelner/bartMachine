#!/usr/bin/env bash
# Every run of the sigma^2 drift study, one after the other, under one compute slot:
#   R_LIBS=<library with bartMachine, BART and dbarts> scripts/dev/compute_slot.sh bash calibration/sigma_drift/run_all.sh <out dir>
# Each fit writes <out dir>/<run>.rds and .log; summarise with summarize.R. About 40 minutes on 6 threads (wbart and dbarts
# run their chains one after the other on one thread).
set -u
O="${1:?usage: run_all.sh <out dir>}"; mkdir -p "$O"; O="$(cd "$O" && pwd)"
cd "$(dirname "$0")"
run() { local out=$1; shift; [ -s "$O/$out.rds" ] || Rscript drift_long.R "$O/$out.rds" "$@" > "$O/$out.log" 2>&1; tail -n 3 "$O/$out.log"; }
Rscript mix.R > "$O/mix.txt" 2>&1; cat "$O/mix.txt"
run m50_n200 200 50 50000 8
run m50_long 200 50 200000 8
run sparse_n200 200 50 50000 8 "sparse = TRUE"
run samplek_n200 200 50 50000 8 "sample_k = TRUE"
run nu10_n200 200 50 50000 8 "nu = 10, q = 0.75"
run m200_n200 200 200 50000 8
run cuts100_n200 200 50 50000 8 "num_cuts = 100"
run dbarts_n200 200 50 50000 8 "" dbarts
run dbarts_long 200 50 200000 4 "" dbarts
run dbarts_allcuts_n200 200 50 50000 8 "usequants = TRUE, numcut = 1000" dbarts
run wbart_n200 200 50 50000 8 "" wbart
run wbart_long 200 50 200000 4 "" wbart
run m50_n1000 1000 50 20000 8
run wbart_n1000 1000 50 20000 8 "" wbart
run m200_n1000 1000 200 20000 8
run m50_n5000 5000 50 10000 8
[ -s "$O/reps_n200.csv" ] || Rscript drift_reps.R "$O/reps_n200.csv" 20 200 > "$O/reps_n200.log" 2>&1
[ -s "$O/reps_n1000.csv" ] || Rscript drift_reps.R "$O/reps_n1000.csv" 10 1000 > "$O/reps_n1000.log" 2>&1
