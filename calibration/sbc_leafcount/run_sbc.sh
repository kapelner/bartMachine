#!/bin/bash
# Runs the exact SBC with the fixed sampler: W single-core workers sharing one work queue (at most W cores in all).
# <lib>: bartMachine installed from the copy with leafcount_fix.diff and ../sbc_exact/exact_prior_hook.diff applied.
# Usage: bash run_sbc.sh <lib> <from> <to> [W = 4]   (run from the directory that gets work/; e.g. this one for the fixed
# sampler and a subdirectory for the unfixed one). Resumable: replicates complete in any
# work/sbc_*.csv are kept (their claims stay); claims of replicates that did not finish are removed first.
set -eu
LIB="$1"; FROM="$2"; TO="$3"; W="${4:-4}"
mkdir -p work/claims
Rscript -e 'f <- Sys.glob("work/sbc_*.csv"); done <- if (length(f)) { d <- do.call(rbind, lapply(f, read.csv)); as.integer(names(which(table(d$rep) == 50))) } else integer(0); cl <- as.integer(list.files("work/claims")); for (r in setdiff(cl, done)) unlink(file.path("work/claims", r), recursive = TRUE); cat("complete replicates kept:", length(done), "\n")'
STAMP=$(date +%Y%m%d%H%M%S)
for w in $(seq 1 "$W"); do
  Rscript "$(dirname "$0")/sbc_driver.R" "$LIB" "$FROM" "$TO" work/claims "work/sbc_${STAMP}_w$w.csv" > "work/log_${STAMP}_w$w.txt" 2>&1 &
done
wait
