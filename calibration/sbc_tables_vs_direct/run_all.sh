#!/bin/bash
# Runs the three arms in parallel. Each arm needs bartMachine installed into its own library:
#   lib_armA: the package as of commit 178479f (10,000-value pre-drawn tables)
#   lib_armB: the same with armB.diff applied and the jar rebuilt (direct normal and gamma draws)
# Arm C reuses lib_armA with num_rand_samps_in_library = 1e6.
# Usage: bash run_all.sh <lib_armA> <lib_armB>   (run from this directory)
set -eu
A="$1"; B="$2"
Rscript sbc_driver.R "$A" 1 1500 4 10000   sbc_A.csv > log_A.txt 2>&1 &
Rscript sbc_driver.R "$B" 1 1500 4 10000   sbc_B.csv > log_B.txt 2>&1 &
Rscript sbc_driver.R "$A" 1 1500 4 1000000 sbc_C.csv > log_C.txt 2>&1 &
wait
xz -9 sbc_A.csv sbc_B.csv sbc_C.csv
