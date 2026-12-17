#!/usr/bin/env bash
# Installs a profile-guided, tuned build (GCC): an instrumented build runs a typical workload, and the package is compiled again
# with what the compiler learnt about the branches. Opt-in, for long studies on one machine; the results are the same.
# Usage: scripts/build_pgo.sh <library to install into>
set -euo pipefail
cd "$(dirname "$0")/.."
lib="$1"
work="$(mktemp -d)"
echo "building in $work"
mkdir -p "$work/lib" "$work/profile" "$lib"
scripts/copy_package.sh "$work"
export BARTMACHINE_PORTABLE="${BARTMACHINE_PORTABLE:-0}" BARTMACHINE_PGO_DIR="$work/profile"
install() { # mode, library: both builds are compiled in the same directory, as the profile is found by the objects' paths
  BARTMACHINE_PGO="$1" R CMD INSTALL --no-docs --no-test-load -l "$2" "$work/bartMachine" > "$work/$1.log" 2>&1 || { tail -30 "$work/$1.log"; exit 1; }
}
install generate "$work/lib"
Rscript -e '
  library(bartMachine, lib.loc = commandArgs(TRUE)[1])
  data <- function(n, p, ties) { x <- matrix(runif(n * p), n); if (ties) x <- round(10 * x); as.data.frame(x) }
  set.seed(1)
  for (n in c(150, 1000, 5000)) for (p in c(8, 200)) for (ties in c(FALSE, TRUE)) {
    X <- data(n, p, ties); y <- 10 * sin(X[[1]] * X[[2]]) + 5 * X[[3]] + rnorm(n)
    size <- list(num_trees = 50, num_burn_in = 60, num_iterations_after_burn_in = ceiling(60000 / n), verbose = FALSE)
    m <- do.call(bartMachine, c(list(X, y), size)); predict(m, data(500, p, ties))
    do.call(bartMachine, c(list(X, factor(y > median(y))), size))
  }' "$work/lib" > /dev/null
find "$work" -name '*.gcda' | grep -q . || { echo "no profile was written"; exit 1; }
rm -f "$work"/bartMachine/src/*.o "$work"/bartMachine/src/*.so
install use "$lib"
echo "installed into $lib"
