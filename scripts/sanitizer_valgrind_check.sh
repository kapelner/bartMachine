#!/usr/bin/env bash
# Runs the package's tests with the engine instrumented, as CRAN does on its own machines ("additional issues"):
#   asan      AddressSanitizer and UndefinedBehaviorSanitizer
#   valgrind  memcheck on an ordinary build
# (ThreadSanitizer runs on the engine without R, see cpp_tests/README.md.) Nothing is deleted: everything is built in a new
# temporary directory.
# Usage: scripts/sanitizer_valgrind_check.sh [asan] [valgrind]   (default: both)
# TEST_FILTER (environment): which test files to run (a regular expression).
set -euo pipefail
cd "$(dirname "$0")/.."
modes=("$@")
[ ${#modes[@]} -eq 0 ] && modes=(asan valgrind)
work="$(mktemp -d)"
echo "working in $work"
tests="$PWD/bartMachine/tests/testthat"

# R itself is not instrumented, so the sanitizers' runtime must be loaded before it, also while the package is installed
# (R loads the library then)
runtime="$(gcc -print-file-name=libasan.so) $(gcc -print-file-name=libubsan.so)"
export ASAN_OPTIONS=detect_leaks=0

build() { # directory, compiler flags, libraries to preload
  mkdir -p "$1/lib"
  scripts/copy_package.sh "$1"
  printf 'CXXFLAGS=-g -O1 -fno-omit-frame-pointer -Wno-ignored-attributes %s\nCXX17FLAGS=$(CXXFLAGS)\nCXX20FLAGS=$(CXXFLAGS)\nLDFLAGS=%s\nMAKEFLAGS=-j4\n' "$2" "$2" > "$1/Makevars"
  LD_PRELOAD="$3" R_MAKEVARS_USER="$1/Makevars" R CMD INSTALL --no-docs --no-test-load -l "$1/lib" "$1/bartMachine" > "$1/install.log" 2>&1 ||
    { tail -40 "$1/install.log"; exit 1; }
}
cat > "$work/run.R" <<'R'
a <- commandArgs(TRUE)
.libPaths(c(a[1], .libPaths()))
Sys.setenv(NOT_CRAN = "true")
library(testthat)
library(bartMachine)
set_bart_machine_num_cores(2, verbose = FALSE)
r <- as.data.frame(test_dir(a[2], package = "bartMachine", load_package = "installed", filter = a[3], stop_on_failure = FALSE, reporter = "minimal"))
cat("\n", sum(r$nb), "checks,", sum(r$failed) + sum(r$error), "failed\n")
quit(status = as.integer(sum(r$failed) + sum(r$error) > 0))
R
status=0
for mode in "${modes[@]}"; do
  dir="$work/$mode"
  mkdir "$dir"
  log="$dir/tests.log"
  case "$mode" in
    asan)
      build "$dir" "-fsanitize=address,undefined" "$runtime"
      LD_PRELOAD="$runtime" \
        Rscript "$work/run.R" "$dir/lib" "$tests" \
        "${TEST_FILTER:-cran-smoke|import|grid-split-points|interaction-constraints|permutation-constraints|num-chains|more-arguments|coverage-predict}" > "$log" 2>&1 || status=1
      ;;
    valgrind)
      build "$dir" "" ""
      R -d "valgrind --leak-check=no" --vanilla --no-echo -f "$work/run.R" --args "$dir/lib" "$tests" \
        "${TEST_FILTER:-cran-smoke}" > "$log" 2>&1 || status=1
      ;;
    *) echo "unknown mode $mode"; exit 2 ;;
  esac
  echo "== $mode"
  grep -E 'checks,|ERROR SUMMARY' "$log" || { tail -30 "$log"; status=1; }
  if grep -qE 'ERROR: AddressSanitizer|runtime error:|Invalid (read|write)|uninitialised' "$log" && grep -E -A14 'ERROR: AddressSanitizer|runtime error:|Invalid (read|write)|uninitialised' "$log" | grep -q 'bartMachine\|bart_'; then
    grep -E -A14 'ERROR: AddressSanitizer|runtime error:|Invalid (read|write)|uninitialised' "$log" | head -60
    status=1
  fi
done
exit $status
