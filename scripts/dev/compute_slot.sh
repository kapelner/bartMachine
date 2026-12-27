#!/usr/bin/env bash
# compute_slot.sh [--threads N] <command...>: runs the command holding one of the machine-wide compute slots, waiting until one
# is free. Every model fit, package build, C++ test run, sanitizer, fuzz or PGO run on this machine should go through it, so
# that several agents (or people) cannot overload the machine. A shared view is needed because pgrep inside a sandbox sees only
# the caller's own processes.
#
#   BARTMACHINE_SLOTS      number of slots (default 2; the WSL machine crashed with 7 heavy processes at once)
#   BARTMACHINE_SLOT_DIR   where the lock files live (default /tmp/bartmachine-slots, which every session shares)
#   --threads N            threads for the command (default: cores / slots, at least 1)
#
# The command gets OMP_NUM_THREADS, MAKEFLAGS=-jN, CMAKE_BUILD_PARALLEL_LEVEL, CTEST_PARALLEL_LEVEL, CARGO_BUILD_JOBS (cargo takes
# every core otherwise, whatever MAKEFLAGS says) and BARTMACHINE_THREADS set to the thread count, and R started by it calls
# set_bart_machine_num_cores(N) when bartMachine loads (through scripts/dev/Rprofile_slot.R, which then reads your own
# ~/.Rprofile).
set -uo pipefail
slots="${BARTMACHINE_SLOTS:-2}"
dir="${BARTMACHINE_SLOT_DIR:-/tmp/bartmachine-slots}"
cores="$(nproc 2>/dev/null || echo 2)"
threads=$(( cores / slots )); [ "$threads" -ge 1 ] || threads=1
if [ "${1:-}" = "--threads" ]; then threads="$2"; shift 2; fi
[ "$#" -gt 0 ] || { echo "usage: compute_slot.sh [--threads N] <command...>" >&2; exit 2; }
here="$(cd "$(dirname "$0")" && pwd)"
mkdir -p "$dir"; chmod 1777 "$dir" 2>/dev/null || true
export OMP_NUM_THREADS="$threads" BARTMACHINE_THREADS="$threads" MAKEFLAGS="-j$threads" \
  CMAKE_BUILD_PARALLEL_LEVEL="$threads" CTEST_PARALLEL_LEVEL="$threads" \
  CARGO_BUILD_JOBS="$threads" R_PROFILE_USER="$here/Rprofile_slot.R"
told=0
while true; do
  for s in $(seq 1 "$slots"); do
    exec {fd}>>"$dir/slot$s.lock"
    if flock -n "$fd"; then
      echo "$$ $(date -u +%FT%TZ) ${*:0:3}" > "$dir/slot$s.owner" 2>/dev/null || true
      "$@"; rc=$?
      flock -u "$fd"; exit "$rc"
    fi
    exec {fd}>&-
  done
  if [ "$told" = 0 ]; then echo "compute_slot: all $slots slots busy, waiting ($(cat "$dir"/slot*.owner 2>/dev/null | tr '\n' ';'))" >&2; told=1; fi
  sleep 10
done
