#!/usr/bin/env bash
# The whole study, resumable: one compute slot at a time, provenance by run_copy.sh, raw results outside the repository.
# Usage: R_LIBS=<library> run_all.sh <raw results dir> <out dir> <data sets> <chains> <reference chains> <reference iterations> [cells]
set -u
here="$(cd "$(dirname "$0")" && pwd)"; root="$(cd "$here/../.." && pwd)"; raw="$1"; out="$2"; shift 2
export CHUNK_SECONDS="${CHUNK_SECONDS:-3600}"
while true; do   # exit status 75: units are left, so the slot is released and asked for again
  "$root/scripts/dev/run_copy.sh" "$raw/runs" "$here/study.R" "$raw/units" "$root" "$@"; rc=$?
  [ "$rc" = 75 ] || break
  sleep 60
done
[ "$rc" = 0 ] || exit "$rc"
"$root/scripts/dev/run_copy.sh" "$raw/runs" "$here/analyze.R" "$raw/units" "$root" "$out"
