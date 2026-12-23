#!/usr/bin/env bash
# Runs one script of this folder in chunks, so that other sessions get the compute slot in between: each chunk is one run_copy.sh call (a copy of the
# script, one slot, provenance in run_info.txt) that starts no unit after CHUNK_SECONDS (default 720) and exits with 75 while units are left.
# Usage: run_chunks.sh <run dir parent> <script.R> [arguments of the script]
set -u
here="$(cd "$(dirname "$0")" && pwd)"; parent="$1"; script="$2"; shift 2
export CHUNK_SECONDS="${CHUNK_SECONDS:-720}"
# Before each chunk: stop on a full disk, or once the kernel has reported a failed write to swap or any error of the disk that holds the results. Failed reads
# of swap are only recorded: they kill the process that needs the page instead of giving it wrong data.
t0="$(cut -d. -f1 /proc/uptime)"
errors_since_start() { dmesg 2>/dev/null | awk -F'[][]' -v t0="$t0" '$2 + 0 >= t0 && /rror/' | grep -E "$1"; }
while true; do
  free_gb="$(df --output=avail -BG /mnt/c 2>/dev/null | tail -1 | tr -dc 0-9)"
  bad="$(errors_since_start '\(WRITE\)|[Ww]rite-error|sdd|EXT4-fs' | tail -3)"
  errors_since_start 'Read-error' | sed 's/^/swap read error (not a reason to stop): /' | tail -3
  if [ "${free_gb:-99}" -lt 5 ] || [ -n "$bad" ]; then echo "CHUNKS $script STOPPED: ${free_gb} GB free on C:; $bad"; exit 3; fi
  "$here/../../scripts/dev/run_copy.sh" "$parent" "$here/$script" "$@"; rc=$?
  [ "$rc" = 75 ] || { echo "CHUNKS $script exit $rc"; exit "$rc"; }
  sleep 180
done
