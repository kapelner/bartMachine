#!/usr/bin/env bash
# run_on_vm.sh USER@HOST [SSH_OPTION...]: runs the GPU prediction test on a rented AMD machine, from your own computer.
# Copies vm_test.sh and forest.cpp there, runs them, and brings the results back into ./amd-results-<time>/.
# Example: scripts/gpu/amd/run_on_vm.sh root@203.0.113.7 -i ~/.ssh/id_ed25519
# If the connection drops, run it again: finished build steps are kept.
set -uo pipefail
[ "$#" -ge 1 ] || { sed -n '2,5p' "$0" | sed 's/^# //'; exit 2; }
host="$1"; shift
here="$(cd "$(dirname "$0")" && pwd)"
opts=(-o StrictHostKeyChecking=accept-new -o ServerAliveInterval=30 "$@")
out="amd-results-$(date +%Y%m%d-%H%M%S)"

tar -C "$here" -cf - vm_test.sh forest.cpp | ssh "${opts[@]}" "$host" 'mkdir -p gpu-test && tar -C gpu-test -xf -' \
  || { echo "RESULT amd-gpu fail cannot copy the files to $host"; exit 1; }
ssh "${opts[@]}" "$host" 'bash gpu-test/vm_test.sh'
status=$?
mkdir -p "$out"
ssh "${opts[@]}" "$host" 'tar -C gpu-test -cf - results' | tar -C "$out" --strip-components=1 -xf - \
  && echo "Results are in $out/" || echo "Could not fetch the results: they are on $host in gpu-test/results/"
echo
echo "DESTROY the machine now if you are done: one that is only powered off still costs money."
exit "$status"
