#!/usr/bin/env bash
# Reinstalls the package into the default library if bartMachine/src, configure or DESCRIPTION changed between two commits, so
# that the installed build never lags the checkout. Called by the post-merge and post-rewrite hooks.
set -euo pipefail
cd "$(git rev-parse --show-toplevel)"
from="$1"
to="$2"
git rev-parse --verify -q "$from" > /dev/null || exit 0
if git diff --quiet "$from" "$to" -- bartMachine/src bartMachine/configure bartMachine/DESCRIPTION; then
  exit 0
fi
# A run that uses the default library holds a shared lock on default-lib.lock (scripts/dev/run_copy.sh takes it): replacing the
# package under it would break it ("lazy-load database is corrupt"), so then nothing is reinstalled and the hook says so.
locks="${BARTMACHINE_SLOT_DIR:-/tmp/bartmachine-slots}"
mkdir -p "$locks"
exec {lock}>>"$locks/default-lib.lock"
if ! flock -n -x "$lock"; then
  echo "the compiled code of bartMachine changed, but a run is using the default library: not reinstalling."
  echo "Reinstall when it is done: scripts/rebuild_after_pull.sh $from $to"
  exit 0
fi
echo "the compiled code of bartMachine changed: reinstalling it"
work="$(mktemp -d)"
scripts/copy_package.sh "$work"
scripts/dev/compute_slot.sh R CMD INSTALL "$work/bartMachine" > "$work/install.log" 2>&1 ||
  { tail -40 "$work/install.log"; echo "the installation failed"; exit 1; }
