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
echo "the compiled code of bartMachine changed: reinstalling it"
work="$(mktemp -d)"
scripts/copy_package.sh "$work"
R CMD INSTALL "$work/bartMachine" > "$work/install.log" 2>&1 || { tail -40 "$work/install.log"; echo "the installation failed"; exit 1; }
