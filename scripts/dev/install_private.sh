#!/usr/bin/env bash
# install_private.sh <library> [git ref]: installs bartMachine into <library> (created if needed) from a clean copy, never from
# the working tree, so that no object files land in bartMachine/src and no one else's installed package changes.
#   without a ref: the working tree as it is now, uncommitted edits included (copied by scripts/copy_package.sh)
#   with a ref:    that commit, taken with git archive (e.g. a release tag, or HEAD to leave uncommitted edits out)
# Refuses the default library (only a person or the final integration step updates it: pass --default to mean it) and the
# libraries of other sessions under ~/R/bartMachine_* unless named exactly. Writes <library>/bartMachine.source: commit, whether
# the tree had uncommitted edits, date. Runs under compute_slot.sh. Note: copy_package.sh leaves out the vignettes.
set -euo pipefail
root="$(cd "$(dirname "$0")/../.." && pwd)"
default=0
if [ "${1:-}" = "--default" ]; then default=1; shift; fi
lib="${1:?usage: install_private.sh [--default] <library> [git ref]}"
ref="${2:-}"
mkdir -p "$lib"; lib="$(cd "$lib" && pwd)"
default_lib="$(Rscript -e 'cat(normalizePath(.libPaths()[1]))')"
if [ "$lib" = "$default_lib" ] && [ "$default" = 0 ]; then
  echo "install_private: $lib is the default library; install there only on purpose, with --default" >&2; exit 2
fi
work="$(mktemp -d)"
trap 'rm -rf "$work"' EXIT
if [ -n "$ref" ]; then
  commit="$(git -C "$root" rev-parse --verify "$ref^{commit}")"; dirty=no
  mkdir "$work/src"
  git -C "$root" archive "$commit" bartMachine | tar -C "$work/src" -xf -
  mkdir -p "$work/src/scripts"; cp "$root/scripts/copy_package.sh" "$work/src/scripts/" # old commits have no copy_package.sh
  mkdir "$work/copy"; "$work/src/scripts/copy_package.sh" "$work/copy"
else
  commit="$(git -C "$root" rev-parse HEAD)"
  dirty="$( [ -z "$(git -C "$root" status --porcelain -- bartMachine)" ] && echo no || echo yes)"
  mkdir "$work/copy"; "$root/scripts/copy_package.sh" "$work/copy"
fi
echo "install_private: installing $commit (uncommitted edits: $dirty) into $lib"
if ! "$root/scripts/dev/compute_slot.sh" R CMD INSTALL --no-docs -l "$lib" "$work/copy/bartMachine" > "$work/install.log" 2>&1; then
  tail -40 "$work/install.log"; echo "RESULT install fail $lib"; exit 1
fi
printf 'commit: %s\nuncommitted_edits: %s\ninstalled: %s\n' "$commit" "$dirty" "$(date -u +%FT%TZ)" > "$lib/bartMachine.source"
echo "RESULT install ok $lib $commit dirty=$dirty"
