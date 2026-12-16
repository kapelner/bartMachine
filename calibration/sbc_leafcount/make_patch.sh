#!/bin/bash
# Regenerates leafcount_fix.diff against the main tree's current files. For each changed file, the edits made in the
# copy (MINE, from the snapshot BASE of the main tree's file taken when the edits started) are merged 3-way into the
# main tree's current file (git merge-file), and the patch is the diff from the current file to the merged one.
# Usage: bash make_patch.sh <base_dir> <mine_dir>  (both hold bartMachine/... paths); run from anywhere.
set -eu
BASE="$1"; MINE="$2"; MAIN=/home/kapelner/workspace/bartMachine; OUT=$MAIN/calibration/sbc_leafcount/leafcount_fix.diff
TMP=$(mktemp -d)
FILES="bartMachine/java/bartMachine/bartMachine_g_mh.java bartMachine/java/bartMachine/bartMachine_d_init.java bartMachine/NEWS.md bartMachine/vignettes/bartMachine.Rnw"
NEW="bartMachine/tests/testthat/test-mh-tree-proposals.R"
: > "$OUT"
for f in $FILES; do
  mkdir -p "$TMP/$(dirname $f)"
  cp "$MINE/$f" "$TMP/$f"
  if ! git merge-file -p "$MINE/$f" "$BASE/$f" "$MAIN/$f" > "$TMP/$f.merged"; then
    echo "CONFLICT in $f: resolve $TMP/$f.merged by hand" >&2; exit 1
  fi
  (cd "$MAIN" && diff -u --label "a/$f" --label "b/$f" "$f" "$TMP/$f.merged") >> "$OUT" || true
done
for f in $NEW; do
  if [ -e "$MAIN/$f" ]; then echo "$f exists in the main tree" >&2; exit 1; fi
  diff -u --label /dev/null --label "b/$f" /dev/null "$MINE/$f" >> "$OUT" || true
done
(cd "$MAIN" && git apply --check "$OUT") && echo "leafcount_fix.diff regenerated; git apply --check passes"
grep '^+++ ' "$OUT" | sed 's#^+++ b/#  #'
