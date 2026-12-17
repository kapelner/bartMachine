#!/usr/bin/env bash
# scripts/dev/merge_changes.sh [--clean]: prints the entries of changes/*.md (see changes/README.md) grouped by target document and
# section, for the integration step to paste into NEWS.md, FINISHED.md and ROADMAP.md. With --clean, deletes the entry files.
set -uo pipefail
root="$(cd "$(dirname "$0")/../.." && pwd)"
shopt -s nullglob
entries=()
for f in "$root"/changes/*.md; do [ "$(basename "$f")" = README.md ] || entries+=("$f"); done
if [ "${#entries[@]}" = 0 ]; then echo "no change entries"; exit 0; fi
if [ "${1:-}" = "--clean" ]; then rm -v "${entries[@]}"; exit 0; fi
awk '
  FNR == 1 { title = ""; target = "" }
  /^# / && title == "" { title = substr($0, 3); next }
  /^## / { target = substr($0, 4); order[target] = order[target] ? order[target] : ++n; next }
  target != "" { text[target] = text[target] $0 "\n"; if (!(target SUBSEP FILENAME in seen)) { seen[target SUBSEP FILENAME]; from[target] = from[target] " " FILENAME } }
  END {
    for (t in order) keys[order[t]] = t
    m = asort(keys, sorted)
    for (i = 1; i <= m; i++) { t = sorted[i]; printf "===== %s\n%s\n", t, text[t] }
  }' "${entries[@]}" | sed '/^$/N;/^\n$/D'
echo "(${#entries[@]} entry files; run with --clean after merging them)"
