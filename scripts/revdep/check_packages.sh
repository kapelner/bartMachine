#!/usr/bin/env bash
# R CMD check of every CRAN package that uses bartMachine, with the version in each of two libraries, and the differences.
# Suggested packages that are not installed are left out by the check (_R_CHECK_FORCE_SUGGESTS_), alike for both versions.
# The packages may write their caches (fonts, downloads) to a folder of this run, as the home folder can be read-only in a sandbox.
# To hold a compute slot per package, call it with a directory of one .tar.gz at a time.
# Usage: scripts/revdep/check_packages.sh <directory with the packages' .tar.gz> <library with the old bartMachine> <with the new>
set -euo pipefail
src="$(cd "$1" && pwd)"; old="$(cd "$2" && pwd)"; new="$(cd "$3" && pwd)"
out="$(mktemp -d)"
echo "results in $out"
export _R_CHECK_FORCE_SUGGESTS_=false OMP_THREAD_LIMIT=2 NOT_CRAN=false
export XDG_CACHE_HOME="$out/cache" XDG_CONFIG_HOME="$out/config" XDG_DATA_HOME="$out/data"
mkdir -p "$XDG_CACHE_HOME" "$XDG_CONFIG_HOME" "$XDG_DATA_HOME"
for tarball in "$src"/*.tar.gz; do
  name="$(basename "$tarball" | sed 's/_.*//')"
  for version in old new; do
    mkdir -p "$out/$version"
    (cd "$out/$version" && R_LIBS="${!version}" timeout 2400 R CMD check --no-manual --no-build-vignettes "$tarball" > "$name.out" 2>&1) || true
    echo "$name, $version: $(grep -E '^Status' "$out/$version/$name.out" || echo 'did not finish')"
  done
  # times in parentheses differ from run to run
  diff <(sed -E 's/ \[[0-9.]+[sm].*\]//' "$out/old/$name.out" | grep -vE "log directory|^\* using session|Status") \
       <(sed -E 's/ \[[0-9.]+[sm].*\]//' "$out/new/$name.out" | grep -vE "log directory|^\* using session|Status") | head -60 || true
done
