#!/usr/bin/env bash
# Runs the calibration study (calibration/run_study.R, without the other BART packages) with the bartMachine in each of two
# libraries, on the same data and folds, for calibration/versions/compare.R.
# Usage: calibration/versions/run.sh <library old> <library new> <out directory> [replicates of the simulations, 30] [cores, 4]
# Finished components are skipped. JOBS (environment): components at a time, default 3.
set -euo pipefail
cd "$(dirname "$0")/../.."
export OLD="$(cd "$1" && pwd)" NEW="$(cd "$2" && pwd)"; mkdir -p "$3"; export OUT="$(cd "$3" && pwd)" REPS="${4:-30}" CORES="${5:-4}"
# for versions before 2.0.0
printf 'options(java.parameters = c("-Xmx3g", "--add-modules=jdk.incubator.vector"))\n' > "$OUT/profile.R"
export R_PROFILE_USER="$OUT/profile.R"
one() {
  component="$1"; version="$2"; file="$OUT/$version-$component.csv"
  [ -f "$file" ] && return 0
  lib="$OLD"; [ "$version" = new ] && lib="$NEW"
  if R_LIBS="$lib" Rscript calibration/run_study.R --component "$component" --reps "$REPS" --cores "$CORES" --competitors none \
    --out "$file.part" > "$OUT/$version-$component.log" 2>&1; then mv "$file.part" "$file"; echo "done: $version $component"
  else echo "FAILED: $version $component"; tail -3 "$OUT/$version-$component.log"; fi
}
export -f one
components="${COMPONENTS:-sim-friedman sim-linear sim-step sim-sparse sim-correlated sim-hetero sim-heavytail sim-highdim sbc bench-small bench-highdim bench-missing bench-letters bench-large}"
for c in $components; do echo "$c old"; echo "$c new"; done | xargs -P "${JOBS:-3}" -n 2 bash -c 'one "$0" "$1"'
