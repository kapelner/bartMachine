#!/usr/bin/env bash
# Builds the CRAN tarball from a clean checkout of a commit, checks it, and (only with --submit) uploads it to win-builder and
# mac-builder. Run it yourself, once per release.
# Usage: scripts/release_tarball.sh [--submit] [commit, default HEAD]
set -euo pipefail
cd "$(dirname "$0")/.."
submit=0
[ "${1:-}" = "--submit" ] && { submit=1; shift; }
commit="${1:-HEAD}"
work="$(mktemp -d)"
git archive "$commit" bartMachine | tar -x -C "$work"
python3 scripts/sync_version.py --check
for check in check_core_no_rcpp.py check_cpp_safety.py check_thread_determinism.py check_interrupts.py; do python3 "scripts/$check"; done
scripts/check_unity_build_safety.sh
cd "$work"
# the portable build, whatever is set in this shell: a tuned one has flags that CRAN does not allow
BARTMACHINE_PORTABLE=1 R CMD build --compact-vignettes=gs+qpdf bartMachine
tarball="$(ls bartMachine_*.tar.gz)"
if tar -tzf "$tarball" | grep -E '\.(o|so|dll)$|/src/(unity_|Makevars|bartmachine_build_flags)'; then
  echo "the tarball holds build products"
  exit 1
fi
mkdir unpacked && tar -xzf "$tarball" -C unpacked
(cd unpacked/bartMachine && R_HOME="$(R RHOME)" BARTMACHINE_PORTABLE='' sh ./configure && ! grep -nE -- '-march|-mtune|override|\+=' src/Makevars) ||
  { echo "the default build is not portable"; exit 1; }
# without the flags of ~/.R/Makevars, which the check would report
: > Makevars
R_MAKEVARS_USER="$work/Makevars" BARTMACHINE_PORTABLE=1 NOT_CRAN=true R CMD check --as-cran "$tarball"
echo "the tarball is $work/$tarball"
if [ "$submit" = 1 ]; then
  for queue in R-devel R-release R-oldrelease; do
    curl -fsS -T "$tarball" "ftp://win-builder.r-project.org/$queue/"
  done
  curl -fsS -F "rflags=" -F "pkgfile=@$tarball" https://mac.r-project.org/macbuilder/v1/submit
  echo "submitted: the results come by e-mail to the maintainer"
else
  echo "not submitted (use --submit)"
fi
