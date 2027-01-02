#!/usr/bin/env bash
# Fails when the prebuilt vignettes (R/vignettes/bartMachine.pdf and bartMachine-html.html, shipped as is
# with the R.rsp::asis engine) were not rebuilt after a change to what they are made from, or were changed by hand.
# A fresh build cannot be compared byte for byte (pdfTeX stamps dates, and TeX and pandoc versions differ between
# machines), so the build records the hashes of its inputs and outputs and this compares them with the files.
set -euo pipefail
cd "$(dirname "$0")/../.."
manifest=scripts/vignette/prebuilt.sha256
python3 scripts/vignette/burn_in_page.py check   # burn-in.Rmd is what its source and the languages' vignettes give
if diff -u "$manifest" <(.github/scripts/vignette-manifest.sh); then
  echo "The prebuilt vignettes match their sources."
else
  echo "::error::The prebuilt vignettes are stale or were edited by hand (lines with - are recorded, + are now)." \
    "Run: Rscript scripts/vignette/build_web_vignette.R and commit R/vignettes/bartMachine.pdf," \
    "R/vignettes/bartMachine-html.html, R/vignettes/burn-in.Rmd, R/vignettes/burn-in.html and $manifest."
  exit 1
fi
