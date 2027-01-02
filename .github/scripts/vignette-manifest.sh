#!/usr/bin/env bash
# Prints the SHA-256 of the files the prebuilt vignettes are made from and of the vignettes themselves, one
# "<hash>  <path>" line each, paths from the repository root. scripts/vignette/build_web_vignette.R saves this in
# scripts/vignette/prebuilt.sha256 after building; .github/scripts/check-vignettes-fresh.sh compares it with the files.
set -euo pipefail
cd "$(dirname "$0")/../.."
{
  ls R/vignettes/bartMachine.Rnw R/vignettes/burn-in.Rmd R/vignettes/*.bib R/vignettes/*.png
  ls bindings/vignette/burn-in.src.md scripts/vignette/burn_in_page.py
  ls scripts/vignette/build_web_vignette.R scripts/vignette/web_vignette.lua
  ls R/vignettes/bartMachine.pdf R/vignettes/bartMachine-html.html R/vignettes/burn-in.html
} | LC_ALL=C sort | xargs sha256sum
