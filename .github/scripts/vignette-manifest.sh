#!/usr/bin/env bash
# Prints the SHA-256 of the files the prebuilt vignettes are made from and of the vignettes themselves, one
# "<hash>  <path>" line each, paths from the repository root. scripts/vignette/build_web_vignette.R saves this in
# scripts/vignette/prebuilt.sha256 after building; .github/scripts/check-vignettes-fresh.sh compares it with the files.
set -euo pipefail
cd "$(dirname "$0")/../.."
{
  ls bartMachine/vignettes/bartMachine.Rnw bartMachine/vignettes/*.bib bartMachine/vignettes/*.png
  ls scripts/vignette/build_web_vignette.R scripts/vignette/web_vignette.lua
  ls bartMachine/vignettes/bartMachine.pdf bartMachine/vignettes/bartMachine-html.html
} | LC_ALL=C sort | xargs sha256sum
