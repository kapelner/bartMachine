#!/usr/bin/env bash
# ci.sh CORPUS RESULTS: the crash corpus in Go (see ../README.md)
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
python go/vendor_engine.py
runner="$(mktemp -d)/crashcorpus"
CGO_ENABLED=1 go -C "$here" build -o "$runner" .
python "$here/../drive.py" "$1" "$2" -- "$runner"
