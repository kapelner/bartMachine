#!/usr/bin/env bash
# ci.sh CORPUS RESULTS: the crash corpus in Swift (see ../README.md)
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
python bindings/vendor.py swift/Sources/CBartEngine
swift build -c release --package-path "$here/runner" --scratch-path swift/.build/crash_corpus
python "$here/../drive.py" "$1" "$2" -- swift/.build/crash_corpus/release/Runner
