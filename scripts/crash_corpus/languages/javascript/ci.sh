#!/usr/bin/env bash
# ci.sh CORPUS RESULTS: the crash corpus in JavaScript, with the addon of Node (see ../README.md)
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
python bindings/vendor.py javascript/engine
(cd javascript && npm install --omit=dev --no-audit --no-fund)
python "$here/../drive.py" "$1" "$2" -- node "$here/run.mjs"
