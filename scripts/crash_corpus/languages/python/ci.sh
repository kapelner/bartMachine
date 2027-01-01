#!/usr/bin/env bash
# ci.sh CORPUS RESULTS: the crash corpus in Python (see ../README.md)
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
python bindings/vendor.py python/engine
python -m pip install ./python pandas
python "$here/../drive.py" "$1" "$2" -- python "$here/run.py"
