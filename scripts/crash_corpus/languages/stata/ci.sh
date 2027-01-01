#!/usr/bin/env bash
# ci.sh CORPUS RESULTS: the crash corpus in the plugin of Stata, which a stand-in for Stata (stata/tests/host.py) drives (see ../README.md)
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
python bindings/vendor.py python/engine
cmake -S stata/plugin -B build/stata -DBART_ENGINE="$PWD/python/engine"
cmake --build build/stata --target plugin --parallel "${CMAKE_BUILD_PARALLEL_LEVEL:-4}"
export BARTMACHINE_PLUGIN="$PWD/build/stata/bartmachine.plugin"
python "$here/../drive.py" "$1" "$2" -- python "$here/run.py"
