#!/usr/bin/env bash
# ci.sh CORPUS RESULTS: the crash corpus in Octave (see ../README.md)
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
python3 bindings/vendor.py matlab/engine
octave="octave --norc --no-gui --no-window-system"
(cd matlab && $octave --eval make)
export RUNNER_PATH="$PWD/matlab:$here"
# Octave takes no arguments beside --eval, so they go through the environment. In MATLAB: run_corpus(CORPUS, RESULTS, FIRST_CASE) with both folders on the path
python3 "$here/../drive.py" "$1" "$2" -- sh -c "CORPUS=\$1 RESULTS=\$2 FIRST=\$3 exec $octave --eval \
  'addpath(getenv(\"RUNNER_PATH\")); run_corpus(getenv(\"CORPUS\"), getenv(\"RESULTS\"), str2double(getenv(\"FIRST\")))'" sh
