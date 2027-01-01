#!/usr/bin/env bash
# ci.sh CORPUS RESULTS: the crash corpus in Erlang (see ../README.md)
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
python3 bindings/vendor.py erlang/c_src/engine
(cd erlang && rebar3 compile)
ebin=$PWD/erlang/_build/default/lib/bartmachine/ebin
runner=$(mktemp -d)
erlc -pa "$ebin" -o "$runner" "$here/crash_corpus.erl"
python3 "$here/../drive.py" "$1" "$2" -- erl -noshell -pa "$ebin" "$runner" -s crash_corpus -extra
