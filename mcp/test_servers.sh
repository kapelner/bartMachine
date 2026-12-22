#!/usr/bin/env bash
# mcp/test_servers.sh [r] [python] [javascript]: tests the MCP servers (by default all three, side by side), each with test_server.py and its unit tests, then
# compares their answers and passes their model files around (test_same_answers.py). scripts/dev/run mcp-test calls it, with bartMachine and jsonlite on R's
# library path. Works in copies in a new temporary folder. A server whose toolchain is missing, or whose WebAssembly build is out of date, is skipped, not failed.
#
#   MCP_PYTHON=<python>      a Python that has bartmachine, NumPy and pytest, instead of a new environment with python/ compiled into it
#   MCP_WASM=<folder>        a folder laid out as javascript/ with a built wasm/ and engine/, instead of the checkout's javascript/
#
# Ends with one line: RESULT mcp-test ok|fail r=ok|fail|skip python=... javascript=... same-answers=...
set -uo pipefail
mcp="$(cd "$(dirname "$0")" && pwd)"; root="$(dirname "$mcp")"
slot="$root/scripts/dev/compute_slot.sh"
export PATH="$HOME/.local/bin:$PATH" PYTHONDONTWRITEBYTECODE=1
if [ -z "${UV_CACHE_DIR:-}" ] && ! { mkdir -p "$HOME/.cache/uv" && [ -w "$HOME/.cache/uv" ]; } 2>/dev/null; then export UV_CACHE_DIR="${TMPDIR:-/tmp}/uv-cache"; fi
work="$(mktemp -d "${TMPDIR:-/tmp}/mcp-test-XXXXXX")"
trap 'rm -rf "$work"' EXIT
cp -r "$mcp" "$work/mcp"
servers=("$@"); [ $# -gt 0 ] || servers=(r python javascript)

r_() {
  command -v Rscript > /dev/null || { echo "no R"; return 77; }
  echo 'Rscript -e bartMachine::mcp_serve()' > "$work/r.command"
  python3 "$work/mcp/test_server.py"
}
python_() {
  local python="${MCP_PYTHON:-}"
  if [ -z "$python" ]; then
    command -v uv > /dev/null || { echo "no uv"; return 77; }
    python="$work/venv/bin/python"
    uv venv -q "$work/venv" --python /usr/bin/python3 || return 1
    (cd "$root" && git ls-files -co --exclude-standard -- python bindings bartMachine/DESCRIPTION LICENSE 'bartMachine/src/bart_*' | tar -cf - -T -) | tar -C "$work" -xf -
    python3 "$work/bindings/vendor.py" "$work/python/engine" | tail -1 || return 1
    uv pip install -q --python "$python" "$work/python" "numpy>=1.26" pytest || return 1
  fi
  export PYTHONPATH="$work/mcp/python/src"
  echo "env PYTHONPATH=$PYTHONPATH $python -m bartmachine_mcp" > "$work/python.command"
  "$python" -m pytest -q -p no:cacheprovider "$work/mcp/python/tests" && python3 "$work/mcp/test_server.py" "$python" -m bartmachine_mcp
}
javascript_() {
  command -v node > /dev/null || { echo "no node"; return 77; }
  local from="${MCP_WASM:-$root/javascript}"
  [ -f "$from/wasm/bartmachine.wasm" ] || { echo "no WebAssembly build in $from (npm run vendor and npm run build:wasm)"; return 77; }
  if [ "$from/src/wasm.cpp" -nt "$from/wasm/bartmachine.wasm" ]; then
    echo "the WebAssembly build in $from is older than its src/wasm.cpp: build it again (npm run vendor and npm run build:wasm there)"; return 77
  fi
  (cd "$work/mcp/javascript" && node scripts/vendor.mjs "$from") || return 1
  echo "node $work/mcp/javascript/bin/bartmachine-mcp.js" > "$work/javascript.command"
  (cd "$work/mcp/javascript" && node --test --test-reporter=dot test/units.test.js) && python3 "$work/mcp/test_server.py" node "$work/mcp/javascript/bin/bartmachine-mcp.js"
}

if [ "${MCP_TEST_HOLDS_SLOT:-}" != 1 ]; then  # one slot for all of them: a server fits on two threads at most, and small models
  trap - EXIT; rm -rf "$work"
  MCP_TEST_HOLDS_SLOT=1 exec "$slot" "$0" "$@"
fi
for s in "${servers[@]}"; do
  case "$s" in r|python|javascript) ;; *) echo "mcp/test_servers.sh: r, python or javascript, not $s" >&2; exit 2 ;; esac
  ( "${s}_" > "$work/$s.log" 2>&1; echo $? > "$work/$s.status" ) &
done
wait
line=""; verdict=ok; ready=()
for s in "${servers[@]}"; do
  echo "==== $s"; grep -v '^ok:' "$work/$s.log"; echo "$(grep -c '^ok:' "$work/$s.log") checks of the tools ok"
  case "$(cat "$work/$s.status")" in
    0) line="$line $s=ok"; ready+=("$s") ;;
    77) line="$line $s=skip" ;;
    *) line="$line $s=fail"; verdict=fail ;;
  esac
done
if [ "${#ready[@]}" -ge 2 ]; then
  echo "==== the servers against each other"
  for ((i = 0; i < ${#ready[@]}; i++)); do for ((j = i + 1; j < ${#ready[@]}; j++)); do  # the pairs side by side
    pair="${ready[i]}-${ready[j]}"
    ( python3 "$work/mcp/test_same_answers.py" "$(cat "$work/${ready[i]}.command")" "$(cat "$work/${ready[j]}.command")" > "$work/$pair.pair" 2>&1 ) &
  done; done
  wait
  same=ok
  for log in "$work"/*.pair; do
    echo "$(basename "$log" .pair):"; grep -v '^ok:' "$log" | cut -c1-400
    grep -q '^RESULT mcp-same-answers ok' "$log" || { same=fail; verdict=fail; }
  done
  line="$line same-answers=$same"
fi
echo "RESULT mcp-test $verdict$line"
[ "$verdict" = ok ]
