#!/usr/bin/env bash
# Compiles the engine for browsers with Emscripten into wasm/ (bartmachine.mjs and bartmachine.wasm). One thread: threads of WebAssembly need a page that is served
# with special HTTP headers (cross-origin isolation). JOBS: compilers at once (default 2).
set -euo pipefail
cd "$(dirname "$0")/.."
[ -f engine/VERSION ] || { echo "the engine is missing: npm run vendor" >&2; exit 1; }
mkdir -p wasm build/wasm
version="$(cat engine/VERSION)"
compile() {
  emcc -std=c++17 -O3 -fwasm-exceptions -Iengine/cpp -Iengine/src -isystem engine/include "-DBART_VERSION=\"$version\"" -c "$1" -o "build/wasm/$(basename "$1" .cpp).o"
}
export -f compile
export version
printf '%s\n' src/wasm.cpp engine/cpp/*.cpp engine/src/bart_*.cpp | xargs -P "${JOBS:-2}" -I{} bash -c 'compile {}'
emcc -O3 -fwasm-exceptions -lembind build/wasm/*.o -o wasm/bartmachine.mjs \
  -sMODULARIZE=1 -sEXPORT_ES6=1 -sENVIRONMENT=web,worker,node -sALLOW_MEMORY_GROWTH=1 -sMAXIMUM_MEMORY=4GB -sSTACK_SIZE=1MB -sFILESYSTEM=0
ls -l wasm
