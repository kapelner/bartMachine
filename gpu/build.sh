#!/usr/bin/env bash
# gpu/build.sh OUTPUT_DIR: compiles the GPU library with AdaptiveCpp's acpp (on the PATH, or ACPP=/path/to/acpp) into OUTPUT_DIR.
# One library serves the GPUs of all vendors: AdaptiveCpp compiles the kernels for the one it finds when they are first used.
set -euo pipefail
out="${1:?usage: gpu/build.sh OUTPUT_DIR}"
here="$(cd "$(dirname "$0")" && pwd)"
acpp="${ACPP:-acpp}"
acpp="$(command -v "$acpp")" || { echo "acpp was not found: install AdaptiveCpp or set ACPP (gpu/README.md)" >&2; exit 1; }
case "$acpp" in /*) ;; *) acpp="$PWD/$acpp" ;; esac
mkdir -p "$out"
case "$(uname -s)" in Darwin) name=libbartmachine_gpu.dylib ;; *) name=libbartmachine_gpu.so ;; esac
work="$(mktemp -d)"; trap 'rm -rf "$work"' EXIT
flags=(--acpp-targets=generic --acpp-pcuda -std=c++17 -O3 -ffp-contract=off -fPIC -fvisibility=hidden -Wall -I . -I ../bartMachine/src)
jobs=()
for part in library kernels_double kernels_float; do
  (cd "$here" && exec "$acpp" "${flags[@]}" -c "$part.cpp" -o "$work/$part.o") & jobs+=($!)  # relative, as the kernels keep the name of their file
done
for job in "${jobs[@]}"; do wait "$job"; done
"$acpp" --acpp-targets=generic --acpp-pcuda -shared "$work"/*.o -o "$out/$name"
echo "$out/$name"
