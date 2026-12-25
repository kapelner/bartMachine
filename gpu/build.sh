#!/usr/bin/env bash
# gpu/build.sh OUTPUT_DIR: compiles the GPU library with AdaptiveCpp's acpp (on the PATH, or ACPP=/path/to/acpp) into OUTPUT_DIR.
# One library serves the GPUs of all vendors: AdaptiveCpp compiles the kernels for the one it finds when they are first used.
# On Windows it runs in Git Bash, in the environment of Visual Studio's command prompt for x64.
set -euo pipefail
out="${1:?usage: gpu/build.sh OUTPUT_DIR}"
here="$(cd "$(dirname "$0")" && pwd)"
acpp="${ACPP:-acpp}"
acpp="$(command -v "$acpp")" || { echo "acpp was not found: install AdaptiveCpp or set ACPP (gpu/README.md)" >&2; exit 1; }
case "$acpp" in /*) ;; *) acpp="$PWD/$acpp" ;; esac
mkdir -p "$out"
run=("$acpp"); system=(-fPIC); link=()
case "$(uname -s)" in
  Darwin) name=libbartmachine_gpu.dylib; link=(-Wl,-headerpad_max_install_names) ;;  # room for gpu/package_macos.sh
  MINGW* | MSYS*) name=bartmachine_gpu.dll; run=(python "$acpp"); link=(-fms-runtime-lib=dll -Wl,-nodefaultlib:libcmt)  # the C++ runtime that AdaptiveCpp's DLLs use; clang adds the static one too
    system=(-fms-runtime-lib=dll -D_DISABLE_CONSTEXPR_MUTEX_CONSTRUCTOR) ;;  # the latter: works if the program loaded an older msvcp140.dll
  *) name=libbartmachine_gpu.so ;;
esac
work="$(mktemp -d)"; trap 'rm -rf "$work"' EXIT
flags=(--acpp-targets=generic --acpp-pcuda -std=c++17 -O3 -ffp-contract=off "${system[@]}" -fvisibility=hidden -Wall -I . -I ../bartMachine/src)
jobs=()
for part in library kernels_double kernels_float; do
  (cd "$here" && exec "${run[@]}" "${flags[@]}" -c "$part.cpp" -o "$work/$part.o") & jobs+=($!)  # relative, as the kernels keep the name of their file
done
for job in "${jobs[@]}"; do wait "$job"; done
"${run[@]}" --acpp-targets=generic --acpp-pcuda ${link[@]+"${link[@]}"} -shared "$work"/*.o -o "$out/$name"
echo "$out/$name"
