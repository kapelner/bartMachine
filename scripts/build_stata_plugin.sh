#!/bin/sh
# Builds the plugin of the Stata package for one of the four platforms of Stata, the way .github/workflows/release-stata.yml does:
#
#   scripts/build_stata_plugin.sh PLATFORM ENGINE OUT
#
#   PLATFORM  linux-x86_64 | macos-aarch64 | macos-x86_64 | windows-x86_64
#   ENGINE    a folder made by `python3 bindings/vendor.py ENGINE`
#   OUT       gets the plugin under the name that stata/bartmachine.pkg gives it: bartmachine_linux64.plugin, bartmachine_macarm64.plugin,
#             bartmachine_macintel64.plugin or bartmachine_win64.plugin
#
# CMake builds in BART_BUILD_DIR (default: OUT/../build-stata-PLATFORM), with BART_BUILD_JOBS compile jobs (default 4).
#
# How each platform is built is that of scripts/build_native_library.sh (Linux in manylinux_2_28 with OpenMP; macOS without OpenMP, for 11.0
# and later; Windows with MinGW-w64 and its runtimes linked statically), but that on Linux libstdc++ and libgcc are linked in, so that a
# plugin shares nothing with the libraries that Stata brings. At the end the script lists what the plugin needs and exports, and fails if it is
# anything else.
set -eu
[ $# -eq 3 ] || { sed -n '2,13p' "$0"; exit 2; }
platform=$1 engine=$2 out=$3
[ -f "$engine/CMakeLists.txt" ] && [ -f "$engine/VERSION" ] || { echo "$engine was not made by bindings/vendor.py" >&2; exit 1; }
here=$(cd "$(dirname "$0")/.." && pwd)
build=${BART_BUILD_DIR:-$(dirname "$out")/build-stata-$platform}
engine=$(cd "$engine" && pwd)

case $platform in
  linux-x86_64) name=linux64; set -- ;;
  macos-aarch64) name=macarm64; set -- -DBART_OPENMP=OFF -DCMAKE_OSX_ARCHITECTURES=arm64 -DCMAKE_OSX_DEPLOYMENT_TARGET=11.0 ;;
  macos-x86_64) name=macintel64; set -- -DBART_OPENMP=OFF -DCMAKE_OSX_ARCHITECTURES=x86_64 -DCMAKE_OSX_DEPLOYMENT_TARGET=11.0 ;;
  # without OpenMP the build stops, and libgomp is linked statically, as in build_native_library.sh
  windows-x86_64) name=win64; set -- -G Ninja -DCMAKE_CXX_FLAGS=-Wa,-mbig-obj -DCMAKE_REQUIRE_FIND_PACKAGE_OpenMP=ON \
    "-DOpenMP_gomp_LIBRARY=$(gcc -print-file-name=libgomp.a)" ;;
  *) echo "Stata has no platform $platform" >&2; exit 2 ;;
esac

rm -rf "$build"
cmake -S "$here/stata/plugin" -B "$build" -DCMAKE_BUILD_TYPE=Release -DBART_ENGINE="$engine" "$@"
cmake --build "$build" --config Release --target plugin --parallel "${BART_BUILD_JOBS:-4}"
mkdir -p "$out"
plugin=$out/bartmachine_$name.plugin
cp "$build/bartmachine.plugin" "$plugin"

echo "== $plugin ($(wc -c < "$plugin") bytes), engine $(cat "$engine/VERSION")"
fail=0
case $platform in
  linux-*)
    needed=$(objdump -p "$plugin" | awk '$1 == "NEEDED" { print $2 }')
    exports=$(nm -D --defined-only "$plugin" | awk '{ print $3 }' | sort | tr '\n' ' ')
    expected=' libgomp.so.1 libm.so.6 libc.so.6 libpthread.so.0 libdl.so.2 librt.so.1 ld-linux-x86-64.so.2 '
    wanted='pginit stata_call '
    glibc=$(objdump -T "$plugin" | grep -o 'GLIBC_[0-9.]*' | sort -u -V | tail -1)
    echo "newest glibc symbol: $glibc"
    if [ "$(printf '%s\nGLIBC_2.28\n' "$glibc" | sort -V | tail -1)" != GLIBC_2.28 ]; then
      echo "$glibc is newer than the glibc 2.28 of manylinux_2_28" >&2; fail=1
    fi ;;
  macos-*)
    lipo -info "$plugin"
    needed=$(otool -L "$plugin" | tail -n +2 | awk '{ print $1 }')
    exports=$(nm -gU "$plugin" | awk '{ print $3 }' | sort | tr '\n' ' ')
    expected=' /usr/lib/libc++.1.dylib /usr/lib/libSystem.B.dylib '
    wanted='_pginit _stata_call ' ;;
  windows-*)
    needed=$(objdump -p "$plugin" | awk '/DLL Name:/ { print $3 }' | tr '[:upper:]' '[:lower:]')
    exports=$(objdump -p "$plugin" | awk '/\[Ordinal\/Name Pointer\] Table/ { on = 1; next } on && NF == 0 { on = 0 } on && $1 ~ /^\[/ { print $NF }' | sort | tr '\n' ' ')
    expected=' kernel32.dll user32.dll advapi32.dll msvcrt.dll ucrtbase.dll '
    wanted='pginit stata_call ' ;;
esac
# shellcheck disable=SC2086 # one line, split on purpose
echo "needs:" $needed
echo "exports: $exports"
for n in $needed; do
  case "$expected" in *" $n "*) continue ;; esac
  case $n in api-ms-win-*) continue ;; esac
  echo "unexpected dependency $n" >&2; fail=1
done
[ "$exports" = "$wanted" ] || { echo "the plugin must export $wanted and nothing else" >&2; fail=1; }
[ "$fail" = 0 ] || exit 1
echo "built $plugin"
