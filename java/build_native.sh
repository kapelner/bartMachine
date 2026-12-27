#!/bin/sh
# Compiles the engine for this machine into native/<os>-<arch>/, from where Maven puts it into the jar. Needs Python, CMake and a C++17 compiler,
# and the headers that ../bindings/vendor.py explains. On Windows run it in Git Bash.
set -eu
cd "$(dirname "$0")"
[ -d engine ] || python3 ../bindings/vendor.py engine
case "$(uname -s)" in
  Linux) os=linux library=libbart.so ;;
  Darwin) os=macos library=libbart.dylib ;;
  MINGW* | MSYS* | CYGWIN*) os=windows library=bart.dll ;;
  *) echo "unknown system $(uname -s)" >&2; exit 1 ;;
esac
case "$(uname -m)" in
  x86_64 | amd64) arch=x86_64 ;;
  aarch64 | arm64) arch=aarch64 ;;
  *) arch="$(uname -m)" ;;
esac
cmake -S engine -B target/native -DCMAKE_BUILD_TYPE=Release
cmake --build target/native --config Release --target bart
mkdir -p "native/$os-$arch"
for built in "target/native/$library" "target/native/Release/$library"; do
  if [ -f "$built" ]; then cp "$built" "native/$os-$arch/"; fi
done
ls -l "native/$os-$arch/$library"
