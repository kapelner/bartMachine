#!/bin/sh
# Compiles the engine for this machine into runtimes/<rid>/native/, from where the package takes it. Needs Python, CMake and a C++17 compiler, and the
# headers that ../bindings/vendor.py explains. On Windows run it in Git Bash.
set -eu
cd "$(dirname "$0")"
[ -d engine ] || python3 ../bindings/vendor.py engine
case "$(uname -s)" in
  Linux) os=linux library=libbart.so ;;
  Darwin) os=osx library=libbart.dylib ;;
  MINGW* | MSYS* | CYGWIN*) os=win library=bart.dll ;;
  *) echo "unknown system $(uname -s)" >&2; exit 1 ;;
esac
case "$(uname -m)" in
  x86_64 | amd64) arch=x64 ;;
  aarch64 | arm64) arch=arm64 ;;
  *) arch="$(uname -m)" ;;
esac
cmake -S engine -B obj/native -DCMAKE_BUILD_TYPE=Release
cmake --build obj/native --config Release --target bart
mkdir -p "runtimes/$os-$arch/native"
for built in "obj/native/$library" "obj/native/Release/$library"; do
  if [ -f "$built" ]; then cp "$built" "runtimes/$os-$arch/native/"; fi
done
ls -l "runtimes/$os-$arch/native/$library"
