#!/bin/sh
# Builds libbart, the C library that the Java jar, the C# package and the PHP split repository carry, for one of the five platforms they ship,
# the way the release workflows do (.github/workflows/native-libraries.yml):
#
#   scripts/build_native_library.sh PLATFORM ENGINE OUT
#
#   PLATFORM  linux-x86_64 | linux-aarch64 | macos-aarch64 | macos-x86_64 | windows-x86_64
#   ENGINE    a folder made by `python3 bindings/vendor.py ENGINE`
#   OUT       gets OUT/PLATFORM/<library>: libbart.so, libbart.dylib or bart.dll (the layout of java/native/), and nothing else
#
# CMake builds in BART_BUILD_DIR (default: OUT/../build-PLATFORM).
# BART_BUILD_JOBS sets the compile jobs (default 4). On this machine, run it inside scripts/dev/compute_slot.sh.
#
# How each platform is built (decided once for Java, C# and PHP; see FINISHED.md, 2.3.0, "The release and test workflows"):
#   Linux    in a manylinux_2_28 container (glibc 2.28), with OpenMP: libgomp.so.1 and libstdc++.so.6 of the user's system.
#   macOS    with Apple's clang, without OpenMP (one thread, the same results), for macOS 11 and later, each architecture on a
#            runner of its own. The library needs nothing but the system's libc++.
#   Windows  with MinGW-w64 GCC (MSYS2's UCRT64, the compiler family of Rtools), with OpenMP, and every GCC runtime (libgomp, libstdc++,
#            libgcc, winpthread) linked in statically: bart.dll needs only DLLs that Windows has.
# At the end the script lists what the library needs, and fails if it needs anything else.
set -eu
[ $# -eq 3 ] || { sed -n '2,13p' "$0"; exit 2; }
platform=$1 engine=$2 out=$3
[ -f "$engine/CMakeLists.txt" ] && [ -f "$engine/VERSION" ] || { echo "$engine was not made by bindings/vendor.py" >&2; exit 1; }
build=${BART_BUILD_DIR:-$(dirname "$out")/build-$platform}
jobs=${BART_BUILD_JOBS:-4}

case $platform in
  linux-x86_64 | linux-aarch64)
    file=libbart.so
    set -- ;;
  macos-aarch64 | macos-x86_64)
    file=libbart.dylib
    arch=x86_64
    [ "$platform" = macos-aarch64 ] && arch=arm64
    set -- -DBART_OPENMP=OFF -DCMAKE_OSX_ARCHITECTURES=$arch -DCMAKE_OSX_DEPLOYMENT_TARGET=11.0 ;;
  windows-x86_64)
    file=bart.dll
    # -static: libgomp.a, libstdc++.a, libgcc.a and libwinpthread.a go into the DLL. -mbig-obj: Eigen's objects can pass COFF's section limit.
    # Without OpenMP (MSYS2 has libgomp in a package of its own) the build stops, where CMake would go on and make a library with one thread.
    # CMake would take libgomp.dll.a, which needs libgomp-1.dll whatever -static says, so it is given libgomp.a.
    set -- -G Ninja -DCMAKE_CXX_FLAGS=-Wa,-mbig-obj -DCMAKE_SHARED_LINKER_FLAGS=-static -DCMAKE_REQUIRE_FIND_PACKAGE_OpenMP=ON \
      "-DOpenMP_gomp_LIBRARY=$(gcc -print-file-name=libgomp.a)" ;;
  *) echo "unknown platform $platform" >&2; exit 2 ;;
esac

rm -rf "$build"
cmake -S "$engine" -B "$build" -DCMAKE_BUILD_TYPE=Release "$@"
cmake --build "$build" --config Release --target bart --parallel "$jobs"
mkdir -p "$out/$platform"
rm -f "$out/$platform/$file"
# MinGW names the DLL libbart.dll; Java (System.mapLibraryName), C# and PHP look for bart.dll
for built in "$build/$file" "$build/Release/$file" "$build/libbart.dll"; do
  if [ -f "$built" ]; then cp "$built" "$out/$platform/$file"; break; fi
done
lib=$out/$platform/$file
[ -f "$lib" ] || { echo "the build made no $file" >&2; exit 1; }

echo "== $lib ($(wc -c < "$lib") bytes), engine $(cat "$engine/VERSION")"
fail=0
case $platform in
  linux-*)
    needed=$(objdump -p "$lib" | awk '$1 == "NEEDED" { print $2 }')
    # shellcheck disable=SC2086 # one line, split on purpose
    echo "needs:" $needed
    for n in $needed; do
      case $n in
        libgomp.so.1 | libstdc++.so.6 | libm.so.6 | libgcc_s.so.1 | libc.so.6 | libpthread.so.0 | libdl.so.2 | librt.so.1 | ld-linux*) ;;
        *) echo "unexpected dependency $n" >&2; fail=1 ;;
      esac
    done
    glibc=$(objdump -T "$lib" | grep -o 'GLIBC_[0-9.]*' | sort -u -V | tail -1)
    echo "newest glibc symbol: $glibc; newest libstdc++ symbol: $(objdump -T "$lib" | grep -o 'GLIBCXX_[0-9.]*' | sort -u -V | tail -1)"
    # manylinux_2_28: nothing newer than glibc 2.28
    if [ "$(printf '%s\nGLIBC_2.28\n' "$glibc" | sort -V | tail -1)" != GLIBC_2.28 ]; then
      echo "$glibc is newer than the glibc 2.28 of manylinux_2_28" >&2; fail=1
    fi ;;
  macos-*)
    lipo -info "$lib"
    otool -L "$lib"
    for n in $(otool -L "$lib" | tail -n +2 | awk '{ print $1 }'); do
      case $n in
        /usr/lib/libc++.1.dylib | /usr/lib/libSystem.B.dylib | @rpath/libbart.dylib) ;;
        *) echo "unexpected dependency $n" >&2; fail=1 ;;
      esac
    done
    otool -l "$lib" | grep -A4 -E 'LC_BUILD_VERSION|LC_VERSION_MIN_MACOSX' | grep -E 'minos|version' | head -2 ;;
  windows-*)
    needed=$(objdump -p "$lib" | awk '/DLL Name:/ { print $3 }')
    # shellcheck disable=SC2086 # one line, split on purpose
    echo "needs:" $needed
    for n in $needed; do
      case $(echo "$n" | tr '[:upper:]' '[:lower:]') in
        kernel32.dll | user32.dll | advapi32.dll | msvcrt.dll | ucrtbase.dll | api-ms-win-*) ;;
        *) echo "unexpected dependency $n (a runtime that is not linked statically)" >&2; fail=1 ;;
      esac
    done ;;
esac
[ "$fail" = 0 ] || exit 1
echo "built $lib"
