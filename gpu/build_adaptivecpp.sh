#!/usr/bin/env bash
# gpu/build_adaptivecpp.sh PREFIX WORK: builds AdaptiveCpp as the packages of the GPU library need it (gpu/package_*.sh) and installs it into PREFIX.
# What it downloads and compiles goes into WORK; the licenses that a package must have into WORK/licenses, the CUDA toolkit into WORK/cuda.
#
#   Linux     for NVIDIA, AMD and Intel. As root in a container of ubuntu:20.04, the oldest system with LLVM 21 packages, so that the package runs on
#             later ones too. PREFIX must be a folder that only root can create, as AdaptiveCpp also looks for backends there: /opt/bartmachine-gpu.
#             With NO_PACKAGES=1 nothing is installed and AMD is left out, to try the build on another system; CMAKE_ARGS says where its LLVM is
#   macOS     for Apple. macOS 26 with Xcode, after: brew install llvm@20 lld@20 boost ninja
#   Windows   for NVIDIA. In Git Bash, in the environment of Visual Studio's command prompt for x64, with clang-cl, lld-link, cmake, ninja and python on
#             the PATH. AdaptiveCpp works there only as a part of LLVM, so LLVM is compiled too, which takes hours. sccache is used if it is there
#
# Everywhere without OpenMP: see gpu/no_openmp/omp.h.
set -euo pipefail
prefix="${1:?usage: gpu/build_adaptivecpp.sh PREFIX WORK}"; work="${2:?usage: gpu/build_adaptivecpp.sh PREFIX WORK}"
here="$(cd "$(dirname "$0")" && pwd)"
version=v26.10.0 commit=a51aad6abff50981dc4d546e14a4cb950d861f25
llvm_windows=llvmorg-20.1.8
jobs="${CMAKE_BUILD_PARALLEL_LEVEL:-$(nproc 2> /dev/null || sysctl -n hw.ncpu)}"
mkdir -p "$work/licenses"; work="$(cd "$work" && pwd)"; acpp="$work/AdaptiveCpp"
system="$(uname -s)"
case "$system" in MINGW* | MSYS*) system=Windows; prefix="$(cygpath -m "$prefix")"; work="$(cygpath -m "$work")"; acpp="$work/AdaptiveCpp"; here="$(cygpath -m "$here")" ;; esac

if [ "$system" = Linux ] && [ "${NO_PACKAGES:-0}" != 1 ]; then
  export DEBIAN_FRONTEND=noninteractive
  apt-get update -q; apt-get install -yq --no-install-recommends ca-certificates curl gnupg
  curl -fsSL https://apt.llvm.org/llvm-snapshot.gpg.key | gpg --dearmor > /etc/apt/trusted.gpg.d/llvm.gpg
  echo "deb https://apt.llvm.org/focal/ llvm-toolchain-focal-21 main" > /etc/apt/sources.list.d/llvm.list
  apt-get update -q
  apt-get install -yq --no-install-recommends build-essential git python3 python3-pip xz-utils llvm-21-dev clang-21 libclang-21-dev libclang-rt-21-dev lld-21 ocl-icd-opencl-dev \
    zlib1g-dev libzstd-dev libxml2-dev libedit-dev libffi-dev
  python3 -m pip install -q --upgrade pip; python3 -m pip install -q 'cmake>=3.24,<4' ninja patchelf
  # ROCm is not made for Ubuntu 20.04. Its files are only compiled and linked against; the user's own are used when the library runs
  rocm=https://repo.radeon.com/rocm/apt/7.2.4
  curl -fsSL "$rocm/dists/jammy/main/binary-amd64/Packages" -o "$work/rocm_packages"
  for package in hip-runtime-amd hip-dev hsa-rocr hsa-rocr-dev comgr rocm-device-libs rocm-core rocprofiler-register hipcc; do
    read -r file sum <<< "$(awk -v p="$package" '$1 == "Package:" {q = ($2 == p)} q && $1 == "Filename:" {f = $2} q && $1 == "SHA256:" {print f, $2; exit}' "$work/rocm_packages")"
    curl -fsSL "$rocm/$file" -o "$work/rocm.deb"; echo "$sum  $work/rocm.deb" | sha256sum -c -; dpkg-deb -x "$work/rocm.deb" /
  done
  rm "$work/rocm.deb"; [ -e /opt/rocm ] || ln -s rocm-7.2.4 /opt/rocm
  export CPLUS_INCLUDE_PATH=/opt/rocm/include
fi

if [ "$(cat "$prefix/built" 2> /dev/null)" = "$commit" ]; then echo "AdaptiveCpp $version is in $prefix already"; exit 0; fi   # kept from an earlier run

[ -d "$acpp" ] || git -c advice.detachedHead=false clone -q --depth 1 --branch "$version" --recurse-submodules https://github.com/AdaptiveCpp/AdaptiveCpp "$acpp"
[ "$(git -C "$acpp" rev-parse HEAD)" = "$commit" ] || { echo "AdaptiveCpp $version is not the commit $commit" >&2; exit 1; }
cp "$acpp/LICENSE" "$work/licenses/AdaptiveCpp.txt"

python="$(command -v python3 || command -v python)"
if [ "$system" != Darwin ]; then
  platform=linux-x86_64; [ "$system" = Linux ] || platform=windows-x86_64
  [ -f "$work/cuda/LICENSE.txt" ] || "$python" "$here/get_cuda.py" "$work/cuda" "$platform"
  cp "$work/cuda/LICENSE.txt" "$work/licenses/NVIDIA-CUDA-EULA.txt"
fi

args=(-G Ninja -DCMAKE_BUILD_TYPE=Release "-DCMAKE_INSTALL_PREFIX=$prefix" -DACPP_COMPILER_FEATURE_PROFILE=full
  "-DOpenMP_C_FLAGS=-I$here/no_openmp" "-DOpenMP_CXX_FLAGS=-I$here/no_openmp" -DOpenMP_C_LIB_NAMES= -DOpenMP_CXX_LIB_NAMES=
  -DOMP_CXX_FLAGS=-D_ENABLE_EXTENDED_ALIGNED_STORAGE)
case "$system" in
  Linux)
    names="-ffile-prefix-map=$acpp=AdaptiveCpp -ffile-prefix-map=$work=build"
    args+=(-DCMAKE_C_COMPILER=/usr/lib/llvm-21/bin/clang -DCMAKE_CXX_COMPILER=/usr/lib/llvm-21/bin/clang++ -DCLANG_EXECUTABLE_PATH=/usr/lib/llvm-21/bin/clang++
      -DLLVM_DIR=/usr/lib/llvm-21/lib/cmake/llvm "-DCMAKE_C_FLAGS=$names" "-DCMAKE_CXX_FLAGS=$names" -DNUMA_INCLUDE_DIR= -DNUMA_LIBRARY= -DOMP_LINK_LINE=-lpthread
      -DWITH_CUDA_BACKEND=ON "-DCUDA_TOOLKIT_ROOT_DIR=$work/cuda" -DWITH_OPENCL_BACKEND=ON -DWITH_LEVEL_ZERO_BACKEND=OFF "-DACPP_SUBPROJECT_PARALLEL_JOBS=$jobs")
    if [ "${NO_PACKAGES:-0}" = 1 ]; then args+=(-DWITH_ROCM_BACKEND=OFF); else
      args+=(-DWITH_ROCM_BACKEND=ON -DROCM_PATH=/opt/rocm -DHIP_PLATFORM=amd -DROCM_DEVICE_LIBS_PATH=/opt/rocm/amdgcn/bitcode
        "-DCMAKE_EXE_LINKER_FLAGS=-fuse-ld=lld -Wl,--allow-shlib-undefined" "-DCMAKE_SHARED_LINKER_FLAGS=-fuse-ld=lld" "-DCMAKE_MODULE_LINKER_FLAGS=-fuse-ld=lld")   # ROCm's libraries want a later glibc
    fi
    source="$acpp" ;;
  Darwin)
    llvm="$(brew --prefix llvm@20)"
    args+=(-DCMAKE_C_COMPILER=/usr/bin/clang -DCMAKE_CXX_COMPILER=/usr/bin/clang++ "-DCLANG_EXECUTABLE_PATH=$llvm/bin/clang++" "-DLLVM_DIR=$llvm/lib/cmake/llvm"
      "-DCMAKE_OSX_SYSROOT=$(xcrun --show-sdk-path)" -DWITH_OPENCL_BACKEND=OFF -DWITH_METAL_BACKEND=ON "-DACPP_LLD_PATH=$(brew --prefix lld@20)/bin/ld64.lld"
      -DOMP_LINK_LINE=-lc++ -DSEQUENTIAL_LINK_LINE=-lc++)
    source="$acpp" ;;
  Windows)
    [ -d "$work/llvm" ] || git -c advice.detachedHead=false -c core.longpaths=true clone -q --depth 1 --branch "$llvm_windows" https://github.com/llvm/llvm-project "$work/llvm"
    cp "$work/llvm/llvm/LICENSE.TXT" "$work/licenses/LLVM.txt"
    args+=(-DCMAKE_C_COMPILER=clang-cl -DCMAKE_CXX_COMPILER=clang-cl -DCMAKE_LINKER=lld-link "-DCMAKE_CXX_FLAGS=-DWIN32 -D_WINDOWS -EHsc -D_DISABLE_CONSTEXPR_MUTEX_CONSTRUCTOR"   # dashes, as Git Bash takes /D... for a path
      "-DLLVM_TARGETS_TO_BUILD=X86;NVPTX" "-DLLVM_ENABLE_PROJECTS=clang;lld" -DLLVM_EXTERNAL_PROJECTS=AdaptiveCpp
      "-DLLVM_EXTERNAL_ADAPTIVECPP_SOURCE_DIR=$acpp" -DLLVM_ADAPTIVECPP_LINK_INTO_TOOLS=ON -DLLVM_PARALLEL_LINK_JOBS=2 -DLLVM_INCLUDE_TESTS=OFF -DLLVM_INCLUDE_BENCHMARKS=OFF
      -DLLVM_INCLUDE_EXAMPLES=OFF -DLLVM_INCLUDE_DOCS=OFF -DLLVM_TOOL_BUGPOINT_BUILD=OFF -DLLVM_ENABLE_ZLIB=OFF -DLLVM_ENABLE_ZSTD=OFF -DLLVM_ENABLE_LIBXML2=OFF
      -DWITH_CUDA_BACKEND=ON "-DCUDA_TOOLKIT_ROOT_DIR=$work/cuda" -DWITH_ROCM_BACKEND=OFF -DWITH_OPENCL_BACKEND=OFF
      -DhipSYCL_OpenMP_libomp_LIBRARY:STRING=kernel32.lib -DOMP_LINK_LINE=-lkernel32 -DSEQUENTIAL_LINK_LINE=-lkernel32)   # in the place of libomp
    if command -v sccache > /dev/null; then args+=(-DCMAKE_C_COMPILER_LAUNCHER=sccache -DCMAKE_CXX_COMPILER_LAUNCHER=sccache); fi
    source="$work/llvm/llvm" ;;
  *) echo "no package is made for $system" >&2; exit 1 ;;
esac
eval "more=(${CMAKE_ARGS:-})"
cmake -S "$source" -B "$work/build" "${args[@]}" ${more[@]+"${more[@]}"}
cmake --build "$work/build" -j "$jobs"
cmake --build "$work/build" --target install   # not cmake --install, which leaves out llvm-spirv: AdaptiveCpp installs that by a command in the build's folder
if [ "$system" = Linux ]; then cp "$work/build/src/compiler/llvm-to-backend/LLVMSpirvTranslator-prefix/src/LLVMSpirvTranslator/LICENSE.TXT" "$work/licenses/llvm-spirv.txt"; fi
if [ "$system" = Darwin ]; then cp "$work"/build/_deps/metal-cpp-src/LICENSE.txt "$work/licenses/metal-cpp.txt"; fi
if [ "$system" = Linux ]; then [ -x "$prefix/lib/hipSYCL/ext/llvm-spirv/bin/llvm-spirv" ] || { echo "llvm-spirv was not installed" >&2; exit 1; }; fi
echo "$commit" > "$prefix/built"
echo "AdaptiveCpp $version: $prefix"
