#!/usr/bin/env bash
# vm_test.sh: runs on an Ubuntu machine with an AMD GPU and ROCm in /opt/rocm (or ROCM_PATH). Builds AdaptiveCpp, then compiles
# forest.cpp (bartMachine's GPU prediction kernels in portable CUDA) and compares the GPU's results with the CPU's.
# Everything goes into gpu-test/ next to this script. The last line is "RESULT amd-gpu ok|fail <details>"; logs are in results/.
set -uo pipefail
version=v26.10.0   # of AdaptiveCpp
llvm=18            # what AdaptiveCpp's own tests on AMD use; must not be newer than ROCm's LLVM
rocm="${ROCM_PATH:-/opt/rocm}"
cd "$(dirname "$0")" || exit 1
root="$PWD"; res="$root/results"; mkdir -p "$res"
fail() { echo "RESULT amd-gpu fail $*" | tee "$res/RESULT"; exit 1; }
step() { echo "== $(date +%T) $*"; }
sudo=""; [ "$(id -u)" = 0 ] || sudo=sudo

step "Checking the GPU and ROCm"
[ -e /dev/kfd ] || fail "no AMD GPU: /dev/kfd is missing"
[ -r /dev/kfd ] && [ -w /dev/kfd ] || fail "no access to /dev/kfd: add this user to the groups render and video, then log in again"
[ -f "$rocm/include/hip/hip_runtime.h" ] || fail "no HIP headers in $rocm: start the machine from a ROCm image, or set ROCM_PATH"
bitcode="$(dirname "$(find -L "$rocm" -name ockl.bc -print -quit 2>/dev/null)")"
[ -f "$bitcode/ockl.bc" ] || fail "no ROCm device libraries (ockl.bc) in $rocm"
{ uname -a; cat "$rocm/.info/version" 2>/dev/null; "$rocm/bin/rocminfo" 2>/dev/null | grep -E 'Marketing Name|^ *Name: *gfx'; } | tee "$res/machine.txt"

step "Installing the packages"
export DEBIAN_FRONTEND=noninteractive
wait_apt=(-o DPkg::Lock::Timeout=600)
{
  $sudo apt-get "${wait_apt[@]}" update &&
  $sudo apt-get "${wait_apt[@]}" install -y git cmake build-essential python3 wget ca-certificates gnupg lsb-release \
    libnuma-dev zlib1g-dev libzstd-dev libxml2-dev libboost-dev libboost-test-dev
} > "$res/packages.log" 2>&1 || fail "packages: see results/packages.log"
if ! apt-cache show "libclang-$llvm-dev" > /dev/null 2>&1; then   # Ubuntu 22.04 has no LLVM 18 of its own
  code="$(lsb_release -cs)"
  { wget -qO- https://apt.llvm.org/llvm-snapshot.gpg.key | $sudo tee /etc/apt/trusted.gpg.d/apt.llvm.org.asc > /dev/null &&
    echo "deb http://apt.llvm.org/$code/ llvm-toolchain-$code-$llvm main" | $sudo tee /etc/apt/sources.list.d/llvm-$llvm.list > /dev/null &&
    $sudo apt-get "${wait_apt[@]}" update; } >> "$res/packages.log" 2>&1 || fail "LLVM's package source: see results/packages.log"
fi
$sudo apt-get "${wait_apt[@]}" install -y clang-$llvm libclang-$llvm-dev clang-tools-$llvm llvm-$llvm-dev lld-$llvm libomp-$llvm-dev \
  >> "$res/packages.log" 2>&1 || fail "LLVM packages: see results/packages.log"

jobs="$(nproc)"; most="$(awk '/MemAvailable/ {print int($2 / 2e6)}' /proc/meminfo)"   # about 2 GB per compiler
[ "$jobs" -le "$most" ] || jobs="$most"; [ "$jobs" -ge 1 ] || jobs=1
if [ ! -f install/.done ]; then
  step "Building AdaptiveCpp $version with $jobs jobs"
  [ -d src/.git ] || git clone -q --depth 1 --branch "$version" --recurse-submodules https://github.com/AdaptiveCpp/AdaptiveCpp src \
    || fail "cannot download AdaptiveCpp"
  cmake -S src -B build -DCMAKE_BUILD_TYPE=Release -DCMAKE_INSTALL_PREFIX="$root/install" \
    -DCMAKE_CXX_COMPILER=/usr/bin/clang++-$llvm -DCLANG_EXECUTABLE_PATH=/usr/bin/clang++-$llvm -DLLVM_DIR=/usr/lib/llvm-$llvm/cmake \
    -DWITH_ROCM_BACKEND=ON -DROCM_PATH="$rocm" -DROCM_DEVICE_LIBS_PATH="$bitcode" \
    -DWITH_CUDA_BACKEND=OFF -DWITH_OPENCL_BACKEND=OFF -DWITH_LEVEL_ZERO_BACKEND=OFF > "$res/configure.log" 2>&1 \
    || fail "configuring AdaptiveCpp: see results/configure.log"
  cmake --build build --target install -j "$jobs" > "$res/build.log" 2>&1 || fail "building AdaptiveCpp: see results/build.log"
  touch install/.done
fi

export ROCM_PATH="$rocm" HIP_DEVICE_LIB_PATH="$bitcode" ACPP_VISIBILITY_MASK="omp;hip" LD_LIBRARY_PATH="$root/install/lib:$rocm/lib:${LD_LIBRARY_PATH:-}"
step "Looking for the GPU with AdaptiveCpp"
install/bin/acpp-info -l 2>&1 | tee "$res/acpp-info.txt"
grep -A3 -E 'backend [0-9]+: HIP' "$res/acpp-info.txt" | grep -q 'Found device' || fail "AdaptiveCpp does not see the AMD GPU: see results/acpp-info.txt"

step "Compiling and running bartMachine's kernels"
install/bin/acpp --acpp-targets=generic --acpp-pcuda -O3 -fopenmp forest.cpp -o forest > "$res/compile.log" 2>&1 \
  || fail "compiling forest.cpp: see results/compile.log"
bad=""
for size in "5000 100" "20000 200" "200000 200"; do   # rows, posterior draws; the last one is for the speed
  # shellcheck disable=SC2086
  ./forest $size 2>&1 | tee "$res/forest-${size/ /x}.txt" || bad="$bad [$size]"
done

step "Running AdaptiveCpp's own portable CUDA tests"
own=ok
{ cmake -S src/tests -B tests-build -DACPP_TARGETS=generic -DWITH_PCUDA_TESTS=ON -DAdaptiveCpp_DIR="$root/install/lib/cmake/AdaptiveCpp" &&
  cmake --build tests-build --target pcuda_tests -j "$jobs"; } > "$res/pcuda-tests-build.log" 2>&1 || own="not built"
if [ "$own" = ok ]; then tests-build/pcuda_tests > "$res/pcuda-tests.txt" 2>&1 || own=failed; tail -2 "$res/pcuda-tests.txt"; fi

[ -z "$bad" ] || fail "bartMachine's kernels failed for$bad; AdaptiveCpp's own tests: $own"
echo "RESULT amd-gpu ok bartMachine's kernels match the CPU at 3 sizes; AdaptiveCpp's own tests: $own" | tee "$res/RESULT"
