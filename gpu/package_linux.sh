#!/usr/bin/env bash
# gpu/package_linux.sh OUTPUT_DIR: packs the GPU library and everything it needs but the GPU's driver and two files of NVIDIA's into
# OUTPUT_DIR/bartmachine-gpu-<version>-linux-x86_64.tar.xz, which works wherever it is unpacked. For NVIDIA's GPUs the user runs the package's
# get_nvidia_files.sh, which downloads those two once NVIDIA's license is accepted: bartMachine does not distribute them.
#
#   ACPP_DIR   AdaptiveCpp's installation, by gpu/build_adaptivecpp.sh. Its prefix must not be a folder that any user can
#              create (such as one in /tmp): AdaptiveCpp also looks for backends there
#   CUDA_DIR   the CUDA toolkit with the libcudart.so that AdaptiveCpp was built with (the same script leaves it)
#   LICENSES   a folder with AdaptiveCpp.txt and llvm-spirv.txt, which no package of the system has (from the same script too)
#   BACKENDS   default "cuda hip ocl": NVIDIA, AMD and Intel. A release has all three
#   LLVM_DIR   the LLVM that AdaptiveCpp was built with (default /usr/lib/llvm-21)
#   SYSROOT    a tree of an older Ubuntu or Debian to take LLVM and the system's libraries from (default: this machine). The package needs the
#              glibc of the system that these files are from
#   GPU_LIB    a library built already (default: gpu/build.sh builds it with ACPP_DIR)
#   ACPP       the acpp that builds it (default: that of ACPP_DIR), such as one that passes --sysroot
#   PATCHELF   patchelf 0.12 or later (default: on the PATH; pip install patchelf)
#
# AdaptiveCpp's own command, acpp --acpp-deploy, gathers the same files, but it stops on Linux at a file that only Windows has, and it takes
# Intel's libsvml when it finds that. This script keeps its layout (doc/deployment.md there).
set -euo pipefail
out="${1:?usage: gpu/package_linux.sh OUTPUT_DIR}"
here="$(cd "$(dirname "$0")" && pwd)"
: "${ACPP_DIR:?}" "${CUDA_DIR:?}" "${LICENSES:?}"
read -ra backends <<< "${BACKENDS:-cuda hip ocl}"; to=() bitcode=()
for b in "${backends[@]}"; do case "$b" in cuda) to+=(ptx); bitcode+=(ptx) ;; hip) to+=(amdgpu); bitcode+=(amdgpu-amdhsa) ;; ocl) to+=(spirv); bitcode+=(spirv) ;; esac; done
root="${SYSROOT:-}"; llvm="${LLVM_DIR:-$root/usr/lib/llvm-21}"; patchelf="${PATCHELF:-patchelf}"
"$patchelf" --version > /dev/null
version="$(sed -n 's/^Version: *//p' "$here/../R/DESCRIPTION")"
name="bartmachine-gpu-$version-linux-x86_64"
mkdir -p "$out"; out="$(cd "$out" && pwd)"; p="$out/$name"
rm -rf "$p" "$p.tar.xz"; mkdir -p "$p/lib/hipSYCL/llvm-to-backend" "$p/lib/hipSYCL/bitcode" "$p/lib/hipSYCL/ext/bitcode/ptx" \
  "$p/lib/hipSYCL/ext/llvm/bin" "$p/lib/hipSYCL/ext/llvm-spirv/bin" "$p/licenses"

# 1. AdaptiveCpp, its compiler and the library. The backends are plugins: AdaptiveCpp skips one whose libraries are missing
a="$ACPP_DIR/lib"; h="$p/lib/hipSYCL"
cp -L "$a/libacpp-rt.so" "$a/libacpp-common.so" "$p/lib/"
for b in omp "${backends[@]}"; do cp -L "$a/hipSYCL/librt-backend-$b.so" "$h/"; done
for b in backend host "${to[@]}"; do cp -L "$a/hipSYCL/llvm-to-backend/libllvm-to-$b.so" "$h/llvm-to-backend/"; done
for b in host host-fast "${bitcode[@]}"; do cp "$a/hipSYCL/bitcode/libkernel-sscp-$b-full.bc" "$h/bitcode/"; done
cp -L "$a/hipSYCL/ext/llvm-spirv/bin/llvm-spirv" "$h/ext/llvm-spirv/bin/"
cp -L "$llvm/bin/opt" "$llvm/bin/llc" "$h/ext/llvm/bin/"
if [ -n "${GPU_LIB:-}" ]; then cp "$GPU_LIB" "$p/libbartmachine_gpu.so"; else ACPP="${ACPP:-$ACPP_DIR/bin/acpp}" "$here/build.sh" "$p"; fi

# 2. The script that downloads NVIDIA's two files. They must be those that AdaptiveCpp was built with
cudart="$(readlink -f "$CUDA_DIR/lib64/libcudart.so")"
for f in "$cudart" "$CUDA_DIR/nvvm/libdevice/libdevice.10.bc"; do
  sum="$(sha256sum "$f" | cut -d ' ' -f 1)"
  grep -qx "[a-z]*_sha256=$sum" "$here/get_nvidia_files.sh" || { echo "gpu/get_nvidia_files.sh downloads another version than $f ($sum)" >&2; exit 1; }
done
install -m 755 "$here/get_nvidia_files.sh" "$p/"

# 3. The other libraries that these need, recursively. Not taken: glibc, libstdc++ and libgcc_s, which every Linux system has and a process must
# have once; the libraries of the GPUs' drivers (libcuda, and ROCm's libamdhip64 and libhiprtc). All but LLVM get names of their own, so that
# the program that loads the package (R, Python, ...) never gets one of these copies in place of its own zlib, libxml2, ... or the reverse
system='^(ld-linux-x86-64|libc|libm|libdl|libpthread|librt|libstdc\+\+|libgcc_s|libcuda|libcudart|libamdhip64|libhiprtc|libacpp-.*|libllvm-to-.*)\.so'
needed() { readelf -d "$1" | sed -n 's/.*(NEEDED).*\[\(.*\)\]/\1/p'; }
elves() { find "$p" -type f ! -name '*.bc' ! -path '*/licenses/*' -exec sh -c 'head -c 4 "$1" | grep -q ELF' _ {} \; -print; }
own_name() { case "$1" in libLLVM*) echo "$1" ;; *) echo "libbartmachine_gpu_${1#lib}" ;; esac; }
declare -A from=()
while true; do
  found=0
  for f in $(elves); do
    for n in $(needed "$f"); do
      [[ "$n" =~ $system ]] || [[ "$n" == libbartmachine_gpu_* ]] || [ -e "$p/lib/$n" ] && continue
      new="$(own_name "$n")"
      if [ ! -e "$p/lib/$new" ]; then
        s=""; for d in "$root/usr/lib/x86_64-linux-gnu" "$root/lib/x86_64-linux-gnu" "$llvm/lib"; do [ -e "$d/$n" ] && { s="$d/$n"; break; }; done
        [ -n "$s" ] || { echo "$n, which $(basename "$f") needs, was not found" >&2; exit 1; }
        cp -L "$s" "$p/lib/$new"; from[$n]="$s"
      fi
      found=1
    done
  done
  for f in $(elves); do
    for n in $(needed "$f"); do
      if [ "$(own_name "$n")" != "$n" ] && [ -e "$p/lib/$(own_name "$n")" ]; then "$patchelf" --replace-needed "$n" "$(own_name "$n")" "$f"; fi
    done
  done
  [ "$found" = 1 ] || break
done
for f in "$p"/lib/libbartmachine_gpu_*; do "$patchelf" --set-soname "$(basename "$f")" "$f"; done

# 4. Where each file finds the others, relative to itself. ROCm's libraries come from the user's system
chmod -R u+w "$p"
for f in $(elves); do
  case "${f#"$p"/}" in
    libbartmachine_gpu.so) r='$ORIGIN/lib' ;;
    lib/hipSYCL/librt-backend-hip.so) r='$ORIGIN/..:$ORIGIN/llvm-to-backend:/opt/rocm/lib' ;;
    lib/hipSYCL/llvm-to-backend/libllvm-to-amdgpu.so) r='$ORIGIN:$ORIGIN/../..:/opt/rocm/lib' ;;
    lib/hipSYCL/llvm-to-backend/*) r='$ORIGIN:$ORIGIN/../..' ;;
    lib/hipSYCL/ext/*) r='$ORIGIN/../../../..' ;;
    lib/hipSYCL/*) r='$ORIGIN/..:$ORIGIN/llvm-to-backend' ;;
    *) r='$ORIGIN' ;;
  esac
  strip --strip-unneeded "$f"
  "$patchelf" --set-rpath "$r" "$f"
done

# 5. Licenses. The files of Debian and Ubuntu refer to the common texts
for l in AdaptiveCpp llvm-spirv; do cp "$LICENSES/$l.txt" "$p/licenses/"; done
cp "$here/../LICENSE" "$p/licenses/bartMachine.txt"
{
  echo "Libraries of $(. "$root/etc/os-release"; echo "$PRETTY_NAME"), changed only in their names and search paths, and stripped:"
  for n in "${!from[@]}"; do
    case "$n" in
      libgomp* | libnuma*) echo "$n is under the (L)GPL, so its sources would have to be offered: build AdaptiveCpp with gpu/build_adaptivecpp.sh" >&2; exit 1 ;;
      libLLVM*) d=libllvm21 ;; libOpenCL*) d=ocl-icd-libopencl1 ;; libxml2*) d=libxml2 ;; libicu*) d=libicu ;;
      libz.*) d=zlib1g ;; libzstd*) d=libzstd1 ;; liblzma*) d=liblzma5 ;; libedit*) d=libedit2 ;; libbsd*) d=libbsd0 ;; libmd*) d=libmd0 ;; libtinfo*) d=libtinfo6 ;;
      libffi*) d=libffi ;; *) echo "no license is known for $n" >&2; exit 1 ;;
    esac
    c="$(ls -d "$root"/usr/share/doc/$d*/copyright 2> /dev/null | head -1 || true)"
    [ -s "$c" ] || { echo "the license of $n was not found in $root/usr/share/doc" >&2; exit 1; }
    k="${n%%.so*}"; k="${k#lib}"; k="${k%%-*}"; cp "$c" "$p/licenses/$k.txt"
    echo "  lib/$(own_name "$n"): licenses/$k.txt"
  done | sort
  echo "Their sources: https://archive.ubuntu.com/ubuntu/pool/ and https://apt.llvm.org"
} > "$p/licenses/README.txt"
for t in GPL-3 GPL-2 LGPL-2.1 LGPL-2 Apache-2.0; do cp -L "$root/usr/share/common-licenses/$t" "$p/licenses/$t.txt"; done

# 6. Nothing may refer to the build machine or need a library that is neither here nor the system's
bad=0
for f in $(elves); do
  for n in $(needed "$f"); do [ -e "$p/lib/$n" ] || [ -e "$h/llvm-to-backend/$n" ] || [[ "$n" =~ $system ]] || { echo "$f needs $n" >&2; bad=1; }; done
  # LLVM's folder may appear, and /opt/bartmachine-gpu, where the release is built: AdaptiveCpp looks there only for what the package lacks, and only root can create them. The two of /tmp are libedit's own
  if grep -aoE "/tmp/[A-Za-z0-9_./-]{6,}|/home/[A-Za-z0-9_./-]{4,}|/usr/lib/llvm[A-Za-z0-9_./-]*|$ACPP_DIR[A-Za-z0-9_./-]*" "$f" | sort -u | sed "s|^|${f#"$p"/}: |" | tee /dev/stderr | grep -vE ': (/usr/lib/llvm|/opt/bartmachine-gpu|/tmp/histedit\.|/tmp/\.history)' | grep -q .; then bad=1; fi
done
newest() { for f in $(elves) "$cudart"; do objdump -T "$f" | grep -oE "$1_[0-9.]+" || true; done | sort -Vu | tail -1; }
glibc="$(newest GLIBC)"; glibcxx="$(newest GLIBCXX)"
[ "$bad" = 0 ] || { echo "the package is not self-contained" >&2; exit 1; }
[ -z "$(find "$p" -name 'libcudart*' -o -name 'libdevice*')" ] || { echo "the package has files of NVIDIA's, which must not be distributed with it" >&2; exit 1; }

# 7. The note for users, and the archive
acpp_version="$(sed -n 's/.*"version-suffix" *: *"+git\.\([0-9a-f]*\).*/\1/p' "$ACPP_DIR/etc/AdaptiveCpp/acpp-core.json")"
cat > "$p/README.txt" << END
bartMachine's GPU library $version for Linux x86-64

Unpack this folder anywhere, keep its files together, and name the library before R, Python, Julia, ... starts:

    export BARTMACHINE_GPU_LIBRARY=/path/to/$name/libbartmachine_gpu.so

For a GPU by NVIDIA, also run this once. It downloads two files from NVIDIA (about 47 MB) after you have accepted NVIDIA's license:

    /path/to/$name/get_nvidia_files.sh

Every language of bartMachine $version loads the same file. Then turn the GPU on in the language, for example in R:

    library(bartMachine)
    bart_machine_gpu_devices()          # the GPUs that were found
    set_bart_machine_gpu("auto")        # or "nvidia", "amd", "intel"
    ... predict(model, new_data) ...    # at least 1,000 rows, else the CPU is used
    bart_machine_gpu_status()           # the GPU that the last prediction used, or why it was the CPU

The other languages have the same three functions with names in their own style. Models are fitted on the CPU.

What the system must have
  $glibc and $glibcxx or later: Ubuntu 20.04, Debian 11, RHEL 9, Fedora 33 or later
  NVIDIA   the driver (nvidia-smi works), release 580 or later, and the two files that get_nvidia_files.sh downloads. Not the CUDA toolkit
  Intel    Intel's OpenCL driver: package intel-opencl-icd. "auto" does not take a GPU that is part of the processor; "intel" does
  AMD      ROCm 7 in /opt/rocm: packages hip-runtime-amd and rocm-device-libs. NEVER TESTED: no AMD GPU was at hand

If a GPU is not found
  NVIDIA: did you run get_nvidia_files.sh? Without it there is no lib/libcudart.so.13, and AdaptiveCpp warns that librt-backend-cuda.so cannot be loaded.
  export ACPP_DEBUG_LEVEL=3 makes AdaptiveCpp say what it loads. (1 silences its warnings, such as the one about a missing AMD library.)
  ldd lib/hipSYCL/librt-backend-cuda.so (NVIDIA), -ocl.so (Intel) and -hip.so (AMD) show what is missing. One that cannot be loaded does not
  stop the others.
The first prediction compiles the kernels for the GPU, which takes some seconds; they are kept in ~/.acpp (or \$ACPP_APPDB_DIR).

What is in it
  AdaptiveCpp 26.10.0${acpp_version:+ (commit $acpp_version)}, LLVM $(basename "$(ls "$p"/lib/libLLVM.so.*)" | sed 's/libLLVM.so.//'), and the libraries that these use. Their licenses are in licenses/.
  It has no file of NVIDIA's. The two files that get_nvidia_files.sh adds (lib/libcudart.so.13, NVIDIA's CUDA runtime $(basename "$cudart" | sed 's/libcudart.so.//'), and
  lib/hipSYCL/ext/bitcode/ptx/libdevice.10.bc) are under NVIDIA's license, https://docs.nvidia.com/cuda/eula/index.html, which it puts into
  licenses/NVIDIA-CUDA-EULA.txt. Do not pass this folder on with them in it. bartMachine is not sponsored or endorsed by NVIDIA.
END
tar -C "$out" --owner=0 --group=0 --sort=name -c "$name" | xz -T"${OMP_NUM_THREADS:-2}" -9 > "$p.tar.xz"
(cd "$out" && sha256sum "$name.tar.xz" > "$name.tar.xz.sha256")
echo "$p.tar.xz: $(du -h "$p.tar.xz" | cut -f1) packed, $(du -sh "$p" | cut -f1) unpacked; needs $glibc and $glibcxx"
