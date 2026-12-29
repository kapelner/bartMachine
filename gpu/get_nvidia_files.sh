#!/bin/sh
# get_nvidia_files.sh [--accept-nvidia-license]: adds NVIDIA's two files to this package of bartMachine's GPU library. Only NVIDIA's GPUs need them.
#
# They are NVIDIA's CUDA runtime and its mathematical functions for GPUs, under NVIDIA's license, so bartMachine does not distribute them. This script
# downloads them from NVIDIA once you have accepted that license, checks them, and puts them where the library looks. It needs curl or wget, tar and xz.
#
#   --accept-nvidia-license   you have read NVIDIA's license and accept it: nothing is asked, as a script needs it
set -eu
cuda=13.2.0
from=https://developer.download.nvidia.com/compute/cuda/redist
license=https://docs.nvidia.com/cuda/eula/index.html
runtime_archive=cuda_cudart-linux-x86_64-13.2.51-archive
runtime_archive_sha256=539edc1056e44d319f2112e9971c6415d78d4dde04b3f6ffbd20ec808e718526
runtime_sha256=b91e6809ea37ba83705404974e3e2d1eb41a62d965f50fb0f6975153833576f3
functions_archive=libnvvm-linux-x86_64-13.2.51-archive
functions_archive_sha256=e013fce38130d2337ea695aadc5ddd5dcfb78f9107903d72492b9819539749bb
functions_sha256=0c6b4d4e4c033e2faffcc6f671c68fec5e813020845a5a08f1dbdd35c19629d6

fail() { echo "$*" >&2; exit 1; }
accepted=no
case "$#,${1:-}" in
  0,) ;;
  1,--accept-nvidia-license) accepted=yes ;;
  *) fail "usage: get_nvidia_files.sh [--accept-nvidia-license]" ;;
esac
package="$(cd "$(dirname "$0")" && pwd)"
runtime="$package/lib/libcudart.so.13"
functions="$package/lib/hipSYCL/ext/bitcode/ptx/libdevice.10.bc"
[ -f "$package/libbartmachine_gpu.so" ] || fail "$package is not the package of the GPU library: this script must stay in its folder"
is() { [ -f "$1" ] && echo "$2  $1" | sha256sum -c - > /dev/null 2>&1; }
if is "$runtime" "$runtime_sha256" && is "$functions" "$functions_sha256"; then echo "NVIDIA's two files are here already."; exit 0; fi

cat << TERMS
bartMachine can predict on NVIDIA's GPUs only with two files of NVIDIA's CUDA toolkit $cuda:

    lib/libcudart.so.13                                the CUDA runtime
    lib/hipSYCL/ext/bitcode/ptx/libdevice.10.bc        mathematical functions for GPUs

They belong to NVIDIA and are not under bartMachine's license. You get them from NVIDIA (about 47 MB to download), under NVIDIA's license:

    $license

Please read it. Among other things, it limits the use to systems with NVIDIA GPUs and restricts passing the files on, so do not share this folder
with them in it. bartMachine is not sponsored or endorsed by NVIDIA. GPUs by Intel and AMD do not need these files.

TERMS
if [ "$accepted" = no ]; then
  [ -t 0 ] || fail "Nobody can be asked here. If you accept NVIDIA's license, run it with --accept-nvidia-license"
  printf 'Do you accept NVIDIA'\''s license? Type yes to download the files: '
  read -r answer || answer=
  case "$answer" in yes | Yes | YES) ;; *) fail "Nothing was downloaded." ;; esac
fi

for program in tar xz sha256sum; do command -v "$program" > /dev/null || fail "the program $program is needed"; done
work="$(mktemp -d "$package/.nvidia.XXXXXX")" || fail "$package cannot be written to: run this as its owner"
trap 'rm -rf "$work"' EXIT
trap 'exit 1' HUP INT TERM

# download URL FILE: goes on where a broken connection stopped, until 10 tries in a row bring nothing
download() {
  try=0 size=0
  while :; do
    if command -v curl > /dev/null; then curl -fL --progress-bar --connect-timeout 30 --speed-limit 1000 --speed-time 30 -C - -o "$2" "$1" && return
    elif command -v wget > /dev/null; then wget -c --tries=1 --timeout=30 -O "$2" "$1" && return
    else fail "curl or wget is needed"; fi
    now=0; [ ! -f "$2" ] || now=$(($(wc -c < "$2")))
    if [ "$now" -gt "$size" ]; then try=0 size=$now; else try=$((try + 1)); fi
    [ "$try" -lt 10 ] || fail "$1 could not be downloaded. Nothing was changed"
    sleep 2
  done
}
# get FOLDER ARCHIVE SHA256
get() {
  echo "$from/$1/linux-x86_64/$2.tar.xz"
  download "$from/$1/linux-x86_64/$2.tar.xz" "$work/$2.tar.xz"
  is "$work/$2.tar.xz" "$3" || fail "$2.tar.xz is not the file that was expected. Nothing was changed"
}
get cuda_cudart "$runtime_archive" "$runtime_archive_sha256"
get libnvvm "$functions_archive" "$functions_archive_sha256"
tar -xJOf "$work/$runtime_archive.tar.xz" "$runtime_archive/lib/libcudart.so.13.2.51" > "$work/runtime"
tar -xJOf "$work/$runtime_archive.tar.xz" "$runtime_archive/LICENSE" > "$work/license"
tar -xJOf "$work/$functions_archive.tar.xz" "$functions_archive/nvvm/libdevice/libdevice.10.bc" > "$work/functions"
{ is "$work/runtime" "$runtime_sha256" && is "$work/functions" "$functions_sha256"; } || fail "NVIDIA's archives could not be unpacked. Nothing was changed"
chmod 644 "$work/runtime" "$work/functions" "$work/license"
mkdir -p "$(dirname "$functions")" "$package/licenses"
mv -f "$work/license" "$package/licenses/NVIDIA-CUDA-EULA.txt"
mv -f "$work/functions" "$functions"
mv -f "$work/runtime" "$runtime"
echo "Done: NVIDIA's two files are in place, and their license is licenses/NVIDIA-CUDA-EULA.txt."
