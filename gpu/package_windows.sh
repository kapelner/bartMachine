#!/usr/bin/env bash
# gpu/package_windows.sh OUTPUT_DIR: packs the GPU library and everything it needs but NVIDIA's driver and two files of NVIDIA's into
# OUTPUT_DIR/bartmachine-gpu-<version>-windows-x86_64.zip, which works wherever it is unpacked. For NVIDIA's GPUs. The user runs the package's
# get_nvidia_files.cmd, which downloads those two once NVIDIA's license is accepted: bartMachine does not distribute them.
# In Git Bash, in the environment of Visual Studio's command prompt for x64.
#
#   ACPP_DIR   AdaptiveCpp's installation, by gpu/build_adaptivecpp.sh
#   CUDA_DIR   the CUDA toolkit that the same script leaves
#   LICENSES   the folder with the licenses that it leaves
#   GPU_LIB    a library built already (default: gpu/build.sh builds it with ACPP_DIR)
#
# On Windows AdaptiveCpp's DLLs lie next to the library, not in lib/: Windows looks there for them.
set -euo pipefail
out="${1:?usage: gpu/package_windows.sh OUTPUT_DIR}"
here="$(cd "$(dirname "$0")" && pwd)"
: "${ACPP_DIR:?}" "${CUDA_DIR:?}" "${LICENSES:?}" "${VCToolsRedistDir:?run it in the environment of Visual Studio}"
ACPP_DIR="$(cygpath -u "$ACPP_DIR")"; CUDA_DIR="$(cygpath -u "$CUDA_DIR")"
version="$(sed -n 's/^Version: *//p' "$here/../R/DESCRIPTION" | tr -d '\r')"
name="bartmachine-gpu-$version-windows-x86_64"
mkdir -p "$out"; out="$(cd "$out" && pwd)"; p="$out/$name"; h="$p/hipSYCL"
rm -rf "$p" "$p.zip"; mkdir -p "$h/bitcode" "$h/ext/bitcode/ptx" "$h/ext/llvm/bin" "$p/licenses"

# 1. AdaptiveCpp, its compiler and the library
cp "$ACPP_DIR/bin/acpp-rt.dll" "$ACPP_DIR/bin/acpp-common.dll" "$p/"
cp "$ACPP_DIR/bin/hipSYCL/rt-backend-omp.dll" "$ACPP_DIR/bin/hipSYCL/rt-backend-cuda.dll" "$h/"
for b in host host-fast ptx; do cp "$ACPP_DIR/lib/hipSYCL/bitcode/libkernel-sscp-$b-full.bc" "$h/bitcode/"; done
cp "$ACPP_DIR/bin/opt.exe" "$ACPP_DIR/bin/llc.exe" "$h/ext/llvm/bin/"
if [ -n "${GPU_LIB:-}" ]; then cp "$GPU_LIB" "$p/bartmachine_gpu.dll"; else ACPP="$ACPP_DIR/bin/acpp" "$here/build.sh" "$p"; fi
rm -f "$p/bartmachine_gpu.lib" "$p/bartmachine_gpu.exp"

# 2. The script that downloads NVIDIA's two files, which must be those that AdaptiveCpp was built with; and Microsoft's C++ runtime, which its license lets
# applications bring along. The programs need it next to them
for f in "$CUDA_DIR/bin/x64/cudart64_13.dll" "$CUDA_DIR/nvvm/libdevice/libdevice.10.bc"; do
  sum="$(sha256sum "$f" | cut -d ' ' -f 1)"; sum="${sum#\\}"
  tr -d '\r' < "$here/get_nvidia_files.ps1" | grep -qx "\$[a-z]*Sha256 = '$sum'" || { echo "gpu/get_nvidia_files.ps1 downloads another version than $f ($sum)" >&2; exit 1; }
done
for f in get_nvidia_files.ps1 get_nvidia_files.cmd; do tr -d '\r' < "$here/$f" | sed 's/$/\r/' > "$p/$f"; done
crt="$(ls -d "$(cygpath -u "$VCToolsRedistDir")"/x64/Microsoft.VC*.CRT | tail -1)"
for d in "$p" "$h/ext/llvm/bin"; do cp "$crt/msvcp140.dll" "$crt/vcruntime140.dll" "$crt/vcruntime140_1.dll" "$d/"; done
for f in "$LICENSES"/*.txt; do case "$f" in */NVIDIA*) ;; *) cp "$f" "$p/licenses/" ;; esac; done; cp "$here/../LICENSE" "$p/licenses/bartMachine.txt"
cat > "$p/licenses/README.txt" << END
msvcp140.dll, vcruntime140.dll and vcruntime140_1.dll are Microsoft's, distributed as the license of Visual Studio allows ("Distributable Code").
cudart64_13.dll and hipSYCL/ext/bitcode/ptx/libdevice.10.bc, which get_nvidia_files.cmd downloads, are NVIDIA's: it adds NVIDIA-CUDA-EULA.txt.
END

# 3. Nothing may need a DLL that is neither here nor a part of Windows 10, but for the driver's nvcuda.dll and what get_nvidia_files.cmd downloads
bad=0
while IFS= read -r f; do
  for n in $("$ACPP_DIR/bin/llvm-readobj.exe" --coff-imports "$(cygpath -m "$f")" | tr -d '\r' | sed -n 's/^ *Name: *//p' | tr 'A-Z' 'a-z' | sort -u); do
    case "$n" in
      kernel32.dll | user32.dll | advapi32.dll | shell32.dll | ole32.dll | oleaut32.dll | ws2_32.dll | psapi.dll | version.dll | ntdll.dll | dbghelp.dll | shlwapi.dll | bcrypt.dll | \
        ucrtbase.dll | api-ms-win-*.dll | nvcuda.dll | cudart64_13.dll) continue ;;
    esac
    [ -e "$p/$n" ] || [ -e "$(dirname "$f")/$n" ] || { echo "$f needs $n" >&2; bad=1; }
  done
done < <(find "$p" -name '*.dll' -o -name '*.exe')
[ "$bad" = 0 ] || { echo "the package is not self-contained" >&2; exit 1; }
[ -z "$(find "$p" -iname 'cudart*' -o -iname 'libdevice*')" ] || { echo "the package has files of NVIDIA's, which must not be distributed with it" >&2; exit 1; }

# 4. The note for users, and the archive
cat > "$p/README.txt" << END
bartMachine's GPU library $version for Windows x64 and NVIDIA's GPUs

1. Unpack this folder anywhere and keep its files together.
2. Double-click get_nvidia_files.cmd in it. It downloads two files from NVIDIA (about 58 MB) after you have accepted NVIDIA's license. Without them no GPU
   is found, and bartMachine predicts on the CPU.
3. Name the library before R, Python, Julia, ... starts. In a command prompt, for good:

    setx BARTMACHINE_GPU_LIBRARY C:\\path\\to\\$name\\bartmachine_gpu.dll

Every language of bartMachine $version loads the same file. Then turn the GPU on in the language, for example in R:

    library(bartMachine)
    bart_machine_gpu_devices()          # the GPUs that were found
    set_bart_machine_gpu("auto")        # or "nvidia"
    ... predict(model, new_data) ...    # at least 1,000 rows, else the CPU is used
    bart_machine_gpu_status()           # the GPU that the last prediction used, or why it was the CPU

The other languages have the same three functions with names in their own style. Models are fitted on the CPU.

It needs Windows 10 (version 1803) or later for x64 and NVIDIA's driver 580 or later, not the CUDA toolkit. GPUs by AMD and Intel are not supported on Windows.

The first prediction compiles the kernels for the GPU, which takes some seconds; they are kept in %LOCALAPPDATA%\\acpp (or %ACPP_APPDB_DIR%).
set ACPP_DEBUG_LEVEL=3 makes AdaptiveCpp say what it loads; 1 silences its warnings, 0 its errors too.
When the program ends, AdaptiveCpp may write "Couldn't destroy stream" and "Couldn't destroy event (error code = CUDA:4)": NVIDIA's driver was closed before
it. That is harmless, and all results were complete before.

What is in it: AdaptiveCpp 26.10.0, LLVM 20 and Microsoft's C++ runtime. Their licenses are in licenses\\.
It has no file of NVIDIA's. The two files that get_nvidia_files.cmd adds (cudart64_13.dll, NVIDIA's CUDA runtime, and hipSYCL\\ext\\bitcode\\ptx\\libdevice.10.bc)
are under NVIDIA's license, https://docs.nvidia.com/cuda/eula/index.html, which it puts into licenses\\NVIDIA-CUDA-EULA.txt. Do not pass this folder on with
them in it. bartMachine is not sponsored or endorsed by NVIDIA.
END
sed -i 's/$/\r/' "$p/README.txt" "$p/licenses/README.txt"
(cd "$out" && 7z a -tzip -mx=9 -bso0 "$name.zip" "$name" && sha256sum "$name.zip" > "$name.zip.sha256")
echo "$p.zip: $(du -h "$p.zip" | cut -f1) packed, $(du -sh "$p" | cut -f1) unpacked"
