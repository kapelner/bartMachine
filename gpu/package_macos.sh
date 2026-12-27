#!/usr/bin/env bash
# gpu/package_macos.sh OUTPUT_DIR: packs the GPU library and everything it needs but macOS into OUTPUT_DIR/bartmachine-gpu-<version>-macos-aarch64.tar.xz,
# which works wherever it is unpacked. For the GPUs of Apple's processors.
#
#   ACPP_DIR   AdaptiveCpp's installation, by gpu/build_adaptivecpp.sh
#   LICENSES   the folder with the licenses that the same script leaves
#   GPU_LIB    a library built already (default: gpu/build.sh builds it with ACPP_DIR)
#
# Homebrew's libraries (LLVM and what it uses) are copied with their licenses. Every file finds the others by its own place (@loader_path), and is
# signed again after that change, ad hoc: Apple's processors run no code without a signature.
set -euo pipefail
out="${1:?usage: gpu/package_macos.sh OUTPUT_DIR}"
here="$(cd "$(dirname "$0")" && pwd)"
: "${ACPP_DIR:?}" "${LICENSES:?}"
version="$(sed -n 's/^Version: *//p' "$here/../bartMachine/DESCRIPTION")"
name="bartmachine-gpu-$version-macos-aarch64"
mkdir -p "$out"; out="$(cd "$out" && pwd)"; p="$out/$name"; h="$p/lib/hipSYCL"; a="$ACPP_DIR/lib"
rm -rf "$p" "$p.tar.xz"; mkdir -p "$h/llvm-to-backend" "$h/bitcode" "$p/licenses"

# 1. AdaptiveCpp, its compiler and the library
cp -L "$a/libacpp-rt.dylib" "$a/libacpp-common.dylib" "$p/lib/"
for b in omp metal; do cp -L "$a/hipSYCL/librt-backend-$b.dylib" "$h/"; done
for b in backend host metal; do cp -L "$a/hipSYCL/llvm-to-backend/libllvm-to-$b.dylib" "$h/llvm-to-backend/"; done
for b in host host-fast metal; do cp "$a/hipSYCL/bitcode/libkernel-sscp-$b-full.bc" "$h/bitcode/"; done
if [ -n "${GPU_LIB:-}" ]; then cp "$GPU_LIB" "$p/libbartmachine_gpu.dylib"; else ACPP="$ACPP_DIR/bin/acpp" "$here/build.sh" "$p"; fi
chmod -R u+w "$p"
cp "$LICENSES"/*.txt "$p/licenses/"; cp "$here/../LICENSE" "$p/licenses/bartMachine.txt"

# 2. The other libraries that these need, recursively, and where each file finds them
python3 - "$p" "$a" << 'END'
import os, re, shutil, subprocess, sys
from pathlib import Path
package, acpp = Path(sys.argv[1]), Path(sys.argv[2])

def lines(*command):
    return subprocess.run(command, check=True, capture_output=True, text=True).stdout.splitlines()

def needs(file):
    own = lines("otool", "-D", str(file))[1:]
    return [name for name in (line.split(" (")[0].strip() for line in lines("otool", "-L", str(file))[1:]) if name not in own]

def search_path(file):
    text = "\n".join(lines("otool", "-l", str(file)))
    return re.findall(r"cmd LC_RPATH\n.*\n\s*path (.*?) \(offset", text)

def original(name, file, rpaths):
    """the file that this name stands for on the build machine"""
    if name.startswith("@rpath/"):
        tries = [Path(r.replace("@loader_path", str(file.parent))) / name[7:] for r in rpaths] + [acpp / name[7:], acpp / "hipSYCL/llvm-to-backend" / name[7:]]
    else:
        tries = [Path(name.replace("@loader_path", str(file.parent)))]
    for one in tries:
        if one.exists():
            return one.resolve()
    sys.exit(f"{name}, which {file.name} needs, was not found")

inside = {f.name: f for f in package.rglob("*.dylib")}
sources = {name: None for name in inside}  # of the files that step 1 copied, the rpaths are enough
queue, notes = list(inside.values()), []
while queue:
    file = queue.pop()
    rpaths, was = search_path(file), sources[file.name]
    for name in needs(file):
        if name.startswith(("/usr/lib/", "/System/")):
            continue
        base = name.rsplit("/", 1)[-1]
        if base not in inside:
            source = original(name, was or file, rpaths)
            inside[base] = package / "lib" / base
            shutil.copy(source, inside[base]); inside[base].chmod(0o755)
            sources[base] = source
            queue.append(inside[base])
            keg = next((d for d in source.parents if d.parent.parent.name == "Cellar"), None)  # Cellar/<formula>/<version>
            texts = [f for f in keg.iterdir() if re.match(r"(LICENSE|COPYING)", f.name, re.I) and f.is_file()] if keg else []
            if not texts:
                sys.exit(f"the license of {source} was not found")
            formula = keg.parent.name
            (package / "licenses" / f"{formula}.txt").write_text("\n\n".join(t.read_text(errors="replace") for t in sorted(texts)))
            notes.append(f"  lib/{base}: {formula} {keg.name} of Homebrew, licenses/{formula}.txt")
        subprocess.run(["install_name_tool", "-change", name, "@loader_path/" + os.path.relpath(inside[base], file.parent), str(file)], check=True)
    for path in rpaths:
        subprocess.run(["install_name_tool", "-delete_rpath", path, str(file)], check=True)
    # a name of its own: macOS may give a library that is loaded already to a program that asks for one of the same name, such as its own LLVM
    subprocess.run(["install_name_tool", "-id", "@rpath/bartmachine_gpu/" + file.name, str(file)], check=True)
(package / "licenses" / "README.txt").write_text("Libraries of Homebrew, changed only in the names by which they find each other, stripped of local symbols and signed again:\n"
                                                 + "\n".join(sorted(notes)) + "\n")
END
find "$p" -name '*.dylib' -exec strip -x {} \;
find "$p" -name '*.dylib' -exec codesign --force --sign - {} \;

# 3. Nothing may need a library that is neither here nor the system's
macos=0
for f in $(find "$p" -name '*.dylib'); do
  codesign --verify --strict "$f"
  if otool -L "$f" | tail -n +2 | awk '{print $1}' | grep -vE '^(@loader_path/|@rpath/bartmachine_gpu/'"$(basename "$f")"'$|/usr/lib/|/System/)'; then echo "$f needs the libraries above" >&2; exit 1; fi
  m="$(otool -l "$f" | awk '$1 == "minos" {print $2; exit}')"; macos="$(printf '%s\n%s\n' "$macos" "$m" | sort -V | tail -1)"
done

# 4. The note for users, and the archive
cat > "$p/README.txt" << END
bartMachine's GPU library $version for Macs with Apple's processors (M1 and later)

Unpack this folder anywhere and keep its files together. If a browser downloaded it, first take away the mark by which macOS refuses the files, as they
are not registered with Apple:

    xattr -dr com.apple.quarantine /path/to/$name

Then name the library before R, Python, Julia, ... starts:

    export BARTMACHINE_GPU_LIBRARY=/path/to/$name/libbartmachine_gpu.dylib

Every language of bartMachine $version loads the same file. Then turn the GPU on in the language, for example in R:

    library(bartMachine)
    bart_machine_gpu_devices()          # the GPUs that were found
    set_bart_machine_gpu("auto")        # or "apple"
    ... predict(model, new_data) ...    # at least 1,000 rows, else the CPU is used
    bart_machine_gpu_status()           # the GPU that the last prediction used, or why it was the CPU

The other languages have the same three functions with names in their own style. Models are fitted on the CPU.

It needs macOS $macos or later. The program must run natively, not through Rosetta. Apple's GPUs have no double precision, so posterior means, draws and
credible intervals run on them, equal to the CPU's to about 1e-6 of the range of the response, and everything else stays on the CPU. AdaptiveCpp calls its
support of Apple's GPUs experimental.

The first prediction compiles the kernels for the GPU, which takes some seconds; they are kept in ~/.acpp (or \$ACPP_APPDB_DIR).
export ACPP_DEBUG_LEVEL=3 makes AdaptiveCpp say what it loads; 1 silences its warnings.

What is in it: AdaptiveCpp 26.10.0, LLVM and the libraries that they use. Their licenses are in licenses/.
END
tar -C "$out" --uid 0 --gid 0 -cf - "$name" | xz -T0 -9 > "$p.tar.xz"
(cd "$out" && shasum -a 256 "$name.tar.xz" > "$name.tar.xz.sha256")
echo "$p.tar.xz: $(du -h "$p.tar.xz" | cut -f1) packed, $(du -sh "$p" | cut -f1) unpacked; needs macOS $macos"
