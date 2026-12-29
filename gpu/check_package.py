#!/usr/bin/env python3
"""Checks an unpacked package of the GPU library (gpu/package_*.sh) as a program of a user would load it:

    python3 gpu/check_package.py ENGINE PACKAGE [--with LIBRARY] [--expect VENDOR] [--nvidia-files yes|no]

ENGINE is a built libbart (.github/workflows/native-libraries.yml), which loads the package's library through BARTMACHINE_GPU_LIBRARY as every
language does. It must say which GPUs there are, or that there is none, but not that the library cannot be loaded. The programs that compile the kernels
are then run. All of this has an environment without the paths of the build, and on a machine without a GPU it is all that can be checked.

--with     loads this library first and uses its OpenMP, as Python packages do: two copies of LLVM's OpenMP library in a process end it
--expect   the GPU that auto must choose: nvidia, amd, apple or intel
--nvidia-files   whether NVIDIA's two files must be there, which get_nvidia_files.sh or .cmd in the package downloads. If they are, they must be usable"""
import argparse
import ctypes
import os
import subprocess
import sys
import tempfile
from pathlib import Path

KERNEL = """target triple = "nvptx64-nvidia-cuda"
define double @f(double %x) {
  %y = fmul double %x, %x
  ret double %y
}
"""


def clean_environment(home):
    keep = {k: v for k, v in os.environ.items() if k.upper() in ("SYSTEMROOT", "WINDIR", "TEMP", "TMP", "ACPP_DEBUG_LEVEL")}
    if sys.platform == "win32":
        root = os.environ["SYSTEMROOT"]
        return {**keep, "PATH": f"{root}\\System32;{root}", "LOCALAPPDATA": home}
    return {**keep, "PATH": "/usr/bin:/bin", "HOME": home}


def text_of(lib, function):
    size = ctypes.c_size_t(0)
    function(None, ctypes.byref(size))
    buffer = ctypes.create_string_buffer(size.value + 1)
    size = ctypes.c_size_t(len(buffer))
    if function(buffer, ctypes.byref(size)) != 0:
        sys.exit(lib.bart_last_error().decode())
    return buffer.value.decode()


def ask_engine(engine, first):
    if first:
        openmp = ctypes.CDLL(first)
        print(f"loaded first: {first}, {openmp.omp_get_max_threads()} threads")
    lib = ctypes.CDLL(engine)
    lib.bart_last_error.restype = ctypes.c_char_p
    if lib.bart_set_gpu(b"auto") != 0:
        sys.exit(lib.bart_last_error().decode())
    print("GPUs: " + (text_of(lib, lib.bart_gpu_devices).replace("\t", ", ").strip() or "none"))
    print("status: " + text_of(lib, lib.bart_gpu_status))


def main():
    if len(sys.argv) > 1 and sys.argv[1] == "--ask-engine":  # the process with the clean environment
        ask_engine(sys.argv[2], sys.argv[3])
        return
    parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument("engine", type=Path)
    parser.add_argument("package", type=Path)
    parser.add_argument("--with", dest="first", default="")
    parser.add_argument("--expect", choices=("nvidia", "amd", "apple", "intel"))
    parser.add_argument("--nvidia-files", choices=("yes", "no"))
    given = parser.parse_args()
    package = given.package.resolve()
    library = next((f for f in package.iterdir() if f.suffix in (".so", ".dylib", ".dll") and "bartmachine_gpu" in f.name), None)
    if library is None:
        sys.exit(f"there is no GPU library in {package}")
    with tempfile.TemporaryDirectory() as home:
        environment = {**clean_environment(home), "BARTMACHINE_GPU_LIBRARY": str(library)}

        def run(*command, stdin=None):
            done = subprocess.run([str(c) for c in command], env=environment, input=stdin, capture_output=True, text=True, timeout=300)
            if done.returncode != 0:
                sys.exit(f"{Path(command[0]).name} ended with {done.returncode}:\n{done.stdout}{done.stderr}")
            return done.stdout

        said = run(sys.executable, Path(__file__).resolve(), "--ask-engine", given.engine.resolve(), given.first)
        print(said, end="")
        status = said.rsplit("status: ", 1)[-1]
        if "could not be loaded" in status or "another version" in status or "does not have the function" in status:
            sys.exit("the engine cannot use the library")
        if given.expect and f"\n{given.expect}" not in said.lower() and f", {given.expect}," not in said.lower():
            sys.exit(f"no GPU by {given.expect} was found")
        if given.expect and status.startswith("CPU"):
            sys.exit("the GPU would not be used")
        nvidia = [f for pattern in ("libcudart*", "cudart*", "libdevice*") for f in package.rglob(pattern)]
        print("NVIDIA's files: " + (", ".join(f.name for f in nvidia) or "none"))
        if given.nvidia_files and len(nvidia) != (2 if given.nvidia_files == "yes" else 0):
            sys.exit("they should be " + ("there" if given.nvidia_files == "yes" else "absent"))
        tools = {f.stem: f for f in package.rglob("ext/*/bin/*")}
        if any(package.rglob("*rt-backend-cuda*")):  # what AdaptiveCpp does for NVIDIA's GPUs, the only ones with programs of LLVM
            better = run(tools["opt"], "-O3", "-S", "-", "-o", "-", stdin=KERNEL)
            if "mul.rn.f64" not in run(tools["llc"], "--mcpu=sm_60", "-O3", "-o", "-", stdin=better):
                sys.exit("llc made no code for NVIDIA's GPUs")
            print("opt and llc compile for NVIDIA's GPUs")
        for f in nvidia:
            if f.suffix == ".bc":  # that the package's LLVM can read it
                run(tools["opt"], "-passes=verify", "-disable-output", f)
            else:
                run(sys.executable, "-c", "import ctypes, sys; ctypes.CDLL(sys.argv[1]).cudaRuntimeGetVersion", f)
        if any(package.rglob("*rt-backend-ocl*")):
            print("llvm-spirv: " + run(tools["llvm-spirv"], "--version").strip().splitlines()[0])


if __name__ == "__main__":
    main()
