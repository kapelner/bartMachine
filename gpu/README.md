# Prediction on a GPU

An optional library that lets every language of bartMachine predict on a GPU by NVIDIA, AMD, Intel or Apple. The engine does not need it: it is
built separately, loaded at run time, and replaced by the CPU whenever something is missing.

**What runs on the GPU**: posterior means, posterior draws and credible intervals of the trees, so also the predictions of the causal, survival and other
models that are built on them; and, on GPUs with double precision, prediction intervals, the class probabilities and partial dependence of multiclass probit
models, causal effects with their summaries, and projection weights. Models are always fitted on the CPU. Ordinary partial dependence stays there too: a
kernel for it was 2x slower than the CPU, which goes through the trees once for all values.

## Use

1. Install [AdaptiveCpp](https://github.com/AdaptiveCpp/AdaptiveCpp) (26.10 or later) with the backend of the GPU, and the GPU's driver:

   | GPU | Backend (CMake option of AdaptiveCpp) | Numbers |
   |---|---|---|
   | NVIDIA | `WITH_CUDA_BACKEND` | double |
   | AMD | `WITH_ROCM_BACKEND` | double |
   | Intel | `WITH_OPENCL_BACKEND` (or `WITH_LEVEL_ZERO_BACKEND`) | double, or single on GPUs without it |
   | Apple | `WITH_METAL_BACKEND` (macOS 26, experimental) | single |

2. Build the library: `ACPP=/path/to/acpp gpu/build.sh ~/.local/lib` (on Windows see the head of `build.sh`). One file serves all four: the kernels are compiled for the GPU that is found, on
   first use.
3. Say where it is, before the program starts: `export BARTMACHINE_GPU_LIBRARY=$HOME/.local/lib/libbartmachine_gpu.so` (`.dylib` on a Mac).
4. Turn it on. Every language has the same three functions, in its own style (`setBartMachineGpu` in Java, `SetBartMachineGpu` in Go, ...):

   | R | |
   |---|---|
   | `set_bart_machine_gpu("auto")` | or `"nvidia"`, `"amd"`, `"intel"`, `"apple"`, and `"off"`, the default, for all models of the process |
   | `bart_machine_gpu_status()` | the GPU that the last prediction used, or why it was the CPU |
   | `bart_machine_gpu_devices()` | the GPUs there are: name, vendor, backend, precision, whether part of the processor, memory |

   The environment variable `BARTMACHINE_GPU` makes the same choice from outside the program.

`export ACPP_DEBUG_LEVEL=1` silences the warnings of AdaptiveCpp, which it otherwise prints when it compiles a kernel for the first time.

`auto` takes the first there is of NVIDIA, AMD, Apple and Intel, but not a GPU that is part of an Intel processor: on the one that was measured (UHD 630) the
processor's cores were faster at every size. `intel` uses it anyway.

## Packages that need only the GPU's driver

`.github/workflows/gpu-libraries.yml` builds one package for each system: the library with AdaptiveCpp's runtime, LLVM and what they use, so that users
compile nothing. For NVIDIA's GPUs they also run a script in the package once (below). A package works wherever it is unpacked, in all 14 languages, with `BARTMACHINE_GPU_LIBRARY` naming the library in it; its `README.txt`
is for users.

| Package | GPUs | Needs |
|---|---|---|
| `linux-x86_64` | NVIDIA, Intel; AMD's are included, but have never been tested | Ubuntu 20.04, Debian 11, RHEL 9 or later |
| `macos-aarch64` | Apple | macOS 26 |
| `windows-x86_64` | NVIDIA | Windows 10 |

- `build_adaptivecpp.sh PREFIX WORK` builds AdaptiveCpp for them (its head says where to run it), `get_cuda.py` fetches the parts of the CUDA toolkit that this
  needs, and `package_linux.sh`, `package_macos.sh` and `package_windows.sh` make the packages. They fail if a file needs a library that is
  neither in the package nor in the system.
- **NVIDIA's two files are not in the packages**: the CUDA runtime (`libcudart.so.13`, `cudart64_13.dll`) and `libdevice.10.bc`. NVIDIA's license allows
  applications to distribute them, but not clearly a library that is downloaded by itself or that also serves other GPUs, and it asks for an indemnity. So
  `get_nvidia_files.sh` (Linux) or `get_nvidia_files.cmd` (Windows, which starts the `.ps1`) in the package names the license, asks the user to accept it, downloads
  NVIDIA's archives from NVIDIA (about 50 MB), checks their SHA-256 and puts the two files in place. Without them the package loads as well, but finds no GPU by
  NVIDIA; those by Intel and AMD do not need them. The scripts that pack fail if the checksums are not those of the toolkit that AdaptiveCpp was built with: with
  a new `VERSION` in `get_cuda.py`, change the versions and checksums in `get_nvidia_files.sh` and `.ps1` too.
- **Without OpenMP.** AdaptiveCpp always has a part for the CPU, which bartMachine never uses. `no_openmp/omp.h` lets it be compiled without an OpenMP library,
  because two copies of LLVM's in one process, the package's and that of Python's scikit-learn for example, end it.
- `check_package.py ENGINE PACKAGE` loads an unpacked package as a language does. It finds out whether everything is there, also on a machine without a GPU.
- `Rscript test_from_R.R PACKAGE` compares the GPU's predictions with the CPU's from R. To try it on Windows before 2.3.0 is on CRAN, the workflow also keeps
  bartMachine for R on Windows (the artifacts `bartMachine-R-release-windows` and `bartMachine-R-devel-windows`), which installs without Rtools.
- **A release**: the tag `gpu-v<version of the engine>` makes a draft of a GitHub release with the three packages. Before publishing it, run
  `test_gpu "[real]"` (below) with the Linux and the Windows package on machines with such GPUs, as GitHub's have none, after
  `get_nvidia_files` in each.

## When the CPU is used

No GPU was asked for; the library cannot be loaded or is of another version; there is no GPU (of that vendor); fewer than 1,000 rows or too few trees
to gain; too little memory; the GPU failed (then not tried again in this process); a forked process; another thread is using the GPU; and wherever a
seeded fit depends on a prediction (the propensity scores of causal models, cross-validation), so that models never depend on the hardware.

## Results

With double precision, draws, and for regression means and credible intervals, are those of the CPU bit for bit; for classification means and
intervals differ by rounding (below 1e-15). In single precision the rows still reach exactly the same leaves, because they are sent through the
trees by integers (the rank of each value among the split values), and only the sums are rounded: about 1e-6 of the range of the response.

## How it is made

- `R/src/bart_gpu.cpp`: chooses the device, prepares the trees and rows, asks for some rows at a time, falls back.
- `R/src/bart_gpu_api.h`: the C interface between the engine and the library, with a version number.
- `library.cpp`: finds the GPUs and exports the interface. `kernels.h`: the kernels in portable CUDA, compiled once with `double` and once with
  `float`. `trees.h`: what a kernel does for one row, in plain C++.
- Tests: `cpp_tests/test_gpu.cpp` with a library whose GPUs are the CPU (`scripts/dev/run test-cpp`), and on real ones
  `BARTMACHINE_GPU_LIBRARY=... build/cpp/test_gpu "[real]"`.
