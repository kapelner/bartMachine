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

2. Build the library: `ACPP=/path/to/acpp gpu/build.sh ~/.local/lib`. One file serves all four: the kernels are compiled for the GPU that is found, on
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

## A package for Linux that needs only the GPU's driver

`gpu/package_linux.sh OUTPUT_DIR` packs the library with AdaptiveCpp's runtime, LLVM, NVIDIA's `libcudart` and `libdevice` and the other libraries that they
use into `bartmachine-gpu-<version>-linux-x86_64.tar.xz` (its head explains the settings). It works wherever it is unpacked, with
`BARTMACHINE_GPU_LIBRARY` naming the `libbartmachine_gpu.so` in it; its `README.txt` is for users. It needs the glibc of the system whose LLVM and
libraries went into it, so build it on (or against a tree of) an old one. The script fails when a file refers to the build machine.

## When the CPU is used

No GPU was asked for; the library cannot be loaded or is of another version; there is no GPU (of that vendor); fewer than 1,000 rows or too few trees
to gain; too little memory; the GPU failed (then not tried again in this process); a forked process; another thread is using the GPU; and wherever a
seeded fit depends on a prediction (the propensity scores of causal models, cross-validation), so that models never depend on the hardware.

## Results

With double precision, draws, and for regression means and credible intervals, are those of the CPU bit for bit; for classification means and
intervals differ by rounding (below 1e-15). In single precision the rows still reach exactly the same leaves, because they are sent through the
trees by integers (the rank of each value among the split values), and only the sums are rounded: about 1e-6 of the range of the response.

## How it is made

- `bartMachine/src/bart_gpu.cpp`: chooses the device, prepares the trees and rows, asks for some rows at a time, falls back.
- `bartMachine/src/bart_gpu_api.h`: the C interface between the engine and the library, with a version number.
- `library.cpp`: finds the GPUs and exports the interface. `kernels.h`: the kernels in portable CUDA, compiled once with `double` and once with
  `float`. `trees.h`: what a kernel does for one row, in plain C++.
- Tests: `cpp_tests/test_gpu.cpp` with a library whose GPUs are the CPU (`scripts/dev/run test-cpp`), and on real ones
  `BARTMACHINE_GPU_LIBRARY=... build/cpp/test_gpu "[real]"`.
