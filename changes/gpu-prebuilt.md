# Packages of the GPU library for Linux, macOS and Windows

## NEWS: Corrections
* On Windows, the engine now finds the DLLs that the GPU library (`BARTMACHINE_GPU_LIBRARY`) needs next to it, so a packaged library works there. If the library
  cannot be loaded, `bart_machine_gpu_status()` gives the number of Windows' error.

## FINISHED: GPU backend (portable CUDA: NVIDIA, AMD, Intel and Apple)
- [x] **All kernels in single precision on an Apple GPU, and the package for macOS** (2026-12-25, run 51763554516 of `gpu-libraries.yml`): unpacked in another folder on a GitHub Mac
      (macOS 26, "Apple Paravirtual device", so a virtual machine), `test_gpu "[real]"` passes its 194 assertions, with nothing loaded from Homebrew or the build, and the
      package loads in a process that already uses LLVM's OpenMP library. 19 MB packed, 103 MB unpacked. Not run on a Mac that is not virtual.

## ROADMAP
- Remove "Run all kernels in single precision on a Mac ..." (2.5.0, "GPU backend: what is left"): done.
- 2.5.0, "Prebuilt GPU libraries for Linux, Windows and macOS": written on the branch `gpu-prebuilt` (`gpu/build_adaptivecpp.sh`, `gpu/package_*.sh`, `gpu/check_package.py`,
  `.github/workflows/gpu-libraries.yml`), which builds the three packages on GitHub. Open until the workflow has passed there, the Windows package has run on a machine with
  an NVIDIA GPU, and a release is published. Not planned for now: Intel's and AMD's GPUs on Windows.
