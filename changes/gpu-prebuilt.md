# Packages of the GPU library for Linux, macOS and Windows

## NEWS: New options
(added to the bullet on GPUs of `changes/gpu-backend.md`, after "a library that is built separately with AdaptiveCpp (`gpu/README.md` in the repository)")
  or comes as a package for Linux (GPUs by NVIDIA and Intel; AMD's are untested), macOS 26 (Apple) or Windows (NVIDIA) that needs only the GPU's driver
  (only once the packages are published: until then leave this out)

## NEWS: Corrections
* On Windows, the engine now finds the DLLs that the GPU library (`BARTMACHINE_GPU_LIBRARY`) needs next to it, so a packaged library works there. If the library
  cannot be loaded, `bart_machine_gpu_status()` gives the number of Windows' error.

## FINISHED: GPU backend (portable CUDA: NVIDIA, AMD, Intel and Apple)
- [x] **All kernels in single precision on an Apple GPU, and the package for macOS** (2026-12-25, run 51763554516 of `gpu-libraries.yml`): unpacked in another folder on a GitHub Mac
      (macOS 26, "Apple Paravirtual device", so a virtual machine), `test_gpu "[real]"` passes its 194 assertions, with nothing loaded from Homebrew or the build, and the
      package loads in a process that already uses LLVM's OpenMP library. 19 MB packed, 103 MB unpacked. Not run on a Mac that is not virtual.

- [x] **Packages of the GPU library for Linux, macOS and Windows** (2026-12-25; `gpu/README.md`, "Packages that need only the GPU's driver"), built and loaded on clean machines by
      `gpu-libraries.yml` (run 51785744254, all jobs passed). What was compared with the CPU, on which GPU (`test_gpu "[real]"`; from R `gpu/test_from_R.R`):

      | Package | GPU | Result |
      |---|---|---|
      | Linux x86-64, 36 MB | NVIDIA Quadro T2000 (WSL) | 259 assertions, and from R (R-devel) |
      | | Intel UHD 630 | only the trial package of 2026-12-24, before the changes below: passed |
      | | AMD | never run |
      | macOS arm64, 19 MB | Apple, in GitHub's virtual Mac | 194 assertions |
      | Windows x64, 47 MB | NVIDIA Quadro T2000, Windows 11 | 259 assertions, and from R 4.7.0 (R-devel): largest difference 9.7e-14 |

    - The other languages load the same file through the same engine; from Python, Julia, Node.js and Octave only the Linux trial package was run, from the rest none.
    - Found on the T2000 under Windows, as GitHub's machines have no NVIDIA GPU, and worked around in `gpu/kernels.h`: AdaptiveCpp 26.10 cannot launch a kernel with a C++ name there
      (it registers the name without ? and @ and looks for it with them), and takes a structure for a pointer when a kernel is launched through a pointer to it. So kernels have C names
      and are launched by name. Neither is reported to AdaptiveCpp yet.
    - Without OpenMP (`gpu/no_openmp/omp.h`), as a second copy of LLVM's libomp ends the process; so the Linux package has no libgomp or libnuma either, whose sources would have to be offered.

## ROADMAP
- Remove "Run all kernels in single precision on a Mac ..." (2.5.0, "GPU backend: what is left"): done.
- 2.5.0, "Prebuilt GPU libraries for Linux, Windows and macOS": replace it by: "Publish the prebuilt GPU libraries: read NVIDIA's license, which the Linux and
  Windows packages contain, push the tag `gpu-v<version>`, repeat `test_gpu "[real]"` with the packages of the draft release, and publish it. Then name the download in the vignettes and in
  `?set_bart_machine_gpu`. Report the two faults of AdaptiveCpp on Windows (FINISHED.md)." Not planned for now: Intel's and AMD's GPUs on Windows.
