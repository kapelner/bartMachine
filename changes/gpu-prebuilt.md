# Packages of the GPU library for Linux, macOS and Windows

## NEWS: Corrections
* On Windows, the engine now finds the DLLs that the GPU library (`BARTMACHINE_GPU_LIBRARY`) needs next to it, so a packaged library works there. If the library
  cannot be loaded, `bart_machine_gpu_status()` gives the number of Windows' error.

## ROADMAP
- 2.5.0, "Prebuilt GPU libraries for Linux, Windows and macOS": written on the branch `gpu-prebuilt` (`gpu/build_adaptivecpp.sh`, `gpu/package_*.sh`, `gpu/check_package.py`,
  `.github/workflows/gpu-libraries.yml`), which builds the three packages on GitHub. Open until the workflow has passed there, the Windows package has run on a machine with
  an NVIDIA GPU, and a release is published. Not planned for now: Intel's and AMD's GPUs on Windows.
