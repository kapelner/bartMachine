# Prediction on a GPU by NVIDIA, AMD, Intel or Apple, with the CPU as the fallback

## NEWS: New options
* Posterior means, posterior draws and credible intervals can be computed on a GPU by NVIDIA, AMD, Intel or Apple, and on one with double precision also
  prediction intervals, the probabilities and partial dependence of multiclass probit models, causal effects and projection weights. It is off by default. It needs
  a library that is built separately with AdaptiveCpp (`gpu/README.md` in the repository), whose path is the environment variable
  `BARTMACHINE_GPU_LIBRARY`. `set_bart_machine_gpu("auto")` (or `"nvidia"`, `"amd"`, `"intel"`, `"apple"`, `"off"`) turns it on,
  `bart_machine_gpu_status()` says which was used, and why, and `bart_machine_gpu_devices()` lists the GPUs. The CPU does the work whenever the library
  or a GPU is missing, for small data, or if the GPU fails. Models are always fitted on the CPU. The packages of the 13 other languages have the same
  three functions.

## ROADMAP
- 2.5.0, "GPU backend": tick "Prediction first", "Write the kernels in plain CUDA" (portable CUDA with the number type as a macro), "Report which device
  is used" and "Results must match the CPU path". Apple GPUs are covered by the single-precision kernels.
- New items under it:

- [ ] Run `test_gpu "[real]"` on an AMD GPU (`scripts/gpu/amd/`), and compare the speed with a build by NVIDIA's own compiler.
- [ ] Prebuilt GPU libraries for Linux, Windows and macOS. `gpu/build.sh` does not build on Windows yet.
- [ ] The paragraph "GPUs of all major vendors" of the vignette says that there is no GPU support.
