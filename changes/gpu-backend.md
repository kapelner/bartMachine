# Prediction on a GPU by NVIDIA, AMD, Intel or Apple, with the CPU as the fallback

## NEWS: New options
* Posterior means, posterior draws and credible intervals can be computed on a GPU by NVIDIA, AMD, Intel or Apple, and on one with double precision also
  prediction intervals, the probabilities and partial dependence of multiclass probit models, causal effects and projection weights. It is off by default. It needs
  a library that is built separately with AdaptiveCpp (`gpu/README.md` in the repository), whose path is the environment variable
  `BARTMACHINE_GPU_LIBRARY`. `set_bart_machine_gpu("auto")` (or `"nvidia"`, `"amd"`, `"intel"`, `"apple"`, `"off"`) turns it on,
  `bart_machine_gpu_status()` says which was used, and why, and `bart_machine_gpu_devices()` lists the GPUs. The CPU does the work whenever the library
  or a GPU is missing, for small data, or if the GPU fails. Models are always fitted on the CPU. The packages of the 13 other languages have the same
  three functions.

ROADMAP and FINISHED (2.5.0, "GPU backend") are already up to date (2026-12-24).
