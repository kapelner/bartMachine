# AdaptiveCpp's Metal backend supports portable CUDA

## ROADMAP
- 2.5.0, "GPU backend (CUDA, portable to AMD and Intel)", the paragraph "Which GPUs": replace "compiles CUDA code into one binary for
  CPUs and NVIDIA, AMD and Intel GPUs" by "compiles CUDA code into one binary for CPUs and NVIDIA, AMD, Intel and Apple GPUs (Apple
  experimental)".
- The same section: replace the item "Macs stay on the CPU for now. ..." by:

- [ ] Macs stay on the CPU for now. AdaptiveCpp's Metal backend supports PCUDA (its CI runs the PCUDA tests on Metal; release 26.10.0,
      December 2026), but it is still labelled experimental and tested only on macOS 26 with Apple Silicon. It rejects `double`, so it
      needs kernels without any: route the rows by the rank of each predictor value among the cut points (integers, the same leaf as in
      double precision), sum the leaves in `float`, and use a looser tolerance. Look again when that backend matures.
