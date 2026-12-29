# The GPU packages do not contain NVIDIA's files; a script in them downloads these from NVIDIA

## FINISHED: 2.5.0
- [x] The packages of the GPU library for Linux and Windows no longer contain NVIDIA's CUDA runtime and `libdevice.10.bc` (decided by the maintainer, 2026-12-29, after NVIDIA's license
      was read: it is unclear whether it covers a library that is downloaded by itself, or one that also serves other GPUs, and it asks for an indemnity). `get_nvidia_files.sh` and
      `get_nvidia_files.cmd` in the packages download them from NVIDIA once the user has accepted the license (`gpu/README.md`). `gpu-libraries.yml` tests the packages without and with them.

## ROADMAP
- 2.5.0, "Publish the prebuilt GPU libraries": NVIDIA's license is settled, as the packages contain no file of NVIDIA's. What is left: the tag `gpu-v2.4.0` (not `gpu-v2.3.0`), a last run
  of `test_gpu "[real]"` on the T2000 with the two packages after `get_nvidia_files`, and publishing the draft release.
