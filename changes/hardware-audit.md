# Fits are faster on processors with AVX-512

## NEWS: Other
* Fits are faster on processors with AVX-512 (Intel from Ice Lake on, AMD from Zen 4 on), with the same results bit for bit: in tests on a Zen 4 processor they took 13% to 28% less time with up to 20,000 rows, and 5% less with 200,000. `bart_machine_build_info()` then reports the kernels `"avx512"`. Builds by Rtools on Windows do not have them.

## FINISHED: An audit of the compiled code
- [x] **A third audit, on GitHub's machines** (`compiled-code-audit.yml`, which now also times kernels, candidates and whole fits on x86-64 and arm64): AVX-512 kernels for the residuals, the in-sample fit and the split of a node's responses
      (whole fits 0.72 to 0.95 on a Zen 4), and an AVX2 kernel for the split of its row numbers (0.967 (0.961-0.974) with 200 trees on a Zen 3, else about 1). What was tried and not kept is in `metadata/compiled_code/DECISIONS.md`.
