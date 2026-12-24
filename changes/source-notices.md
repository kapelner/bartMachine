# The notices of two functions that follow code of others

## FINISHED: 2.3.0: new models that keep the core assumption
- [x] **Notices for two functions**, compared with their originals on 2026-12-24. `incomplete_beta()` (`bindings/cpp/bart.cpp`, the p-value of the t-test) is an altered version of `incbeta()` of
      Lewis Van Winkle (zlib License). The logarithm (`portable_log()`, `portable_log1p()` in `bartMachine/src/bart_elementary.h`, `Log` in `bart_kernels_vector.h`) has the reduction, the two parts of ln 2
      and the final sum of Sun's fdlibm (`e_log.c`, `s_log1p.c`), with another polynomial. Both licenses allow it if their notice stays: it is now in the sources, in `bindings/LICENSES` and,
      for the logarithm, in `bartMachine/inst/COPYRIGHTS` (the R package has no `incomplete_beta()`). `vendor.py` and `scripts/test_checks.py` fail without them. Only comments changed in the code.
