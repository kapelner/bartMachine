# Eigen (RcppEigen) is no longer a dependency

## NEWS: Other
* The package no longer needs RcppEigen: its engine used nothing of Eigen any more. Installing from source takes less time, and the source packages for the other languages are smaller. Results do not change.

## NEWS: The other languages
* The packages contain no code of Eigen any more, so their license fields and license files no longer name the Mozilla Public License 2.0 and the other licenses that only Eigen's files needed.

## FINISHED: 2.4.0: for CRAN and the registries of the other languages
- [x] **Eigen (RcppEigen) is no longer a dependency**, of R's package, the engine, the C and C++ interfaces and the 13 language packages. The engine used nothing of it: what was left were an include and two unused aliases in `bart_core.h`.
      Every file now includes the standard headers it uses, some of which Eigen had brought in. `BART_INCLUDE_DIRS` has two directories, Boost's and that of `xoshiro.h`. `cpp_tests/test_soft.cpp` has a small matrix code of its own; it
      fails when the engine's marginal likelihood loses its determinant or has 0.49 in place of 0.5, and when the draws' standard deviation is 2% too large. The flags for Eigen alone are gone (`-DEIGEN_NO_DEBUG`, `-Wno-ignored-attributes`,
      `-mbig-obj` of the native libraries); `NDEBUG` stays, as Boost has asserts. Results are the same: `bit-identity aa44823a HEAD` finds no difference, here and on GitHub (R-tests, run 53126620927), and no reference file changed.
      The copy of the engine in the packages has 367 files and 3.4 MB instead of 582 and 9.0 MB (0.77 MB compressed instead of 1.57). On a busy machine a full build of it took 405 s of processor time instead of 452.
      The packages' license fields no longer name MPL-2.0, and BSD-3-Clause and Apache-2.0 only where something else needs them. On GitHub passed: `languages` (53123989946), `cpp-checks` (53123993115), `language-vignettes` (53123996502),
      `julia-docs` (53124000188), `native-libraries` (53132298232), `release-mcp` (53124007103), `R-CMD-check` (53124010503). Comparisons with commits before this one still need RcppEigen for the old side: `R-tests` and `speed-benchmark` install it.
