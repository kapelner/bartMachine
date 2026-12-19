## Submission

bartMachine 2.3.0, the first 2.x version on CRAN; it follows 1.4.5 directly (2.0.0 to 2.2.0 were not submitted). The Java engine
is replaced by a C++ engine, as announced in 1.4.5. The package no longer needs Java, rJava or bartMachineJARs.

* Imports: Rcpp instead of rJava and bartMachineJARs; randomForest and missForest are no longer needed. LinkingTo: Rcpp,
  RcppEigen, BH and dqrng. Of dqrng (AGPL-3) only the header `xoshiro.h` is included, which is under CC0 (see inst/COPYRIGHTS).
* Two reverse dependencies are affected, bartMan and bartXViz (below).
  <!-- TODO before submission: send the drafts in metadata/maintainer_notes/ at least two weeks ahead, then add:
  "Their maintainers were told on DATE, with a fix." -->
* After this version no package on CRAN uses bartMachineJARs (same maintainer), so it can be archived.

Details are in NEWS.md.

## Test environments

<!-- TODO: fill in the remote ones once they have run on the final tree -->

* Local: Ubuntu, R-devel: `R CMD check --as-cran`; the tests also with AddressSanitizer, UndefinedBehaviorSanitizer and valgrind
* GitHub Actions (`R CMD check --as-cran`): Ubuntu (R-devel, release, oldrel-1), macOS (release), Windows (R-devel, release),
  and Ubuntu with only the hard dependencies
* win-builder: R-devel

## R CMD check results

Local: 0 errors, 0 warnings, 1 note:

* "Compilation used the following non-portable flag(s): '-march=native'": this flag is in the configuration of the R installation
  used, not in the package.

<!-- TODO: add the remote results -->

## Reverse dependencies

<!-- TODO: rerun against 2.3.0 (scripts/dev/run revdep-direct) and renew the table; the results below are of 2.1.0 -->

bartMachine has 7 reverse dependencies on CRAN. Each was checked with `R CMD check` against bartMachine 1.4.5 and this version, and
every function in them that calls bartMachine was also run directly, as most of their own checks do not reach it.

| Package | 1.4.5 | 2.3.0 |
|---|---|---|
| bartMan | 1 ERROR (example of `mdsBart()` with a dbarts model) | the same; `extractTreeData()` fails on 2.x (no check runs it) |
| bartXViz | OK | OK; `barps()` draws no intervals, as it reads the old column names (no check runs it) |
| condvis2 | 1 WARNING | the same |
| evalITR | 1 ERROR, 1 NOTE (vignettes that load a missing data file) | the same |
| MachineShop | 5 WARNINGs, 5 NOTEs | the same |
| SuperLearner | 1 ERROR, 1 NOTE (its tests of `method.*`, which do not use bartMachine) | the same |
| vivid | OK | OK |

Suggested packages that were not installed were left out of the checks, alike for both versions.
