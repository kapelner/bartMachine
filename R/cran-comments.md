## Submission

bartMachine 2.4.0, the first 2.x version on CRAN; it follows 1.4.5 directly (2.0.0 to 2.3.0 were released on GitHub only or not at all). The Java
engine is replaced by a C++ engine. The package no longer needs Java, rJava or bartMachineJARs.

* Imports: Rcpp instead of rJava and bartMachineJARs; randomForest and missForest are no longer needed. LinkingTo: Rcpp,
  RcppEigen, BH and dqrng. Of dqrng (AGPL-3) only the header `xoshiro.h` is included, which is under CC0 (see inst/COPYRIGHTS).
* Two reverse dependencies are affected, bartMan and bartXViz (below).
  <!-- TODO before submission: send the notes in metadata/maintainer_notes/ at least two weeks ahead, then add:
  "Their maintainers were told on DATE, with a fix." -->
* The results of a model for a given seed differ from those of 1.4.5: the random number generator is a new one, and two defaults have changed
  (`sparse = TRUE`, and `sample_k = TRUE` for binary classification). NEWS.md says how to get the former model.
* Models can be built in the background (`wait = FALSE`, off by default) in threads of the C++ engine that never call R.
* Predictions can use a GPU through a separate library, which is not part of the package. It is loaded only if the user asks for it with
  `set_bart_machine_gpu()` or the environment variable `BARTMACHINE_GPU`, and has installed it. The package downloads and builds nothing for it, and
  without it everything runs on the CPU, as in all checks below.
* After this version no package on CRAN uses bartMachineJARs (same maintainer), so it can be archived.

Details are in NEWS.md.

## Test environments

<!-- TODO: run the remote ones on the final tree, and leave out what has not run -->

* Local: Ubuntu 26.04, R-devel (2026-10-13 r90668): `R CMD check --as-cran`
* GitHub Actions: the package's tests with AddressSanitizer and valgrind, the engine's also with UndefinedBehaviorSanitizer and ThreadSanitizer
* GitHub Actions (`R CMD check --as-cran`): Ubuntu (R-devel, release, oldrel-1), macOS (release), Windows (R-devel, release),
  and Ubuntu with only the hard dependencies
* win-builder: R-devel, release, oldrelease; mac-builder

## R CMD check results

Local: 0 errors, 0 warnings, 1 note:

* "Compilation used the following non-portable flag(s): '-march=native'": this flag is in the configuration of the R installation
  used, not in the package.

<!-- TODO: add the remote results -->

## Reverse dependencies

<!-- TODO: these results, and the local check above, are of commit 6a0a6ba1 (2026-12-30). Repeat them on the final release code if the R code or the
engine changed since: scripts/release_tarball.sh, scripts/revdep/check_packages.sh and scripts/revdep/direct_checks.R, outside the agents' sandbox. -->

bartMachine has 8 reverse dependencies on CRAN (tidytreatment by Enhances). Each was checked with `R CMD check` against bartMachine 1.4.5
and this version: the results are the same. The functions in them that call bartMachine were also run directly with both versions, 56 calls, as
most of their own checks do not reach them.

| Package | `R CMD check`, 1.4.5 and 2.4.0 alike | Functions that call bartMachine, 2.4.0 against 1.4.5 |
|---|---|---|
| bartMan 0.2.1 | OK | **`extractTreeData()` and what uses its trees fail**, as they call the Java object of 1.x. The others work |
| bartXViz 1.0.11 | OK | **`barps()` gives intervals of 0**, as it reads the column names of 1.4.5 (`ci_lower_bd`, `ci_upper_bd`). The others work |
| condvis2 0.1.2 | 1 WARNING (vignettes need keras and mclust, not installed) | work |
| evalITR 1.1.0 | 1 ERROR (its vignettes load a file that is not there) | work |
| MachineShop 3.9.4 | 1 WARNING (a vignette needs kableExtra, not installed) | work |
| SuperLearner 2.0-43 | 1 ERROR (6 tests fail, none of which uses bartMachine: those of glmnet and knn, and four in `test-methods.R`) | work |
| tidytreatment 0.3.2 | OK | work (`predicted_draws()` of a classification model gives an error with both) |
| vivid 0.3.0 | OK | work |

Suggested packages that were not installed were left out of the checks, alike for both versions. Arguments that 2.1.0 renamed still work under
their old names, with a warning; bartMan, bartXViz, MachineShop and SuperLearner use some of them.
