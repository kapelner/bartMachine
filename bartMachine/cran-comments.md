## Submission

bartMachine 2.3.0, the first 2.x version on CRAN; it follows 1.4.5 directly (2.0.0 to 2.2.0 were not submitted). The Java engine
is replaced by a C++ engine, as announced in 1.4.5. The package no longer needs Java, rJava or bartMachineJARs.

* Imports: Rcpp instead of rJava and bartMachineJARs; randomForest and missForest are no longer needed. LinkingTo: Rcpp,
  RcppEigen, BH and dqrng. Of dqrng (AGPL-3) only the header `xoshiro.h` is included, which is under CC0 (see inst/COPYRIGHTS).
* Two reverse dependencies are affected, bartMan and bartXViz (below).
  <!-- TODO before submission: send the drafts in metadata/maintainer_notes/ at least two weeks ahead, then add:
  "Their maintainers were told on DATE, with a fix." -->
* Predictions can use a GPU through a separate library, which is not part of the package. It is loaded only if the user asks for it with
  `set_bart_machine_gpu()` or the environment variable `BARTMACHINE_GPU`, and has installed it. The package downloads and builds nothing for it, and
  without it everything runs on the CPU, as in all checks below.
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

<!-- TODO: repeat on the final release code (scripts/dev/run revdep-direct and scripts/revdep/check_packages.sh): the results below are of
commit 6717f94 (2026-12-22), and the R code has changed since. Run the checks outside the agents' sandbox, which causes some of the messages
below, and with a current mlbench. Once 1.4.5 is on CRAN, use it as the old version of R CMD check too, which was run with 1.4.4. -->

bartMachine has 8 reverse dependencies on CRAN (tidytreatment by Enhances). Each was checked with `R CMD check` against bartMachine 1.4.4
and this version: the results are the same. The functions in them that call bartMachine were also run directly, with 1.4.5 and this version, as
most of their own checks do not reach them.

| Package | `R CMD check`, 1.4.4 and 2.3.0 alike | Functions that call bartMachine, 2.3.0 against 1.4.5 |
|---|---|---|
| bartMan 0.2.1 | 1 ERROR: the example of `mdsBart()` (a dbarts model) could not write a font cache here, and the later examples did not run | **`extractTreeData()` and what uses its trees fail**, as they call the Java object of 1.x. The others work |
| bartXViz 1.0.11 | OK | **`barps()` gives intervals of 0**, as it reads the column names of 1.4.5 (`ci_lower_bd`, `ci_upper_bd`). The others work |
| condvis2 0.1.2 | 1 WARNING (a vignette needs keras, not installed) | work |
| evalITR 1.1.0 | 1 ERROR, 1 NOTE (vignettes that load a missing data file) | work |
| MachineShop 3.9.4 | 4 WARNINGs, 5 NOTEs (mostly messages of the test machine) | work |
| SuperLearner 2.0-43 | 1 ERROR, 1 NOTE (3 tests need a newer mlbench, 4 fail in `method.AUC`; none uses bartMachine) | work |
| tidytreatment 0.3.2 | OK | work, except that its `epred_draws()`, `predicted_draws()` and `residual_draws()` were not run |
| vivid 0.3.0 | OK | work |

Suggested packages that were not installed were left out of the checks, alike for both versions.
