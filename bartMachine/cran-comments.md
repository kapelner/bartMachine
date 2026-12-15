## Submission

bartMachine 1.4.4. This is the first CRAN release since 1.4.2: version 1.4.3 was released on GitHub and R-universe
only, so NEWS.md lists its changes under 1.4.4.

Main changes (details in NEWS.md):

* Bug fixes: `calc_prediction_intervals()` gave intervals that were too narrow on models reloaded in a new R session
  (GitHub issue #63); `print_tree_illustrations = TRUE` failed when no display was reachable; failures inside the
  Java engine's parallel chains were lost and surfaced as an unrelated `jobjRef` error.
* Training data is now passed to Java as exact numbers instead of 15-digit text. This intentionally changes
  in-sample results (`y_hat_train`, residuals, training RMSE) for a given seed compared with 1.4.2, so that they
  match the fitted trees; predictions on new data change only negligibly.
* Faster fitting with much less memory use. For a fixed seed on one core all results other than the in-sample
  change above are bit-identical to before.

The companion package bartMachineJARs 1.2.4 (removing an unused LGPL-licensed JAR) was accepted on CRAN beforehand.
bartMachine itself only needs bartMachineJARs (>= 1.2.2): 1.2.2 ships byte-identical copies of the two JARs it uses
(commons-math 2.1 and fastutil 8.5.18), and the full test suite passes against it, so users need not upgrade.

## Test environments

* Local: Ubuntu 26.04, R-devel (2026-10-13 r90668): `R CMD check --as-cran`
* GitHub Actions (`R CMD check --as-cran`):
  * Ubuntu: R-devel, release, oldrel-1
  * macOS: R release
  * Windows: R-devel, release
  * Ubuntu, R release, with only hard dependencies installed (no Suggests)
  * Ubuntu, R release, with CRAN incoming feasibility checks enabled

## R CMD check results

0 errors | 0 warnings | 0 notes

## Reverse dependencies

bartMachine has 7 reverse dependencies on CRAN: bartMan, bartXViz, condvis2, evalITR, MachineShop, SuperLearner and
vivid. Each was checked with `R CMD check` against both bartMachine 1.4.2 (current CRAN) and this release.

RESULTS PENDING: fill in before submitting.
