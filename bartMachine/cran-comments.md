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
* win-builder: R-devel (2026-12-14 r91093 ucrt)

## R CMD check results

0 errors | 0 warnings | 0 notes

## Reverse dependencies

bartMachine has 7 reverse dependencies on CRAN: bartMan, bartXViz, condvis2, evalITR, MachineShop, SuperLearner and
vivid. Each was checked with `R CMD check` against both bartMachine 1.4.2 (current CRAN) and this release.

No package is broken by this release: every check gives the same status with both versions.

| Package | bartMachine 1.4.2 | bartMachine 1.4.4 |
|---|---|---|
| bartMan 0.2.1 | OK | OK |
| bartXViz 1.0.11 | OK | OK |
| condvis2 0.1.2 | OK | OK |
| evalITR 1.1.0 | OK | OK |
| MachineShop 3.9.4 | OK | OK |
| SuperLearner 2.0-43 | OK | OK |
| vivid 0.3.0 | OK | OK |

Most of these packages' own checks do not run bartMachine (its examples are in `\dontrun`, or the tests are gated or
commented out), so every function in them that calls bartMachine was also run directly under both versions,
including bartMan's tree extraction, bartXViz's Shapley explanations, SuperLearner's `SL.bartMachine`,
MachineShop's `BARTMachineModel` and condvis2's `CVpredict.bartMachine`. All ran under both versions with
identical structure; predictions on new data agree to about 1e-13, and the only differences are the documented
in-sample ones. No maintainer action is needed.
