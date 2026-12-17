## Submission

bartMachine 1.4.5. This is the last release with the Java engine: bartMachine 2.0.0 will replace it with a C++
engine and no longer need Java or rJava. This release gives users notice of what 2.0.0 changes and a way to keep
their saved models.

Main changes (details in NEWS.md):

* Correctness fixes to the sampler that intentionally change results for a fixed seed:
    - the Metropolis-Hastings ratios of the grow, prune and change steps and the tree prior were corrected, so the
      sampler now targets the BART posterior (on a problem whose posterior can be enumerated, the total variation
      distance fell from 0.18 to 0.004);
    - normal and chi-squared draws now come directly from each chain's generator instead of tables pre-drawn in R,
      which reused values and were shared between models;
    - the sigma^2 draws now line up with the kept trees, so prediction intervals are slightly narrower (4-6% in one
      example);
    - cross-validation and the permutation tests now build their internal models with the model's own settings.

  Accuracy on held-out data is unchanged within MCMC noise. Where a change is not a correctness fix (for example
  the many speedups and the more accurate chi-squared quantile), results are bit-identical to 1.4.4 for a fixed seed.
* New features: `num_chains` (independent of the number of cores; seeded fits no longer depend on the core count),
  `dispersed_starts`, `thin`, `bart_machine_convergence_diagnostics()` (split R-hat, effective sample sizes, Geweke
  z-scores), `num_cuts` (split values on a grid), `alpha_cvs` and `loss_function` in `bartMachineCV()`, and
  `bart_machine_export()`, which writes a model to a portable file for 2.0.0 to import. Models saved with
  `serialize = TRUE` by releases 1.3.4 to 1.4.4 load again.
* Deprecations, each with a warning: `replace_missing_data_with_x_j_bar` and `impute_missingness_with_rf_impute`
  (removed in 2.0.0); `num_rand_samps_in_library` (already ignored). `use_xoshiro = TRUE` and
  `options(bartMachine.use_gpu = FALSE)` warn once that 2.0.0 ignores them. No argument was removed.
* The Java engine no longer ends the R session on invalid input (a very small `nu` used to crash the JVM or call
  `System.exit()`); it now gives an R error.
* R 4.1.0 or later is now required (ggplot2 and randomForest already require it).
* The vignette is updated to 1.4.5, with every example rerun.

bartMachineJARs is unchanged (1.2.4, already on CRAN); bartMachine requires bartMachineJARs (>= 1.2.4).

## Test environments

<!-- TODO: fill in once the checks of the final tree have run -->

* Local: Ubuntu 26.04, R-devel: `R CMD check --as-cran`
* GitHub Actions (`R CMD check --as-cran`):
  * Ubuntu: R-devel, release, oldrel-1
  * macOS: R release
  * Windows: R-devel, release
  * Ubuntu, R release, with only hard dependencies installed (no Suggests)
  * Ubuntu, R release, with CRAN incoming feasibility checks enabled
* win-builder: R-devel

## R CMD check results

<!-- TODO: fill in -->

## Reverse dependencies

<!-- TODO: rerun against 1.4.5 and fill in the table -->

bartMachine has 7 reverse dependencies on CRAN: bartMan, bartXViz, condvis2, evalITR, MachineShop, SuperLearner and
vivid. Each was checked with `R CMD check` against both bartMachine 1.4.4 (current CRAN) and this release.

| Package | bartMachine 1.4.4 | bartMachine 1.4.5 |
|---|---|---|
| bartMan | | |
| bartXViz | | |
| condvis2 | | |
| evalITR | | |
| MachineShop | | |
| SuperLearner | | |
| vivid | | |

As for 1.4.4, most of these packages' own checks do not run bartMachine (examples in `\dontrun`, or tests gated or
commented out), so every function in them that calls bartMachine should also be run directly under both versions.
The revdep-check workflow does these direct runs (its "direct" job, `scripts/revdep/direct_checks.R`) and compares
them in its summary.
No argument they use was removed in 1.4.5; the deprecated imputation arguments still work, with a warning.
