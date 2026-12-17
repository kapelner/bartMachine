## Submission

bartMachine 1.4.5, two days after 1.4.4. We ask for an exception to the usual interval between submissions because
this is a bug-fix release: 1.4.4 can end the user's R session, breaks a reverse dependency, and gives wrong
posterior results. Each fix below is a bug in 1.4.4; details are in NEWS.md under "Bug fixes" and "Results for a
fixed seed change".

Bugs in 1.4.4 that this release fixes:

* **The Java engine could end the R session.** A very small `nu` made the engine call `System.exit(0)` or crash the
  JVM, which closed R without an error. It now gives an ordinary R error, and a test checks that the Java sources
  never call `System.exit`.
* **A reverse dependency failed.** vivid's default `vivi()` on a bartMachine regression model gave an error, because
  its `prob = TRUE` partially matched `predict()`'s `prob_rule_class`. `predict()` now matches its arguments after
  `...` only by their full names.
* **The sampler did not target the BART posterior.** The Metropolis-Hastings ratios of the grow, prune and change
  steps and the tree prior were wrong (grow and prune counted every leaf instead of the leaves that can be split;
  the factor P(PRUNE) / P(GROW) was missing; a leaf that cannot be split got the wrong prior factor). On a problem
  whose posterior can be enumerated, the total variation distance to the posterior fell from 0.18 to 0.004.
* **Random draws came from small tables drawn in R.** They reused each value hundreds of times, cut off the normal
  tails at about +/-3.9, were shared by every model in the session (so one model's prediction intervals could use
  another model's draws), and were empty in a reloaded model, which broke it (GitHub issue #63). Draws now come from
  each chain's own generator.
* **Wrong results from several functions:**
    - cross-validation for regression (`k_fold_cv()`, `bartMachineCV()`) evaluated a different model from the one
      it tuned (the fold models drew sigma^2 with the full data's degrees of freedom and ignored some settings), so
      `bartMachineCV()` could choose the wrong hyperparameters;
    - the sigma^2 draws were misaligned with the kept trees in `get_sigsqs()`, `summary()` and
      `calc_prediction_intervals()`;
    - a `sig_sq_est` passed to `bartMachine()` was ignored;
    - the permutation tests (`var_selection_by_permute()`, `cov_importance_test()`) built their null models with
      settings different from the tested model's;
    - `get_var_counts_over_chain(type = "trees")` returned counts of at most 2;
    - `interaction_constraints` gave an error with `mem_cache_for_speed = FALSE`.
* **Functions that failed:** `bartMachineCV()` with a one-point grid, `var_selection_by_permute_cv()` with
  missingness dummies, `linearity_test()` with factors, and predictions from models built with
  `impute_missingness_with_rf_impute = TRUE`; also a wrong QQ line in `check_bart_error_assumptions()`, a misspelled
  class name in `bartMachineArr()`, and lost column names on the interval matrices.
* **DESCRIPTION:**
    - `Depends` said R (>= 2.14.0), but ggplot2 and randomForest need R 4.1.0, so it now says R (>= 4.1.0);
    - the `bartMachineJARs` requirement is raised from (>= 1.2.2) to (>= 1.2.4), the version on CRAN since
      2026-12-15, whose bundled JARs are all under the Apache License 2.0 (1.2.4 removed the LGPL-licensed Trove JAR,
      which bartMachine no longer uses).

The sampler fixes intentionally change results for a fixed seed. Accuracy on held-out data is unchanged within MCMC
noise, in the package's calibration study of simulated and real data, which also checks that its 95% prediction
intervals keep their coverage.
Wherever a change is not a correctness fix, results are bit-identical to 1.4.4 for a fixed seed.

The release also has some additions, listed in NEWS.md: `num_chains`, `dispersed_starts`, `thin`,
`bart_machine_convergence_diagnostics()`, `num_cuts`, `alpha_cvs` and `loss_function` in `bartMachineCV()`, and
`bart_machine_export()`. Models saved with `serialize = TRUE` by releases 1.3.4 to 1.4.4 load again. No argument was
removed. Two imputation arguments are deprecated with a warning, ahead of bartMachine >= 2.0.

bartMachineJARs itself is not part of this submission: 1.2.4 is already on CRAN.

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
