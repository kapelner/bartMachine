# Ordinal models: tuning, variable importance and selection, partial dependence and the covariate test

## NEWS: Additions to the sampler and second forests
* Ordinal models (an ordered factor with three or more levels, with either link) work with more functions. `k_fold_cv()` gives their out-of-fold
  class probabilities and errors, and `bartMachineCV()` tunes the number of trees, `k`, `alpha` and `num_cuts` on a grid, by the new
  `loss_function = "RPS"`, the ranked probability score, which is their default; `"Brier"`, `"Log"` and `"misclassification"` can be chosen.
  `investigate_var_importance()` and `var_selection_by_permute()` work as for binary classification, `cov_importance_test()` compares
  in-sample ranked probability scores, and `pd_plot()` shows the partial dependence of every level's probability and returns that of the latent mean.
  Models that also have `linear_covariates` or `random_intercepts` still stop with a message.

## FINISHED: Ordinal responses
- [x] **The ordinal models' gaps in R** (`R/bart_package_ordinal.R`; `src/` unchanged): `k_fold_cv()`, `bartMachineCV()`,
      `investigate_var_importance()`, `var_selection_by_permute()`, `cov_importance_test()` (with `stop_alpha`) and `pd_plot()` (with `prop_data`).
      The loss of tuning and the statistic of the test are the ranked probability score, the sum over the cutpoints of the Brier scores of
      P(y <= k): proper, aware of the order, and for two levels the package's binary Brier score.
      Refits are the engine's, one after another with parallel chains; permutations are the engine's too, and nothing depends on the number of cores
      when `num_chains` is set (except `var_selection_by_permute()`, which has one chain per core, as for binary classification).
      Tests: `tests/testthat/test-ordinal-functions.R` (scores against direct computation, out-of-fold predictions free of the held-out
      responses, a useful predictor told from a useless one, the same seed the same result, both links, missing values, errors).
      Level and power of the covariate test (200 data sets each, n = 100, 10 trees, 19 permutations): a useless predictor is rejected at 5% in 7%
      (probit) and 4% (cloglog) of them (at 20%: 22.5% and 20%), one with slope 2 on a latent scale with unit noise in 84% and 91%.

## ROADMAP
- In "Gaps of 2.3.0 not yet listed here": remove "and the ordinal models' gaps in R itself (no tuning, importance, partial dependence or covariate
  tests for them)" (done).
- New item: **Ordinal models, what is left**: `var_selection_by_permute_cv()` and `interaction_investigator()`; searches other than the grid in
  `bartMachineCV()`; and ordinal models with a linear part or random intercepts in the functions above. If the other languages are to offer these
  functions, move the loops of `bart_package_ordinal.R` into the engine first (as `multiclass_cross_validate()` and `multiclass_permuted_losses()`
  are), which would also build many one-chain models at a time.
