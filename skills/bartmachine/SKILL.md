---
name: bartmachine
description: Fit Bayesian additive regression trees (BART) in R with the bartMachine package, for regression or binary and multiclass classification with uncertainty, and (2.3.0) causal effects, survival, competing risks, recurrent events and hurdle models, meaning credible and prediction intervals, plus variable importance and selection, partial dependence, convergence checks, cross-validated tuning, and missing predictor values without imputation. Use when someone wants a flexible nonparametric model with honest intervals, when tree ensembles such as random forests or boosting are on the table but uncertainty matters, or when code calls bartMachine(), bartMachineCV(), bart_machine_causal(), bart_machine_survival() or other functions of this package.
license: MIT
---

# bartMachine

bartMachine fits BART: a sum of many small regression trees with a prior that keeps each tree weak, sampled by MCMC. Every
prediction comes with a posterior, so intervals, variable importance and tests come with it. From version 2.0.0 the engine is
C++ (no Java). This skill targets 2.1.0 and later.

## When BART is a good choice

- A nonlinear regression or a binary classification with interactions, where you need intervals, not only point predictions.
- Tabular data with numeric and factor predictors. Run time grows with rows × trees × iterations, so start with the defaults
  and time a fit before scaling up.
- Missing predictor values, especially when the missingness itself carries information.
- Since 2.3.0: effects of a binary treatment (`bart_machine_causal`, `bart_machine_bcf`), time-to-event data with censoring,
  competing risks or recurrent events, and responses with many exact zeros (recipes 11-13).

Prefer something else for count responses, or when a linear model is clearly adequate. More than two classes
work since 2.3.0 (`?bartMachine_multiclass`, recipe 2).

## Working rules

1. **Threads**: call `set_bart_machine_num_cores(n)` once per session. The default is one thread. With `seed` set, results are
   identical for any thread count, compiler and platform.
2. **Reproducibility**: always pass `seed = ...` to `bartMachine()` and `bartMachineCV()`.
3. **Classification**: `y` must be a factor. With two levels `predict(fit, X, type = "prob")` gives the probability of the
   **first** level (the package prints which), and `type = "class"` gives labels. With more levels it gives an n x K matrix of
   class probabilities; `multiclass_method` picks sequential binary models or a multinomial probit.
4. **Missing values**: don't impute. Use `use_missing_data = TRUE`, and also `missing_indicators = TRUE` when whether a value
   is missing may say something about the response. New data passed to `predict()` may contain `NA` too.
5. **Argument names (2.1.0)**: `num_samples` (not `num_iterations_after_burn_in`), `conf_level`, `num_draws_per_row`,
   `num_permutations`, `num_replicates`, `new_data`, `new_y`, `missing_indicators`. The old names still work but warn, until
   4.0.0. Never write them in new code. Arguments after `...` must be written in full.
6. **Intervals**: `calc_credible_intervals()` is for f(x), the mean, with columns `ci_lower`, `ci_upper`.
   `calc_prediction_intervals()` is for a new y, with columns `pi_lower`, `pi_upper`. Use the prediction interval when the
   question is where a new observation will fall.
7. **Convergence**: for anything you will report, fit with `num_chains = 4` and check
   `bart_machine_convergence_diagnostics(fit)$converged`. If it is `FALSE`, raise `num_burn_in` and `num_samples`.
8. **Tuning**: `bartMachineCV()` cross-validates the prior (`k`, `nu`/`q`) and the number of trees, and returns the refit best
   model. The defaults (`bartMachine()` with 50 trees) are good. Tune when accuracy matters most.
9. **Saving**: `saveRDS()` and `readRDS()` keep a model fully usable. `bart_machine_export()` and `bart_machine_import()` give a
   documented, versioned file that predicts without the training data. Use them to move a model from 1.x to 2.x.
10. **Messages**: pass `verbose = FALSE` to keep logs short. Error messages usually say which argument to change: read them
    before retrying.

## Recipes

[references/recipes.md](references/recipes.md) has one tested block per task. They are run by the package's development
checks, so they match the current version:

| Task | Recipe | Main functions |
|---|---|---|
| Fit, predict, intervals | 1 | `bartMachine`, `predict`, `calc_credible_intervals`, `calc_prediction_intervals` |
| Binary and multiclass classification | 2 | `bartMachine` with a factor `y`, `predict(type = "prob" / "class")`, `multiclass_method` |
| Tune | 3 | `bartMachineCV` |
| Out-of-sample error | 4 | `k_fold_cv` |
| Missing predictors | 5 | `use_missing_data`, `missing_indicators` |
| Importance, selection, tests | 6 | `investigate_var_importance`, `var_selection_by_permute`, `cov_importance_test` |
| Convergence | 7 | `num_chains`, `bart_machine_convergence_diagnostics` |
| Partial dependence | 8 | `pd_plot` |
| Save, load, export | 9, 10 | `saveRDS`, `bart_machine_export`, `bart_machine_import`; `bart_machine_save`, `bart_machine_load` (2.3.0) |
| Causal effects of a binary treatment | 11 | `bart_machine_causal`, `bart_machine_bcf`, `bcf_effects` |
| Survival, competing risks, recurrent events | 12 | `bart_machine_survival`, `bart_machine_hazard_ratio`, `bart_machine_competing_risks`, `bart_machine_recurrent` |
| Many zeros plus positive values | 13 | `bart_machine_hurdle` |

## Minimal example

```r
library(bartMachine)
set_bart_machine_num_cores(4)
fit <- bartMachine(X_train, y_train, seed = 1, verbose = FALSE)   # X: data frame; factors are fine
yhat <- predict(fit, X_test)
pi <- calc_prediction_intervals(fit, X_test, conf_level = 0.95)
```

## More

- Every help page as plain text: <https://kapelner.github.io/bartMachine/llms-full.txt> (index: `llms.txt` at the same place).
- Vignette: <https://kapelner.github.io/bartMachine/articles/bartMachine.html>.
- Agents that don't write R can use the MCP server in the package repository (`mcp/`).
- Cite: Kapelner and Bleich (2016), Journal of Statistical Software 70(4), doi:10.18637/jss.v070.i04.
