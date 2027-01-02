---
name: bartmachine
description: Fit Bayesian additive regression trees (BART) with the bartMachine package, in R or in Python, Julia, JavaScript, MATLAB, Java, C#, Ruby, Rust, Go, PHP, Erlang, Swift or Stata, which run the same engine, with credible and prediction intervals for regression and binary, ordinal and multiclass classification, causal effects, survival, competing risks, recurrent events, counts, quantiles and amounts with many zeros, plus variable importance and selection, partial dependence, checks of a fitted model, cross-validated tuning, missing predictor values without imputation, and long fits in the background. Use when someone wants a flexible nonparametric model with honest intervals, when tree ensembles such as random forests or boosting are on the table but uncertainty matters, or when code calls bartMachine(), bartMachineCV(), bart_machine_causal(), bart_machine_survival() or other functions of this package, or imports bartmachine / BartMachine in another language.
license: MIT
---

# bartMachine

bartMachine fits BART: a sum of many small regression trees with a prior that keeps each tree weak, sampled by MCMC. Every
prediction comes with a posterior, so intervals, variable importance and tests come with it. From version 2.0.0 the engine is
C++ (no Java). This skill is for 2.4.0. What came
after 2.1.0 is marked with its version: in R, recipes 10-13, 18, 19 and 22 need 2.3.0 and recipes 14-17 need 2.4.0; the packages for the other languages start with 2.4.0.

## When BART is a good choice

- A nonlinear regression or a binary classification with interactions, where you need intervals, not only point predictions.
- Tabular data with numeric and factor predictors. Run time grows with rows × trees × iterations, so start with the defaults
  and time a fit before scaling up.
- Missing predictor values, especially when the missingness itself carries information.
- More than two classes (`?bartMachine_multiclass`, recipe 2), effects of a binary treatment (`bart_machine_causal`, `bart_machine_bcf`), time-to-event
  data with censoring, competing risks or recurrent events, and responses with many exact zeros (2.3.0, recipes 11-13).
- Quantiles of the response, and counts with or without exposures (2.4.0, recipes 14 and 15).
- Groups of rows (random intercepts), an effect known to be linear, censored times, ordered levels, noise that varies (2.3.0, recipe 18), and positive responses whose effects
  multiply (2.3.0, recipe 19).

Prefer something else when a linear model is clearly adequate.

New in 2.4.0: quantiles, counts, multinomial logistic classification (`multiclass_method = "logit"`), checks of a fitted model (recipe 16), builds in the background
(recipe 17), cross-validation by the log density of the responses (`loss_function = "log_density"`) and of whether the noise varies (`heteroskedastic_cvs`), the prior of
that variation (`variance_prior_sd`), `sparse_covariates_only` for causal effects with many covariates, and the sampling error of the predictions in `summary()`.

## Working rules

The names and calls are R's; where another language differs, the rule says so.

1. **Threads**: call `set_bart_machine_num_cores(n)` once per session. R's default is one thread; most of the other packages use every
   processor unless the call says otherwise (`num_threads`, `numThreads`; PHP: one). With `seed` set, results are
   identical for any thread count, compiler and platform.
2. **Reproducibility**: always pass `seed = ...` to `bartMachine()` and `bartMachineCV()`.
3. **Classification**: in R `y` must be a factor. With two levels `predict(fit, X, type = "prob")` gives the probability of the
   **first** level (the package prints which), so of "no" for no/yes: put the level you want first, `factor(y, levels = c("yes", "no"))`. In the other languages
   it is the class that you name or, by default, the **second** in sorted order ("yes"; in Stata the larger value). Check it: the mean prediction is close to
   the share of that class. `type = "class"` gives labels. With more levels it gives an n x K matrix of
   class probabilities; `multiclass_method` picks sequential binary models or a multinomial probit.
4. **Missing values**: don't impute. Use `use_missing_data = TRUE`, and also `missing_indicators = TRUE` when whether a value
   is missing may say something about the response. New data passed to `predict()` may contain `NA` too.
5. **Argument names (2.1.0)**: `num_samples` (not `num_iterations_after_burn_in`), `conf_level`, `num_draws_per_row`,
   `num_permutations`, `num_replicates`, `new_data`, `new_y`, `missing_indicators`. The old names still work but warn, until
   4.0.0. Never write them in new code. Arguments after `...` must be written in full.
6. **Intervals**: `calc_credible_intervals()` is for f(x), the mean, with columns `ci_lower`, `ci_upper`.
   `calc_prediction_intervals()` is for a new y, with columns `pi_lower`, `pi_upper`. Use the prediction interval when the
   question is where a new observation will fall. For a difference between rows, or the probability of one, use the posterior draws (recipe 21).
7. **Convergence**: for anything you will report, fit with `num_chains = 4` and look at the R-hat of f(x) in
   `bart_machine_convergence_diagnostics(fit)` or `summary(fit)`. Above 1.01 is usual for BART: with 4 chains of the default length the largest was typically 1.3 to 1.8
   in regressions on real data and 1.15 in binary classification. No value separates good fits from bad ones. Worry if your predictions, or the held-out error
   (`summary(fit, new_data = , new_y = )` (2.3.0) or `k_fold_cv()`), change with the `seed`: then take more chains or draws. Do not raise `num_burn_in` for R-hat
   alone, as it can predict better or worse: compare the held-out error. `sampling_error` in `summary()` (2.4.0) says how much the mean prediction would differ in another run, as a share of the variance of `y`: more
   draws or chains lower it. It is no sign of convergence.
8. **Tuning**: `bartMachineCV()` cross-validates the prior (`k`, `nu`/`q`) and the number of trees, and returns the refit best
   model. The defaults (`bartMachine()` with 50 trees) are good. Tune when accuracy matters most. When the prediction intervals matter more than the
   mean, `heteroskedastic_cvs = c(FALSE, TRUE)` (2.4.0) also decides by the out-of-fold log density whether to model a varying noise; its RMSE can be worse.
9. **Saving**: `saveRDS()` and `readRDS()` keep a model fully usable in R. `bart_machine_save()` and `bart_machine_load()` (2.3.0)
   write the engine's model file, which predicts without the training data and which every other language reads (a classification
   keeps its class labels). `bart_machine_export()` / `bart_machine_import()` move a model from 1.x to 2.x.
10. **Messages**: `options(bartMachine.verbose = FALSE)` (2.3.0) silences building and predicting for the session; or pass
    `verbose = FALSE`. Error messages say which argument to change and how: read them before retrying.
11. **Results as data** (2.3.0): `summary(fit, verbose = FALSE)` returns the printed numbers as a list; `generics::glance(fit)` gives
    one row (size, fit, R-hat) and `generics::tidy(fit)` a row per predictor (share of the splits).
12. **Noise that varies** (2.3.0): fit `heteroskedastic = TRUE` whenever prediction intervals matter: its intervals follow the noise, and it costs little where the noise is
    constant. With constant noise assumed, intervals can be right on average and too wide for small, too narrow for large predictions. `check_assumption_homoskedasticity(fit)` tests a plain
    model three ways (Breusch-Pagan: variance linear in the predictors; White: variance that follows the mean; a BART permutation test: any dependence, also on a predictor not in
    the mean); `check_assumption_error_normality(fit)` checks normal noise. Of a heteroskedastic model, `bart_machine_get_sd_posterior()` gives the noise per row, and `summary()` its
    range and median over the training rows (`noise_sd_min`, `noise_sd_median`, `noise_sd_max` of its list; before 2.4.0 it printed an "avg sigsq" that is a constant). `investigate_var_importance()`, `var_selection_by_permute()`, `cov_importance_test()` and
    `pd_plot()` refuse it: use a plain model of the same data for them. For a positive, right-skewed `y` also try `response_transform = "log"`, which models `log(y)` and predicts on the scale of `y`: it wins
    when effects are multiplicative and loses when they are additive, which the tests cannot tell, so compare by `k_fold_cv(...)$rmse` (on the scale of `y` for both).
    With both options at once pass `summarize_posterior_via = "median"` (2.4.0) to `predict()`, `bart_predict_for_test_data()` and `k_fold_cv()`: the posterior mean of that model does not
    exist, and a few extreme draws can make the average of the draws absurdly large. A warning of `predict()` about extreme draws means the same.
    If the noise is alike everywhere but not normal (skewed, several modes, heavy tails), `nonparametric_errors = TRUE` estimates its distribution, for prediction intervals of
    that shape; `get_error_density(fit)` shows it.
13. **Independent rows** (2.3.0): BART assumes independent noise. If rows have an order (time), groups (repeated measures, students of
    a school, batches, sites) or coordinates, test it: `check_assumption_independence(fit, order = ..., groups = ..., coordinates = ...)` (a vector
    per training row, or column names). If the group tests reject, refit with `random_intercepts = "<group column>"`; for an order or
    coordinates, add the time or the coordinates as predictors.
14. **Quantiles** (2.4.0): `bartMachine(X, y, quantile = 0.9)` models that quantile of `y` instead of its mean (0.5: the median, robust to outliers), with `k = 5`
    by default. Its error is the check loss (`bart_predict_for_test_data()`, `k_fold_cv(quantile = )`). It has no prediction intervals: for an
    interval that contains a new `y` with probability 0.9, fit `quantile = 0.05` and `quantile = 0.95`, and check the
    coverage on held-out rows: with few rows (some hundreds) it can be well below.
15. **Check the model before you report its numbers** (2.4.0), by rows it did not see (out-of-fold by default, or `new_data`): `check_calibration(fit)` before probabilities or
    prediction intervals (its test `coverage` and the table below the tests say whether the 90% intervals hold for small and for large predictions too; the other tests are averages over the rows), `check_systematic_error_regions(fit)` for where it predicts too low or too high, `check_extrapolation(fit, new_data)` before predicting rows that may be
    unlike the training data, `check_posterior_predictive(fit)` for whether the kind of model suits the response (the zeros and the spread of counts), `log_predictive_density()` to
    choose between models of the same response, `check_survival_predictions()` for survival models and `check_causal_assumptions()` before an effect is reported. Each refits the
    model 5 times, but the extrapolation and posterior predictive checks. Report what a check finds, also when it is against the model: with many rows a small p-value can be a deviation too small
    to matter, and with few rows a large one is no proof, so look at the sizes (coverage, `mean_error`) too.
16. **Long fits** (2.4.0): if a fit may take longer than your tool call or the user can wait, build it in the background (`wait = FALSE`, recipe 17): look at
    `bart_machine_progress()`, tell the user how far it is, and use `bart_machine_stop()` if the draws so far are enough. The build lives in the R session and ends with it, so start it
    in a session that stays open, not in one `Rscript -e` call. Do not stop as soon as R-hat looks good: that makes it too optimistic.

17. **Does this column matter?** Use `cov_importance_test(fit, covariates = "x")`, which takes a factor as a whole, and for how much, the `k_fold_cv()` error with and without the
    column. `investigate_var_importance()` only describes how often the trees split on each predictor (a factor has a share per level: add them up). `var_selection_by_permute()`
    selects among many predictors, by any of its rules. **Not selected does not mean unimportant**: a few strong predictors take most of the splits and push others below the cutoffs,
    and each level of a factor is judged alone.

## Recipes

[references/recipes.md](references/recipes.md) has one tested block per task. They are run by the package's development
checks, so they match the current version:

| Task | Recipe | Main functions |
|---|---|---|
| Fit, predict, intervals | 1 | `bartMachine`, `predict`, `calc_credible_intervals`, `calc_prediction_intervals` |
| Binary and multiclass classification | 2 | `bartMachine` with a factor `y`, `predict(type = "prob" / "class")`, `multiclass_method` |
| Tune, also for the prediction intervals | 3 | `bartMachineCV`, `loss_function = "log_density"`, `heteroskedastic_cvs`, `sample_k_cvs` (2.4.0) |
| Out-of-sample error | 4 | `k_fold_cv` |
| Missing predictors | 5 | `use_missing_data`, `missing_indicators` |
| Importance, selection, tests | 6 | `investigate_var_importance`, `var_selection_by_permute`, `var_selection_by_permute_cv`, `cov_importance_test` |
| Convergence | 7 | `num_chains`, `bart_machine_convergence_diagnostics` |
| Partial dependence | 8 | `pd_plot` |
| Save, load, export | 9, 10 | `saveRDS`, `bart_machine_export`, `bart_machine_import`; `bart_machine_save`, `bart_machine_load` (2.3.0) |
| Causal effects of a binary treatment | 11 | `bart_machine_causal`, `bart_machine_bcf`, `bcf_effects` |
| Survival, competing risks, recurrent events | 12 | `bart_machine_survival`, `bart_machine_hazard_ratio`, `bart_machine_competing_risks`, `bart_machine_recurrent` |
| Many zeros plus positive values | 13 | `bart_machine_hurdle` |
| A quantile instead of the mean | 14 | `bartMachine(quantile = )`, `bart_predict_for_test_data`, `k_fold_cv` |
| Counts, with exposures | 15 | `bart_machine_count` (2.4.0) |
| Check a model before its numbers are reported | 16 | `check_calibration`, `check_systematic_error_regions`, `check_extrapolation`, `check_posterior_predictive`, `log_predictive_density`, `check_survival_predictions`, `check_causal_assumptions` (2.4.0) |
| A long fit in the background, with its progress, stopped early | 17 | `bartMachine(wait = FALSE)`, `bart_machine_progress`, `bart_machine_stop`, `bart_machine_wait` (2.4.0) |
| Groups, linear terms, censored and ordinal responses, noise that varies | 18 | `random_intercepts`, `linear_covariates`, `censored`, an ordered factor `y`, `heteroskedastic`, `bart_machine_aft_survival` (2.3.0) |
| A positive response with multiplicative effects | 19 | `response_transform = "log"` (2.3.0) |
| Interactions, constraints on them, is a linear model enough | 20 | `interaction_investigator`, `interaction_constraints`, `cov_prior_vec`, `linearity_test` |
| Posterior draws, averaged models, the training rows behind a prediction | 21 | `bart_machine_get_posterior`, `bartMachineArr`, `get_projection_weights` |
| Predict many rows on a GPU | 22 | `set_bart_machine_gpu`, `bart_machine_gpu_status`, `bart_machine_gpu_devices` (2.3.0) |

Without a recipe, but with a help page: the error by the number of trees (`rmse_by_num_trees`), the plots `plot_y_vs_yhat`, `plot_convergence_diagnostics` and
`bart_machine_watch`, the draws of the noise variance (`get_sigsqs`), and the trees themselves (`extract_raw_node_data`).

## Other languages

Python, Julia, JavaScript, MATLAB, Java, C#, Ruby, Rust, Go, PHP, Erlang, Swift and Stata have packages that run the same engine: for
the same data, options and seed they give R's numbers bit for bit, and they read and write the same model file.
[bindings/LANGUAGES.md](https://github.com/kapelner/bartMachine/blob/master/bindings/LANGUAGES.md) lists how to install each, the
few things only R has, and where each function lives. R's functions have R's names in every language, in its case style: `calc_credible_intervals` is
`calcCredibleIntervals` in JavaScript, MATLAB, Java, PHP and Swift, `CalcCredibleIntervals` in C# and Go; `bartMachine` is `bart_machine` where words are joined by `_`.
`wait = FALSE` is the option `wait` in Python, Julia, JavaScript (Node only), MATLAB, Ruby, PHP and Erlang, `nowait` in Stata, and a function of its own in Java, C#, Swift, Go and Rust (`bartMachineNoWait`).
`summary` is the text that R prints, `summary_values` the numbers. The arguments have R's names too.

Tested recipes for the same tasks, run by the repository's checks on GitHub. All 13 files have the same recipes under the same numbers, which are not R's: go by the titles:

| Language | Recipes |
|---|---|
| Python (`bartmachine`) | [references/recipes_python.md](references/recipes_python.md) |
| Julia (`BartMachine`) | [references/recipes_julia.md](references/recipes_julia.md) |
| JavaScript (`bartmachine`, Node and browsers) | [references/recipes_javascript.md](references/recipes_javascript.md) |
| MATLAB and Octave (`bartmachine`) | [references/recipes_matlab.md](references/recipes_matlab.md) |
| Java (`io.github.kapelner.bartmachine`) | [references/recipes_java.md](references/recipes_java.md) |
| C# (`BartMachine`) | [references/recipes_csharp.md](references/recipes_csharp.md) |
| Ruby (`bartmachine`) | [references/recipes_ruby.md](references/recipes_ruby.md) |
| Rust (`bartmachine`) | [references/recipes_rust.md](references/recipes_rust.md) |
| Go (`bartmachine`) | [references/recipes_go.md](references/recipes_go.md) |
| PHP (`BartMachine`) | [references/recipes_php.md](references/recipes_php.md) |
| Swift (`BartMachine`) | [references/recipes_swift.md](references/recipes_swift.md) |
| Erlang (`bartmachine`) | [references/recipes_erlang.md](references/recipes_erlang.md) |
| Stata (`bartmachine`; run only where Stata is installed) | [references/recipes_stata.md](references/recipes_stata.md) |

For a task without a recipe in your language, translate the R recipe with the name map of LANGUAGES.md, and read the package's own guide.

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
- Agents that don't write code can use the MCP server that comes with the package (2.3.0): `Rscript -e "bartMachine::mcp_serve()"`
  (`?mcp_serve`, `mcp/README.md` in the repository): fits, predictions with intervals,
  causal, survival, hurdle and count models, checks, tests and diagnostics as tools, their plots as images with `plot: true`.
- Cite: Kapelner and Bleich (2016), Journal of Statistical Software 70(4), doi:10.18637/jss.v070.i04.
