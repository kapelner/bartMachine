# Changes of bartmachine for Stata

## 2.4.0-beta (unreleased)

The first release, with the engine of bartMachine 2.4 and its model file. Versions follow the engine's major.minor: every 2.4.x holds the
engine of 2.4, gives the same results for a given seed and reads and writes R 2.4's model file; the patch number is this package's own.

- `summarize_posterior_via(mean|median|mode)`, as in R: whether the prediction of a regression is the mean (the default), the median or the mode of the
  posterior draws of a row, for `predict`, `bart_predict_for_test_data` and `k_fold_cv`, whose errors are then those of these predictions. Use the median for a
  model of log(y) with heteroskedastic noise, of which a few extreme draws can make the mean far too large, which a
  note says, always, as in R. So it does for the held-out errors of `bartmachine_summary` and for `plot_y_vs_yhat`.
- `bart_machine_bcf` imputes missing values of the covariates, also in `predict`, from the other covariates, as in R; `noimpute` makes them an error.
- A covariate of numbers with the name of a column that the model adds (`time`, `treatment`, `propensity`, ...) is called `x_<name>` in the trees, with a warning, as in R. In
  `interaction_constraints()` such a name is the covariate; the added column is given by its number.
- Models built in the background, R's `wait = FALSE`: with the option `nowait` every command that builds a model returns at once, also of three or more classes, `bart_machine_cv` and the models of causal
  effects, survival, competing risks, recurrent events, hurdle models and counts. `bart_machine_progress` shows how far the model is and how well its chains agree so far (`r(convergence)`,
  `r(sampling_error)`; not with `noconvergence`), `bart_machine_stop` ends it early with the draws that there are, and `bart_machine_wait` waits for it, makes it the current model and posts in `e()` what its
  command posts. `generate()` and `genfolds()` do not go with `nowait`.
- `bart_machine_watch`, R's `bart_machine_watch()`: draws sigma^2 (or the number of leaves) of every chain while a model is built in the background, and renews the graph every
  `time_delay_in_seconds()` until the build has ended; with `once` it draws once. Its help is in `help bart_machine`.
- The summary has R's line on the sampling error of the mean prediction, a share of the variance of the response, for a model of two chains or more, and `bartmachine_summary` stores the number in `r(sampling_error)`.
- The convergence diagnostics of a model with random intercepts also check the variance between the groups, as R's: `tau_sq` in the text, quantity 5 in the results.
- The checks of models of R 2.4.0, with R's numbers, text and plots: `check_calibration`, `log_predictive_density`, `check_posterior_predictive`, `check_survival_predictions`,
  `check_causal_assumptions`, `check_systematic_error_regions` and `check_extrapolation`, all in `help check_calibration`. Without an outcome they check the estimation sample out of fold, with one
  (`check_calibration y if !train`) new data. The tables are matrices in `r()`, and `generate(stub)` keeps what there is per observation. `check_posterior_predictive` has the statistics that R
  names; functions of the user's have no natural form in Stata.
- The check of the calibration also shows whether the 90% prediction intervals (`coverage_level()`) hold for small and for large predictions: `r(coverage_by_prediction)`, their coverage in
  4 groups (`num_groups()`) by the size of the held-out prediction, below the tests in the text and in the plot, and a test, `coverage`, of whether it differs between them.
- Commands that belong together share a help file (survival models; saving, loading and dropping; selection by permutation; the nodes of the trees; numbers of splits; importance and
  interactions; convergence), as Stata installs at most 100 files of a package. `help bartmachine` links every command to its place.
- `sparse_covariates_only` for `bart_machine_causal`, as in R: the sparse prior for the covariates, but not for the treatment and the propensity score, whose small effects it would shrink. For observational studies
  with a numeric response and many covariates of which few matter; off by default.
- Quantile BART, as in R: the option `quantile()`, a probability strictly between 0 and 1, makes a regression of that quantile of the response instead of its mean, alone or with linear
  covariates and random intercepts. `k()` is then 5 unless it is given. The errors, also of `bart_predict_for_test_data` and `k_fold_cv`, are the check loss, the pseudo-R^1 and the share of
  the responses at most their predictions (`r(check_loss)`, `r(PseudoR1)`, `r(share_below)`); there are credible but no prediction intervals.
- The options `nonparametric_errors` and `error_prior()` of `bart_machine`, as in R: the errors of a regression are a Dirichlet-process mixture of normals instead of normal. The prediction
  intervals are those of the mixture; `get_error_density using` writes its density (`draws`: by posterior draw), `bartmachine_summary` returns `r(num_clusters_mean)`, and the
  file has a kind of its own (38).
- `bart_machine_count` (R's `bart_machine_count()`): Poisson and negative binomial regression of counts with log-linear BART (Murray 2021), with exposures; its predictions have the
  expected count with its interval, the exact prediction interval of a new count and the probability of a zero. The multiclass method `logit`: multinomial logistic
  regression. Model files of both, as R's.
- The help of `get_linear_part` and `get_cutpoints` is in `help bartmachine_draws`: a package of Stata installs at most 100 files.
- `bartmachine_summary`: `r(rhat)` is, as in R, the largest split R-hat of f(x) at 50 training rows (`f(x)`, the whole one with a linear part or random intercepts); NaN
  (missing) for a model from a file. `bartmachine_summary depvar if ...` (`r(held_out_rmse)`, `r(held_out_coverage)`, ...): also the errors at test data (RMSE and
  coverage of the 95% prediction intervals, or the share misclassified and the Brier score), R's `summary(new_data = , new_y = )`.
- The noise in cross-validation, as in R: `loss_function(rmse)` and `loss_function(log_density)` of `k_fold_cv` and `bart_machine_cv` for regressions, `heteroskedastic` and `num_variance_trees()`
  of both, `heteroskedastic_cvs()` of `bart_machine_cv`, whose model is like one of `bart_machine, heteroskedastic` when a heteroskedastic one is chosen, and `pointwise_log_density()` of
  `k_fold_cv`, which now also follows a heteroskedastic model.
- The option `variance_prior_sd()` of `bart_machine`, `bart_machine_cv` and `k_fold_cv`, as R's `variance_prior_sd`: how much the standard deviation s(x) of heteroskedastic noise may vary a priori, the prior standard deviation of
  log s²(x) (1.5). With a probability of about 95% s(x) is a priori within a factor of its exponential of the prior estimate of sigma. The default changes nothing.
- the option `print_tree_illustrations` of `bart_machine` and `bart_machine_cv`: R's option of
  this name, off by default, which draws the trees of the new model to PNG files in the working directory, a file per posterior sample (`BART_sample_00001.png`,
  ...), with R's nodes, rules and values.
- **A native package.** The engine is in a plugin of Stata (one per platform, which `net install` chooses), so the package no longer needs Python, the
  Python package `bartmachine` or `python set exec`, and works from Stata 14.1 on. The commands, options and results are the same. New: models
  outlive `clear all` and `discard`; the Break key ends every call; `bart_machine_load` finds the values of a response with value labels of three or
  more classes, which `bart_machine_save` now writes beside the model. `bart_machine_build_info` returns `r(engine_version)`, and no longer `r(python)`.
- Prediction on a GPU by NVIDIA, AMD, Intel or Apple (R's functions of these names): `set_bart_machine_gpu` chooses it, `bart_machine_gpu_status` says what is used
  and why, `bart_machine_gpu_devices` lists the GPUs. Off by default; it needs a library that is built separately (`gpu/README.md` in the repository).
- `bart_machine` takes `linear_covariates()`, `random_intercepts()`, `censored()` or `y_upper()`, `heteroskedastic` with `num_variance_trees()`, and `ordinal` with `ordinal_link()`:
  R's `bartMachine()` with a linear part, random intercepts, a censored response, unequal variances or an ordered factor. `predict` gives their predictions, with `sd`,
  `sddraws` and `outcome()`; `get_linear_part` and `get_cutpoints` write their draws.
- `response_transform(log)` of `bart_machine`, `bart_machine_cv` and `k_fold_cv` (R's `response_transform = "log"`): a regression of the logarithm of a response above 0 whose
  predictions, intervals and out-of-fold errors of `k_fold_cv` are on the scale of the response. `e(method)` is then `log_response`.
- Ordinal models: `bart_machine_cv` takes `ordinal`, `ordinal_link()`, `linear_covariates()` and `random_intercepts()`, and `k_fold_cv`, `cov_importance_test`,
  `investigate_var_importance`, `interaction_investigator`, `var_selection_by_permute`, `var_selection_by_permute_cv` and `pd_plot` (with `r(latent)`) work after them. The loss is
  the ranked probability score, `loss_function(rps)`, unless another is given.
- `bart_machine_bcf`: Bayesian causal forests (R's `bart_machine_bcf()`); `bartmachine_draws, effects`.
- `bart_machine_recurrent`: recurrent events (R's `bart_machine_recurrent()`), with `bartmachine_records`.
- `bartmachine_curves`: survival curves, cumulative incidences, medians and restricted means, after survival and competing risks;
  `bart_machine_aft_survival` (R's function of this name) after a censored model. `predict` after competing risks: `incidence(#)` with `cause(#)`; `credible` with `survival(#)` or `incidence(#)`.
- `check_assumption error_normality`, `homoskedasticity` and `independence`: R's `check_assumption_*()`, `r(tests)`; the first two draw R's plots of the
  residuals that were tested (`noplot`, `hetero_plot()`). `bartmachine_summary`: the numbers of R's
  `summary()` and `glance()` as `r()` results, and `r(tidy)`, R's `tidy()`, also after `bart_machine_causal`, which has `generate(stub)`, R's `augment()`.
  `bart_machine_build_info` also returns how the engine was compiled. `verbose` of the models with more than trees and of `bart_machine_bcf` prints R's lines.
- `predict` after three or more classes: `credible` and `draws` of the probability of `outcome(#)`; after causal models and forests `draws`; after hurdle models `draws`,
  `predictivedraws` and `seed(#)`; after a regression `prediction num_draws_per_row(#)`. `bart_predict_for_test_data depvar p1 p2 p3, classification` for three or more classes.
  `bartmachine_draws, effects` also after `bart_machine_causal`; `bartmachine_summary` also after `bart_machine_bcf`; `plot_y_vs_yhat` for the regressions with more than trees.
- `pd_plot`, `investigate_var_importance` and `cov_importance_test`, with their graphs, after three or more classes (R's `pd_plot()`, `investigate_var_importance()` and
  `cov_importance_test()` of such models).
- `get_projection_weights`, `extract_raw_node_data` and `node_prediction_training_data, same` write their results to a CSV file with `using`, for more than the 800 rows or columns of a matrix.
- `bart_machine_hazard_ratio, over(varname)`: the hazard ratio of two sets of observations, after survival and competing risks (R's `bart_machine_hazard_ratio()`).
- `predict ..., new_propensity(varname)` after `bart_machine_causal` with given scores.
- `bart_machine_cv` (R's `bartMachineCV()`): the model whose hyperparameters cross-validate best, over a grid or with `search(random|halving|bayesopt)`,
  with `e(cv_stats)` and `e(cv_trials)`; for three or more classes too. `var_selection_by_permute_cv` (R's `var_selection_by_permute_cv()`).
- `k_fold_cv` is R's `k_fold_cv()` at every point: also `r(errors)`, `r(confusion)`, `prob_rule_class()` and `genfolds()`. **Changed:** the default loss of a
  classification is `brier`, as R's (was `misclassification`), so `r(best_loss)` and possibly `r(best)` differ, and
  `loss_function(misclassification)` is rounded to 3 decimals, as R's; the predictions do not change.
- `verbose` (off by default): R's messages before a fit, and its warnings about new levels in `predict` and about too few permutations.
- `node_prediction_training_data` (R's `node_prediction_training_data_indices()`) and `dummify_data` (R's `dummify_data()`).
- `get_var_props_over_chain, type(trees) splitprobs` of the fitted model; `get_var_counts_over_chain, type(trees)`; `bartmachine_draws, concentrations`;
  `get_projection_weights, regression_kludge`; `bart_machine_convergence` after a model of three or more classes.
- `bart_machine_convergence` after a model with a linear part, random intercepts, a censored or ordinal response, unequal variances or `response_transform(log)`, as in R: f(x) is that
  of the whole model.
- New commands: `bart_machine_convergence` (R's `bart_machine_convergence_diagnostics()` and its print(), line for line; `r(diagnostics)`),
  `linearity_test` (R's `linearity_test()` of the fitted regression), `extract_raw_node_data, g(#)` (R's `extract_raw_node_data()`,
  `r(nodes)`) and `get_projection_weights` (R's `get_projection_weights()`, `r(weights)`); `cov_importance_test, stop_alpha(#)` (R's early
  stop); the option `keep_leaf_y_avg` of `bart_machine`.
- `linearity_test` draws its null by sign flips of the leverage-scaled OLS residuals, re-projected on the design, as R's
  `linearity_test()` now does (`bart_linearity_test()`), not by permuting the residuals, so it keeps its level under heteroskedastic noise.
- The commands have the names of R's functions and the options those of R's arguments: `bart_machine`, `k_fold_cv`, `num_trees()`, `k_folds()`, `prob_rule_class()`,
  `type(splits|trees)`. The confidence level is Stata's `level(#)`, in percent.
- The output of `bart_machine` (a fit, or its replay `bart_machine [, prob_rule_class(#)]`, and `bart_machine_load`) ends with R's `summary()` of the
  model, line for line, from the engine (the classes named by their value labels). The vignette shows it for R's summaries.
- The output for three or more classes and that of `bart_machine_causal`, `bart_machine_survival`, `bart_machine_competing_risks`,
  `bart_machine_hurdle` and `bart_machine_load` of their models end with R's `print()` of the model too.
- `bart_machine_arr #`: R's `bartMachineArr(fit, R = #)`, the fit and the engine's replicates, bit for bit, kept as name, name_2, ...
  (`r(arr)`); `predict newvar, average(`r(arr)')` is R's `predict_bartMachineArr`. The vignette now has R's "Averaging Several Models".
- `predict newvar, average(names)`: the average of the posterior means of several models in memory, by the engine (R's `predict()` of a
  `bartMachineArr`).
- `bart_predict_for_test_data depvar [, generate(newvar)]`: the predictions of the model for these observations and their errors, as R's function of this name;
  `bart_predict_for_test_data depvar prediction [, classification positive(#) prob_rule_class(#)]`: the errors as R computes them, by the engine, in r()
  with R's names (`r(L1_err)`, `r(L2_err)`, `r(rmse)`, `r(PseudoRsq)`; `r(misclassification_error)`, `r(brier_score)`, `r(log_loss)`,
  `r(counts)`). The losses of `k_fold_cv` are the engine's too, and the vignette uses the command in place of `summarize`.
- `e(sigsq_mean)`: the average of the draws of sigma^2 by the engine's reduction, with the bits of R's summary (the vignette shows it in place
  of `summarize` of the draws); the mean shares of `investigate_var_importance` are the engine's too.
- `interaction_constraints()` of the models built on the fits may name the columns that a model adds (`treatment`, `propensity_score`, `time`);
  `e(num_treated)`; `predict ..., rmst rmst_horizon(#)` (and with `credible`) for the restricted mean survival time up to a horizon.

- Three or more classes: `bart_machine` with `classification` and a response of three or more values fits a multiclass model (as R's
  `bartMachine()`), with `multiclass_method()`, `class_order()` and `reference_class()`; the value labels of the response, where it has them, are the classes.
  `predict` makes a variable per class (`pr`) or the most probable class (`class`). e(num_classes), e(classes), e(method).
- `bart_machine_causal`, `bart_machine_survival`, `bart_machine_competing_risks` and `bart_machine_hurdle`, the models built on the fits of
  bartMachine 2.3.0, with `predict`, `bart_machine_save`, `bart_machine_load` and `bartmachine_drop`.
- `predict` takes as many new variables as a multiclass model has classes; the labels of new variables come back in one macro.
- `sparse` is on by default (engine 2.3.0; `nosparse` turns it off); `sample_k` and `nosample_k` set sample_k to 1 and 0 (by default the engine
  draws it for classification only).
- `sparse` is off by default in `bart_machine_causal`, whose small average effects it shrinks (engine 2.3.0); `sparse` turns it on there.

A beta from GitHub only: **run in StataNow 19.5 MP on Linux and Windows**, where its test suite passes; not yet tried in Stata 14 to 18 or on
macOS (see `TESTED.md`). Reports of what fails and what works are welcome at https://github.com/kapelner/bartMachine/issues.

- `bart_machine`: regression and classification with every option of the engine, factors from `i.` terms and string variables, missing values
  with `use_missing_data`.
- `predict`: posterior means and probabilities, classes, credible and prediction intervals, posterior draws.
- `investigate_var_importance`, `interaction_investigator`, `pd_plot`, `var_selection_by_permute`, `cov_importance_test`, `k_fold_cv`,
  `rmse_by_num_trees`.
- `plot_convergence_diagnostics`, `plot_y_vs_yhat`, `pd_plot`, `check_assumption` and `bartmachine_graph`: the figures of the R package as Stata graphs.
- `bart_machine_save` and `bart_machine_load`: model files that every language of bartMachine reads; `get_sigsqs`, `get_var_counts_over_chain`; `bartmachine_drop`.
- Help files for every command and `bartmachine_example.do`.
- The vignette of R's package in Stata: `bartmachine_vignette.do` and `help bartmachine_vignette`, with the outputs of its commands, and the theory in `bartmachine_vignette_theory.md`. `stata/tests/vignette_run.py` runs it and compares its
  numbers with R's.
- `k_fold_cv`: `nu_q_cvs()`, pairs of nu and q as R's `nu_q_cvs`, and `loss_function(brier|log|misclassification)` for classifications; the losses
  are shown with 7 significant digits.
- The file of a classification of two classes holds the names of its classes (the value labels of the response, else its values), so a model of another language is
  loaded with them. `bart_machine_load` needs `classes()` only for names that are not numbers, and for files of bartMachine 2.2, which have none; values that contradict the
  file, also in the other order, are an error.
