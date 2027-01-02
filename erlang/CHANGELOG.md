# Changes

## 2.4.0 (unreleased)

The first release, with the engine of bartMachine 2.4 and its model file. Versions follow the engine's major.minor: a 2.4.x package
holds the engine of 2.4 and gives the same results for a seed; the patch number is the package's own.

It has models for regression and classification with every option of the engine; predictions, posterior draws, credible and prediction
intervals, partial dependence; what is in a model; saving and loading in the engine's format; cross-validation, permutation tests, variable
selection, replicate models; the plots of the R package as pixels and PNG files; progress messages, and flags that stop long calls.

Also: `k_fold_cv/3` takes a grid as a list of its points (`[#{nu => 3, q => 0.9}, ...]`), for settings that go together, such as R's pairs of
`nu` and `q`; and the guide `guides/vignette.md`, the counterpart of R's vignette, whose code is the test `bartmachine_vignette_tests`.

Added since the first draft:

- The option `summarize_posterior_via` (`mean`, `median` or `mode`), as in R: whether the prediction of a regression is the mean (the default), the median or the mode of the
  posterior draws of a row, for `predict/3`, `bart_predict_for_test_data/4` and `k_fold_cv/3`, whose errors are then those of these predictions. Use the median for a
  model of log(y) with heteroskedastic noise, of which a few extreme draws can make the mean far too large: `unreliable_means` of the results counts the rows where they
  do, and with `verbose => true` R's warning says so. The held-out errors of `summary/2` and `summary_values/2` have both too.
- Models built in the background, as in R: `wait => false` of all the functions that build a model (`bart_machine/3` and its relatives, `bart_machine_cv/3`, and those for causal effects,
  survival, competing risks, recurrent events, hurdle models and counts) gives a build at once. `bart_machine_progress/1` tells how far it is, with the convergence of the chains and the
  sampling error of the mean prediction so far, `bart_machine_stop/1` ends it early with the draws that there are, and `bart_machine_wait/1` gives the model.
- `bart_machine_watch/2`, R's `bart_machine_watch()`: plots sigma^2 (or the number of leaves) of every chain while the model is built. The function `on_plot` gets the plot with the progress
  and the draws so far, every `time_delay_in_seconds` until the build has ended; with `undefined` it plots once.
- The summary has R's line on the sampling error of the mean prediction, a share of the variance of the response, for a model of two chains or more, and `summary_values` has the number, `sampling_error`.
- The convergence diagnostics of a model with random intercepts also check the variance between the groups, as R's: `tau_sq` in the text, quantity 5 in the results.
- R's checks of fitted models: `check_calibration/2,3`, `log_predictive_density/2,3`, `check_posterior_predictive/2,3` (with functions of yours as `statistics`),
  `check_survival_predictions/2,3`, `check_causal_assumptions/2,3`, `check_systematic_error_regions/2,3` and `check_extrapolation/3,4`, of every kind of model that R
  has them for. The maps they return have R's tables, `text` (what R prints: `print/1`, or `check_text/2` with other digits) and R's plots, which
  `plot_check_calibration/1` and its relatives draw again.
- The check of the calibration also shows whether the 90% prediction intervals (`coverage_level`) hold for small and for large predictions: `coverage_by_prediction`, their coverage in
  4 groups (`num_groups`) by the size of the held-out prediction, below the tests in the text and in the plot, and a test, `coverage`, of whether it differs between them.
- `bart_machine_bcf/4` takes missing values of the covariates: with `impute => true` (the default) each covariate that has some is predicted from the other covariates, never from the treatment or
  the response, by a model of its own, also in new data. With `impute => false` they are an error.
- A covariate of numbers with the name of a column that the model adds (`time`, `num_previous`, `time_since`, `treatment`, `propensity_score`, `propensity`) is called `x_<name>` in the trees, with a
  warning by `logger`, and is no longer an error. New data keep the name. The groups of `interaction_constraints` may also have numbers of columns.
- `sparse_covariates_only => true` for `bart_machine_causal`, as in R: the sparse prior for the covariates, but not for the treatment and the propensity score, whose small effects it would shrink. For observational studies
  with a numeric response and many covariates of which few matter; off by default.
- Quantile BART, as in R: the option `quantile`, a probability strictly between 0 and 1, makes a regression of that quantile of the response instead of its mean, alone or with linear
  covariates and random intercepts. `k` is then 5 unless it is given. The errors, also of `bart_predict_for_test_data` and `k_fold_cv`, are the check loss, the pseudo-R^1 and the share of
  the responses at most their predictions (`check_loss`, `pseudo_r1`, `share_below`); there are credible but no prediction intervals.
- `k` in `default_options()` is now `undefined`, "not given": the engine then takes 2, or 5 with a quantile, so models without one are the same as before. Code that reads it as a number has to
  allow for that.
- `nonparametric_errors => true` of `bart_machine/3` and `bart_machine_extended/3`, with `error_prior`, as in R: the errors of a regression are a Dirichlet-process mixture of
  normals instead of normal. The prediction intervals are those of the mixture, `get_error_density/2` gives its density, and the file has a kind of its own
  (38, `nonparametric_errors`).
- `bart_machine_count/3` (R's `bart_machine_count()`): Poisson and negative binomial regression of counts with log-linear BART (Murray 2021), with exposures; its predictions have the
  expected count with its interval, the exact prediction interval of a new count and the probability of a zero. The multiclass method `logit`: multinomial logistic
  regression. Model files of both, as R's.
- `rhat` of the summary's text and numbers and of glance is, as in R, the largest split R-hat of f(x) at 50 training rows (`f(x)`, the whole one with a linear part or random intercepts); NaN
  (missing) for a model from a file. `summary/2` and `summary_values/2` with the options `new_data` and `new_y`: also the errors at test data (RMSE and
  coverage of the 95% prediction intervals, or the share misclassified and the Brier score), R's `summary(new_data = , new_y = )`.
- `print_tree_illustrations => true` of `bart_machine/3`, `bart_machine_extended/3`, `bart_machine_ordinal/4` and `bart_machine_cv/3`: R's option of
  this name, off by default, which draws the trees of the new model to PNG files in the working directory, a file per posterior sample (`BART_sample_00001.png`,
  ...), with R's nodes, rules and values.
- The option `response_transform` (R's): with `log`, `bart_machine/3`, `bart_machine_extended/3` and `bart_machine_cv/3` fit the logarithm of a response above 0 and predict on the
  scale of the response, and the errors of `k_fold_cv/3` are on that scale. `extended_info/1` has `log_response`, and the kind is `log_response`.
- Tuning, tests, importance and selection for ordinal responses, also with linear covariates and random intercepts: the option `levels` of `k_fold_cv/3`, `bart_machine_cv/3`,
  `cov_importance_test/3`, `investigate_var_importance/3`, `interaction_investigator/3`, `var_selection_by_permute/3` and `var_selection_by_permute_cv/3`; `pd_plot/4,5` of a model
  of `bart_machine_ordinal/4`; `plot_cov_importance_test/2` with `ordinal => true`. The `loss_function` is `rps`, the ranked probability score, unless another is given.
- Multiclass models: `pd_plot/4,5` (R's `pd_plot()`), `investigate_var_importance/1,2` (`investigate_var_importance()`) and `cov_importance_test/3`
  (`cov_importance_test()`, for a response of more than two classes), with their plots. `check_assumption_error_normality/1` also of a regression of `bart_machine_extended/3`.
- R's checks of the assumptions about the noise: `check_assumption_homoskedasticity/2,3`, `check_assumption_independence/2` and
  `check_assumption_error_normality/1,2`. The first and the last give R's plot as `figure` unless the option `plot` is `false`.
- `summary_values/1,2`, the list that R's `summary()` returns (plain, multiclass and extended models); `glance/1` and `tidy/1,2` of R's generics, `tidy/1,2`
  and `augment/2` of a causal model; `bart_machine_build_info/0` (`bart_machine_build_info()`).
- Prediction on a GPU by NVIDIA, AMD, Intel or Apple (R's functions of these names): `set_bart_machine_gpu` chooses it, `bart_machine_gpu_status` says what is used
  and why, `bart_machine_gpu_devices` lists the GPUs. Off by default; it needs a library that is built separately (`gpu/README.md` in the repository).
- With `verbose => true`, `bart_machine_extended/3`, `bart_machine_ordinal/4` and `bart_machine_bcf/4` print R's messages too.
- Every index is from 1, as Erlang counts (README, "Indexing"): `extract_raw_node_data/3` and `leaves/2` now number trees, nodes, daughters and split
  features from 1 (the root is node 1; depth stays 0 at the root), and the `record_subject` of `fit_results/1` and `predict/5` is from
  1. Samples, convergence rows and fold labels were already from 1.
- The vignette has R's section 6, "Models built on the fits" (causal effects, survival on `lung`, competing risks, recurrent events, hurdle, and
  prior weights, constraints and missing values), follows R's vignette of the 2.3.0 defaults, and is checked against its outputs.
- The models built on the existing fits, of the engine of bartMachine 2.3.0: `bart_machine_causal/4`, `bart_machine_survival/4`, `bart_machine_competing_risks/4`,
  `bart_machine_recurrent/4` and `bart_machine_hurdle/3` (on dirty CPU schedulers, with `progress` and `stop`, and every option of `bart_wrapper_options` in the same
  map, `default_wrapper_options/0`); `wrapper_info/1`, `summary/1`, `summary_values/1`, `fit_results/1`, `predict/3`, `predict/5` (recurrent events) and
  `bart_machine_hazard_ratio/4`, whose results are maps by R's names; saving and loading with `bart_machine_save/2`, `to_binary/1`
  (version 3 of the model file). Interaction groups may name the columns that these models add (`time`, `treatment`, ...).
- Multiclass classification: `bart_machine/3` with more than two classes gives a multiclass model, as R's `bartMachine()`; `bart_machine_multiclass/3` with the options
  of `default_multiclass_options/0`; `multiclass_info/1`, `predict/3` (the probabilities), `bart_machine_get_posterior/3`, `calc_credible_intervals/3`,
  `predict_class/2`, `multiclass_fit_results/1`, `multiclass_errors/3`, `multiclass_covariances/1`; the file holds the class labels.
- `bart_machine_load/1`, `from_binary/1`, `kind_of/1` and `kind/1`: model files of any kind.
- `to_binary/2` and `bart_machine_save/3`: version 1 (the layout of 2.2) or 2 of the model file. `bart_machine_save/2` now writes version 2 (the compact trees); files of version 1
  still load.
- The option `sample_k` is `undefined` by default: the engine's default, which now samples k for classification only. The other defaults are the
  engine's too (`sparse` is now on by default).
- The option `sparse` is `undefined` by default, which means the default of the model: the sparse prior is on, but off for
  `bart_machine_causal/4`, whose small average effects it shrinks (engine 2.3.0).
- `predict_bart_machine_arr/2,3`: the average of the predictions of several models, as R's `predict()` of a `bartMachineArr`, bit for bit (the engine's
  `bart_average_prediction`, on a dirty CPU scheduler); the vignette's "averaging several models" uses it.
- `replicates/4` and `bart_machine_arr/3,4`: R's `bartMachineArr`, bit for bit (the engine's `bart_replicates`, on a dirty CPU scheduler); the vignette's
  "averaging several models" now gives R's models.
- `summary/1,2` of a model and `print/1`: R's `summary()` / `print()`, line for line (the engine's `bart_summary`), with the options `classes`
  and `prob_rule_class`; `num_rows/1` (and `num_rows` in `info/1`). The vignette
  prints the summaries with them.
- The functions and their options have R's names: `bart_machine/3`, `k_fold_cv/3` with `k_folds` and `folds_vec`, `calc_credible_intervals/3` with `conf_level`, ...
  `predict/3`, `predict_class/3`, `bart_machine_get_posterior/3`, `summary/1` and `summary_values/1` take a model of any kind that has them, and
  `bart_machine_load/1` reads every kind.
- `pd_plot/4,5` returns the averages and R's plot, `plot_convergence_diagnostics/1,2` R's four plots, `bart_predict_for_test_data/3,4` the predictions of a test
  set and their errors, and `bart_machine_get_sd_posterior/2,3` the draws of the standard deviation of heteroskedastic noise.
- The option `variance_prior_sd` of `bart_machine_extended/3`, `k_fold_cv/3` and `bart_machine_cv/3`, as R's `variance_prior_sd`: how much the standard deviation s(x) of heteroskedastic noise may vary a priori, the prior standard deviation of
  log s²(x) (1.5). With a probability of about 95% s(x) is a priori within a factor of its exponential of the prior estimate of sigma. The default changes nothing.
- `summary/1` and `print/1` also take a model built on the fits (R's `print()` of it) and a multiclass model (R's `summary()`), line for line.
- `bart_machine_convergence_diagnostics/2,3`: R's `bart_machine_convergence_diagnostics()`, numbers equal to R's, with R's options (`num_rows`, `rows`,
  `rhat_threshold`, `geweke_frac1`, `geweke_frac2`, `geweke_z_threshold`) and `max_rows_shown` of its `print()`: `#{results, text}`;
  `print_convergence_diagnostics/1` prints the text (the engine's `bart_convergence_diagnostics` and `bart_convergence_text`).
- `linearity_test/3` (R's `linearity_test()`), the option `stop_alpha` of `cov_importance_test/3` (R's of `cov_importance_test()`),
  `ols_residuals/2` and `permutation_stop_after/2` (the engine's `bart_ols_residuals`, `bart_permutation_test_ex` and
  `bart_permutation_stop_after`).
- `linearity_test/3` draws its null by sign flips of the leverage-scaled residuals, re-projected on the design, as R's `linearity_test()` now
  does (the engine's `bart_linearity_test`), not by permuting the residuals, so it keeps its level under heteroskedastic noise.
- The nodes of the trees, given the training data again: `extract_raw_node_data/3` (R's `extract_raw_node_data()`, the sample from 1 as R's `g`),
  `get_projection_weights/3` (R's `get_projection_weights()`), `leaves/2` and `node_prediction_training_data_indices/3` (R's `node_prediction_training_data_indices()`); and
  `dummify_data/1,2` (R's `dummify_data()`, or with a model's options). The NIF has `model_call/5` and `permutation_stop_after/2` for them.
- `k_fold_cv/3` is now R's `k_fold_cv()` (the engine's `bart_k_fold_cv`): besides `predictions` and `points` its map has the folds, R's errors by
  point (`l1`, `l2`, `rmse`, `pseudo_rsq`; or `classes`, `confusion_matrix`, `misclassification_error`, `brier_score`, `log_loss`), `oos_error` and
  `best`, with the options `loss_function` (`brier` by default) and `prob_rule_class`. Changed: without `num_chains` a fold's model of a regression has one chain, as
  in R, instead of one per thread, so such predictions differ from before; with `num_chains` they are the same.
- `bart_machine_cv/3`: R's `bartMachineCV()`, with a grid or a search (`search => random`, `halving` or `bayesopt`), for regression, two classes and more:
  `#{model, cv_stats, folds, cv_trials}`. `var_selection_by_permute_cv/3`: R's `var_selection_by_permute_cv()`.
- `loss_function` `rmse` (the default) and `log_density` of regressions in `k_fold_cv/3` and `bart_machine_cv/3`: the latter is minus the mean log predictive density of the held-out
  responses (`log_density`, `pointwise_log_density`). Both cross-validate heteroskedastic models (`heteroskedastic`, `num_variance_trees`), and `heteroskedastic_cvs => [false, true]` of
  `bart_machine_cv/3` compares them with the others; its model is then one of `bart_machine_extended/3` if a heteroskedastic setting is chosen.
- The option `verbose` (`false` by default) prints R's messages (`bart_machine/3`, `bart_machine_arr/3,4`, `bart_machine_multiclass/3`, `bart_machine_cv/3`) and gives R's warnings
  through `logger`: features of new data that the training data did not have (every function that predicts at new data) and too few permutations
  (`var_selection_by_permute/3`, `var_selection_by_permute_cv/3`). `predict_class/3` takes options.
- `get_var_counts_over_chain/2` and `get_var_props_over_chain/2` with `type => trees`; `split_probabilities/1` and `split_concentrations/1` of the sparse prior;
  `get_projection_weights/4` with `regression_kludge`. Changed: `get_var_props_over_chain/1` of a model without any split gives `nan`, as in R, not 0.
- `bart_machine_convergence_diagnostics/2,3` also of a multiclass model, with the class of every quantity and R's text.
- `bart_machine_convergence_diagnostics/2,3` also of a model of `bart_machine_extended/3` or `bart_machine_ordinal/4`, as R's: f(x) is that of the whole model, with the linear part and
  the random intercepts, not of its `extended_trees/1` alone.
- `bart_machine_extended/3` and `bart_machine_ordinal/4`:
  the models whose sampler does more than the trees, as R's `bartMachine()` with `linear_covariates`, `random_intercepts`, `censored` or `y_upper`,
  `heteroskedastic`, or an ordered factor (probit or cumulative cloglog): `extended_info/1`, `predict/3`, `predict_class/3`,
  `get_linear_part/1`, `get_cutpoints/1`, `bart_machine_aft_survival/4`, `extended_trees/1`, `extended_fit_results/1`.
- Bayesian causal forests, R's `bart_machine_bcf()`: `bart_machine_bcf/4` with `default_bcf_options/0`, `bcf_info/1`, `summary_values/1`, `bcf_fit_results/1`,
  `bcf_effects/3`. `bart_machine_load/1`, `kind/1`, `summary/1`, `print/1`, `bart_machine_save/2` and `to_binary/1` take both (kinds 30 to 35 of the model file).
- `bart_machine_cv/3` with `verbose => true` also prints what R prints of the model that it builds with the chosen setting.
- The file of a classification of two classes holds the names of its classes, as text, so a loaded model has them. `set_classes/3` takes names for files without
  them, such as those of bartMachine 2.2; names that contradict the file, also the same two in the other order, are an error. The version of the file is by default
  the one that holds all of the model (3 for a classification with names, else 2); versions 1 and 2 have no names.
