# Changes

## 2.4.0 (unreleased)

The first release, with the engine of bartMachine 2.4 and its model file. Versions follow the engine's major.minor: a 2.4.x package
holds the engine of 2.4 and gives the same results for a seed; the patch number is the package's own.

It has models for regression and classification with every option of the engine, from any table of Tables.jl or a matrix; predictions,
posterior draws, credible and prediction intervals, partial dependence; what is in a model (sigma^2, split and interaction counts, tree shapes, the
record of the sampler, convergence); saving and loading in the engine's format; cross-validation, permutation tests, variable selection, replicate
models; the plots of the R package, as pictures and as recipes for Plots.jl; progress functions, Ctrl+C and a flag to stop long calls.

Also: `k_fold_cv` takes a grid as a vector of its points (named tuples), for settings that go together, such as R's pairs of `nu`
and `q`; and the page Vignette of the manual, the counterpart of R's vignette, whose numbers are compared with R's while it is built.

Every function that R's bartMachine has has R's name, and R's arguments: `bart_machine`, `bart_machine_cv`, `k_fold_cv`, `calc_credible_intervals`, `pd_plot`, ....
`fit(BartModel, X, y; ...)` is `bart_machine` as a method of StatsAPI.

Added since the first draft:

- `summarize_posterior_via` (`:mean`, `:median` or `:mode`), as in R: whether the prediction of a regression is the mean (the default), the median or the mode of the
  posterior draws of a row, for `predict`, `extended_predictions` (its `y_hat`), `bart_predict_for_test_data` and `k_fold_cv`, whose errors are then those of these predictions. Use the median for a
  model of log(y) with heteroskedastic noise, of which a few extreme draws can make the mean far too large: `unreliable_means` of `extended_predictions` counts the rows where they
  do, and a warning says so, always, as in R. The held-out errors of `summary` and `summary_values` have both too.
- Models built in the background, as in R: `wait = false` of all the functions that build a model (`bart_machine` and its relatives, `bart_machine_cv`, and those for causal effects, survival,
  competing risks, recurrent events, hurdle models and counts) returns a `BartMachineBuild` at once. `bart_machine_progress` tells how far it is, with the convergence of the chains and the
  sampling error of the mean prediction so far, `bart_machine_stop` ends it early with the draws that there are, and `bart_machine_wait` returns the model.
- `bart_machine_watch`, R's `bart_machine_watch()`: plots sigma^2 (or the number of leaves) of every chain while the model is built. A function gets the plot, a `Figure`, with the
  progress and the draws so far, every `time_delay_in_seconds` until the build has ended; with `nothing` it plots once.
- The summary has R's line on the sampling error of the mean prediction, a share of the variance of the response, for a model of two chains or more, and `summary_values` has the number, `sampling_error`.
- The convergence diagnostics of a model with random intercepts also check the variance between the groups, as R's: `tau_sq` in the text, quantity 5 in the results.
- The plot of `var_selection_by_permute` drawn by Plots.jl shows the variables that were not selected as open marks; they were filled like the selected ones.
- `bart_machine_bcf` takes missing values of the covariates: with `impute = true` (the default) each covariate that has some is predicted from the other covariates, never from the treatment or the
  response, by a model of its own, also in new data. With `impute = false` they are an error.
- A covariate of numbers with the name of a column that the model adds (`time`, `num_previous`, `time_since`, `treatment`, `propensity_score`, `propensity`) is called `x_<name>` in the trees, with a
  warning, and is no longer an error. New data keep the name. The groups of `interaction_constraints` may also have numbers of columns.
- New data of every kind of model but those of `bart_machine_extended` and `bart_machine_ordinal`: a column in which everything is missing is of the type that it had in the training data.
- `sparse_covariates_only = true` for `bart_machine_causal`, as in R: the sparse prior for the covariates, but not for the treatment and the propensity score, whose small effects it would shrink. For observational studies
  with a numeric response and many covariates of which few matter; off by default.
- Quantile BART, as in R: the option `quantile`, a probability strictly between 0 and 1, makes a regression of that quantile of the response instead of its mean, alone or with linear
  covariates and random intercepts. `k` is then 5 unless it is given. The errors, also of `bart_predict_for_test_data` and `k_fold_cv`, are the check loss, the pseudo-R^1 and the share of
  the responses at most their predictions (`check_loss`, `PseudoR1`, `share_below`); there are credible but no prediction intervals.
- `k` in `default_options()` is now `nothing`, "not given": the engine then takes 2, or 5 with a quantile, so models without one are the same as before. Code that reads it as a number has to
  allow for that.
- `bart_machine_count` (R's `bart_machine_count()`): Poisson and negative binomial regression of counts with log-linear BART (Murray 2021), with exposures; its predictions have the
  expected count with its interval, the exact prediction interval of a new count and the probability of a zero. The multiclass method `:logit`: multinomial logistic
  regression. Model files of both, as R's.
- Model types for MLJ, `BartRegressor` and `BartClassifier` (two or more classes), with the options of `bart_machine` as hyperparameters and the same models: predictive
  distributions, `predict_mean`, `predict_mode`, `feature_importances`, saving of machines, and the package's model in `fitted_params(mach).model`. The new dependency is
  MLJModelInterface; the page MLJ of the manual has the examples.
- `nonparametric_errors = true` of `bart_machine` and `bart_machine_extended`, with `error_prior`, as in R: the errors of a regression are a Dirichlet-process mixture of normals
  instead of normal. It gives a `BartExtendedModel` (`has_nonparametric_errors`) whose prediction intervals are those of the mixture, with `get_error_density`; its file has a
  kind of its own (38).
- `rhat` of the summary's text and numbers and of glance is, as in R, the largest split R-hat of f(x) at 50 training rows (`f(x)`, the whole one with a linear part or random intercepts); NaN
  (missing) for a model from a file. `summary(model; new_data, new_y)` and `summary_values(model; new_data, new_y)`: also the errors at test data (RMSE and
  coverage of the 95% prediction intervals, or the share misclassified and the Brier score), R's `summary(new_data = , new_y = )`.
- The noise in cross-validation, as in R: the losses `:rmse` and `:log_density` of `k_fold_cv` and `bart_machine_cv` for regression, `heteroskedastic` and `num_variance_trees` of both, and
  `heteroskedastic_cvs` of `bart_machine_cv`, whose model is a `BartExtendedModel` when the chosen one is heteroskedastic.
- The keyword `variance_prior_sd` of `bart_machine_extended`, `k_fold_cv` and `bart_machine_cv`, as R's `variance_prior_sd`: how much the standard deviation s(x) of heteroskedastic noise may vary a priori, the prior standard deviation of
  log s²(x) (1.5). With a probability of about 95% s(x) is a priori within a factor of its exponential of the prior estimate of sigma. The default changes nothing.
- `print_tree_illustrations = true` of `bart_machine`, `bart_machine_extended`, `bart_machine_ordinal` and `bart_machine_cv`: R's option of
  this name, off by default, which draws the trees of the new model to PNG files in the working directory, a file per posterior sample (`BART_sample_00001.png`,
  ...), with R's nodes, rules and values.
- Tuning, tests, importance and selection for ordinal responses, also with linear covariates and random intercepts: the keyword `levels` of `k_fold_cv`, `bart_machine_cv`,
  `cov_importance_test`, `investigate_var_importance`, `interaction_investigator`, `var_selection_by_permute` and `var_selection_by_permute_cv`, with `ordinal_link`,
  `linear_covariates` and `random_intercepts`; `pd_plot` of a `BartExtendedModel`. The loss is
  the ranked probability score, `:rps`, unless another is given.
- `pd_plot` gives the averages and the figure, `plot_convergence_diagnostics` R's four figures, `bart_predict_for_test_data` the predictions of new data with their
  errors, `bart_machine_get_sd_posterior` the draws of the standard deviation of the noise of a heteroskedastic model; `bart_machine_save` writes the file of any model.

- The checks of a fitted model, R's functions of 2.4.0 with R's numbers and texts: `check_calibration`, `log_predictive_density`, `check_posterior_predictive` (also with statistics of your own,
  any Julia functions), `check_survival_predictions`, `check_causal_assumptions`, `check_systematic_error_regions` and `check_extrapolation`, for every kind of model that R's take. They return a
  `BartCheck` with R's tables, whose text is R's (`summary(check; digits)`, and the REPL), and with R's plots as `figure` or `figures` (`plot = false`: none; `plot_check_calibration(check)`, ...).
- The check of the calibration also shows whether the 90% prediction intervals (`coverage_level`) hold for small and for large predictions: `coverage_by_prediction`, their coverage in
  4 groups (`num_groups`) by the size of the held-out prediction, below the tests in the text and in the plot, and a test, `coverage`, of whether it differs between them.
- The recipe for Plots.jl knows the new parts of the figures: a vertical axis of categories or without signs, small texts and dashed lines in a legend.
- The assumptions about the noise: `check_assumption_homoskedasticity(model, X)`, `check_assumption_independence(model; order, groups, coordinates)` and `check_assumption_error_normality(model)`
  (R's `check_assumption_*()`), of which the first and the last have R's plot as `figure`, unless `plot = false`; the numbers of R's `summary()`, `summary_values`; R's `tidy`, `glance` and, of a causal model, `augment`; `bart_machine_build_info` (R's
  `bart_machine_build_info()`); `verbose = true` of `bart_machine_extended`, `bart_machine_ordinal` and `bart_machine_bcf` prints R's lines.
- Prediction on a GPU by NVIDIA, AMD, Intel or Apple (R's functions of these names): `set_bart_machine_gpu` chooses it, `bart_machine_gpu_status` says what is used
  and why, `bart_machine_gpu_devices` lists the GPUs. Off by default; it needs a library that is built separately (`gpu/README.md` in the repository).
- Models of three or more classes: `pd_plot`, `investigate_var_importance` with `plot_investigate_var_importance`, and `cov_importance_test` (of the Brier score), as in R.
- `check_assumption_error_normality` also takes the regressions with additions to the sampler, as in R.
- **Changed:** the defaults of `investigate_var_importance` and `interaction_investigator` (20 trees) and of `rmse_by_num_trees` (30% of the rows held out, 4 replicates, 5 to 200
  trees) are R's; `rmse_by_num_trees` has `in_sample` for the error on the training data, which was the default. `tidy` and `augment` also take a causal forest.
- Every index is from 1, as Julia indexes (README, "Indexing"): `extract_raw_node_data` and `leaves` now number trees, nodes, daughters and split
  features from 1 (the root is node 1; depth stays 0 at the root), and the `record_subject` of `fit_results` and `predict` is
  from 1. Samples, convergence rows and fold labels were already from 1.
- The vignette has R's section 6, "Models built on the fits" (causal effects, survival on `lung`, competing risks, recurrent events, hurdle, and
  prior weights, constraints and missing values), follows R's vignette of the 2.3.0 defaults, and is checked against its outputs.
- The models built on the existing fits, of the engine of bartMachine 2.3.0: `bart_machine_causal`, `bart_machine_survival`, `bart_machine_competing_risks`, `bart_machine_recurrent`
  and `bart_machine_hurdle` (with `progress`, `stop` and Ctrl+C as for `bart_machine`, every option of `bart_wrapper_options` as keywords, `default_wrapper_options()`);
  `BartWrapperModel` with `summary_values`, `fit_results`, `bart_machine_hazard_ratio` and `predict`, which goes by the kind of the model and whose results are `NamedTuple`s of vectors and matrices by R's names; `bytes`, `write`, `read` (version 3 of the model file).
  Interaction groups may name the columns that these models add (`"time"`, `"treatment"`, ...).
- Multiclass classification: `bart_machine(X, y)` with more than two classes gives a `BartMulticlassModel`, as R's `bartMachine()`;
  `bart_machine_multiclass(X, y; multiclass_method, class_order, reference_class, ...)` (`default_multiclass_options()`); `predict` (the means of the class probabilities) and `bart_machine_get_posterior` (every draw), `calc_credible_intervals`, `predict_class`, `fit_results`, `classification_errors`, `covariances`, `class_order`, `reference_class`;
  the file holds the class labels.
- `bart_machine_load(path)` reads a model file of any kind; `kind_of(path or bytes)` and `kind(model)` name it.
- `bytes(model; version = 1)`: the layout of bartMachine 2.2. `bytes(model)` and `write` now give version 2 (the compact trees); files of version 1
  still load.
- The option `sample_k` is `nothing` by default: the engine's default, which now samples k for classification only. The other defaults are the
  engine's too (`sparse` is now on by default).
- The option `sparse` is `nothing` by default, which means the default of the model: the sparse prior is on, but off for
  `bart_machine_causal`, whose small average effects it shrinks (engine 2.3.0).
- `predict_bart_machine_arr(models, X)`: the average of the predictions of several models, as R's `predict()` of a `bartMachineArr`, bit for bit (the
  engine's `bart_average_prediction`); the vignette's "averaging several models" uses it.
- `replicates(X, y, num_models; ...)` and `bart_machine_arr(X, y, num_models = 10; ...)`: R's `bartMachineArr`, bit for bit (the engine's
  `bart_replicates`); the vignette's "averaging several models" now gives R's models.
- `summary(model; classes, prob_rule_class)`: R's `summary()` / `print()` of a model, line for line (the engine's `bart_summary`); the REPL shows
  it for a model (`show` with `MIME"text/plain"`), while `print` and `show(io, model)` stay one line; `num_rows(model)`. The vignette prints the
  summaries with it. Also for a `BartWrapperModel` (R's `print()` of causal, survival, competing risks, recurrent and hurdle models) and a
  `BartMulticlassModel`.
- Argument names follow R's 2.1.0 scheme: `conf_level` (was `coverage`, in every function and `default_wrapper_options()`),
  `num_draws_per_row`, `prob_rule_class` (`predict_class`), `num_replicates` (`var_selection_by_permute`, `investigate_var_importance`, `interaction_investigator` and
  its result), `holdout_share` (`rmse_by_num_trees`, whose numbers of trees are `num_trees`).
- `bart_machine_convergence_diagnostics(model, X; num_rows, rows, rhat_threshold, geweke_frac1, geweke_frac2, geweke_z_threshold, max_rows_shown)`: R's
  `bart_machine_convergence_diagnostics()`, numbers equal to R's, as a `ConvergenceDiagnostics` with `results` and `text` (R's `print()`, which the
  REPL shows) (the engine's `bart_convergence_diagnostics` and `bart_convergence_text`).
- `linearity_test(X, y; num_permutations, stop_alpha, options...)` (R's `linearity_test()`), the keyword `stop_alpha` of `cov_importance_test` (R's of
  `cov_importance_test()`; `permuted_fits` then holds the permutations done), `ols_residuals` and `permutation_stop_after` (the engine's
  `bart_ols_residuals`, `bart_permutation_test_ex` and `bart_permutation_stop_after`).
- The nodes of the trees, given the training data again: `extract_raw_node_data(model, X; g)` (R's `extract_raw_node_data()`, `g` from 1 as in R), `get_projection_weights` (R's `get_projection_weights()`), `leaves` and `node_prediction_training_data_indices` (R's `node_prediction_training_data_indices()`, an array
  rows × samples × trees × training rows of `Bool`); and `dummify_data(X; options...)` (R's `dummify_data()`, or with a model's options). The
  guide shows them, and the vignette now mirrors R's `linearity_test()` and its convergence diagnostics (the printed text and the table of the
  thinned model) with the API, compared with R's outputs.
- `k_fold_cv` is now R's `k_fold_cv()` (the engine's `bart_k_fold_cv`): besides `predictions` and `points` it returns the folds, R's errors by
  point (`L1`, `L2`, `rmse`, `pseudo_rsq`; or `classes`, `confusion_matrix`, `misclassification_error`, `brier_score`, `log_loss`), `oos_error` and
  `best`, with the keywords `loss_function` (`:brier` by default) and `prob_rule_class`. Changed: without `num_chains` a fold's model of a regression has one chain,
  as in R, instead of one per thread, so such predictions differ from before; with `num_chains` they are the same.
- `bart_machine_cv(X, y; ...)`: R's `bartMachineCV()`, with a grid or a search (`search = :random`, `:halving`, `:bayesopt`), for regression, two classes and
  more; returns `model`, `cv_stats`, `folds` and `cv_trials`. `var_selection_by_permute_cv(X, y; ...)`: R's `var_selection_by_permute_cv()`.
- `verbose = true` (off by default) prints R's messages (`bart_machine`, `bart_machine_arr`, `bart_machine_cv`) and gives R's warnings: features of new data that the training
  data did not have (every function that predicts at new data) and too few permutations (`var_selection_by_permute`, `var_selection_by_permute_cv`).
- `get_var_counts_over_chain` and `get_var_props_over_chain` have `type` (`:splits` or `:trees`); `split_probabilities` and `split_concentrations` of the sparse prior;
  `get_projection_weights` has `regression_kludge`. Changed: `get_var_props_over_chain` of a model without any split are `NaN`, as in R, not 0.
- `bart_machine_convergence_diagnostics` also of a `BartMulticlassModel`, with the class of every quantity and R's text.
- `bart_machine_convergence_diagnostics` also of a `BartExtendedModel`, as R's: f(x) is that of the whole model, with the linear part and the random intercepts.
- `linearity_test` calls the engine's `bart_linearity_test`, as R's now does: its null draws are sign flips of the least-squares residuals, each
  divided by sqrt(1 - its leverage), and the residuals of the same regression taken again, not permutations of the residuals, so it keeps its level
  under heteroskedastic noise. `y` is still the response; seeded p-values differ from before.
- `bart_machine_extended(X, y; ...)` and `bart_machine_ordinal(X, y, levels; ...)`:
  the models whose sampler does more than the trees, as R's `bartMachine()` with `linear_covariates`, `random_intercepts`, `censored` or `y_upper`,
  `heteroskedastic`, or an ordered factor (probit or cumulative cloglog): a `BartExtendedModel` with `extended_predictions` (also `predict`,
  `bart_machine_get_posterior`, the intervals, `class_probabilities`, `predict_class`), `get_linear_part`, `get_cutpoints`, `bart_machine_aft_survival`, `tree_model`, `fit_results`, `summary`.
- Bayesian causal forests, R's `bart_machine_bcf()`: `bart_machine_bcf(X, treatment, y; ...)` with `default_bcf_options()`: a `BartBcfModel` with `summary_values`,
  `fit_results`, `bcf_effects`, `summary`. `bart_machine_load` reads these files too (kinds 30 to 36).
- `response_transform = :log` of `bart_machine`, `bart_machine_extended`, `bart_machine_cv` and `k_fold_cv`, as in R: a model of log(y) for a response above 0 that predicts on the
  scale of y. It is a `BartExtendedModel` (`is_log_response`).
- `bart_machine_cv` with `verbose = true` also prints what R prints of the model that it builds with the chosen setting.
- The file of a classification of two classes holds the names of its classes, as text, so a loaded model has them. `set_classes!` takes names for files without
  them, such as those of bartMachine 2.2; names that contradict the file, also the same two in the other order, are an error. The version of the file is by default
  the one that holds all of the model (3 for a classification with names, else 2); versions 1 and 2 have no names.
