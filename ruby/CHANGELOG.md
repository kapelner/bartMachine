# Changelog

## 2.4.0 (unreleased)

The first release, with the engine of bartMachine 2.4 and its model file. Versions follow the engine's major.minor: every 2.4.x holds the
engine of 2.4, gives the same results for a given seed and reads and writes R 2.4's model file; the patch number is this package's own.

- `summarize_posterior_via:` (`"mean"`, `"median"` or `"mode"`), as in R: whether the prediction of a regression is the mean (the default), the median or the mode of the
  posterior draws of a row, for `predict`, `bart_predict_for_test_data` and `k_fold_cv`, whose errors are then those of these predictions. Use the median for a
  model of log(y) with heteroskedastic noise, of which a few extreme draws can make the mean far too large: `unreliable_means` of the results counts the rows where they
  do, and with `verbose: true` R's warning says so. The held-out errors of `summary` and `summary_values` have both too, and `plot_y_vs_yhat` takes `verbose`.
- `bart_machine_bcf` takes missing values of the covariates, as R's `bart_machine_bcf()`: with `impute: true` (the default) each covariate that has some is predicted from the other covariates, never from the
  treatment or the response, by a model of its own, also in new data.
- A covariate of numbers may have the name of a column that the model adds (`time`, `num_previous`, `time_since`, `treatment`, `propensity_score`, or `propensity` of `bart_machine_bcf`): it is called
  `x_<name>` in the trees, with a warning (`Kernel#warn`); the data, also new data, keep the name.
- Models built in the background, as in R: `wait: false` of all the functions that build a model (`bart_machine` and its relatives, `bart_machine_cv`, and those for causal effects, survival,
  competing risks, recurrent events, hurdle models and counts) returns a `BartMachineBuild` at once. Its `bart_machine_progress` tells how far it is, with the convergence of the chains and the
  sampling error of the mean prediction so far, `bart_machine_stop` ends it early with the draws that there are, and `bart_machine_wait` returns the model.
- `bart_machine_watch` of a `BartMachineBuild`, R's `bart_machine_watch()`: plots sigma^2 (or the number of leaves) of every chain while the model is built. A block gets the plot, a `Figure`,
  with the progress and the draws so far, every `time_delay_in_seconds` until the build has ended; with `nil` it plots once.
- The summary has R's line on the sampling error of the mean prediction, a share of the variance of the response, for a model of two chains or more, and `summary_values` has the number, `sampling_error`.
- The convergence diagnostics of a model with random intercepts also check the variance between the groups, as R's: `tau_sq` in the text, quantity 5 in the results.
- R's checks of fitted models, as methods of every class of models: `check_calibration`, `log_predictive_density`, `check_posterior_predictive` (its `statistics:` may be lambdas),
  `check_survival_predictions`, `check_causal_assumptions`, `check_systematic_error_regions` and `check_extrapolation`. A `ModelCheck` has R's tables as Hashes of columns, R's text (`puts check`,
  `text(digits:)`) and R's plots (`figure` or `figures`, and `plot`).
- The check of the calibration also shows whether the 90% prediction intervals (`coverage_level`) hold for small and for large predictions: `coverage_by_prediction`, their coverage in
  4 groups (`num_groups`) by the size of the held-out prediction, below the tests in the text and in the plot, and a test, `coverage`, of whether it differs between them.
- `sparse_covariates_only: true` for `bart_machine_causal`, as in R: the sparse prior for the covariates, but not for the treatment and the propensity score, whose small effects it would shrink. For observational studies
  with a numeric response and many covariates of which few matter; off by default.
- Quantile BART, as in R: the option `quantile`, a probability strictly between 0 and 1, makes a regression of that quantile of the response instead of its mean, alone or with linear
  covariates and random intercepts. `k` is then 5 unless it is given. The errors, also of `bart_predict_for_test_data` and `k_fold_cv`, are the check loss, the pseudo-R^1 and the share of
  the responses at most their predictions (`check_loss`, `PseudoR1`, `share_below`); there are credible but no prediction intervals.
- `nonparametric_errors: true` of `bart_machine` and `bart_machine_extended`, with `error_prior:`, as in R: the errors of a regression are a Dirichlet-process mixture of normals
  instead of normal. It gives an `ExtendedModel` (`nonparametric_errors?`) whose prediction intervals are those of the mixture, with `get_error_density`; its file has a
  kind of its own (38).
- `BartMachine.bart_machine_count` (R's `bart_machine_count()`): Poisson and negative binomial regression of counts with log-linear BART (Murray 2021), with exposures; its predictions have the
  expected count with its interval, the exact prediction interval of a new count and the probability of a zero. The multiclass method `"logit"`: multinomial logistic
  regression. Model files of both, as R's.
- `rhat` of the summary's text and numbers and of glance is, as in R, the largest split R-hat of f(x) at 50 training rows (`f(x)`, the whole one with a linear part or random intercepts); NaN
  (missing) for a model from a file. `summary(new_data:, new_y:)` and `summary_values(new_data:, new_y:)`: also the errors at test data (RMSE and
  coverage of the 95% prediction intervals, or the share misclassified and the Brier score), R's `summary(new_data = , new_y = )`.
- `print_tree_illustrations: true` of `bart_machine`, `bart_machine_extended`, `bart_machine_ordinal` and `bart_machine_cv`: R's option of
  this name, off by default, which draws the trees of the new model to PNG files in the working directory, a file per posterior sample (`BART_sample_00001.png`,
  ...), with R's nodes, rules and values.
- Tuning, tests, importance and selection for ordinal responses, also with linear covariates and random intercepts: the argument `levels:` of `k_fold_cv`, `bart_machine_cv`,
  `cov_importance_test`, `investigate_var_importance`, `interaction_investigator`, `var_selection_by_permute` and `var_selection_by_permute_cv`, with `ordinal_link:`,
  `linear_covariates:` and `random_intercepts:`; `ExtendedModel#pd_plot`. The loss is
  the ranked probability score, `loss_function: "rps"`, unless another is given.
- Every function that R's bartMachine has has R's name, and R's arguments: `BartMachine.bart_machine`, `bart_machine_cv`, `k_fold_cv`,
  `Model#calc_credible_intervals`, `#pd_plot`, .... `pd_plot` gives the averages and the figure, `bart_predict_for_test_data` the predictions of new data with their
  errors, `ExtendedModel#bart_machine_get_sd_posterior` the draws of the standard deviation of the noise of a heteroskedastic model.
- `variance_prior_sd:` of `bart_machine_extended`, `k_fold_cv` and `bart_machine_cv`, as R's `variance_prior_sd`: how much the standard deviation s(x) of heteroskedastic noise may vary a priori, the prior standard deviation of
  log s²(x) (1.5). With a probability of about 95% s(x) is a priori within a factor of its exponential of the prior estimate of sigma. The default changes nothing.
- The models whose sampler does more than the trees: `BartMachine.bart_machine_extended` (`linear_covariates:`, `random_intercepts:`, `censored:` or `y_upper:`,
  `heteroskedastic:`, `num_variance_trees:`) and `bart_machine_ordinal` (`ordinal_link:` probit or cloglog) give an `ExtendedModel` with `predict`,
  `predict_class`, `get_linear_part`, `get_cutpoints`, `bart_machine_aft_survival` (R's `bart_machine_aft_survival()`), `trees` (the trees as a `Model`), `fit_results`,
  `summary` (R's text), saving, loading and Marshal.
- Bayesian causal forests (R's `bart_machine_bcf()`): `BartMachine.bart_machine_bcf` with given or estimated propensity scores, `default_bcf_options`, and
  `BcfModel` with `estimates`, `summary_values`, `fit_results`, `bcf_effects`, `summary`, saving, loading and Marshal.
- The assumptions about the noise: `Model#check_assumption_homoskedasticity(x)`, `#check_assumption_independence(order:, groups:, coordinates:)` and `#check_assumption_error_normality` (R's
  `check_assumption_*()`), which return an `AssumptionCheck` (`table`, `p_values`, `residuals`, and for the first and the last the
  `figure` of R's plot, unless `plot: false`).
- The numbers of R's `summary()`, `summary_values`, of plain, multiclass and extended models; R's `tidy` and `glance`; `CausalModel#tidy(conf_level:)` and
  `#augment(x, treatment)`, also of a `BcfModel`; `BartMachine.bart_machine_build_info` (R's `bart_machine_build_info()`).
- Prediction on a GPU by NVIDIA, AMD, Intel or Apple (R's functions of these names): `set_bart_machine_gpu` chooses it, `bart_machine_gpu_status` says what is used
  and why, `bart_machine_gpu_devices` lists the GPUs. Off by default; it needs a library that is built separately (`gpu/README.md` in the repository).
- Models of three or more classes: `MulticlassModel#pd_plot`, `MulticlassModel#investigate_var_importance` and `BartMachine.cov_importance_test` of such a response (R's `cov_importance_test()`, of the Brier score).
- `ExtendedModel#check_assumption_error_normality`: that test also for the regressions with additions to the sampler.
- `Plots.plot_y_vs_yhat` also takes a regression that is an `ExtendedModel`.
- `verbose: true` of `bart_machine_extended`, `bart_machine_ordinal` and `bart_machine_bcf` prints R's lines too.
- `BartMachine.bart_machine_load` and `from_bytes` also read the files of these models (kinds 30 to 36 of version 3).
- `response_transform: "log"` of `bart_machine`, `bart_machine_extended`, `bart_machine_cv` and `k_fold_cv`, as in R: a model of log(y) for a response above 0 that predicts on
  the scale of y. It is an `ExtendedModel` (`log_response?`).
- `bart_machine_cv` with `verbose: true` also prints the messages of the model that it builds, after the chosen setting, as R.
- R's messages and warnings: `verbose: true` (off by default) of `bart_machine`, `bart_machine_multiclass`, `bart_machine_arr` and `bart_machine_cv` prints R's lines before a model is
  built to `$stdout`; of the predictions of every kind of model it warns (`warn`) of columns and levels that the training data did not have; of
  `var_selection_by_permute` and `var_selection_by_permute_cv` of too few permutations. The models built on the fits take it and print nothing when they are fitted, as R.
- `BartMachine.bart_machine_cv` (R's `bartMachineCV()`): the model with the setting that cross-validates best, with `cv_stats`, the folds and, for
  `search: "random"`, `"halving"` or `"bayesopt"`, `cv_trials`; for three or more classes too. `BartMachine.var_selection_by_permute_cv` (R's
  `var_selection_by_permute_cv()`).
- `loss_function: "rmse"` (the default) and `"log_density"` for regressions in `k_fold_cv` and `bart_machine_cv`: the latter is minus the mean log predictive density of the held-out
  responses (`errors["log_density"]`, `pointwise_log_density`). Both cross-validate heteroskedastic models: `heteroskedastic: true` with `num_variance_trees:`, and
  `heteroskedastic_cvs: [false, true]` of `bart_machine_cv` compares them with the others; `FitCV#model` is then an `ExtendedModel` if a heteroskedastic setting is chosen.
- `BartMachine.k_fold_cv` is R's `k_fold_cv()` now: its result also has the `folds`, R's `errors` (with a `ConfusionMatrix` for a classification),
  `oos_error` by the chosen `loss_function:` (new, `"brier"` by default, with `prob_rule_class:`) and `best`, the number of the best point. **Changed:** without
  `num_chains:`, the folds' models of a regression have one chain, as in R (they had one per thread), so the predictions of such a call differ.
- `Model#get_var_counts_over_chain(type:)` and `#get_var_props_over_chain(type:)`: the trees that use a feature instead of its splits;
  `#split_probabilities` and `#split_concentrations` of the sparse prior; `#get_projection_weights(..., regression_kludge: true, y:)`;
  `MulticlassModel#bart_machine_convergence_diagnostics`, with R's text.
- `ExtendedModel#bart_machine_convergence_diagnostics`, as R's: f(x) is that of the whole model, with the linear part and the random intercepts, not of its `trees` alone.
- `BartMachine.linearity_test`'s null draws are sign flips of the leverage-scaled residuals, re-projected (R 2.3.0's), not permutations: the
  test keeps its level under heteroskedastic noise. The engine does it (`bart::linearity_test`); `ols_residuals` is unchanged.
- Indexes are from 0 everywhere, as Ruby's (README, "Indexing"): `bart_machine_convergence_diagnostics(rows:)` takes rows from 0 and its results `row`,
  `rows` and `chains_f` are from 0 (they were from 1, as R's; the printed text still numbers rows from 1), and `k_fold_cv(folds_vec:)` takes
  folds 0, ..., `k_folds` - 1 (was 1, ..., `k_folds`). `extract_raw_node_data` and `leaves` were and are from 0.
- `record_time`, the position in the grid `times` of each person-time record (`fit_results` of the survival, competing-risks and
  recurrent-event models, and `RecurrentModel#predict`), is from 0 like every other index (was from 1, as the C interface's): `times[record_time]`.
- Argument names follow R's 2.1.0 scheme: `conf_level:` (was `coverage:`) in the intervals, plots and wrapper models (and
  `WrapperModel#conf_level`, was `#coverage`), `num_draws_per_row:` (was `draws_per_row:`), `num_trees` in `rmse_by_num_trees` (the
  positional list; the result's member is `tree_counts`), and `prob_rule_class:` in `predict_class` (was `threshold:`).
- `Model#summary(labels: nil, prob_rule_class: 0.5)`, and `to_s`, so `puts model` prints R's `summary()` / `print()` of a model, line for line, from the
  engine (`inspect` stays one line). The vignette shows it for R's summaries.
- `WrapperModel#summary`: R's `print()` of the models built on the fits (causal, survival, competing risks, recurrent events, hurdle), and
  `MulticlassModel#summary`: R's `summary()` / `print()` of a multiclass model, line for line, from the engine; `puts model` prints them.
- `BartMachine.bart_machine_arr(x, y, num_models = 10, ...)`: R's `bartMachineArr(bartMachine(x, y, ...), R = num_models)`, the fit and the engine's
  replicates, bit for bit; with `predict_bart_machine_arr` R's `predict_bartMachineArr`. The vignette now has R's "Averaging Several Models".
- `BartMachine.predict_bart_machine_arr(models, x)`: the average of the predictions of several models, by the engine (R's `predict()` of a
  `bartMachineArr`).
- `BartMachine.regression_errors` and `BartMachine.classification_errors`: the errors of predictions as R computes them (L1, L2, RMSE, pseudo
  R^2; the counts, misclassification, Brier score and log loss, with `prob_rule_class:`), by the engine, so they have R's bits. The vignette and guide use them.
- The averages that R also shows are the engine's (`bart_reduce`), so they have R's bits: the mean shares of `investigate_var_importance`
  (an internal helper over the engine's sums and means, not a public method). The vignette's partial-dependence prices use it too.
- The groups of the interaction constraints of the models built on the fits may name the columns that a model adds (`treatment`,
  `propensity_score`, `time`, `num_previous`, `time_since`), as R's do, or number them after the covariates.

- Classification with three or more classes: `BartMachine.bart_machine` makes a `MulticlassModel` when y has more than two classes (as R's `bartMachine()`),
  and `bart_machine_multiclass` with `multiclass_method:` (`probit_independent`, the default; `sequential`, `probit`), `class_order:`, `reference_class:`,
  `gamma_variance:`, `phi_df:`, `phi_scale:`, `num_mc:`; probabilities, their draws and intervals, `predict_class`, `fit_results`, `errors`,
  `covariances`, Marshal. The file holds the labels of the classes.
- `Model#bart_machine_convergence_diagnostics(x = nil, num_rows:, rows:, rhat_threshold: 1.01, geweke_frac1: 0.1, geweke_frac2: 0.5, geweke_z_threshold: 1.96)`:
  R's `bart_machine_convergence_diagnostics()` (R-hat, bulk and tail ESS, Geweke z of sigma^2, k, the number of leaves and f(x) at rows of the
  training data, rows numbered from 1 as in R), a `ConvergenceDiagnostics` whose `to_s` / `text(max_rows_shown: 10)` is R's `print()`.
- `stop_alpha:` in `cov_importance_test` (R's early stop, the sequential p-value of Besag and Clifford); `BartMachine.linearity_test(x, y)` (R's
  `linearity_test()`), `BartMachine.ols_residuals(x, y)` and `BartMachine.dummify_data(x, **options)` (R's `dummify_data()`: the matrix and the
  names of its features).
- The nodes: `Model#leaves(x)`, `#node_prediction_training_data_indices(x_train, x_new = nil)` (R's `node_prediction_training_data_indices()`), `#get_projection_weights(x_train,
  x_new = nil)` (R's `get_projection_weights()`) and `#extract_raw_node_data(g = 0, x_train = nil)` (R's `extract_raw_node_data()`, `g` from 0), with
  the option `keep_leaf_y_avg:` (the posterior means of the leaves; it changes no draw).
- `sample_k:` takes -1 (the engine's new default: for classification only), 0 or 1 as well as true and false; `sparse` is on by default (engine 2.3.0).
- `sparse:` takes -1, 0 or 1 as well as true and false and is -1 by default, which means the default of the model: the sparse prior is on, but off for
  `bart_machine_causal`, whose small average effects it shrinks (engine 2.3.0).

- The models built on the fits of bartMachine 2.3.0: `BartMachine.bart_machine_causal`, `bart_machine_survival`, `bart_machine_competing_risks`, `bart_machine_recurrent` and
  `bart_machine_hurdle`, with every option of `bart_machine` and of the engine's wrapper options, progress and interrupts; `CausalModel`, `SurvivalModel` (also
  competing risks), `RecurrentModel` and `HurdleModel` with `predict`, `bart_machine_hazard_ratio`, `summary`, `summary_values`, `fit_results`, `estimates`, `bart_machine_save`, `to_bytes`
  and Marshal. Results are Hashes under R's names. Their files are version 3 of the model file, which R reads too.
- `BartMachine.bart_machine_load` and `from_bytes` return the class of a file's kind.
- `Model#bart_machine_save` and `#to_bytes` take `version:`: 2, the default, writes compact trees; 1 the layout of bartMachine 2.2. Files of both versions load.

The first version, on the engine of bartMachine 2.2.0.

- `BartMachine.bart_machine` for regression and classification with every option of the engine, a progress function, and stopping by Ctrl+C, `Timeout` and
  `Thread#raise`.
- Data as a Hash of columns or rows of numbers; factors from Strings and Symbols; missing values.
- Predictions, posterior draws, credible and prediction intervals, partial dependence.
- Draws of sigma^2, split counts, inclusion proportions, interaction counts, convergence diagnostics, the shapes of the trees and the record of
  the sampler.
- Models in the engine's file format, which every language reads, and through `Marshal`.
- Cross-validation over a grid or a list of points (which pairs nu with q as R's `nu_q_cvs`), the permutation test, variable selection, variable
  importance, interactions and the error by number of trees.
- The plots of the R package as `BartMachine::Figure`: PNG files, pixels, or a `ChunkyPNG::Image`.
- The vignette (`guide/vignette.md`), the counterpart of R's, with R's data, settings and seeds and the same numbers, checked by
  `guide/check_vignette.py`.
- The file of a classification of two classes holds the names of its classes, as text, so a loaded model has them. `bart_machine_load(path, classes:)` and `from_bytes` take names for files without
  them, such as those of bartMachine 2.2; names that contradict the file, also the same two in the other order, are an error. The version of the file is by default
  the one that holds all of the model (3 for a classification with names, else 2); versions 1 and 2 have no names.
