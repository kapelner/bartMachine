# Changes

## 2.3.0 (unreleased)

The first release, with the engine of bartMachine 2.3 and its model file. Versions follow the engine's major.minor: a 2.3.x package
holds the engine of 2.3 and gives the same results for a seed; the patch number is the package's own.

It has models for regression and classification with every option of the engine, from any table of Tables.jl or a matrix; predictions,
posterior draws, credible and prediction intervals, partial dependence; what is in a model (sigma^2, split and interaction counts, tree shapes, the
record of the sampler, convergence); saving and loading in the engine's format; cross-validation, permutation tests, variable selection, replicate
models; the plots of the R package, as pictures and as recipes for Plots.jl; progress functions, Ctrl+C and a flag to stop long calls.

Also: `cross_validate` takes a grid as a vector of its points (named tuples), for settings that go together, such as R's pairs of `nu`
and `q`; and the page Vignette of the manual, the counterpart of R's vignette, whose numbers are compared with R's while it is built.

Added since the first draft:

- The assumptions about the noise: `check_assumption_homoskedasticity(model, X)`, `check_assumption_independence(model; order, groups, coordinates)` and `check_assumption_error_normality(model)`
  (R's `check_assumption_*()`), of which the first and the last have R's plot as `figure`, unless `plot = false`; the numbers of R's `summary()`, `summary_values`; R's `tidy`, `glance` and, of a causal model, `augment`; `build_info` (R's
  `bart_machine_build_info()`); `verbose = true` of `fit_extended`, `fit_ordinal` and `fit_bcf` prints R's lines.
- Models of three or more classes: `partial_dependence` with `plot_partial_dependence(...; classes)` (R's `pd_plot()`), `var_importance` with
  `plot_var_importance` (R's `investigate_var_importance()`) and `permutation_test` (R's `cov_importance_test()`, of the Brier score).
- `check_assumption_error_normality` also takes the regressions with additions to the sampler, as in R.
- **Changed:** the defaults of `replicate_inclusion` and `replicate_interactions` (20 trees) and of `rmse_by_num_trees` (30% of the rows held out, 4 replicates, 5 to 200
  trees) are R's; `rmse_by_num_trees` has `in_sample` for the error on the training data, which was the default. `tidy` and `augment` also take a causal forest.
- Every index is from 1, as Julia indexes (README, "Indexing"): `node_table` and `leaves` now number trees, nodes, daughters and split
  features from 1 (the root is node 1; depth stays 0 at the root), and the `record_subject` of `fit_results` and `recurrent_events` is
  from 1. Samples, convergence rows and fold labels were already from 1.
- The vignette has R's section 6, "Models built on the fits" (causal effects, survival on `lung`, competing risks, recurrent events, hurdle, and
  prior weights, constraints and missing values), follows R's vignette of the 2.3.0 defaults, and is checked against its outputs.
- The models built on the existing fits, of the engine of bartMachine 2.3.0: `fit_causal`, `fit_survival`, `fit_competing_risks`, `fit_recurrent`
  and `fit_hurdle` (with `progress`, `stop` and Ctrl+C as for `fit`, every option of `bart_wrapper_options` as keywords, `default_wrapper_options()`);
  `BartWrapperModel` with `model_summary`, `fit_results`, `causal_effects`, `event_curves`, `hazard_ratio`, `recurrent_events` and
  `hurdle_predictions`, whose results are `NamedTuple`s of vectors and matrices by R's names; `bytes`, `write`, `read` (version 3 of the model file).
  Interaction groups may name the columns that these models add (`"time"`, `"treatment"`, ...).
- Multiclass classification: `fit(BartModel, X, y)` with more than two classes gives a `BartMulticlassModel`, as R's `bartMachine()`;
  `fit(BartMulticlassModel, X, y; method, class_order, reference_class, ...)` (`default_multiclass_options()`); `class_probabilities` (mean, or
  every draw), `credible_intervals`, `predict_classes`, `fit_results`, `classification_errors`, `covariances`, `class_order`, `reference_class`;
  the file holds the class labels.
- `load_model(path)` reads a model file of any kind; `kind_of(path or bytes)` and `kind(model)` name it.
- `bytes(model; version = 1)`: the layout of bartMachine 2.2. `bytes(model)` and `write` now give version 2 (the compact trees); files of version 1
  still load.
- The option `sample_k` is `nothing` by default: the engine's default, which now samples k for classification only. The other defaults are the
  engine's too (`sparse` is now on by default).
- `average_prediction(models, X)`: the average of the predictions of several models, as R's `predict()` of a `bartMachineArr`, bit for bit (the
  engine's `bart_average_prediction`); the vignette's "averaging several models" uses it.
- `replicates(X, y, num_models; ...)` and `fit_array(X, y, num_models = 10; ...)`: R's `bartMachineArr`, bit for bit (the engine's
  `bart_replicates`); the vignette's "averaging several models" now gives R's models.
- `summary_text(model; classes, prob_rule)`: R's `summary()` / `print()` of a model, line for line (the engine's `bart_summary`); the REPL shows
  it for a model (`show` with `MIME"text/plain"`), while `print` and `show(io, model)` stay one line; `num_rows(model)`. The vignette prints the
  summaries with it. Also for a `BartWrapperModel` (R's `print()` of causal, survival, competing risks, recurrent and hurdle models) and a
  `BartMulticlassModel`.
- Argument names follow R's 2.1.0 scheme: `conf_level` (was `coverage`, in every function and `default_wrapper_options()`),
  `num_draws_per_row`, `prob_rule` (`predict_classes`), `num_replicates` (`select_variables`, `replicate_inclusion`, `replicate_interactions` and
  its result), `holdout_share` (`rmse_by_num_trees`, whose result has `tree_counts`).
- `convergence_diagnostics(model, X; num_rows, rows, rhat_threshold, geweke_frac1, geweke_frac2, geweke_z_threshold, max_rows_shown)`: R's
  `bart_machine_convergence_diagnostics()`, numbers equal to R's, as a `ConvergenceDiagnostics` with `results` and `text` (R's `print()`, which the
  REPL shows) (the engine's `bart_convergence_diagnostics` and `bart_convergence_text`).
- `linearity_test(X, y; num_permutations, stop_alpha, options...)` (R's `linearity_test()`), the keyword `stop_alpha` of `permutation_test` (R's of
  `cov_importance_test()`; `permuted_fits` then holds the permutations done), `ols_residuals` and `permutation_stop_after` (the engine's
  `bart_ols_residuals`, `bart_permutation_test_ex` and `bart_permutation_stop_after`).
- The nodes of the trees, given the training data again: `node_table(model, X; sample)` (R's `extract_raw_node_data()`, `sample` from 1 as R's
  `g`), `projection_weights` (R's `get_projection_weights()`), `leaves` and `same_leaf` (R's `node_prediction_training_data_indices()`, an array
  rows × samples × trees × training rows of `Bool`); and `model_matrix(X; options...)` (R's `dummify_data()`, or with a model's options). The
  guide shows them, and the vignette now mirrors R's `linearity_test()` and its convergence diagnostics (the printed text and the table of the
  thinned model) with the API, compared with R's outputs.
- `cross_validate` is now R's `k_fold_cv()` (the engine's `bart_k_fold_cv`): besides `predictions` and `points` it returns the folds, R's errors by
  point (`L1`, `L2`, `rmse`, `pseudo_rsq`; or `classes`, `confusion_matrix`, `misclassification_error`, `brier_score`, `log_loss`), `oos_error` and
  `best`, with the keywords `loss` (`:brier` by default) and `prob_rule`. Changed: without `num_chains` a fold's model of a regression has one chain,
  as in R, instead of one per thread, so such predictions differ from before; with `num_chains` they are the same.
- `fit_cv(X, y; ...)`: R's `bartMachineCV()`, with a grid or a search (`search = :random`, `:halving`, `:bayesopt`), for regression, two classes and
  more; returns `model`, `cv_stats`, `folds` and `cv_trials`. `select_variables_cv(X, y; ...)`: R's `var_selection_by_permute_cv()`.
- `verbose = true` (off by default) prints R's messages (`fit`, `fit_array`, `fit_cv`) and gives R's warnings: features of new data that the training
  data did not have (every function that predicts at new data) and too few permutations (`select_variables`, `select_variables_cv`).
- `split_counts` and `inclusion_proportions` have `count_trees`; `split_probabilities` and `split_concentrations` of the sparse prior;
  `projection_weights` has `regression_kludge`. Changed: `inclusion_proportions` of a model without any split are `NaN`, as in R, not 0.
- `convergence_diagnostics` also of a `BartMulticlassModel`, with the class of every quantity and R's text.
- `linearity_test` calls the engine's `bart_linearity_test`, as R's now does: its null draws are sign flips of the least-squares residuals, each
  divided by sqrt(1 - its leverage), and the residuals of the same regression taken again, not permutations of the residuals, so it keeps its level
  under heteroskedastic noise. `y` is still the response; seeded p-values differ from before.
- `fit_extended(X, y; ...)` and `fit_ordinal(X, y, levels; ...)`:
  the models whose sampler does more than the trees, as R's `bartMachine()` with `linear_covariates`, `random_intercepts`, `censored` or `y_upper`,
  `heteroskedastic`, or an ordered factor (probit or cumulative cloglog): a `BartExtendedModel` with `extended_predictions` (also `predict`,
  `posterior`, the intervals, `class_probabilities`, `predict_classes`), `linear_part`, `cutpoints`, `aft_survival`, `tree_model`, `fit_results`, `summary_text`.
- Bayesian causal forests, R's `bart_machine_bcf()`: `fit_bcf(X, treatment, y; ...)` with `default_bcf_options()`: a `BartBcfModel` with `model_summary`,
  `fit_results`, `causal_effects`, `summary_text`. `load_model` reads these files too (kinds 30 to 35).
- `fit_cv` with `verbose = true` also prints what R prints of the model that it builds with the chosen setting.
