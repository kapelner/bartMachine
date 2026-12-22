# Changelog

## 2.3.0 (unreleased)

The first release, with the engine of bartMachine 2.3 and its model file. Versions follow the engine's major.minor: every 2.3.x holds the
engine of 2.3, gives the same results for a given seed and reads and writes R 2.3's model file; the patch number is this package's own.

- The models whose sampler does more than the trees: `BartMachine.fit_extended` (`linear_covariates:`, `random_intercepts:`, `censored:` or `y_upper:`,
  `heteroskedastic:`, `num_variance_trees:`) and `fit_ordinal` (`ordinal_link:` probit or cloglog) give an `ExtendedModel` with `predict`,
  `predict_class`, `linear_part`, `cutpoints`, `aft_survival` (R's `bart_machine_aft_survival()`), `trees` (the trees as a `Model`), `fit_results`,
  `summary` (R's text), saving, loading and Marshal.
- Bayesian causal forests (R's `bart_machine_bcf()`): `BartMachine.fit_bcf` with given or estimated propensity scores, `default_bcf_options`, and
  `BcfModel` with `estimates`, `summary`, `fit_results`, `predict` (R's `bcf_effects()`), `summary_text`, saving, loading and Marshal.
- The assumptions about the noise: `Model#check_assumption_homoskedasticity(x)`, `#check_assumption_independence(order:, groups:, coordinates:)` and `#check_assumption_error_normality` (R's
  `check_assumption_*()`), which return an `AssumptionCheck` (`table`, `p_values`, `residuals`, and for the first and the last the
  `figure` of R's plot, unless `plot: false`). **Removed:** `Plots.error_assumptions`, which gave both plots.
- The numbers of R's `summary()`, `summary_values`, of plain, multiclass and extended models; R's `tidy` and `glance`; `CausalModel#tidy(conf_level:)` and
  `#augment(x, treatment)`, also of a `BcfModel`; `BartMachine.build_info` (R's `bart_machine_build_info()`).
- Models of three or more classes: `MulticlassModel#partial_dependence` and `Plots.partial_dependence` (R's `pd_plot()`), `MulticlassModel#var_importance` (R's
  `investigate_var_importance()`) and `BartMachine.permutation_test` of such a response (R's `cov_importance_test()`, of the Brier score).
- `ExtendedModel#check_assumption_error_normality`: that test also for the regressions with additions to the sampler.
- `Plots.y_vs_yhat` also takes a regression that is an `ExtendedModel`.
- `verbose: true` of `fit_extended`, `fit_ordinal` and `fit_bcf` prints R's lines too.
- `BartMachine.load` and `from_bytes` also read the files of these models (kinds 30 to 35 of version 3).
- `fit_cv` with `verbose: true` also prints the messages of the model that it builds, after the chosen setting, as R.
- R's messages and warnings: `verbose: true` (off by default) of `fit`, `fit_multiclass`, `fit_array` and `fit_cv` prints R's lines before a model is
  built to `$stdout`; of the predictions of every kind of model it warns (`warn`) of columns and levels that the training data did not have; of
  `select_variables` and `select_variables_cv` of too few permutations. The models built on the fits take it and print nothing when they are fitted, as R.
- `BartMachine.fit_cv` (R's `bartMachineCV()`): the model with the setting that cross-validates best, with `cv_stats`, the folds and, for
  `search: "random"`, `"halving"` or `"bayesopt"`, `cv_trials`; for three or more classes too. `BartMachine.select_variables_cv` (R's
  `var_selection_by_permute_cv()`).
- `BartMachine.cross_validate` is R's `k_fold_cv()` now: its result also has the `folds`, R's `errors` (with a `ConfusionMatrix` for a classification),
  `oos_error` by the chosen `loss:` (new, `"brier"` by default, with `prob_rule:`) and `best`, the number of the best point. **Changed:** without
  `num_chains:`, the folds' models of a regression have one chain, as in R (they had one per thread), so the predictions of such a call differ.
- `Model#split_counts(count_trees:)` and `#inclusion_proportions(count_trees:)`: the trees that use a feature instead of its splits;
  `#split_probabilities` and `#split_concentrations` of the sparse prior; `#projection_weights(..., regression_kludge: true, y:)`;
  `MulticlassModel#convergence_diagnostics`, with R's text.
- `BartMachine.linearity_test`'s null draws are sign flips of the leverage-scaled residuals, re-projected (R 2.3.0's), not permutations: the
  test keeps its level under heteroskedastic noise. The engine does it (`bart::linearity_test`); `ols_residuals` is unchanged.
- Indexes are from 0 everywhere, as Ruby's (README, "Indexing"): `convergence_diagnostics(rows:)` takes rows from 0 and its results `row`,
  `rows` and `chains_f` are from 0 (they were from 1, as R's; the printed text still numbers rows from 1), and `cross_validate(folds:)` takes
  folds 0, ..., `num_folds` - 1 (was 1, ..., `num_folds`). `node_table` and `leaves` were and are from 0.
- `record_time`, the position in the grid `times` of each person-time record (`fit_results` of the survival, competing-risks and
  recurrent-event models, and `RecurrentModel#predict`), is from 0 like every other index (was from 1, as the C interface's): `times[record_time]`.
- Argument names follow R's 2.1.0 scheme: `conf_level:` (was `coverage:`) in the intervals, plots and wrapper models (and
  `WrapperModel#conf_level`, was `#coverage`), `num_draws_per_row:` (was `draws_per_row:`), `tree_counts` in `rmse_by_num_trees` (the
  positional list and the result's member, was `num_trees`), and `prob_rule:` in `predict_class` (was `threshold:`).
- `Model#summary(labels: nil, prob_rule: 0.5)`, and `to_s`, so `puts model` prints R's `summary()` / `print()` of a model, line for line, from the
  engine (`inspect` stays one line). The vignette shows it for R's summaries.
- `WrapperModel#summary_text`: R's `print()` of the models built on the fits (causal, survival, competing risks, recurrent events, hurdle), and
  `MulticlassModel#summary`: R's `summary()` / `print()` of a multiclass model, line for line, from the engine; `puts model` prints them.
- `BartMachine.fit_array(x, y, num_models = 10, ...)`: R's `bartMachineArr(bartMachine(x, y, ...), R = num_models)`, the fit and the engine's
  replicates, bit for bit; with `average_prediction` R's `predict_bartMachineArr`. The vignette now has R's "Averaging Several Models".
- `BartMachine.average_prediction(models, x)`: the average of the predictions of several models, by the engine (R's `predict()` of a
  `bartMachineArr`).
- `BartMachine.regression_errors` and `BartMachine.classification_errors`: the errors of predictions as R computes them (L1, L2, RMSE, pseudo
  R^2; the counts, misclassification, Brier score and log loss, with `prob_rule:`), by the engine, so they have R's bits. The vignette and guide use them.
- The averages that R also shows are the engine's (`bart_reduce`), so they have R's bits: the mean shares of `var_importance`
  (an internal helper over the engine's sums and means, not a public method). The vignette's partial-dependence prices use it too.
- The groups of the interaction constraints of the models built on the fits may name the columns that a model adds (`treatment`,
  `propensity_score`, `time`, `num_previous`, `time_since`), as R's do, or number them after the covariates.

- Classification with three or more classes: `BartMachine.fit` makes a `MulticlassModel` when y has more than two classes (as R's `bartMachine()`),
  and `fit_multiclass` with `method:` (`probit_independent`, the default; `sequential`, `probit`), `class_order:`, `reference_class:`,
  `gamma_variance:`, `phi_df:`, `phi_scale:`, `num_mc:`; probabilities, their draws and intervals, `predict_class`, `fit_results`, `errors`,
  `covariances`, Marshal. The file holds the labels of the classes.
- `Model#convergence_diagnostics(x = nil, num_rows:, rows:, rhat_threshold: 1.01, geweke_frac1: 0.1, geweke_frac2: 0.5, geweke_z_threshold: 1.96)`:
  R's `bart_machine_convergence_diagnostics()` (R-hat, bulk and tail ESS, Geweke z of sigma^2, k, the number of leaves and f(x) at rows of the
  training data, rows numbered from 1 as in R), a `ConvergenceDiagnostics` whose `to_s` / `text(max_rows_shown: 10)` is R's `print()`.
- `stop_alpha:` in `permutation_test` (R's early stop, the sequential p-value of Besag and Clifford); `BartMachine.linearity_test(x, y)` (R's
  `linearity_test()`), `BartMachine.ols_residuals(x, y)` and `BartMachine.model_matrix(x, **options)` (R's `dummify_data()`: the matrix and the
  names of its features).
- The nodes: `Model#leaves(x)`, `#same_leaf(x_train, x_new = nil)` (R's `node_prediction_training_data_indices()`), `#projection_weights(x_train,
  x_new = nil)` (R's `get_projection_weights()`) and `#node_table(sample = 0, x_train = nil)` (R's `extract_raw_node_data()`, sample from 0), with
  the option `keep_leaf_y_avg:` (the posterior means of the leaves; it changes no draw).
- `sample_k:` takes -1 (the engine's new default: for classification only), 0 or 1 as well as true and false; `sparse` is on by default (engine 2.3.0).

- The models built on the fits of bartMachine 2.3.0: `BartMachine.fit_causal`, `fit_survival`, `fit_competing_risks`, `fit_recurrent` and
  `fit_hurdle`, with every option of `fit` and of the engine's wrapper options, progress and interrupts; `CausalModel`, `SurvivalModel` (also
  competing risks), `RecurrentModel` and `HurdleModel` with `predict`, `hazard_ratio`, `summary`, `fit_results`, `estimates`, `save`, `to_bytes`
  and Marshal. Results are Hashes under R's names. Their files are version 3 of the model file, which R reads too.
- `BartMachine.load` and `from_bytes` return the class of a file's kind.
- `Model#save` and `#to_bytes` take `version:`: 2, the default, writes compact trees; 1 the layout of bartMachine 2.2. Files of both versions load.

The first version, on the engine of bartMachine 2.2.0.

- `BartMachine.fit` for regression and classification with every option of the engine, a progress function, and stopping by Ctrl+C, `Timeout` and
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
