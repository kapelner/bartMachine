# Changelog

## 2.3.0 (unreleased)

The first release, with the engine of bartMachine 2.3 and its model file. Versions follow the engine's major.minor: every 2.3.x holds the
engine of 2.3, gives the same results for a given seed and reads and writes R 2.3's model file; the patch number is this package's own.

- The models whose sampler does more than the trees: `fit` takes R's `linear_covariates`, `random_intercepts`, `censored`, `y_upper`, `heteroskedastic`,
  `num_variance_trees` and `ordinal_link`, as do `fit_extended` and `fit_ordinal` (`link`). They give an `ExtendedModel` with `predict` (intervals, the
  standard deviation of the noise, class probabilities, draws), `predict_class`, `linear_part`, `cutpoints`, `aft_survival`, `trees`, R's `summary()`,
  `save`, `to_bytes` and pickle. **Changed:** an ordered pandas categorical with three or more categories makes an ordinal model in `fit`, as R's
  ordered factor does (it made a `MulticlassModel`; `fit_multiclass` still does), and `fit_cv` refuses it, as R's `bartMachineCV()`.
- Bayesian causal forests, R's `bart_machine_bcf()`: `fit_bcf`, with given or estimated propensity scores, and `BcfModel` with `estimates`,
  `summary()`, `fit_results()`, `predict` (R's `bcf_effects()`), R's `print()` text, `save`, `to_bytes` and pickle.
- The assumptions about the noise: `check_assumption_homoskedasticity(X)`, `check_assumption_independence(order=, groups=, coordinates=)` and `check_assumption_error_normality()` of a fitted
  regression (R's `check_assumption_*()`), which return an `AssumptionCheck` (`table`, `p_values`, `residuals`, `figure`). The first
  and the last draw R's plot with matplotlib, unless `plot=False`. **Removed:** `plot_error_assumptions` and `plots.error_assumptions`, which drew both plots.
- The numbers of R's `summary()` as a dict, `summary_values()` of plain, multiclass and extended models; R's `tidy()` and `glance()`; `tidy(conf_level)` and
  `augment(X, treatment)` of a `CausalModel` and a `BcfModel`; `build_info()` (R's `bart_machine_build_info()`).
- `plots.y_vs_yhat` also takes a regression that is an `ExtendedModel`, which has `plot_y_vs_yhat`.
- Models of three or more classes: `MulticlassModel.partial_dependence()` and `plot_partial_dependence()` (R's `pd_plot()`), `MulticlassModel.var_importance()`
  (R's `investigate_var_importance()`; a `MulticlassImportance`), and `permutation_test` of a response of three or more classes (R's `cov_importance_test()`).
- `ExtendedModel.check_assumption_error_normality()`: that test also for the regressions with additions to the sampler.
- `verbose=True` of `fit_extended`, `fit_ordinal` and `fit_bcf` prints R's lines too.
- `load` and `from_bytes` also read the files of these models (kinds 30 to 35).
- R's messages and warnings: `verbose=True` (off by default) of `fit`, `fit_multiclass`, `fit_array` and `fit_cv` prints R's lines before a model is
  built; of the predictions of every kind of model it warns (`warnings.warn`) of columns and levels that the training data did not have; of
  `select_variables` and `select_variables_cv` of too few permutations. `fit_causal` and the other models built on the fits take it and print nothing, as R.
- `fit_cv` (R's `bartMachineCV()`): the model with the setting that cross-validates best, with `cv_stats`, the folds and, for `search="random"`,
  `"halving"` or `"bayesopt"`, `cv_trials`; for three or more classes too. `select_variables_cv` (R's `var_selection_by_permute_cv()`).
- `cross_validate` is R's `k_fold_cv()` now: its result also has the `folds`, R's `errors`, `oos_error` by the chosen `loss` (new, `"brier"` by default,
  with `prob_rule`), the `best` point, and the confusion matrices of a classification. **Changed:** without `num_chains`, the folds' models of a
  regression have one chain, as in R (they had one per thread), so the predictions of such a call differ from before.
- `split_counts(count_trees=)` and `inclusion_proportions(count_trees=)`: the trees that use a feature instead of its splits;
  `split_probabilities()` and `split_concentrations()` of the sparse prior; `projection_weights(regression_kludge=True, y_train=)`;
  `MulticlassModel.convergence_diagnostics()`, with R's text.
- `linearity_test`'s null draws are sign flips of the leverage-scaled residuals, re-projected (R 2.3.0's), not permutations: the test keeps its
  level under heteroskedastic noise. The engine does it (`bart::linearity_test`); `ols_residuals` is unchanged.
- R's `bart_machine_convergence_diagnostics()`: `BartMachine.convergence_diagnostics(X, num_rows=, rows=, rhat_threshold=, geweke_frac1=,
  geweke_frac2=, geweke_z_threshold=)`, a `ConvergenceDiagnostics` whose `print()` / `text(max_rows_shown)` is R's text and whose `results` are
  R's numbers. `linearity_test(X, y, num_permutations=, stop_alpha=)` and `ols_residuals`; `permutation_test(..., stop_alpha=)` (R's early
  stop). The nodes: `leaves`, `same_leaf` (R's `node_prediction_training_data_indices()`), `projection_weights` (`get_projection_weights()`),
  `node_table` (`extract_raw_node_data()`), given the training data; `model_matrix` (`dummify_data()`); the option `keep_leaf_y_avg`.
- Indexes are from 0 everywhere, as Python's (README, "Indexing"): `convergence_diagnostics(rows=)` takes rows from 0 and its results `row`,
  `rows` and `chains_f` are from 0 (they were from 1, as R's; the printed text still numbers rows from 1), and `cross_validate(folds=)` takes
  folds 0, ..., `num_folds` - 1 (was 1, ..., `num_folds`). `node_table` and `leaves` were and are from 0.
- `record_time`, the position in the grid `times` of each person-time record (`fit_results()` of the survival, competing-risks and
  recurrent-event models, and `RecurrentModel.predict`), is from 0 like every other index (was from 1, as the C interface's): `times[record_time]`.
- Argument names follow R's 2.1.0 scheme: `conf_level` (was `coverage`) in the intervals, plots and wrapper models, `num_draws_per_row`
  (was `draws_per_row`), `num_replicates` in `select_variables` (was `num_for_average`), `tree_counts` (was `sizes`; the attribute of the
  result was `num_trees`) in `rmse_by_num_trees`, and `prob_rule` in `predict_class` (was `threshold`).
- `BartMachine.summary(labels=None, prob_rule=0.5)` and `print(model)`: R's `summary()` / `print()` of a model, line for line, from the engine
  (`repr` stays one line). The vignette shows it for R's summaries.
- `WrapperModel.summary_text()`: R's `print()` of the models built on the fits (causal, survival, competing risks, recurrent events, hurdle), and
  `MulticlassModel.summary()`: R's `summary()` / `print()` of a multiclass model, line for line, from the engine; `print(model)` shows them.
- `fit_array(X, y, num_models=10, ...)`: R's `bartMachineArr(bartMachine(X, y, ...), R = num_models)`, the fit and the engine's replicates, bit
  for bit; with `average_prediction` R's `predict_bartMachineArr`. The vignette now has R's "Averaging Several Models".
- `average_prediction(models, X)`: the average of the predictions of several models, by the engine (R's `predict()` of a `bartMachineArr`).
- `regression_errors` and `classification_errors`: the errors of predictions as R computes them (L1, L2, RMSE, pseudo R^2; the counts,
  misclassification, Brier score and log loss, with `prob_rule`), by the engine, so they have R's bits. The vignette's and the guide's errors use them.
- The averages that R also shows are the engine's (`bart_reduce`), so they have R's bits: the mean shares of `var_importance`. The
  vignette's average of the sigma^2 draws and its partial-dependence prices use it too (`bartmachine._core.reduce`).
- The groups of the interaction constraints of the models built on the fits may name the columns that a model adds (`treatment`,
  `propensity_score`, `time`, `num_previous`, `time_since`), as R's do, or number them after the covariates.

- Classification with three or more classes: `fit` makes a `MulticlassModel` when y has more than two classes (as R's `bartMachine()`), and
  `fit_multiclass` with `method` (`probit_independent`, the default; `sequential`, `probit`), `class_order`, `reference_class`, `gamma_variance`,
  `phi_df`, `phi_scale`, `num_mc`; probabilities, their draws and intervals, `predict_class`, `fit_results`, `errors`, `covariances`, pickle. The
  file holds the labels of the classes.
- `sample_k` takes -1 (the engine's new default: for classification only), 0 or 1 as well as booleans; `sparse` is on by default (engine 2.3.0).

- The models built on the fits of bartMachine 2.3.0: `fit_causal`, `fit_survival`, `fit_competing_risks`, `fit_recurrent` and `fit_hurdle`,
  with every option of `fit` and of the engine's wrapper options, progress and Ctrl+C; `CausalModel`, `SurvivalModel` (also competing risks),
  `RecurrentModel` and `HurdleModel` with `predict`, `hazard_ratio`, `summary()`, `fit_results()`, `estimates`, `save`, `to_bytes` and pickle.
  Results are dicts of NumPy arrays under R's names. Their files are version 3 of the model file, which R reads too.
- `load` and `from_bytes` return the class of a file's kind (they ask the engine for it).
- `save` and `to_bytes` take `version`: 2, the default, writes compact trees; 1 the layout of bartMachine 2.2. Files of both versions load.

The first version, on the engine of bartMachine 2.2.0.

- `bartmachine.fit` for regression and classification with every option of the engine, a progress function, and Ctrl+C.
- Data as NumPy arrays, pandas DataFrames or dicts of columns; factors from strings and categoricals; missing values.
- `BartMachine`: predictions, posterior draws, credible and prediction intervals, partial dependence, the draws of sigma^2, split counts,
  inclusion proportions, interaction counts, convergence diagnostics, the shapes of the trees and the record of the sampler.
- Models in the engine's file format, which every language reads, and through pickle.
- Cross-validation over a grid, the permutation test, variable selection, variable importance, interactions and the error by number of trees.
- The plots of the R package: with matplotlib (`plot_...`), or as `bartmachine.Figure` with PNG files and pixels from the engine.
- `bartmachine.sklearn.BartRegressor` and `BartClassifier`.
- Type hints (`py.typed`).
- `cross_validate` takes a grid as a list of points too, which can pair values as R's `nu_q_cvs` does.
- The vignette (`docs/vignette.ipynb`), the counterpart of R's, with the same numbers; `docs/check_vignette.py` compares them.
