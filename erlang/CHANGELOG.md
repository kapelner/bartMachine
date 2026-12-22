# Changes

## 2.3.0 (unreleased)

The first release, with the engine of bartMachine 2.3 and its model file. Versions follow the engine's major.minor: a 2.3.x package
holds the engine of 2.3 and gives the same results for a seed; the patch number is the package's own.

It has models for regression and classification with every option of the engine; predictions, posterior draws, credible and prediction
intervals, partial dependence; what is in a model; saving and loading in the engine's format; cross-validation, permutation tests, variable
selection, replicate models; the plots of the R package as pixels and PNG files; progress messages, and flags that stop long calls.

Also: `cross_validate/3` takes a grid as a list of its points (`[#{nu => 3, q => 0.9}, ...]`), for settings that go together, such as R's pairs of
`nu` and `q`; and the guide `guides/vignette.md`, the counterpart of R's vignette, whose code is the test `bartmachine_vignette_tests`.

Added since the first draft:

- Multiclass models: `partial_dependence/4,5` (R's `pd_plot()`), `var_importance/1,2` (`investigate_var_importance()`) and `permutation_test/3`
  (`cov_importance_test()`, for a response of more than two classes), with their plots by `plot_partial_dependence/4`, `plot_var_importance/2` and
  `plot_permutation_test/2`. `check_assumption_error_normality/1` also of a regression of `fit_extended/3`.
- R's checks of the assumptions about the noise: `check_assumption_homoskedasticity/2,3`, `check_assumption_independence/2` and
  `check_assumption_error_normality/1,2`. The first and the last give R's plot as `figure` unless the option `plot` is `false`.
- `summary_values/1,2`, the list that R's `summary()` returns (plain, multiclass and extended models); `glance/1` and `tidy/1,2` of R's generics, `tidy/1,2`
  and `augment/2` of a causal model; `build_info/0` (`bart_machine_build_info()`).
- With `verbose => true`, `fit_extended/3`, `fit_ordinal/4` and `fit_bcf/4` print R's messages too.
- Every index is from 1, as Erlang counts (README, "Indexing"): `node_table/3` and `leaves/2` now number trees, nodes, daughters and split
  features from 1 (the root is node 1; depth stays 0 at the root), and the `record_subject` of `fit_results/1` and `recurrent_events/5` is from
  1. Samples, convergence rows and fold labels were already from 1.
- The vignette has R's section 6, "Models built on the fits" (causal effects, survival on `lung`, competing risks, recurrent events, hurdle, and
  prior weights, constraints and missing values), follows R's vignette of the 2.3.0 defaults, and is checked against its outputs.
- The models built on the existing fits, of the engine of bartMachine 2.3.0: `fit_causal/4`, `fit_survival/4`, `fit_competing_risks/4`,
  `fit_recurrent/4` and `fit_hurdle/3` (on dirty CPU schedulers, with `progress` and `stop`, and every option of `bart_wrapper_options` in the same
  map, `default_wrapper_options/0`); `wrapper_info/1`, `summary/1`, `fit_results/1`, `causal_effects/3`, `event_curves/3`, `hazard_ratio/4`,
  `recurrent_events/5` and `hurdle_predictions/3`, whose results are maps by R's names; saving and loading with `save/2`, `to_binary/1`
  (version 3 of the model file). Interaction groups may name the columns that these models add (`time`, `treatment`, ...).
- Multiclass classification: `fit/3` with more than two classes gives a multiclass model, as R's `bartMachine()`; `fit_multiclass/3` with the options
  of `default_multiclass_options/0`; `multiclass_info/1`, `class_probabilities/3` (mean and draws), `class_credible_intervals/3`,
  `predict_multiclass/2`, `multiclass_fit_results/1`, `multiclass_errors/3`, `multiclass_covariances/1`; the file holds the class labels.
- `load_any/1`, `from_binary_any/1`, `kind_of/1` and `kind/1`: model files of any kind.
- `to_binary/2` and `save/3`: version 1 (the layout of 2.2) or 2 of the model file. `save/2` now writes version 2 (the compact trees); files of version 1
  still load.
- The option `sample_k` is `undefined` by default: the engine's default, which now samples k for classification only. The other defaults are the
  engine's too (`sparse` is now on by default).
- `average_prediction/2,3`: the average of the predictions of several models, as R's `predict()` of a `bartMachineArr`, bit for bit (the engine's
  `bart_average_prediction`, on a dirty CPU scheduler); the vignette's "averaging several models" uses it.
- `replicates/4` and `fit_array/3,4`: R's `bartMachineArr`, bit for bit (the engine's `bart_replicates`, on a dirty CPU scheduler); the vignette's
  "averaging several models" now gives R's models.
- `summary/1,2` of a model and `print/1`: R's `summary()` / `print()`, line for line (the engine's `bart_summary`), with the options `classes`
  and `prob_rule`; `summary/1` of a model built on the fits still gives its results; `num_rows/1` (and `num_rows` in `info/1`). The vignette
  prints the summaries with them.
- Argument names follow R's 2.1.0 scheme: the options `conf_level` (was `coverage`, also of the models built on the fits),
  `num_draws_per_row`, `prob_rule` (`predict_classes/3`), `num_replicates` (`select_variables/3`, `replicate_inclusion/3`,
  `replicate_interactions/3` and its result) and `holdout_share` (`rmse_by_num_trees/3`). `summary/1` is always a model's summary text; the
  results of a model built on the fits are `wrapper_summary/1`.
- `summary/1` and `print/1` also take a model built on the fits (R's `print()` of it) and a multiclass model (R's `summary()`), line for line.
- `convergence_diagnostics/2,3`: R's `bart_machine_convergence_diagnostics()`, numbers equal to R's, with R's options (`num_rows`, `rows`,
  `rhat_threshold`, `geweke_frac1`, `geweke_frac2`, `geweke_z_threshold`) and `max_rows_shown` of its `print()`: `#{results, text}`;
  `print_convergence_diagnostics/1` prints the text (the engine's `bart_convergence_diagnostics` and `bart_convergence_text`).
- `linearity_test/3` (R's `linearity_test()`), the option `stop_alpha` of `permutation_test/3` (R's of `cov_importance_test()`),
  `ols_residuals/2` and `permutation_stop_after/2` (the engine's `bart_ols_residuals`, `bart_permutation_test_ex` and
  `bart_permutation_stop_after`).
- `linearity_test/3` draws its null by sign flips of the leverage-scaled residuals, re-projected on the design, as R's `linearity_test()` now
  does (the engine's `bart_linearity_test`), not by permuting the residuals, so it keeps its level under heteroskedastic noise.
- The nodes of the trees, given the training data again: `node_table/3` (R's `extract_raw_node_data()`, the sample from 1 as R's `g`),
  `projection_weights/3` (R's `get_projection_weights()`), `leaves/2` and `same_leaf/3` (R's `node_prediction_training_data_indices()`); and
  `model_matrix/1,2` (R's `dummify_data()`, or with a model's options). The NIF has `model_call/5` and `permutation_stop_after/2` for them.
- `cross_validate/3` is now R's `k_fold_cv()` (the engine's `bart_k_fold_cv`): besides `predictions` and `points` its map has the folds, R's errors by
  point (`l1`, `l2`, `rmse`, `pseudo_rsq`; or `classes`, `confusion_matrix`, `misclassification_error`, `brier_score`, `log_loss`), `oos_error` and
  `best`, with the options `loss` (`brier` by default) and `prob_rule`. Changed: without `num_chains` a fold's model of a regression has one chain, as
  in R, instead of one per thread, so such predictions differ from before; with `num_chains` they are the same.
- `fit_cv/3`: R's `bartMachineCV()`, with a grid or a search (`search => random`, `halving` or `bayesopt`), for regression, two classes and more:
  `#{model, cv_stats, folds, cv_trials}`. `select_variables_cv/3`: R's `var_selection_by_permute_cv()`.
- The option `verbose` (`false` by default) prints R's messages (`fit/3`, `fit_array/3,4`, `fit_multiclass/3`, `fit_cv/3`) and gives R's warnings
  through `logger`: features of new data that the training data did not have (every function that predicts at new data) and too few permutations
  (`select_variables/3`, `select_variables_cv/3`). `predict_multiclass/3` takes options.
- `split_counts/2` and `inclusion_proportions/2` with `count_trees`; `split_probabilities/1` and `split_concentrations/1` of the sparse prior;
  `projection_weights/4` with `regression_kludge`. Changed: `inclusion_proportions/1` of a model without any split gives `nan`, as in R, not 0.
- `convergence_diagnostics/2,3` also of a multiclass model, with the class of every quantity and R's text.
- `fit_extended/3` and `fit_ordinal/4`:
  the models whose sampler does more than the trees, as R's `bartMachine()` with `linear_covariates`, `random_intercepts`, `censored` or `y_upper`,
  `heteroskedastic`, or an ordered factor (probit or cumulative cloglog): `extended_info/1`, `extended_predictions/3`, `extended_classes/3`,
  `linear_part/1`, `cutpoints/1`, `aft_survival/4`, `extended_trees/1`, `extended_fit_results/1`.
- Bayesian causal forests, R's `bart_machine_bcf()`: `fit_bcf/4` with `default_bcf_options/0`, `bcf_info/1`, `bcf_summary/1`, `bcf_fit_results/1`,
  `bcf_effects/3`. `load_any/1`, `kind/1`, `summary/1`, `print/1`, `save/2` and `to_binary/1` take both (kinds 30 to 35 of the model file).
- `fit_cv/3` with `verbose => true` also prints what R prints of the model that it builds with the chosen setting.
