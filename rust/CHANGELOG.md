# Changes

## 2.3.0 (unreleased)

The first release, with the engine of bartMachine 2.3 and its model file. Versions follow the engine's major.minor: a 2.3.x package
holds the engine of 2.3 and gives the same results for a seed; the patch number is the package's own.

It has models for regression and classification with every option of the engine, predictions, posterior draws, credible and prediction
intervals, partial dependence, what is in a model (sigma^2, split and interaction counts, tree shapes, the record of the sampler, convergence),
saving and loading in the engine's format, cross-validation, permutation tests, variable selection, replicate models, the plots of the R package, progress
functions and a flag to stop long calls.

Also: `Grid::from_points`, a grid of its points, for settings that go together, such as R's pairs of `nu` and `q`; and the vignette
`docs/vignette.md` of the repository, the counterpart of R's, whose code is the test `tests/vignette.rs`.

Added since the first draft:

- Multiclass models: `MulticlassModel::partial_dependence` (R's `pd_plot()`), `MulticlassModel::var_importance` (`investigate_var_importance()`; a
  `MulticlassImportance`) and `Options::multiclass_permutation_test` (`cov_importance_test()`, also on `Run`), with `plot::multiclass_partial_dependence`,
  `plot::multiclass_var_importance` and `plot::multiclass_permutation_test`. `ExtendedModel::check_assumption_error_normality`.
- R's checks of the assumptions about the noise: `Model::check_assumption_homoskedasticity`, `Model::check_assumption_independence` and
  `Model::check_assumption_error_normality`, with `HomoskedasticityOptions`, `IndependenceOptions` and `NormalityOptions`, which give `AssumptionChecks`.
  The first and the last draw R's plot (`AssumptionChecks::figure`) unless the option `plot` is false.
- `summary_values`, the list that R's `summary()` returns (plain, multiclass and extended models); `glance` and `tidy` of R's generics, `tidy` and
  `augment` of a causal `WrapperModel`; `build_info` (`bart_machine_build_info()`).
- With `verbose`, `fit_extended`, `fit_ordinal` and `fit_bcf` print R's messages too.
- The models whose sampler does more than the trees: `Options::fit_extended` and `fit_ordinal` with `ExtendedOptions` (`linear_covariates`,
  `random_intercepts`, `censored` or `y_upper`, `heteroskedastic`, `num_variance_trees`, `ordinal_link`) give an `ExtendedModel` with `predict`,
  `predict_classes`, `linear_part`, `cutpoints`, `aft_survival` (R's `bart_machine_aft_survival()`), `trees` (the trees as a `Model`), `fit_results`,
  `summary` (R's text), saving and loading.
- Bayesian causal forests (R's `bart_machine_bcf()`): `Options::fit_bcf` with `BcfOptions` and given or estimated propensity scores, `Options::for_bcf` (the
  defaults of mu, which are not those of `Options::new`), and `BcfModel` with `summary`, `fit_results`, `effects` (R's `bcf_effects()`), `summary_text`.
- `load` and `from_bytes` also read the files of these models: `AnyModel::Extended`, `AnyModel::Bcf` and six more of `Kind`.
- `fit_cv` with `verbose` also prints the messages of the model that it builds, after the chosen setting, as R.
- R's messages and warnings, with the option `verbose` (off by default): fitting and `Options::fit_cv` print R's lines to the standard output, and
  the variable selection and the predictions of the models write R's warnings (too few permutations; columns and levels that the training data did not
  have) to the standard error. The texts themselves: `Options::fit_messages`, `permutations_warning` and `new_data_warning` of every kind of
  model; `set_verbose` of a model. The models built on the fits print nothing when they are fitted, as R.
- `Options::fit_cv`, `fit_multiclass_cv` and `fit_classes_cv` with `CvOptions` (R's `bartMachineCV()`): a `CvFit`, the model with the setting that
  cross-validates best, with `cv_stats`, the folds and, for `Search::Random`, `Halving` or `Bayesopt`, `cv_trials`. `Options::select_variables_cv`
  with `SelectionCv` (R's `var_selection_by_permute_cv()`).
- `Options::cross_validate` is R's `k_fold_cv()` now and gives a `CrossValidation`: the points, the predictions (it dereferences to their matrix, which
  it was before), the folds, R's errors, `oos_error` and `best`; `cross_validate_with` takes the `Loss` (Brier by default) and `prob_rule`.
  **Changed:** without `num_chains`, the folds' models of a regression have one chain, as in R (they had one per thread), so the predictions of
  such a call differ.
- `Model::tree_counts` and `tree_inclusion_proportions` (the trees that use a feature instead of its splits), `split_probabilities` and
  `split_concentrations` of the sparse prior, `scaled_projection_weights` (R's `regression_kludge`), and `MulticlassModel::convergence_diagnostics` with
  R's text. **Changed:** `inclusion_proportions` is the engine's, so the shares of a model without a split are NaN (were 0).
- Every index counts from 0, as Rust does (README, "Indexing"): `Folds::Given` takes the folds 0, ..., k - 1 (were 1, ..., k), and
  `ConvergenceOptions::rows` and the `row`, `rows` and `chains_f` of the convergence diagnostics' results count from 0 (were from 1, as R). The
  node table and `Model::leaves` were already from 0; their documentation now says so.
- `record_time`, the position in the grid of times of each person-time record (`WrapperModel::fit_results` of the survival, competing-risks
  and recurrent-event models, and `WrapperModel::recurrent`), counts from 0 like every other index (it counted from 1, as the C interface's).
- The vignette has R's section 6, "Models built on the fits" (causal effects, survival on `lung`, competing risks, recurrent events, hurdle, and
  prior weights, constraints and missing values), follows R's vignette of the 2.3.0 defaults, and is checked against its outputs.
- The models built on the existing fits, of the engine of bartMachine 2.3.0: `Options::fit_causal`, `fit_survival`, `fit_competing_risks`,
  `fit_recurrent` and `fit_hurdle` (also with a progress function, through `Options::progress`), with every option of `bart_wrapper_options` in
  `WrapperOptions`; `WrapperModel` with its summary, fit results, causal effects, event curves, hazard ratio, recurrent-event and hurdle
  predictions as `Results` (arrays by R's names), saving and loading (version 3 of the model file). Interaction groups may name the columns that
  these models add (`"time"`, `"treatment"`, ...).
- `bartmachine::load` and `bartmachine::from_bytes` read a model file of any kind and return an `AnyModel`; `Kind::of_file` and `Kind::of_bytes` tell the
  kind.
- `Model::save_version` and `Model::to_bytes_version`: version 1 (the layout of 2.2) or 2 of the model file. `save` now writes version 2 (the compact
  trees of the engine of 2.3.0); files of version 1 still load.
- Multiclass classification: `Options::fit_multiclass` with `MulticlassOptions` (method `ProbitIndependent` by default, as in R, `Probit` or
  `Sequential`, with class order, reference class and the probit's prior), `Options::fit_classes` (two labels: a classification `Model`, more: a
  `MulticlassModel`, as R's `bartMachine()`), `MulticlassModel` with probabilities, their draws, credible intervals, class predictions, fit results,
  errors and covariances, saving and loading with the class labels; `load` reads kinds 20-22 (`AnyModel::Multiclass`).
- `Options::sample_k` is an `Option<bool>`: `None` is the engine's default, which now samples k for classification only; the setter
  `sample_k(bool)` sets it. The other defaults are the engine's too (`sparse` is now on by default).
- `bartmachine-sys` declares the new functions of `bart.h` (`bart_save_version`, `bart_serialize_version`, `bart_fit_causal`, ...,
  `bart_wrapper_*`, `bart_kind_*`, `bart_results_*`).
- `average_prediction(&[&Model], &Table)`: the average of the predictions of several models, as R's `predict()` of a `bartMachineArr`, bit for
  bit (the engine's `bart_average_prediction`); the vignette's "averaging several models" uses it.
- `Options::replicates` and `Options::fit_array` (also on `Run`, with a progress function): R's `bartMachineArr`, bit for bit (the engine's
  `bart_replicates`); the vignette's "averaging several models" now gives R's models.
- `Model::summary` and `Model::summary_with`: R's `summary()` / `print()` of a model, line for line (the engine's `bart_summary`), with the
  classes of the model in the confusion matrix by default; `Model::num_rows`. `Debug` stays short. The vignette prints the summaries with them.
- `WrapperModel::summary_text` and `MulticlassModel::summary`: R's `print()` of the other kinds of models, line for line (the engine's
  `bart_wrapper_summary_text` and `bart_multiclass_summary`).
- `Model::convergence_diagnostics` with `ConvergenceOptions` (R's defaults: `num_rows` 50, `rows`, `rhat_threshold`, `geweke_frac1`,
  `geweke_frac2`, `geweke_z_threshold`): R's `bart_machine_convergence_diagnostics()`, numbers equal to R's, as `ConvergenceDiagnostics` with
  `results()`, `converged()` and `text(max_rows_shown)` (R's `print()`, also `Display`). The engine's `bart_convergence_diagnostics` and
  `bart_convergence_text`.
- `Options::linearity_test` (R's `linearity_test()`, with `stop_alpha`), `Options::permutation_test_with_stop` (R's `stop_alpha` of
  `cov_importance_test()`), `ols_residuals` and `permutation_stop_after`, also on `Run`. The engine's `bart_ols_residuals`,
  `bart_permutation_test_ex` and `bart_permutation_stop_after`.
- `Options::linearity_test` calls the engine's `bart_linearity_test`, as R's `linearity_test()` now does: its null draws are sign flips of the
  least-squares residuals, each divided by sqrt(1 - its leverage), and the residuals of the same regression taken again, not permutations of the
  residuals, so it keeps its level under heteroskedastic noise. `y` is still the response; seeded p-values differ from before.
- The nodes of the trees, given the training data again: `Model::node_table` (R's `extract_raw_node_data()`), `Model::projection_weights` (R's
  `get_projection_weights()`), `Model::leaves` and `Model::same_leaf` (R's `node_prediction_training_data_indices()`); and `model_matrix` (R's
  `dummify_data()`, or with a model's options). The guide shows them.
- Argument names follow R's 2.1.0 scheme: `conf_level` (was `coverage`, also `WrapperOptions::conf_level`), `num_draws_per_row`,
  `prob_rule` (`predict_classes`), `num_replicates` (`Selection`, `replicate_inclusion`, `replicate_interactions` and `ReplicateInteractions`),
  `tree_counts` and `holdout_share` (`rmse_by_num_trees`, `RmseByNumTrees::tree_counts`).
