# Changes

## 2.4.0 (unreleased)

The first release, with the engine of bartMachine 2.4 and its model file. Versions follow the engine's major.minor: a 2.4.x package
holds the engine of 2.4 and gives the same results for a seed; the patch number is the package's own.

It has models for regression and classification with every option of the engine, predictions, posterior draws, credible and prediction
intervals, partial dependence, what is in a model (sigma^2, split and interaction counts, tree shapes, the record of the sampler, convergence),
saving and loading in the engine's format, cross-validation, permutation tests, variable selection, replicate models, the plots of the R package, progress
functions and a flag to stop long calls.

Also: `Grid::from_points`, a grid of its points, for settings that go together, such as R's pairs of `nu` and `q`; and the vignette
`docs/vignette.md` of the repository, the counterpart of R's, whose code is the test `tests/vignette.rs`.

Added since the first draft:

- `SummarizePosteriorVia` (`Mean`, `Median` or `Mode`), R's `summarize_posterior_via`: whether the prediction of a regression is the mean (the default), the median or the mode of the
  posterior draws of a row, for `predict_via`, `bart_predict_for_test_data_via` and `Options::k_fold_cv_via`, whose errors are then those of these predictions. Use the median for a
  model of log(y) with heteroskedastic noise, of which a few extreme draws can make the mean far too large: `unreliable_means` of the results counts the rows where they
  do, and with `verbose` R's warning says so. The held-out errors of `summary_held_out` have both too.
- `bart_machine_bcf` imputes missing values of the covariates, also of new rows, from the other covariates (`BcfOptions::impute`, by default true), as in R.
- A covariate of numbers with the name of a column that the model adds (`time`, `treatment`, `propensity`, ...) is called `x_<name>` in the trees, with a warning on the standard error, as in R:
  `fit_warning` of the model gives the text. In `interaction_constraints` such a name is the covariate; the added column is given by its number.
- Models built in the background, R's `wait = FALSE`: every function that builds a model, `bart_machine_cv` and its relatives included, has one whose name ends in `_no_wait`
  (`Options::bart_machine_no_wait`, `bart_machine_multiclass_no_wait`, `bart_machine_causal_no_wait`, ...), which returns a `BartMachineBuild` at once. Its `bart_machine_progress`
  tells how far it is, with the convergence of the chains and the sampling error of the mean prediction so far (`bart_machine_progress_with(false)`: without them),
  `bart_machine_stop` ends it early with the draws that there are, and `bart_machine_wait` returns what the function without `_no_wait` returns.
- The summary has R's line on the sampling error of the mean prediction, a share of the variance of the response, for a model of two chains or more, and `summary_values` has the number, `sampling_error`.
- The convergence diagnostics of a model with random intercepts also check the variance between the groups, as R's: `tau_sq` in the text, quantity 5 in the results.
- R's checks of fitted models: `check_calibration`, `log_predictive_density`, `check_posterior_predictive` (with functions of yours, `Statistic::function`),
  `check_survival_predictions`, `check_causal_assumptions`, `check_systematic_error_regions` and `check_extrapolation`, methods of the kinds of model that each is for, with a
  struct of options each (`CalibrationOptions`, ...). The results have R's tables, print as R prints them (`text(digits)` for other digits) and have R's figures, which
  `plot::check_calibration` and its relatives draw again. The training data are `&table`, or `None` where the options have new data.
- The check of the calibration also shows whether the 90% prediction intervals (`coverage_level`) hold for small and for large predictions: `coverage_by_prediction`, their coverage in
  4 groups (`num_groups`) by the size of the held-out prediction, below the tests in the text and in the plot, and a test, `coverage`, of whether it differs between them.
- `WrapperOptions::sparse_covariates_only` for `bart_machine_causal`, as in R: the sparse prior for the covariates, but not for the treatment and the propensity score, whose small effects it would shrink. For observational studies
  with a numeric response and many covariates of which few matter; off by default.
- Quantile BART, as in R: the option `quantile`, a probability strictly between 0 and 1, makes a regression of that quantile of the response instead of its mean, alone or with linear
  covariates and random intercepts. `k` is then 5 unless it is given. The errors, also of `bart_predict_for_test_data` and `k_fold_cv`, are the check loss, the pseudo-R^1 and the share of
  the responses at most their predictions (`QuantileErrors`); there are credible but no prediction intervals.
- Cross-validation of the noise of a regression, as R's `loss_function = "log_density"` and `heteroskedastic_cvs`: `Loss::Rmse` and `Loss::LogDensity` (minus the mean log
  predictive density of the held-out responses; `log_density` and `pointwise_log_density` of `CrossValidation`), `heteroskedastic_cvs`, `heteroskedastic` and
  `num_variance_trees` of `CvOptions`, `Options::k_fold_cv_extended`, and `Options::bart_machine_regression_cv`, whose model is an `AnyModel::Plain` or, if the best one
  is heteroskedastic, an `AnyModel::Extended`.
- `variance_prior_sd` of `ExtendedOptions` and `CvOptions`, as R's `variance_prior_sd`: how much the standard deviation s(x) of heteroskedastic noise may vary a priori, the prior standard deviation of
  log s²(x) (1.5). With a probability of about 95% s(x) is a priori within a factor of its exponential of the prior estimate of sigma. The default changes nothing.
- `Options::k` is now an `Option<f64>`, `None` unless it is given: the engine then takes 2, or 5 with a quantile, so models without one are the same as before. Code that reads it as a number has to
  allow for that.
- `Options::nonparametric_errors` with `ErrorPrior`, as in R: the errors of a regression are a Dirichlet-process mixture of normals instead of normal, for
  `bart_machine_extended`. The prediction intervals of the `ExtendedModel` (`has_nonparametric_errors`) are those of the mixture, `get_error_density` gives its density, and
  its file has a kind of its own (38, `Kind::NonparametricErrors`).
- `Options::bart_machine_count` (R's `bart_machine_count()`): Poisson and negative binomial regression of counts with log-linear BART (Murray 2021), with exposures; its predictions have the
  expected count with its interval, the exact prediction interval of a new count and the probability of a zero. The multiclass method `MulticlassMethod::Logit`: multinomial logistic
  regression. Model files of both, as R's.
- `rhat` of the summary's text and numbers and of glance is, as in R, the largest split R-hat of f(x) at 50 training rows (`f(x)`, the whole one with a linear part or random intercepts); NaN
  (missing) for a model from a file. `summary_held_out(new_data, new_y, ...)`, whose `HeldOutSummary` has R's text and list: also the errors at test data (RMSE and
  coverage of the 95% prediction intervals, or the share misclassified and the Brier score), R's `summary(new_data = , new_y = )`.
- Tuning, tests, importance and selection for ordinal responses, also with linear covariates and random intercepts: `Options::k_fold_cv_ordinal`, `bart_machine_ordinal_cv`,
  `cov_importance_test_ordinal`, `investigate_var_importance_ordinal`, `interaction_investigator_ordinal`, `var_selection_by_permute_ordinal`,
  `var_selection_by_permute_cv_ordinal`, `ExtendedModel::pd_plot` and `plot::cov_importance_test_ordinal`. The loss is the ranked probability score
  (`Loss::RankedProbability`). `Loss::Default` is new and the default: R's loss of the kind of response, which for two or more classes is the Brier score as before.
- The functions have R's names: `Options::bart_machine`, `Options::k_fold_cv`, `Options::var_selection_by_permute`, `Model::calc_credible_intervals`, ..., and so have
  the arguments. `pd_plot` gives the values and the figure, `Model::plot_convergence_diagnostics` R's four figures (`ConvergencePlots`), and `CountType` is R's
  `type`. `Model`, `WrapperModel` and the others are made of an `AnyModel` by `try_from`.
- `bart_predict_for_test_data` of a `Model` and a `MulticlassModel` (R's `bart_predict_for_test_data()`): predictions with their errors, with
  `Response::test_classes` for the classes of new data; and `ExtendedModel::bart_machine_get_sd_posterior` (R's `bart_machine_get_sd_posterior()`): the draws of the
  standard deviation of unequal noise.
- Multiclass models: `MulticlassModel::pd_plot` (R's `pd_plot()`), `MulticlassModel::investigate_var_importance` (`investigate_var_importance()`; a
  `MulticlassImportance`) and `Options::cov_importance_test_multiclass` (`cov_importance_test()`, also on `Run`), with the figure of `pd_plot`,
  `plot::investigate_var_importance_multiclass` and `plot::cov_importance_test_multiclass`. `ExtendedModel::check_assumption_error_normality`.
- R's checks of the assumptions about the noise: `Model::check_assumption_homoskedasticity`, `Model::check_assumption_independence` and
  `Model::check_assumption_error_normality`, with `HomoskedasticityOptions`, `IndependenceOptions` and `NormalityOptions`, which give `AssumptionChecks`.
  The first and the last draw R's plot (`AssumptionChecks::figure`) unless the option `plot` is false.
- `summary_values`, the list that R's `summary()` returns (plain, multiclass and extended models); `glance` and `tidy` of R's generics, `tidy` and
  `augment` of a causal `WrapperModel`; `bart_machine_build_info`.
- Prediction on a GPU by NVIDIA, AMD, Intel or Apple (R's functions of these names): `set_bart_machine_gpu` chooses it, `bart_machine_gpu_status` says what is used
  and why, `bart_machine_gpu_devices` lists the GPUs. Off by default; it needs a library that is built separately (`gpu/README.md` in the repository).
- With `verbose`, `bart_machine_extended`, `bart_machine_ordinal` and `bart_machine_bcf` print R's messages too.
- The models whose sampler does more than the trees: `Options::bart_machine_extended` and `bart_machine_ordinal` with `ExtendedOptions` (`linear_covariates`,
  `random_intercepts`, `censored` or `y_upper`, `heteroskedastic`, `num_variance_trees`, `ordinal_link`) give an `ExtendedModel` with `predict`,
  `predict_class`, `get_linear_part`, `get_cutpoints`, `bart_machine_aft_survival` (R's `bart_machine_aft_survival()`), `trees` (the trees as a `Model`), `fit_results`,
  `summary` (R's text), saving and loading.
- The option `response_transform` (R's): `ResponseTransform::Log` makes `Options::bart_machine_extended` fit the logarithm of a response above 0 and predict on the scale
  of the response; `Options::k_fold_cv` takes it too, and `Options::bart_machine_extended_cv` is `bart_machine_cv` for it. `ExtendedModel::is_log_response`
  and `Kind::LogResponse`.
- Bayesian causal forests (R's `bart_machine_bcf()`): `Options::bart_machine_bcf` with `BcfOptions` and given or estimated propensity scores, `Options::for_bcf` (the
  defaults of mu, which are not those of `Options::new`), and `BcfModel` with `summary_values`, `fit_results`, `bcf_effects`, `summary` (R's text).
- `bart_machine_load` and `from_bytes` also read the files of these models: `AnyModel::Extended`, `AnyModel::Bcf` and six more of `Kind`.
- `bart_machine_cv` with `verbose` also prints the messages of the model that it builds, after the chosen setting, as R.
- R's messages and warnings, with the option `verbose` (off by default): fitting and `Options::bart_machine_cv` print R's lines to the standard output, and
  the variable selection and the predictions of the models write R's warnings (too few permutations; columns and levels that the training data did not
  have) to the standard error. The texts themselves: `Options::fit_messages`, `permutations_warning` and `new_data_warning` of every kind of
  model; `set_verbose` of a model. The models built on the fits print nothing when they are fitted, as R.
- `Options::bart_machine_cv`, `bart_machine_multiclass_cv` and `bart_machine_classes_cv` with `CvOptions` (R's `bartMachineCV()`): a `CvFit`, the model with the setting that
  cross-validates best, with `cv_stats`, the folds and, for `Search::Random`, `Halving` or `Bayesopt`, `cv_trials`. `Options::var_selection_by_permute_cv`
  with `SelectionCv` (R's `var_selection_by_permute_cv()`).
- `Options::k_fold_cv` is R's `k_fold_cv()` now and gives a `CrossValidation`: the points, the predictions (it dereferences to their matrix, which
  it was before), the folds, R's errors, `oos_error` and `best`; `k_fold_cv_with` takes the `loss_function` (Brier by default) and `prob_rule_class`.
  **Changed:** without `num_chains`, the folds' models of a regression have one chain, as in R (they had one per thread), so the predictions of
  such a call differ.
- `Model::get_var_counts_over_chain` and `get_var_props_over_chain` with `CountType::Trees` (the trees that use a feature instead of its splits), `split_probabilities` and
  `split_concentrations` of the sparse prior, `get_projection_weights` with `y` (R's `regression_kludge`), and `MulticlassModel::bart_machine_convergence_diagnostics` with
  R's text. **Changed:** `get_var_props_over_chain` is the engine's, so the shares of a model without a split are NaN (were 0).
- `ExtendedModel::bart_machine_convergence_diagnostics`, as R's: f(x) is that of the whole model, with the linear part and the random intercepts, not of its `trees` alone.
- Every index counts from 0, as Rust does (README, "Indexing"): `Folds::FoldsVec` takes the folds 0, ..., k - 1 (were 1, ..., k), and
  `ConvergenceOptions::rows` and the `row`, `rows` and `chains_f` of the convergence diagnostics' results count from 0 (were from 1, as R). The
  node table and `Model::leaves` were already from 0; their documentation now says so.
- `record_time`, the position in the grid of times of each person-time record (`WrapperModel::fit_results` of the survival, competing-risks
  and recurrent-event models, and `WrapperModel::predict_recurrent`), counts from 0 like every other index (it counted from 1, as the C interface's).
- The vignette has R's section 6, "Models built on the fits" (causal effects, survival on `lung`, competing risks, recurrent events, hurdle, and
  prior weights, constraints and missing values), follows R's vignette of the 2.3.0 defaults, and is checked against its outputs.
- The models built on the existing fits, of the engine of bartMachine 2.3.0: `Options::bart_machine_causal`, `bart_machine_survival`, `bart_machine_competing_risks`,
  `bart_machine_recurrent` and `bart_machine_hurdle` (also with a progress function, through `Options::progress`), with every option of `bart_wrapper_options` in
  `WrapperOptions`; `WrapperModel` with its summary, fit results, causal effects, event curves, hazard ratio, recurrent-event and hurdle
  predictions as `Results` (arrays by R's names), saving and loading (version 3 of the model file). Interaction groups may name the columns that
  these models add (`"time"`, `"treatment"`, ...).
- `bartmachine::bart_machine_load` and `bartmachine::from_bytes` read a model file of any kind and return an `AnyModel`; `Kind::of_file` and `Kind::of_bytes` tell the
  kind.
- `Model::save_version` and `Model::to_bytes_version`: version 1 (the layout of 2.2) or 2 of the model file. `bart_machine_save` now writes version 2 (the compact
  trees of the engine of 2.3.0); files of version 1 still load.
- Multiclass classification: `Options::bart_machine_multiclass` with `MulticlassOptions` (method `ProbitIndependent` by default, as in R, `Probit` or
  `Sequential`, with class order, reference class and the probit's prior), `Options::bart_machine_classes` (two labels: a classification `Model`, more: a
  `MulticlassModel`, as R's `bartMachine()`), `MulticlassModel` with probabilities, their draws, credible intervals, class predictions, fit results,
  errors and covariances, saving and loading with the class labels; `bart_machine_load` reads kinds 20-22 (`AnyModel::Multiclass`).
- `Options::sample_k` is an `Option<bool>`: `None` is the engine's default, which now samples k for classification only; the setter
  `sample_k(bool)` sets it. The other defaults are the engine's too (`sparse` is now on by default).
- `Options::sparse` is an `Option<bool>` (the setter `sparse(bool)` sets it), `None` by default, which means the default of the model: the sparse prior is on, but off for
  `bart_machine_causal`, whose small average effects it shrinks (engine 2.3.0).
- `bartmachine-sys` declares the new functions of `bart.h` (`bart_save_version`, `bart_serialize_version`, `bart_fit_causal`, ...,
  `bart_wrapper_*`, `bart_kind_*`, `bart_results_*`).
- `predict_bart_machine_arr(&[&Model], &Table)`: the average of the predictions of several models, as R's `predict()` of a `bartMachineArr`, bit for
  bit (the engine's `bart_average_prediction`); the vignette's "averaging several models" uses it.
- `Options::replicates` and `Options::bart_machine_arr` (also on `Run`, with a progress function): R's `bartMachineArr`, bit for bit (the engine's
  `bart_replicates`); the vignette's "averaging several models" now gives R's models.
- `Model::summary` and `Model::summary_with`: R's `summary()` / `print()` of a model, line for line (the engine's `bart_summary`), with the
  classes of the model in the confusion matrix by default; `Model::num_rows`. `Debug` stays short. The vignette prints the summaries with them.
- `WrapperModel::summary` and `MulticlassModel::summary`: R's `print()` of the other kinds of models, line for line (the engine's
  `bart_wrapper_summary_text` and `bart_multiclass_summary`).
- `Model::bart_machine_convergence_diagnostics` with `ConvergenceOptions` (R's defaults: `num_rows` 50, `rows`, `rhat_threshold`, `geweke_frac1`,
  `geweke_frac2`, `geweke_z_threshold`): R's `bart_machine_convergence_diagnostics()`, numbers equal to R's, as `ConvergenceDiagnostics` with
  `results()`, `converged()` and `text(max_rows_shown)` (R's `print()`, also `Display`). The engine's `bart_convergence_diagnostics` and
  `bart_convergence_text`.
- `Options::linearity_test` (R's `linearity_test()`, with `stop_alpha`), `Options::cov_importance_test` (with R's
  `stop_alpha`), `ols_residuals` and `permutation_stop_after`, also on `Run`. The engine's `bart_ols_residuals`,
  `bart_permutation_test_ex` and `bart_permutation_stop_after`.
- `Options::linearity_test` calls the engine's `bart_linearity_test`, as R's `linearity_test()` now does: its null draws are sign flips of the
  least-squares residuals, each divided by sqrt(1 - its leverage), and the residuals of the same regression taken again, not permutations of the
  residuals, so it keeps its level under heteroskedastic noise. `y` is still the response; seeded p-values differ from before.
- The nodes of the trees, given the training data again: `Model::extract_raw_node_data` (R's `extract_raw_node_data()`), `Model::get_projection_weights` (R's
  `get_projection_weights()`), `Model::leaves` and `Model::node_prediction_training_data_indices` (R's `node_prediction_training_data_indices()`); and `dummify_data` (R's
  `dummify_data()`, or with a model's options). The guide shows them.
- Argument names follow R's 2.1.0 scheme: `conf_level` (was `coverage`, also `WrapperOptions::conf_level`), `num_draws_per_row`,
  `prob_rule_class` (`predict_class`), `num_replicates` (`Selection`, `investigate_var_importance`, `interaction_investigator` and `ReplicateInteractions`),
  `num_trees` and `holdout_share` (`rmse_by_num_trees`).
- The file of a classification of two classes holds the names of its classes, as text, so a loaded model has them. `Model::with_classes` takes names for files without
  them, such as those of bartMachine 2.2; names that contradict the file, also the same two in the other order, are an error. The version of the file is by default
  the one that holds all of the model (3 for a classification with names, else 2); versions 1 and 2 have no names.
