# Changelog

## 2.4.0 (unreleased)

The first release, with the engine of bartMachine 2.4 and its model file. Versions follow the engine's major.minor: every 2.4.x holds the
engine of 2.4, gives the same results for a given seed and reads and writes R 2.4's model file; the patch number is this package's own.

- `summarize_posterior_via` (`"mean"`, `"median"` or `"mode"`), as in R: whether the prediction of a regression is the mean (the default), the median or the mode of the
  posterior draws of a row, for `predict`, `bart_predict_for_test_data` and `k_fold_cv`, whose errors are then those of these predictions. Use the median for a
  model of log(y) with heteroskedastic noise, of which a few extreme draws can make the mean far too large: `unreliable_means` of the results counts the rows where they
  do, and a `RuntimeWarning` says so, always, as in R. The held-out errors of `summary` and `summary_values` have both too.
- Models built in the background, as in R: `wait=False` of all the functions that build a model (`bart_machine` and its relatives, `bart_machine_cv`, and those for causal effects, survival,
  competing risks, recurrent events, hurdle models and counts) returns a `BartMachineBuild` at once. Its `bart_machine_progress` tells how far it is, with the convergence of the chains and the
  sampling error of the mean prediction so far, `bart_machine_stop` ends it early with the draws that there are, and `bart_machine_wait` returns the model.
- `bart_machine_bcf` imputes missing values of the covariates, also of new rows, from the other covariates (`impute=True`, the default), as in R.
- A covariate of numbers with the name of a column that the model adds (`time`, `treatment`, `propensity`, ...) is called `x_<name>` in the trees, with a warning, as in R.
- `bart_machine_watch` of a `BartMachineBuild`, R's `bart_machine_watch()`: plots sigma^2 (or the number of leaves) of every chain with matplotlib while the model is built, and renews the plot
  every `time_delay_in_seconds` until the build has ended; with `None` it plots once.
- The summary has R's line on the sampling error of the mean prediction, a share of the variance of the response, for a model of two chains or more, and `summary_values()` has the number, `sampling_error`.
- The convergence diagnostics of a model with random intercepts also check the variance between the groups, as R's: `tau_sq` in the text, quantity 5 in the results.
- R's checks of fitted models, as methods of every kind of model: `check_calibration`, `log_predictive_density`, `check_posterior_predictive` (also with functions of one's own as
  statistics), `check_survival_predictions`, `check_causal_assumptions`, `check_systematic_error_regions` and `check_extrapolation`. They give R's numbers for the same seed, in a `ModelCheck` with R's
  tables as dicts of columns, its text (`print()`) and its plots, drawn with matplotlib or, without it, by the engine. The estimators of `bartmachine.sklearn` have those that fit them.
- The check of the calibration also shows whether the 90% prediction intervals (`coverage_level`) hold for small and for large predictions: `coverage_by_prediction`, their coverage in
  4 groups (`num_groups`) by the size of the held-out prediction, below the tests in the text and in the plot, and a test, `coverage`, of whether it differs between them.
- `sparse_covariates_only=True` for `bart_machine_causal`, as in R: the sparse prior for the covariates, but not for the treatment and the propensity score, whose small effects it would shrink. For observational studies
  with a numeric response and many covariates of which few matter; off by default.
- Quantile BART, as in R: the option `quantile`, a probability strictly between 0 and 1, makes a regression of that quantile of the response instead of its mean, alone or with linear
  covariates and random intercepts. `k` is then 5 unless it is given. The errors, also of `bart_predict_for_test_data` and `k_fold_cv`, are the check loss, the pseudo-R^1 and the share of
  the responses at most their predictions (`check_loss`, `PseudoR1`, `share_below`); there are credible but no prediction intervals.
- `nonparametric_errors=True` of `bart_machine` and `bart_machine_extended`, with `error_prior`, as in R: the errors of a regression are a Dirichlet-process mixture of normals
  instead of normal. It gives an `ExtendedModel` (`nonparametric_errors`) whose prediction intervals are those of the mixture, with `get_error_density`; its file has a
  kind of its own (38).
- `bart_machine_count` (R's `bart_machine_count()`): Poisson and negative binomial regression of counts with log-linear BART (Murray 2021), with exposures; its predictions have the
  expected count with its interval, the exact prediction interval of a new count and the probability of a zero. The multiclass method `logit`: multinomial logistic
  regression. Model files of both, as R's.
- `rhat` of the summary's text and numbers and of glance is, as in R, the largest split R-hat of f(x) at 50 training rows (`f(x)`, the whole one with a linear part or random intercepts); NaN
  (missing) for a model from a file. `summary(new_data=, new_y=)` and `summary_values(new_data=, new_y=)`: also the errors at test data (RMSE and
  coverage of the 95% prediction intervals, or the share misclassified and the Brier score), R's `summary(new_data = , new_y = )`.
- `print_tree_illustrations=True` of `bart_machine`, `bart_machine_extended`, `bart_machine_ordinal` and `bart_machine_cv`: R's option of
  this name, off by default, which draws the trees of the new model to PNG files in the working directory, a file per posterior sample (`BART_sample_00001.png`,
  ...), with R's nodes, rules and values.
- Tuning, tests, importance and selection for ordinal responses, also with linear covariates and random intercepts: `k_fold_cv`, `bart_machine_cv`,
  `cov_importance_test`, `investigate_var_importance`, `interaction_investigator`, `var_selection_by_permute` and `var_selection_by_permute_cv` take the `levels` of
  the response, or an ordered pandas categorical, with `ordinal_link`, `linear_covariates` and `random_intercepts`; `ExtendedModel.pd_plot`. The loss is
  the ranked probability score, `loss_function="rps"`, unless another is given.
- The models whose sampler does more than the trees: `bart_machine` takes R's `linear_covariates`, `random_intercepts`, `censored`, `y_upper`, `heteroskedastic`,
  `num_variance_trees` and `ordinal_link`, as do `bart_machine_extended` and `bart_machine_ordinal`. They give an `ExtendedModel` with `predict` (intervals, the
  standard deviation of the noise, class probabilities, draws), `predict_class`, `bart_machine_get_sd_posterior`, `get_linear_part`, `get_cutpoints`, `bart_machine_aft_survival`, `trees`, R's `summary()`,
  `bart_machine_save`, `to_bytes` and pickle. An ordered pandas categorical with three or more categories makes an ordinal model in `bart_machine`, as R's
  ordered factor does, and `bart_machine_cv` tunes it (above).
- The argument `variance_prior_sd` of `bart_machine`, `bart_machine_extended`, `k_fold_cv` and `bart_machine_cv`, as R's `variance_prior_sd`: how much the standard deviation s(x) of heteroskedastic noise may vary a priori, the prior standard deviation of
  log s²(x) (1.5). With a probability of about 95% s(x) is a priori within a factor of its exponential of the prior estimate of sigma. The default changes nothing.
- `response_transform="log"` of `bart_machine`, `bart_machine_extended`, `bart_machine_cv` and `k_fold_cv`, as in R: a model of log(y) for a response above 0 that predicts on the scale
  of y, as `exp(f(x) + sigma^2 / 2)` averaged over the draws. It is an `ExtendedModel` (`log_response`), and its file has a kind of its own (36).
- Bayesian causal forests, R's `bart_machine_bcf()`: `bart_machine_bcf`, with given or estimated propensity scores, and `BcfModel` with `estimates`,
  `bcf_effects`, `fit_results()`, `summary()` (R's text), `summary_values()`, `bart_machine_save`, `to_bytes` and pickle.
- The assumptions about the noise: `check_assumption_homoskedasticity(X)`, `check_assumption_independence(order=, groups=, coordinates=)` and `check_assumption_error_normality()` of a fitted
  regression (R's `check_assumption_*()`), which return an `AssumptionCheck` (`table`, `p_values`, `residuals`, `figure`). The first
  and the last draw R's plot with matplotlib, unless `plot=False`: that of `check_assumption_homoskedasticity` shows the residuals that were tested.
- `summary()` of every kind of model is the text that R prints, `summary_values()` the numbers as a dict; R's `tidy()` and `glance()`; `tidy(conf_level)` and
  `augment(X, treatment)` of a `CausalModel` and a `BcfModel`; `bart_machine_build_info()`.
- Prediction on a GPU by NVIDIA, AMD, Intel or Apple (R's functions of these names): `set_bart_machine_gpu` chooses it, `bart_machine_gpu_status` says what is used
  and why, `bart_machine_gpu_devices` lists the GPUs. Off by default; it needs a library that is built separately (`gpu/README.md` in the repository).
- `plots.plot_y_vs_yhat` also takes a regression that is an `ExtendedModel`, which has `plot_y_vs_yhat`.
- Models of three or more classes: `MulticlassModel.pd_plot()`, `MulticlassModel.investigate_var_importance()` (a `MulticlassImportance`) and
  `MulticlassModel.bart_predict_for_test_data()`, and `cov_importance_test` of a response of three or more classes.
- `pd_plot` of a model gives a `PartialDependence` (`values`, `averages`, `figure`) and draws it, unless `plot=False`. `bart_predict_for_test_data(new_data, new_y)`
  gives the predictions and their errors in one call.
- `ExtendedModel.check_assumption_error_normality()`: that test also for the regressions with additions to the sampler.
- `verbose=True` of `bart_machine_extended`, `bart_machine_ordinal` and `bart_machine_bcf` prints R's lines too.
- `bart_machine_load` and `from_bytes` also read the files of these models (kinds 30 to 36).
- R's messages and warnings: `verbose=True` (off by default) of `bart_machine`, `bart_machine_multiclass`, `bart_machine_arr` and `bart_machine_cv` prints R's lines before a model is
  built; of the predictions of every kind of model it warns (`warnings.warn`) of columns and levels that the training data did not have; of
  `var_selection_by_permute` and `var_selection_by_permute_cv` of too few permutations. `bart_machine_causal` and the other models built on the fits take it and print nothing, as R.
- `bart_machine_cv` (R's `bartMachineCV()`): the model with the setting that cross-validates best, with `cv_stats`, the folds and, for `search="random"`,
  `"halving"` or `"bayesopt"`, `cv_trials`; for three or more classes too. `var_selection_by_permute_cv`.
- `k_fold_cv` is R's: its result has the predictions, the `folds`, R's `errors`, `oos_error` by the chosen `loss_function` (`"brier"` by default,
  with `prob_rule_class`), the `best` point, and the confusion matrices of a classification. Without `num_chains`, the folds' models of a
  regression have one chain, as in R.
- `get_var_counts_over_chain(type="trees")` and `get_var_props_over_chain(type="trees")`: the trees that use a feature instead of its splits;
  `split_probabilities()` and `split_concentrations()` of the sparse prior; `get_projection_weights(regression_kludge=True, y_train=)`;
  `MulticlassModel.bart_machine_convergence_diagnostics()`, with R's text.
- `ExtendedModel.bart_machine_convergence_diagnostics()`, as R's: f(x) is that of the whole model, with the linear part and the random intercepts, not of its `trees` alone.
- `linearity_test`'s null draws are sign flips of the leverage-scaled residuals, re-projected (R 2.3.0's), not permutations: the test keeps its
  level under heteroskedastic noise. The engine does it (`bart::linearity_test`); `ols_residuals` is unchanged.
- `BartMachine.bart_machine_convergence_diagnostics(X, num_rows=, rows=, rhat_threshold=, geweke_frac1=,
  geweke_frac2=, geweke_z_threshold=)`, a `ConvergenceDiagnostics` whose `print()` / `text(max_rows_shown)` is R's text and whose `results` are
  R's numbers. `linearity_test(X, y, num_permutations=, stop_alpha=)` and `ols_residuals`; `cov_importance_test(..., stop_alpha=)` (R's early
  stop). The nodes: `leaves`, `node_prediction_training_data_indices`, `get_projection_weights`,
  `extract_raw_node_data`, given the training data; `dummify_data`; the option `keep_leaf_y_avg`.
- Indexes are from 0 everywhere, as Python's (README, "Indexing"): `bart_machine_convergence_diagnostics(rows=)` takes rows from 0 and its results `row`,
  `rows` and `chains_f` are from 0 (the printed text numbers rows from 1, as R's), `k_fold_cv(folds_vec=)` takes folds 0, ..., `k_folds` - 1, and
  `extract_raw_node_data` and `leaves` count from 0.
- `record_time`, the position in the grid `times` of each person-time record (`fit_results()` of the survival, competing-risks and
  recurrent-event models, and `RecurrentModel.predict`), is from 0 like every other index: `times[record_time]`.
- Functions and arguments have R's names (`conf_level`, `num_draws_per_row`, `num_replicates`, `k_folds`, `folds_vec`, `loss_function`, `prob_rule_class`, `covariates`,
  `rmst_horizon`, ...).
- `BartMachine.summary(labels=None, prob_rule_class=0.5)` and `print(model)`: R's `summary()` / `print()` of a model, line for line, from the engine
  (`repr` stays one line). The vignette shows it for R's summaries.
- `WrapperModel.summary()`: R's `print()` of the models built on the fits (causal, survival, competing risks, recurrent events, hurdle), and
  `MulticlassModel.summary()`: R's `summary()` / `print()` of a multiclass model, line for line, from the engine; `print(model)` shows them.
- `bart_machine_arr(X, y, num_models=10, ...)`: R's `bartMachineArr(bartMachine(X, y, ...), R = num_models)`, the fit and the engine's replicates, bit
  for bit; with `predict_bart_machine_arr` R's `predict_bartMachineArr`. The vignette now has R's "Averaging Several Models".
- `predict_bart_machine_arr(models, X)`: the average of the predictions of several models, by the engine (R's `predict()` of a `bartMachineArr`).
- `regression_errors` and `classification_errors`: the errors of predictions as R computes them (L1, L2, RMSE, pseudo R^2; the counts,
  misclassification, Brier score and log loss, with `prob_rule_class`), by the engine, so they have R's bits. The vignette's and the guide's errors use them.
- The averages that R also shows are the engine's (`bart_reduce`), so they have R's bits: the mean shares of `investigate_var_importance`. The
  vignette's average of the sigma^2 draws and its partial-dependence prices use it too (`bartmachine._core.reduce`).
- The groups of the interaction constraints of the models built on the fits may name the columns that a model adds (`treatment`,
  `propensity_score`, `time`, `num_previous`, `time_since`), as R's do, or number them after the covariates.

- Classification with three or more classes: `bart_machine` makes a `MulticlassModel` when y has more than two classes (as R's `bartMachine()`), and
  `bart_machine_multiclass` with `multiclass_method` (`probit_independent`, the default; `sequential`, `probit`), `class_order`, `reference_class`, `gamma_variance`,
  `phi_df`, `phi_scale`, `num_mc`; probabilities, their draws and intervals, `predict_class`, `fit_results`, `errors`, `covariances`, pickle. The
  file holds the labels of the classes.
- `sample_k` takes -1 (the engine's new default: for classification only), 0 or 1 as well as booleans; `sparse` is on by default (engine 2.3.0).
- `sparse` takes -1, 0 or 1 as well as booleans and is -1 by default, which means the default of the model: the sparse prior is on, but off for
  `bart_machine_causal`, whose small average effects it shrinks (engine 2.3.0).

- The models built on the fits of bartMachine 2.3.0: `bart_machine_causal`, `bart_machine_survival`, `bart_machine_competing_risks`, `bart_machine_recurrent` and `bart_machine_hurdle`,
  with every option of `bart_machine` and of the engine's wrapper options, progress and Ctrl+C; `CausalModel`, `SurvivalModel` (also competing risks),
  `RecurrentModel` and `HurdleModel` with `predict`, `bart_machine_hazard_ratio`, `summary()`, `summary_values()`, `fit_results()`, `estimates`, `bart_machine_save`, `to_bytes` and pickle.
  Results are dicts of NumPy arrays under R's names. Their files are version 3 of the model file, which R reads too.
- `bart_machine_load` and `from_bytes` return the class of a file's kind (they ask the engine for it).
- `bart_machine_save` and `to_bytes` take `version`: 2, the default, writes compact trees; 1 the layout of bartMachine 2.2. Files of both versions load.

The first version, on the engine of bartMachine 2.2.0.

- `bartmachine.bart_machine` for regression and classification with every option of the engine, a progress function, and Ctrl+C.
- Data as NumPy arrays, pandas DataFrames or dicts of columns; factors from strings and categoricals; missing values.
- `BartMachine`: predictions, posterior draws, credible and prediction intervals, partial dependence, the draws of sigma^2, split counts,
  inclusion proportions, interaction counts, convergence diagnostics, the shapes of the trees and the record of the sampler.
- Models in the engine's file format, which every language reads, and through pickle.
- Cross-validation over a grid, the permutation test, variable selection, variable importance, interactions and the error by number of trees.
- The plots of the R package: with matplotlib (`plot_...`), or as `bartmachine.Figure` with PNG files and pixels from the engine.
- `bartmachine.sklearn.BartRegressor` and `BartClassifier`.
- Type hints (`py.typed`).
- `k_fold_cv` takes a grid as a list of points too, which can pair values as R's `nu_q_cvs` does.
- The vignette (`docs/vignette.ipynb`), the counterpart of R's, with the same numbers; `docs/check_vignette.py` compares them.
- The file of a classification of two classes holds the names of its classes, as text, so a loaded model has them. `bart_machine_load(path, classes=)` and `from_bytes` take names for files without
  them, such as those of bartMachine 2.2; names that contradict the file, also the same two in the other order, are an error. The version of the file is by default
  the one that holds all of the model (3 for a classification with names, else 2); versions 1 and 2 have no names.
