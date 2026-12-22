# Changes

## 2.3.0 (unreleased)

The first release, with the engine of bartMachine 2.3 and its model file. Versions follow the engine's major.minor: a 2.3.x package
holds the engine of 2.3 and gives the same results for a seed; the patch number is the package's own.

It has models for regression and classification with every option of the engine, predictions, posterior draws, credible and prediction
intervals, partial dependence, what is in a model (sigma^2, split and interaction counts, tree shapes, the record of the sampler, convergence),
saving and loading in the engine's format, cross-validation, permutation tests, variable selection, replicate models, the plots of the R package as
images, contexts and progress functions.

Also: the vignette `docs/vignette.md`, the counterpart of R's, whose code is the test `vignette_test.go` (build tag `vignette`); the
engine is compiled a file per source (`vendor_engine.py`), as two of its sources now have functions of the same name.

Added since the first draft:

- Multiclass models: `MulticlassModel.PartialDependence` (R's `pd_plot()`), `MulticlassModel.VarImportance` (`investigate_var_importance()`; a
  `MulticlassImportance`) and `PermuteColumnsMulticlass` (`cov_importance_test()`), with `PlotMulticlassPartialDependence`, `MulticlassImportance.Plot`
  and `PermutationTest.PlotMulticlass`. `ExtendedModel.CheckAssumptionErrorNormality`.
- R's checks of the assumptions about the noise: `Model.CheckAssumptionHomoskedasticity`, `Model.CheckAssumptionIndependence` and
  `Model.CheckAssumptionErrorNormality`, which give `AssumptionChecks`. The first and the last draw R's plot (`AssumptionChecks.Figure`) unless the option `Plot`
  is false.
- `SummaryValues`, the list that R's `summary()` returns (plain, multiclass and extended models); `Glance` and `Tidy` of R's generics, `Tidy` and
  `Augment` of a causal `WrapperModel`; `BuildInfo` (`bart_machine_build_info()`).
- With `Options.Verbose`, `FitExtended`, `FitOrdinal` and `FitBCF` print R's messages too.
- The models whose sampler does more than the trees: `FitExtended` and `FitOrdinal` with `ExtendedOptions` (`DefaultExtendedOptions`: `LinearCovariates`,
  `RandomIntercepts`, `Censored` or `YUpper`, `Heteroskedastic`, `NumVarianceTrees`, `OrdinalLink`) give an `ExtendedModel` with `Predict`,
  `PredictClasses`, `LinearPart`, `Cutpoints`, `AFTSurvival` (R's `bart_machine_aft_survival()`), `Trees` (the trees as a `Model`), `FitResults`,
  `Summary` (R's text), saving and loading.
- Bayesian causal forests (R's `bart_machine_bcf()`): `FitBCF` with `BCFOptions` and given or estimated propensity scores, `DefaultBCFModelOptions` (the
  defaults of mu, which are not those of `DefaultOptions`), and `BCFModel` with `Summary`, `FitResults`, `Effects` (R's `bcf_effects()`), `SummaryText`.
- `LoadAny` and `UnmarshalAny` also read the files of these models; six more kinds (`KindLinearPart`, ..., `KindBCF`, `KindCensored`).
- `FitCV` with `Options.Verbose` also prints the messages of the model that it builds, after the chosen setting, as R.
- R's messages and warnings, with `Options.Verbose` (off by default): fitting and `FitCV` print R's lines to the standard output, and the variable
  selection and the predictions of the models write R's warnings (too few permutations; columns and levels that the training data did not have) to
  the standard error. The texts themselves: `FitMessages`, `PermutationsWarning` and `NewDataWarning` of every kind of model; `SetVerbose` of a
  model. The models built on the fits print nothing when they are fitted, as R.
- `FitCV`, `FitMulticlassCV` and `FitClassesCV` with `CVOptions` (`DefaultCVOptions`; R's `bartMachineCV()`): the model with the setting that
  cross-validates best, with `CVStats`, the folds and, for `RandomSearch`, `HalvingSearch` or `BayesoptSearch`, `CVTrials`. `SelectVariablesCV` with
  `SelectionCV` (R's `var_selection_by_permute_cv()`).
- `CrossValidate` is R's `k_fold_cv()` now and returns a `*CrossValidation`: the matrix of the predictions (embedded; it was the result before), the
  points, the folds, R's errors, `OOSError` and `Best`; `CrossValidateWith` takes the `Loss` (Brier by default) and the `probRule`. **Changed:** without
  `NumChains`, the folds' models of a regression have one chain, as in R (they had one per thread), so the predictions of such a call differ.
- `Model.TreeCounts` and `TreeInclusionProportions` (the trees that use a feature instead of its splits), `SplitProbabilities` and
  `SplitConcentrations` of the sparse prior, `ScaledProjectionWeights` (R's `regression_kludge`), and `MulticlassModel.ConvergenceDiagnostics` with
  R's text. **Changed:** `InclusionProportions` is the engine's, so the shares of a model without a split are NaN (were 0).
- Every index counts from 0, as Go does (README, "Indexing"): `Folds.Of` takes the folds 0, ..., k - 1 (were 1, ..., k), and
  `ConvergenceOptions.Rows` and the `row`, `rows` and `chains_f` of `ConvergenceDiagnostics.Results` count from 0 (were from 1, as R). The
  node table and `Leaves` were already from 0; their documentation now says so.
- `record_time`, the position in the grid of times of each person-time record (`WrapperModel.FitResults` of the survival, competing-risks
  and recurrent-event models, and `WrapperModel.Recurrent`), counts from 0 like every other index (it counted from 1, as the C interface's).
- The vignette has R's section 6, "Models built on the fits" (causal effects, survival on `lung`, competing risks, recurrent events, hurdle, and
  prior weights, constraints and missing values), follows R's vignette of the 2.3.0 defaults, and is checked against its outputs.
- The models built on the existing fits, of the engine of bartMachine 2.3.0: `FitCausal`, `FitSurvival`, `FitCompetingRisks`, `FitRecurrent`
  and `FitHurdle`, with contexts and progress functions as for `Fit` and every option of `bart_wrapper_options` in `WrapperOptions`
  (`DefaultWrapperOptions`); `WrapperModel` with `Summary`, `FitResults`, `CausalEffects`, `EventCurves`, `HazardRatio`, `Recurrent` and `Hurdle`,
  whose results are `Results` (named arrays by R's names), saving and loading (version 3 of the model file), and `Close`. Interaction groups may
  name the columns that these models add (`"time"`, `"treatment"`, ...).
- `LoadAny` and `UnmarshalAny` read a model file of any kind (a `*Model` or a `*WrapperModel`); `KindOf`, `KindOfFile`, `Kind`, and
  `Model.Kind`.
- `Model.SaveVersion` and `Model.MarshalBinaryVersion`: version 1 (the layout of 2.2) or 2 of the model file. `Save` now writes version 2 (the
  compact trees of the engine of 2.3.0); files of version 1 still load.
- Multiclass classification: `FitMulticlass` with `MulticlassOptions` (`DefaultMulticlassOptions`), `FitClasses` (two labels: a `*Model`, more: a
  `*MulticlassModel`, as R's `bartMachine()`), `MulticlassModel` with probabilities, their draws, credible intervals, class predictions, fit results,
  errors, covariances, class order and reference class, saving and loading with the class labels; `LoadAny` reads kinds 20-22.
- `Options.SampleK` is a `*bool`: nil is the engine's default, which now samples k for classification only (`Bool(true)` sets it); the other defaults
  are the engine's too (`sparse` is now on by default).
- The engine as `vendor_engine.py` copies it now includes its model file (`bart_model_file.cpp`) and `cpp/bart_wrapper_models.cpp`.
- `AveragePrediction(ctx, models, x)`: the average of the predictions of several models, as R's `predict()` of a `bartMachineArr`, bit for bit (the
  engine's `bart_average_prediction`); the vignette's "averaging several models" uses it.
- `Replicates` and `FitArray`: R's `bartMachineArr`, bit for bit (the engine's `bart_replicates`); the vignette's "averaging several models" now gives
  R's models.
- `Model.Summary` and `Model.SummaryWith`: R's `summary()` / `print()` of a model, line for line (the engine's `bart_summary`), with the classes
  of the model in the confusion matrix by default; `Model.NumRows`; `Model.String`, a line. The vignette prints the summaries with them.
- `WrapperModel.SummaryText` and `MulticlassModel.Summary`: R's `print()` of the other kinds of models, line for line (the engine's
  `bart_wrapper_summary_text` and `bart_multiclass_summary`).
- `Model.ConvergenceDiagnostics` with `ConvergenceOptions` (`DefaultConvergenceOptions`: R's `num_rows` 50, `rhat_threshold`, `geweke_frac1`,
  `geweke_frac2`, `geweke_z_threshold` and `max_rows_shown` of its `print()`; `Rows` for given rows): R's `bart_machine_convergence_diagnostics()`,
  numbers equal to R's, as `ConvergenceDiagnostics` with `Results`, `Text` (R's `print()`, also `String`) and `Converged` (the engine's
  `bart_convergence_diagnostics` and `bart_convergence_text`).
- `LinearityTest` (R's `linearity_test()`, with `stopAlpha`), `PermuteColumnsWithStop` (R's `stop_alpha` of `cov_importance_test()`), `OLSResiduals`
  and `PermutationStopAfter` (the engine's `bart_ols_residuals`, `bart_permutation_test_ex` and `bart_permutation_stop_after`).
- `LinearityTest` calls the engine's `bart_linearity_test`, as R's `linearity_test()` now does: its null draws are sign flips of the
  least-squares residuals, each divided by sqrt(1 - its leverage), and the residuals of the same regression taken again, not permutations of the
  residuals, so it keeps its level under heteroskedastic noise. `y` is still the response; seeded p-values differ from before.
- The nodes of the trees, given the training data again: `Model.NodeTable` (R's `extract_raw_node_data()`), `Model.ProjectionWeights` (R's
  `get_projection_weights()`), `Model.Leaves` and `Model.SameLeaf` (R's `node_prediction_training_data_indices()`); and `ModelMatrix` (R's
  `dummify_data()`, or with a model's options). Examples show them.
- Argument names follow R's 2.1.0 scheme: `confLevel` (was `coverage`; `WrapperOptions.ConfLevel`), `numDrawsPerRow`, `probRule`
  (`PredictClasses`), `Selection.NumReplicates` and `ReplicateInteractions.NumReplicates`, `RMSEByNumTrees.TreeCounts` with `treeCounts` and
  `holdoutShare`; `TestColumns` is now `PermuteColumns`.
