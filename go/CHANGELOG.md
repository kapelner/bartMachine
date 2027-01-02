# Changes

## 2.4.0 (unreleased)

The first release, with the engine of bartMachine 2.4 and its model file. Versions follow the engine's major.minor: a 2.4.x package
holds the engine of 2.4 and gives the same results for a seed; the patch number is the package's own.

It has models for regression and classification with every option of the engine, predictions, posterior draws, credible and prediction
intervals, partial dependence, what is in a model (sigma^2, split and interaction counts, tree shapes, the record of the sampler, convergence),
saving and loading in the engine's format, cross-validation, permutation tests, variable selection, replicate models, the plots of the R package as
images, contexts and progress functions.

Also: the vignette `docs/vignette.md`, the counterpart of R's, whose code is the test `vignette_test.go` (build tag `vignette`); the
engine is compiled a file per source (`vendor_engine.py`), as two of its sources now have functions of the same name.

Added since the first draft:

- `SummarizePosteriorVia` (`ViaMean`, `ViaMedian` or `ViaMode`), R's `summarize_posterior_via`: whether the prediction of a regression is the mean (the default), the median or the mode of the
  posterior draws of a row, for `PredictVia`, `BartPredictForTestDataVia` and `KFoldCvVia`, whose errors are then those of these predictions. Use the median for a
  model of log(y) with heteroskedastic noise, of which a few extreme draws can make the mean far too large: `unreliable_means` of the results counts the rows where they
  do, and with `Options.Verbose` R's warning says so. The held-out errors of `Summary` and `SummaryValues` have both too.
- `BartMachineBcf` imputes missing values of the covariates, also of new rows, from the other covariates (`BCFOptions.Impute`, on in `DefaultBCFOptions`), as in R.
- A covariate of numbers with the name of a column that the model adds (`time`, `treatment`, `propensity`, ...) is called `x_<name>` in the trees, with a warning on the standard error, as in R:
  `FitWarning` of the model returns the text. In `InteractionConstraints` such a name is the covariate; the added column is given by its number.
- Models built in the background, R's `wait = FALSE`: every function that builds a model, `BartMachineCV` and its relatives included, has one whose name ends in `NoWait`
  (`BartMachineNoWait`, `BartMachineMulticlassNoWait`, `BartMachineCausalNoWait`, ...), which returns a `BartMachineBuild` at once. Its `BartMachineProgress` tells how far it is,
  with the convergence of the chains and the sampling error of the mean prediction so far (`BartMachineProgressWith(false)`: without them), `BartMachineStop` ends it early with the
  draws that there are, and `BartMachineWait` returns what the function without `NoWait` returns.
- `BartMachineWatch` of a `BartMachineBuild`, R's `bart_machine_watch()`: plots sigma^2 (or the number of leaves) of every chain while the model is built. A function gets the plot, a `Figure`,
  with the progress and the draws so far, at every delay until the build has ended; with a delay of 0 it plots once.
- The summary has R's line on the sampling error of the mean prediction, a share of the variance of the response, for a model of two chains or more, and `SummaryValues` has the number, `sampling_error`.
- The convergence diagnostics of a model with random intercepts also check the variance between the groups, as R's: `tau_sq` in the text, quantity 5 in the results.
- R's checks of fitted models: `CheckCalibration`, `LogPredictiveDensity`, `CheckPosteriorPredictive` (with functions of yours, `Statistic`), `CheckSurvivalPredictions`,
  `CheckCausalAssumptions`, `CheckSystematicErrorRegions` and `CheckExtrapolation`, methods of the kinds of model that each is for, with a struct of options each
  (`DefaultCalibrationOptions`, ...). The results have R's tables, print as R prints them (`Text(digits)` for other digits) and have R's figures, which
  `PlotCheckCalibration` and its relatives draw again.
- The check of the calibration also shows whether the 90% prediction intervals (`CoverageLevel`) hold for small and for large predictions: `CoverageByPrediction`, their coverage in
  4 groups (`NumGroups`) by the size of the held-out prediction, below the tests in the text and in the plot, and a test, `coverage`, of whether it differs between them.
- `WrapperOptions.SparseCovariatesOnly` for `BartMachineCausal`, as in R: the sparse prior for the covariates, but not for the treatment and the propensity score, whose small effects it would shrink. For observational studies
  with a numeric response and many covariates of which few matter; off by default.
- Quantile BART, as in R: the option `Quantile`, a probability strictly between 0 and 1, makes a regression of that quantile of the response instead of its mean, alone or with linear
  covariates and random intercepts. `K` is then 5 unless it is given. The errors, also of `BartPredictForTestData` and `KFoldCv`, are the check loss, the pseudo-R^1 and the share of
  the responses at most their predictions (`QuantileErrors`); there are credible but no prediction intervals.
- Cross-validation of the noise of a regression, as R's `loss_function = "log_density"` and `heteroskedastic_cvs`: `RMSELoss` and `LogDensityLoss` (minus the mean log
  predictive density of the held-out responses; `LogDensity` and `PointwiseLogDensity` of `CrossValidation`), `HeteroskedasticCVs`, `Heteroskedastic` and `NumVarianceTrees` of
  `CVOptions`, and `KFoldCvExtended`. A heteroskedastic model that `BartMachineCV` chooses is `CVFit.Extended`, and `CVFit.Model` is then nil.
- `VariancePriorSD` of `ExtendedOptions` and `CVOptions`, as R's `variance_prior_sd`: how much the standard deviation s(x) of heteroskedastic noise may vary a priori, the prior standard deviation of
  log s²(x) (1.5). With a probability of about 95% s(x) is a priori within a factor of its exponential of the prior estimate of sigma. The default changes nothing.
- `K` in the default options is now NaN, "not given": the engine then takes 2, or 5 with a quantile, so models without one are the same as before. Code that reads it as a number has to
  allow for that.
- `Options.NonparametricErrors` and `Options.ErrorPrior`, as in R: the errors of a regression are a Dirichlet-process mixture of normals instead of normal, for
  `BartMachineExtended`. The prediction intervals of the `ExtendedModel` (`HasNonparametricErrors`) are those of the mixture, `GetErrorDensity` gives its density, and its
  file has a kind of its own (38, `KindNonparametricErrors`).
- `BartMachineCount` (R's `bart_machine_count()`): Poisson and negative binomial regression of counts with log-linear BART (Murray 2021), with exposures; its predictions have the
  expected count with its interval, the exact prediction interval of a new count and the probability of a zero. The multiclass method `Logit`: multinomial logistic
  regression. Model files of both, as R's.
- `rhat` of the summary's text and numbers and of glance is, as in R, the largest split R-hat of f(x) at 50 training rows (`f(x)`, the whole one with a linear part or random intercepts); NaN
  (missing) for a model from a file. `Summary(HeldOutData{...})` and `SummaryValues(..., HeldOutData{...})`: also the errors at test data (RMSE and
  coverage of the 95% prediction intervals, or the share misclassified and the Brier score), R's `summary(new_data = , new_y = )`.
- `Options.PrintTreeIllustrations`, for `BartMachine`, `BartMachineExtended`, `BartMachineOrdinal`, `BartMachineCV` and `BartMachineExtendedCV`: R's option of
  this name, off by default, which draws the trees of the new model to PNG files in the working directory, a file per posterior sample (`BART_sample_00001.png`,
  ...), with R's nodes, rules and values.
- Tuning, tests, importance and selection for ordinal responses, also with linear covariates and random intercepts: `KFoldCvOrdinal`, `BartMachineOrdinalCV`,
  `CovImportanceTestOrdinal` (with `PermutationTest.PlotOrdinal`), `InvestigateVarImportanceOrdinal`, `InteractionInvestigatorOrdinal`, `VarSelectionByPermuteOrdinal`,
  `VarSelectionByPermuteCvOrdinal` and `ExtendedModel.PdPlot`. The loss is the ranked probability score (`RankedProbabilityLoss`). `DefaultLoss` is new and the
  default: R's loss of the kind of response, which for two or more classes is the Brier score as before.
- The functions have R's names in Go's style: `BartMachine`, `KFoldCv`, `VarSelectionByPermute`, `Model.CalcCredibleIntervals`, ..., and so have the
  arguments. `Model.PdPlot` gives the values and the figure, `Model.PlotConvergenceDiagnostics` R's four figures (`ConvergencePlots`), and `CountType`
  (`CountSplits`, `CountTrees`) is R's `type`.
- `BartPredictForTestData` of a `Model` and a `MulticlassModel` (R's `bart_predict_for_test_data()`): predictions with their errors; and
  `ExtendedModel.BartMachineGetSdPosterior` (R's `bart_machine_get_sd_posterior()`): the draws of the standard deviation of unequal noise.
- Multiclass models: `MulticlassModel.PdPlot` (R's `pd_plot()`), `MulticlassModel.InvestigateVarImportance` (`investigate_var_importance()`; a
  `MulticlassImportance`) and `CovImportanceTestMulticlass` (`cov_importance_test()`), with the figure of `PdPlot`, `MulticlassImportance.Plot`
  and `PermutationTest.PlotMulticlass`. `ExtendedModel.CheckAssumptionErrorNormality`.
- R's checks of the assumptions about the noise: `Model.CheckAssumptionHomoskedasticity`, `Model.CheckAssumptionIndependence` and
  `Model.CheckAssumptionErrorNormality`, which give `AssumptionChecks`. The first and the last draw R's plot (`AssumptionChecks.Figure`) unless the option `Plot`
  is false.
- `SummaryValues`, the list that R's `summary()` returns (plain, multiclass and extended models); `Glance` and `Tidy` of R's generics, `Tidy` and
  `Augment` of a causal `WrapperModel`; `BartMachineBuildInfo` (`bart_machine_build_info()`).
- Prediction on a GPU by NVIDIA, AMD, Intel or Apple (R's functions of these names): `SetBartMachineGpu` chooses it, `BartMachineGpuStatus` says what is used
  and why, `BartMachineGpuDevices` lists the GPUs. Off by default; it needs a library that is built separately (`gpu/README.md` in the repository).
- With `Options.Verbose`, `BartMachineExtended`, `BartMachineOrdinal` and `BartMachineBcf` print R's messages too.
- The models whose sampler does more than the trees: `BartMachineExtended` and `BartMachineOrdinal` with `ExtendedOptions` (`DefaultExtendedOptions`: `LinearCovariates`,
  `RandomIntercepts`, `Censored` or `YUpper`, `Heteroskedastic`, `NumVarianceTrees`, `OrdinalLink`) give an `ExtendedModel` with `Predict`,
  `PredictClass`, `GetLinearPart`, `GetCutpoints`, `BartMachineAftSurvival` (R's `bart_machine_aft_survival()`), `Trees` (the trees as a `Model`), `FitResults`,
  `Summary` (R's text), saving and loading.
- `Options.ResponseTransform` (R's `response_transform`): with `LogTransform`, `BartMachineExtended` fits a model of log(y), y > 0, that predicts on the scale of y
  (`ExtendedModel.IsLogResponse`, `KindLogResponse`), `KFoldCv` gives errors on that scale, and `BartMachineExtendedCV` is `BartMachineCV` for such a model.
- Bayesian causal forests (R's `bart_machine_bcf()`): `BartMachineBcf` with `BCFOptions` and given or estimated propensity scores, `DefaultBCFModelOptions` (the
  defaults of mu, which are not those of `DefaultOptions`), and `BCFModel` with `SummaryValues`, `FitResults`, `BcfEffects` (R's `bcf_effects()`), `Summary` (R's text).
- `BartMachineLoad` and `UnmarshalAny` also read the files of these models; six more kinds (`KindLinearPart`, ..., `KindBCF`, `KindCensored`).
- `BartMachineCV` with `Options.Verbose` also prints the messages of the model that it builds, after the chosen setting, as R.
- R's messages and warnings, with `Options.Verbose` (off by default): fitting and `BartMachineCV` print R's lines to the standard output, and the variable
  selection and the predictions of the models write R's warnings (too few permutations; columns and levels that the training data did not have) to
  the standard error. The texts themselves: `FitMessages`, `PermutationsWarning` and `NewDataWarning` of every kind of model; `SetVerbose` of a
  model. The models built on the fits print nothing when they are fitted, as R.
- `BartMachineCV`, `BartMachineMulticlassCV` and `BartMachineClassesCV` with `CVOptions` (`DefaultCVOptions`; R's `bartMachineCV()`): the model with the setting that
  cross-validates best, with `CVStats`, the folds and, for `RandomSearch`, `HalvingSearch` or `BayesoptSearch`, `CVTrials`. `VarSelectionByPermuteCv` with
  `SelectionCV` (R's `var_selection_by_permute_cv()`).
- `KFoldCv` is R's `k_fold_cv()` now and returns a `*CrossValidation`: the matrix of the predictions (embedded; it was the result before), the
  points, the folds, R's errors, `OOSError` and `Best`; `KFoldCvWith` takes the `lossFunction` (Brier by default) and the `probRuleClass`. **Changed:** without
  `NumChains`, the folds' models of a regression have one chain, as in R (they had one per thread), so the predictions of such a call differ.
- `Model.GetVarCountsOverChain` and `GetVarPropsOverChain` with `CountTrees` (the trees that use a feature
  instead of its splits), `SplitProbabilities` and
  `SplitConcentrations` of the sparse prior, `GetProjectionWeights` with `y` (R's `regression_kludge`), and `MulticlassModel.BartMachineConvergenceDiagnostics` with
  R's text. **Changed:** `GetVarPropsOverChain` is the engine's, so the shares of a model without a split are NaN (were 0).
- `ExtendedModel.BartMachineConvergenceDiagnostics`, as R's: f(x) is that of the whole model, with the linear part and the random intercepts, not of its `Trees` alone.
- Every index counts from 0, as Go does (README, "Indexing"): `Folds.FoldsVec` takes the folds 0, ..., k - 1 (were 1, ..., k), and
  `ConvergenceOptions.Rows` and the `row`, `rows` and `chains_f` of `ConvergenceDiagnostics.Results` count from 0 (were from 1, as R). The
  node table and `Leaves` were already from 0; their documentation now says so.
- `record_time`, the position in the grid of times of each person-time record (`WrapperModel.FitResults` of the survival, competing-risks
  and recurrent-event models, and `WrapperModel.PredictRecurrent`), counts from 0 like every other index (it counted from 1, as the C interface's).
- The vignette has R's section 6, "Models built on the fits" (causal effects, survival on `lung`, competing risks, recurrent events, hurdle, and
  prior weights, constraints and missing values), follows R's vignette of the 2.3.0 defaults, and is checked against its outputs.
- The models built on the existing fits, of the engine of bartMachine 2.3.0: `BartMachineCausal`, `BartMachineSurvival`, `BartMachineCompetingRisks`, `BartMachineRecurrent`
  and `BartMachineHurdle`, with contexts and progress functions as for `BartMachine` and every option of `bart_wrapper_options` in `WrapperOptions`
  (`DefaultWrapperOptions`); `WrapperModel` with `SummaryValues`, `FitResults`, `PredictCausal`, `PredictSurvival`, `BartMachineHazardRatio`, `PredictRecurrent` and `PredictHurdle`,
  whose results are `Results` (named arrays by R's names), saving and loading (version 3 of the model file), and `Close`. Interaction groups may
  name the columns that these models add (`"time"`, `"treatment"`, ...).
- `BartMachineLoad` and `UnmarshalAny` read a model file of any kind (a `*Model` or a `*WrapperModel`); `KindOf`, `KindOfFile`, `Kind`, and
  `Model.Kind`.
- `Model.SaveVersion` and `Model.MarshalBinaryVersion`: version 1 (the layout of 2.2) or 2 of the model file. `BartMachineSave` now writes version 2 (the
  compact trees of the engine of 2.3.0); files of version 1 still load.
- Multiclass classification: `BartMachineMulticlass` with `MulticlassOptions` (`DefaultMulticlassOptions`), `BartMachineClasses` (two labels: a `*Model`, more: a
  `*MulticlassModel`, as R's `bartMachine()`), `MulticlassModel` with probabilities, their draws, credible intervals, class predictions, fit results,
  errors, covariances, class order and reference class, saving and loading with the class labels; `BartMachineLoad` reads kinds 20-22.
- `Options.SampleK` is a `*bool`: nil is the engine's default, which now samples k for classification only (`Bool(true)` sets it); the other defaults
  are the engine's too (`sparse` is now on by default).
- `Options.Sparse` is a `*bool` (`Bool(false)` turns it off), nil by default, which means the default of the model: the sparse prior is on, but off for
  `BartMachineCausal`, whose small average effects it shrinks (engine 2.3.0).
- The engine as `vendor_engine.py` copies it now includes its model file (`bart_model_file.cpp`) and `cpp/bart_wrapper_models.cpp`.
- `PredictBartMachineArr(ctx, models, x)`: the average of the predictions of several models, as R's `predict()` of a `bartMachineArr`, bit for bit (the
  engine's `bart_average_prediction`); the vignette's "averaging several models" uses it.
- `Replicates` and `BartMachineArr`: R's `bartMachineArr`, bit for bit (the engine's `bart_replicates`); the vignette's "averaging several models" now gives
  R's models.
- `Model.Summary` and `Model.SummaryWith`: R's `summary()` / `print()` of a model, line for line (the engine's `bart_summary`), with the classes
  of the model in the confusion matrix by default; `Model.NumRows`; `Model.String`, a line. The vignette prints the summaries with them.
- `WrapperModel.Summary` and `MulticlassModel.Summary`: R's `print()` of the other kinds of models, line for line (the engine's
  `bart_wrapper_summary_text` and `bart_multiclass_summary`).
- `Model.BartMachineConvergenceDiagnostics` with `ConvergenceOptions` (`DefaultConvergenceOptions`: R's `num_rows` 50, `rhat_threshold`, `geweke_frac1`,
  `geweke_frac2`, `geweke_z_threshold` and `max_rows_shown` of its `print()`; `Rows` for given rows): R's `bart_machine_convergence_diagnostics()`,
  numbers equal to R's, as `ConvergenceDiagnostics` with `Results`, `Text` (R's `print()`, also `String`) and `Converged` (the engine's
  `bart_convergence_diagnostics` and `bart_convergence_text`).
- `LinearityTest` (R's `linearity_test()`, with `stopAlpha`), `CovImportanceTest` (with R's `stop_alpha`), `OLSResiduals`
  and `PermutationStopAfter` (the engine's `bart_ols_residuals`, `bart_permutation_test_ex` and `bart_permutation_stop_after`).
- `LinearityTest` calls the engine's `bart_linearity_test`, as R's `linearity_test()` now does: its null draws are sign flips of the
  least-squares residuals, each divided by sqrt(1 - its leverage), and the residuals of the same regression taken again, not permutations of the
  residuals, so it keeps its level under heteroskedastic noise. `y` is still the response; seeded p-values differ from before.
- The nodes of the trees, given the training data again: `Model.ExtractRawNodeData` (R's `extract_raw_node_data()`), `Model.GetProjectionWeights` (R's
  `get_projection_weights()`), `Model.Leaves` and `Model.NodePredictionTrainingDataIndices` (R's `node_prediction_training_data_indices()`); and `DummifyData` (R's
  `dummify_data()`, or with a model's options). Examples show them.
- Argument names follow R's 2.1.0 scheme: `confLevel` (was `coverage`; `WrapperOptions.ConfLevel`), `numDrawsPerRow`, `probRuleClass`
  (`PredictClass`), `Selection.NumReplicates` and `ReplicateInteractions.NumReplicates`, `RmseByNumTrees` with `numTrees` and
  `holdoutShare`.
- The file of a classification of two classes holds the names of its classes, as text, so a loaded model has them. `Model.SetClasses` takes names for files without
  them, such as those of bartMachine 2.2; names that contradict the file, also the same two in the other order, are an error. The version of the file is by default
  the one that holds all of the model (3 for a classification with names, else 2); versions 1 and 2 have no names.
