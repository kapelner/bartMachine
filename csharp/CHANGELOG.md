# Changelog

The versions of this package follow the engine's major.minor: 2.4.x runs the engine of bartMachine 2.4, gives the same results for a seed as every
other package of 2.4, and reads and writes its model file. The patch number is this package's own. `Bart.EngineVersion` gives the engine's full
version.

## 2.4.0 (unreleased)

The first release, with the engine of bartMachine 2.4 and its model file. Versions follow the engine's major.minor.

- `SummarizePosteriorVia` (`Mean`, `Median` or `Mode`), R's `summarize_posterior_via`: whether the prediction of a regression is the mean (the default), the median or the mode of the
  posterior draws of a row, for `Predict`, `BartPredictForTestData` and `Bart.KFoldCv`, whose errors are then those of these predictions. Use the median for a
  model of log(y) with heteroskedastic noise, of which a few extreme draws can make the mean far too large: `unreliable_means` of the results counts the rows where they
  do, and with `verbose: true` R's warning says so. The held-out errors of `Summary` and `SummaryValues` have both too.
- `Bart.BartMachineBcf` takes missing values of the covariates: each covariate that has some is predicted from the other covariates, never from the treatment or the response, by a model of its
  own, also in new data. With `BcfOptions.Impute` false they are an error. A loaded model has not these models and needs new data without missing values.
- A numeric covariate with the name of a column that the model adds (`time`, `num_previous`, `time_since`, `treatment`, `propensity_score`, and `propensity` of a causal forest) is no longer an
  error: it is called `x_<name>` in the trees and variable importances, with a warning on the standard error. The data, also new data, keep the name.
- Models built in the background, R's `wait = FALSE`: `Bart.BartMachineNoWait` and such a method for every other kind of model and the cross-validations
  (`BartMachineMulticlassNoWait`, `BartMachineCausalNoWait`, `BartMachineCVNoWait`, ...) return a `BartMachineBuild` at once. Its `BartMachineProgress` tells how far it is and,
  for plain, extended and ordinal models, how well the chains agree so far (`Convergence`, `SamplingError`); `BartMachineStop` ends it early with the draws that there are, and
  `BartMachineWait` returns the model or, of a cross-validation, the `CvFit`.
- `BartMachineWatch` of a `BartMachineBuild`, R's `bart_machine_watch()`: plots sigma^2 (or the number of leaves) of every chain while the model is built. A function gets the plot, a `Figure`,
  with the progress and the draws so far, every so many seconds until the build has ended; with `null` seconds it plots once.
- The summary has R's line on the sampling error of the mean prediction, a share of the variance of the response, for a model of two chains or more, and `SummaryValues()` has the number, `sampling_error`.
- The convergence diagnostics of a model with random intercepts also check the variance between the groups, as R's: `tau_sq` in the text, quantity 5 in the results.
- `WrapperOptions.SparseCovariatesOnly` for `BartMachineCausal`, as in R: the sparse prior for the covariates, but not for the treatment and the propensity score, whose small effects it would shrink. For observational studies
  with a numeric response and many covariates of which few matter; off by default.
- Quantile BART, as in R: the option `Quantile`, a probability strictly between 0 and 1, makes a regression of that quantile of the response instead of its mean, alone or with linear
  covariates and random intercepts. `K` is then 5 unless it is given. The errors, also of `BartPredictForTestData` and `KFoldCv`, are the check loss, the pseudo-R^1 and the share of
  the responses at most their predictions (`QuantileErrors`); there are credible but no prediction intervals.
- Cross-validation of the noise of a regression, as R's `loss_function = "log_density"` and `heteroskedastic_cvs`: `CvLoss.Rmse` and `CvLoss.LogDensity` (minus the mean log
  predictive density of the held-out responses; `LogDensity` and `PointwiseLogDensity` of `CrossValidation`), `HeteroskedasticCvs`, `Heteroskedastic` and `NumVarianceTrees` of
  `CvOptions`, and `heteroskedastic` and `numVarianceTrees` of `Bart.KFoldCv`. A heteroskedastic model that `Bart.BartMachineCV` chooses is `CvFit.Extended`, and
  `CvFit.Model` is then null; `Bart.BartMachineClassesCV` has either kind as `Model`.
- `VariancePriorSd` of `ExtendedOptions` and `CvOptions`, and `variancePriorSd` of `Bart.KFoldCv`, as R's `variance_prior_sd`: how much the standard deviation s(x) of heteroskedastic noise may vary a priori, the prior standard deviation of
  log s²(x) (1.5). With a probability of about 95% s(x) is a priori within a factor of its exponential of the prior estimate of sigma. The default changes nothing.
- `BartOptions.K` is now a `double?`, `null` unless it is given: the engine then takes 2, or 5 with a quantile, so models without one are the same as before. Code that reads it as a number has to
  allow for that.
- Nonparametric errors, as R's `nonparametric_errors` and `error_prior`: `NonparametricErrors` and `ErrorPrior` of `BartOptions`, for `Bart.BartMachineExtended`. The errors of a
  regression are a Dirichlet-process mixture of normals instead of normal; the prediction intervals of the `ExtendedModel` (`HasNonparametricErrors`) are those of the
  mixture, `GetErrorDensity()` gives its density, and its file has a kind of its own (38).
- `Bart.BartMachineCount` (R's `bart_machine_count()`): Poisson and negative binomial regression of counts with log-linear BART (Murray 2021), with exposures; its predictions have the
  expected count with its interval, the exact prediction interval of a new count and the probability of a zero. The multiclass method `Logit`: multinomial logistic
  regression. Model files of both, as R's.
- `rhat` of the summary's text and numbers and of glance is, as in R, the largest split R-hat of f(x) at 50 training rows (`f(x)`, the whole one with a linear part or random intercepts); NaN
  (missing) for a model from a file. `Summary(test: new HeldOutData(...))` and `SummaryValues(test: ...)`: also the errors at test data (RMSE and
  coverage of the 95% prediction intervals, or the share misclassified and the Brier score), R's `summary(new_data = , new_y = )`.
- `printTreeIllustrations: true` of `BartMachine`, `BartMachineAsync`, `BartMachineClasses`, `BartMachineExtended`, `BartMachineOrdinal`, `BartMachineCV`, `BartMachineExtendedCV` and
  `BartMachineClassesCV`: R's option of
  this name, off by default, which draws the trees of the new model to PNG files in the working directory, a file per posterior sample (`BART_sample_00001.png`,
  ...), with R's nodes, rules and values.
- R's checks of fitted models, as methods of every `ISavedModel` with `CheckOptions`: `CheckCalibration` (`check_calibration()`), `LogPredictiveDensity`
  (`log_predictive_density()`), `CheckPosteriorPredictive` (`check_posterior_predictive()`, also with your own statistics), `CheckSurvivalPredictions`
  (`check_survival_predictions()`), `CheckCausalAssumptions` (`check_causal_assumptions()`), `CheckSystematicErrorRegions` (`check_systematic_error_regions()`) and
  `CheckExtrapolation` (`check_extrapolation()`). Their result, `ModelCheck`, has R's tables and arrays, the text that R prints and R's plots.
- The check of the calibration also shows whether the 90% prediction intervals (`CoverageLevel`) hold for small and for large predictions: `CoverageByPrediction`, their coverage in
  4 groups (`NumGroups`) by the size of the held-out prediction, below the tests in the text and in the plot, and a test, `coverage`, of whether it differs between them.
- The checks of R's assumptions about the noise: `CheckAssumptionHomoskedasticity` (`check_assumption_homoskedasticity()`), `CheckAssumptionIndependence`
  (`check_assumption_independence()`) and `CheckAssumptionErrorNormality` (`check_assumption_error_normality()`), whose results are
  `AssumptionChecks`. Those of normality and homoskedasticity have R's plot as `Figure` unless `Plot` is false.
- Tuning, tests, importance and selection for ordinal responses, also with linear covariates and random intercepts: forms of `Bart.KFoldCv` (an `OrdinalCrossValidation`),
  `BartMachineCV`, `CovImportanceTest`, `InvestigateVarImportance`, `InteractionInvestigator`, `VarSelectionByPermute` and `VarSelectionByPermuteCv` with the labels and
  `ExtendedOptions`; `ExtendedModel.PdPlot`. The loss is
  the ranked probability score, `CvLoss.Rps`, unless another is given.
- `SummaryValues`, the list that R's `summary()` returns (plain, multiclass and extended models); `Glance` and `Tidy` of R's generics, `Tidy`
  and `Augment` of a causal model; `Bart.BartMachineBuildInfo` (`bart_machine_build_info()`).
- Prediction on a GPU by NVIDIA, AMD, Intel or Apple (R's functions of these names): `Bart.SetBartMachineGpu` chooses it, `Bart.BartMachineGpuStatus` says what is used
  and why, `Bart.BartMachineGpuDevices` lists the GPUs. Off by default; it needs a library that is built separately (`gpu/README.md` in the repository).
- With `verbose` the fits of an `ExtendedModel` and a `BcfModel` print R's messages too.
- Multiclass models: `MulticlassModel.PdPlot` (`pd_plot()`), `MulticlassModel.InvestigateVarImportance` (`investigate_var_importance()`,
  a `MulticlassImportance`) and `MulticlassModel.CovImportanceTest` (`cov_importance_test()`; `Bart.CovImportanceTest` passes three or more classes on to it),
  with their plots. `CheckAssumptionErrorNormality` also for a regression that is an `ExtendedModel`.
- `ExtendedModel` and `ExtendedOptions`: the models whose sampler does more than the trees, as R's `bartMachine()` with `linear_covariates`,
  `random_intercepts`, `censored` or `y_upper`, `heteroskedastic`, or an ordered factor as the response (`BartMachineOrdinal`, with the probit or cloglog link):
  predictions with intervals and draws, `GetLinearPart`, `GetCutpoints`, `BartMachineAftSurvival` (`bart_machine_aft_survival()`), `Trees`, `PredictClass`, R's `Summary`.
- `ResponseTransform.Log` as `BartOptions.ResponseTransform` (R's `response_transform`): `Bart.BartMachineExtended` fits a model of log(y), y > 0, that predicts on the scale of y
  (`ExtendedModel.IsLogResponse`, `ModelKind.LogResponse`), `Bart.KFoldCv` gives errors on that scale, and `Bart.BartMachineExtendedCV` is `BartMachineCV` for such a model.
- `BcfModel` and `BcfOptions`: Bayesian causal forests, R's `bart_machine_bcf()`, with given or estimated propensity scores: `SummaryValues`, `FitResults`,
  `BcfEffects` at new rows, R's text (`Summary`). Its options start from `BcfModel.DefaultOptions`, which are not those of a plain model.
- Both are saved in the model file that R reads, and `Bart.BartMachineLoad` recognizes them (`ModelKind` has six new kinds).
- `BartMachineCV` with `verbose` also prints the messages of the model it builds, after the chosen setting, as R does.
  The functions that fit a `WrapperModel` take `verbose` like the others; as in R, they print nothing.
- **`Bart.KFoldCv` is R's `k_fold_cv()` now, and its default loss for classification is the Brier score**, as in R: `CrossValidation.Best` and
  `Errors` were by the misclassification error, which `loss: CvLoss.Misclassification` still gives. The engine computes the errors and the best point:
  `L1Err`, `L2Err`, `Rmse`, `PseudoRsq`, or `ConfusionMatrix`, `MisclassificationError`, `BrierScore`, `LogLoss`; `OosError` (`Errors` is the same),
  `Folds`. A fold's model of a regression has one chain unless `NumChains` is set, as in R (it had one per thread). A response of three or more classes is
  refused; its codes were taken for numbers before, and also by variable selection and the other functions of `Bart` for regression
  and two classes. `CrossValidation` has no public constructor any more.
- `Bart.BartMachineClassesCV`, `Bart.BartMachineCV` and `Bart.BartMachineMulticlassCV`, R's `bartMachineCV()`: the model of all rows with the best setting, the table of the
  settings tried, the folds and the trials of a search (`CvFit<TModel>`). `CvOptions`: the values to try, the folds, the loss (`CvLoss`), and the search
  (`CvSearch`: all combinations, random, successive halving, Bayesian optimization). `Bart.VarSelectionByPermuteCv`, R's `var_selection_by_permute_cv()`
  (`VariableSelectionCv`, `SelectionRule`).
- `verbose: true` prints R's messages (`BartMachine`, `BartMachineAsync`, `BartMachineCV`) to the standard output and its warnings (variable selection with too few permutations;
  predictions for new data with columns or levels that the training data did not have) to the standard error. It is off by default.
- `SplitProbabilities()` and `SplitConcentrations()` of the sparse prior; `GetProjectionWeights` with `y` (`get_projection_weights(regression_kludge = TRUE)`);
  `MulticlassModel.BartMachineConvergenceDiagnostics` with R's text.
- `ExtendedModel.BartMachineConvergenceDiagnostics`, as R's: f(x) is that of the whole model, with the linear part and the random intercepts, not of its `Trees()` alone.
- Every index counts from 0, as C#'s do (README, Indexing): `ConvergenceOptions.Rows` and the `row`, `rows` and `chains_f` of
  `BartMachineConvergenceDiagnostics` (they counted from 1, as R's), and the folds given to `Bart.KFoldCv`, now 0 to k - 1 (they were 1 to k).
  The node table and the leaves already counted trees, nodes and features from 0.
- `record_time`, the position in the grid of times of each person-time record (`WrapperModel.FitResults()` of the survival, competing-risks
  and recurrent-event models, and `WrapperModel.PredictRecurrent`), counts from 0 like every other index (it counted from 1, as the C interface's).
- `BartModel.BartMachineConvergenceDiagnostics(training, options, numThreads)`: R's `bart_machine_convergence_diagnostics()` and its printed text, as a
  `ConvergenceDiagnostics` (the values and the text; `ConvergenceOptions` holds R's defaults). `Bart.LinearityTest` (R's `linearity_test()`),
  `Bart.OlsResiduals`, `Bart.CovImportanceTest(..., stopAlpha:)` and `Bart.PermutationStopAfter` (R's `stop_alpha`), `Bart.DummifyData`
  (`dummify_data()`), and the nodes: `BartModel.Leaves`, `NodePredictionTrainingDataIndices` (`node_prediction_training_data_indices()`), `GetProjectionWeights`
  (`get_projection_weights()`) and `ExtractRawNodeData` (`extract_raw_node_data()`), with the option `KeepLeafYAvg` for its leaf averages and posterior moments.
- `Bart.LinearityTest` calls the engine's `bart_linearity_test`, as R's `linearity_test()` now does: its null draws are sign flips of the
  least-squares residuals, each divided by sqrt(1 - its leverage), and the residuals of the same regression taken again, not permutations of the
  residuals, so it keeps its level under heteroskedastic noise. `y` is still the response; seeded p-values differ from before.
- The functions and their arguments have R's names, in this language's case: `Bart.BartMachine`, `BartMachineCV`, `KFoldCv`, `VarSelectionByPermute`,
  `CovImportanceTest`, `InvestigateVarImportance`, `InteractionInvestigator`, `CalcCredibleIntervals`, `BartMachineGetPosterior`, ...; `confLevel`, `numDrawsPerRow`,
  `numReplicates`, `holdoutShare`, `probRuleClass`, `kFolds`, `foldsVec`, `lossFunction`. `Bart.BartMachineClasses` makes the type of model that the response asks for.
- `PdPlot` of a plain and of a multiclass model (`pd_plot()`): the averages and the figure. `Plots.PlotConvergenceDiagnostics` (`plot_convergence_diagnostics()`): R's four figures.
- `BartPredictForTestData` (`bart_predict_for_test_data()`) of a plain and of a multiclass model: the predictions of new data and their errors.
- `ExtendedModel.BartMachineGetSdPosterior` (`bart_machine_get_sd_posterior()`): the draws of the standard deviation of the noise.
- `CountType` (R's `type`): whether `GetVarCountsOverChain`, `GetVarPropsOverChain`, `InvestigateVarImportance` and `Tidy` count splits or trees.
- `BartModel.Summary(labels, probRuleClass)`: the text of R's `summary()` and `print()`, line for line, made by the engine (the settings, the
  build time and cores, sigma^2, R-hat, the in-sample fit or the confusion matrix; a loaded model says it has no training data). `ToString()`
  stays one line. `NumRows`: the rows of the training data, 0 for a loaded model.
- `WrapperModel.Summary()`: R's `print()` of the models built on the fits (causal, survival, competing risks, recurrent events, hurdle), and
  `MulticlassModel.Summary()`: R's `summary()` / `print()` of a multiclass model, line for line, made by the engine.
- The engine's new defaults (sparse prior on, `SampleK` drawn for classification only) come from the engine: `BartOptions.SampleK` is now a
  `bool?`, null for that default.
- `BartOptions.Sparse` is a `bool?`, null by default, which means the default of the model: the sparse prior is on, but off for
  `BartMachineCausal`, whose small average effects it shrinks (engine 2.3.0).
- `WrapperModel`: the models built on BART fits, as R's `bart_machine_causal()`, `bart_machine_survival()`,
  `bart_machine_competing_risks()`, `bart_machine_recurrent()` and `bart_machine_hurdle()` (`BartMachineCausal`, `BartMachineSurvival`, `BartMachineCompetingRisks`,
  `BartMachineRecurrent`, `BartMachineHurdle`; `WrapperModel.FitAsync` runs them on a thread of their own), with every option of `BartOptions` and the new `WrapperOptions`, progress and cancellation;
  summaries, the results of fitting, causal effects at new rows, survival curves, RMST and median survival, hazard ratios, recurrent events
  of new subjects, hurdle predictions, all as `NamedArrays` (arrays by R's names); save and load (version 3 of the model file).
- `MulticlassModel` and `MulticlassOptions`: three or more classes, as R's `bartMachine()` with a factor of more than two levels (the
  methods `ProbitIndependent`, the default, `Sequential` and `Probit`): probabilities, their draws and credible intervals, classes, the
  results of fitting, the covariances of the probit, `MulticlassModel.Errors`; save and load with the class labels. `Response.Classes` takes
  three or more classes (`AllClasses`), and `Bart.BartMachineClasses` makes a `BartModel` or a `MulticlassModel` as R does.
- `Bart.BartMachineLoad` and `Bart.FromBytes` read a model file of any kind and return an `ISavedModel` (`BartModel`, `WrapperModel` or `MulticlassModel`); `Bart.KindOf`,
  `Bart.KindName` and `ModelKind` tell the kind.
- `BartModel.BartMachineSave` and `ToBytes` write version 2 of the model file (compact trees); `BartMachineSave(path, version)` and `ToBytes(version)` also write
  version 1, the layout of 2.2. Files of version 1 still load.
- `BartModel`: regression and classification with every option of the engine, `Bart.BartMachine` and `Bart.BartMachineAsync` with `IProgress<double>` and
  `CancellationToken`, predictions, posterior draws, credible and prediction intervals, partial dependence, draws of sigma^2, split and
  interaction counts, inclusion proportions, convergence diagnostics, the shapes of the trees and the record of the sampler.
- `BartData`: numbers and factors with names and missing values.
- `Bart`: cross-validation over a grid, the permutation test, variable selection, variable importance and interactions over several models,
  the error by the number of trees, the Shapiro-Wilk test.
- `Plots` and `Figure`: the plots of the R package as PNG files, RGBA pixels (`BartImage`) and JSON.
- Models are saved in the engine's format, which the packages for all languages read.
- `Grid.Concat` (grids whose points are not all combinations, such as R's pairs of nu and q, in one cross-validation).
- The vignette (`docs/vignette.md`): the counterpart of R's, with R's numbers.
- The file of a classification of two classes holds the names of its classes, as text, so a loaded model has them. `Bart.BartMachineLoad(path, labels)` and `BartModel.FromBytes` take names for files without
  them, such as those of bartMachine 2.2; names that contradict the file, also the same two in the other order, are an error. The version of the file is by default
  the one that holds all of the model (3 for a classification with names, else 2); versions 1 and 2 have no names.
