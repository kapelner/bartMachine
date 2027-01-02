# Changelog

The versions of this package follow the engine's major.minor: 2.4.x runs the engine of bartMachine 2.4, gives the same results for a seed as every
other package of 2.4, and reads and writes its model file. The patch number is this package's own. `Bart.engineVersion()` gives the engine's full
version.

## 2.4.0 (unreleased)

The first release, with the engine of bartMachine 2.4 and its model file. Versions follow the engine's major.minor.

- `SummarizePosteriorVia` (`MEAN`, `MEDIAN` or `MODE`), R's `summarize_posterior_via`: whether the prediction of a regression is the mean (the default), the median or the mode of the
  posterior draws of a row, for `predict`, `bartPredictForTestData` and `Bart.kFoldCv`, whose errors are then those of these predictions. Use the median for a
  model of log(y) with heteroskedastic noise, of which a few extreme draws can make the mean far too large: `unreliable_means` of the results counts the rows where they
  do, and with `RunOptions.withVerbose` R's warning says so. The held-out errors of `summary` and `summaryValues` have both too.
- `Bart.bartMachineBcf` takes missing values of the covariates: each covariate that has some is predicted from the other covariates, never from the treatment or the response, by a model of its
  own, also in new data. With `BcfOptions.Builder.impute` false they are an error. A loaded model has not these models and needs new data without missing values.
- A numeric covariate with the name of a column that the model adds (`time`, `num_previous`, `time_since`, `treatment`, `propensity_score`, and `propensity` of a causal forest) is no longer an
  error: it is called `x_<name>` in the trees and variable importances, with a warning on the standard error. The data, also new data, keep the name.
- Models built in the background, R's `wait = FALSE`: `Bart.bartMachineNoWait` and such a method for every other kind of model and the cross-validations
  (`bartMachineMulticlassNoWait`, `bartMachineCausalNoWait`, `bartMachineCVNoWait`, ...) return a `BartMachineBuild` at once. Its `bartMachineProgress` tells how far it is and,
  for plain, extended and ordinal models, how well the chains agree so far (`convergence()`, `samplingError()`); `bartMachineStop` ends it early with the draws that there are, and
  `bartMachineWait` returns the model or, of a cross-validation, the `CvFit`.
- `bartMachineWatch` of a `BartMachineBuild`, R's `bart_machine_watch()`: plots sigma^2 (or the number of leaves) of every chain while the model is built. A function gets the plot, a `Figure`,
  with the progress and the draws so far, every so many seconds until the build has ended; with `null` seconds it plots once.
- The summary has R's line on the sampling error of the mean prediction, a share of the variance of the response, for a model of two chains or more, and `summaryValues()` has the number, `sampling_error`.
- The convergence diagnostics of a model with random intercepts also check the variance between the groups, as R's: `tau_sq` in the text, quantity 5 in the results.
- `WrapperOptions.Builder.sparseCovariatesOnly` for `bartMachineCausal`, as in R: the sparse prior for the covariates, but not for the treatment and the propensity score, whose small effects it would shrink. For observational studies
  with a numeric response and many covariates of which few matter; off by default.
- Quantile BART, as in R: the option `quantile`, a probability strictly between 0 and 1, makes a regression of that quantile of the response instead of its mean, alone or with linear
  covariates and random intercepts. `k` is then 5 unless it is given. The errors, also of `bartPredictForTestData` and `kFoldCv`, are the check loss, the pseudo-R^1 and the share of
  the responses at most their predictions (`QuantileErrors`); there are credible but no prediction intervals.
- Cross-validation of the noise of a regression, as R's `loss_function = "log_density"` and `heteroskedastic_cvs`: `CvOptions.Loss.RMSE` and `LOG_DENSITY` (minus the mean log
  predictive density of the held-out responses; `CrossValidation.logDensity()` and `pointwiseLogDensity()`), `heteroskedasticCvs`, `heteroskedastic` and `numVarianceTrees` of
  `CvOptions`, and forms of `Bart.kFoldCv` with `ExtendedOptions` for a numeric response. A heteroskedastic model that `Bart.bartMachineCV` chooses is `CvFit.extended()`, and
  `CvFit.model()` is then null; `Bart.bartMachineClassesCV` has either kind as `model()`.
- `variancePriorSd` of the builders of `ExtendedOptions` and `CvOptions`, as R's `variance_prior_sd`: how much the standard deviation s(x) of heteroskedastic noise may vary a priori, the prior standard deviation of
  log s²(x) (1.5). With a probability of about 95% s(x) is a priori within a factor of its exponential of the prior estimate of sigma. The default changes nothing.
- `BartOptions.k()` is now an `OptionalDouble`, empty unless it is given: the engine then takes 2, or 5 with a quantile, so models without one are the same as before. Code that reads it as a number has to
  allow for that.
- Nonparametric errors, as R's `nonparametric_errors` and `error_prior`: `BartOptions.Builder.nonparametricErrors(true)` and `errorPrior(ErrorPrior)` for `Bart.bartMachineExtended`. The
  errors of a regression are a Dirichlet-process mixture of normals instead of normal; the prediction intervals of the `ExtendedModel` (`hasNonparametricErrors()`) are
  those of the mixture, `getErrorDensity()` gives its density, and its file has a kind of its own (38).
- `Bart.bartMachineCount` (R's `bart_machine_count()`): Poisson and negative binomial regression of counts with log-linear BART (Murray 2021), with exposures; its predictions have the
  expected count with its interval, the exact prediction interval of a new count and the probability of a zero. The multiclass method `LOGIT`: multinomial logistic
  regression. Model files of both, as R's.
- `rhat` of the summary's text and numbers and of glance is, as in R, the largest split R-hat of f(x) at 50 training rows (`f(x)`, the whole one with a linear part or random intercepts); NaN
  (missing) for a model from a file. `summary(HeldOutData)` and `summaryValues(HeldOutData)`: also the errors at test data (RMSE and
  coverage of the 95% prediction intervals, or the share misclassified and the Brier score), R's `summary(new_data = , new_y = )`.
- `RunOptions.withPrintTreeIllustrations(true)`, for `bartMachine`, `bartMachineExtended`, `bartMachineOrdinal`, `bartMachineCV` and `bartMachineExtendedCV`: R's option of
  this name, off by default, which draws the trees of the new model to PNG files in the working directory, a file per posterior sample (`BART_sample_00001.png`,
  ...), with R's nodes, rules and values.
- R's checks of fitted models, as methods of every `SavedModel` with `CheckOptions`: `checkCalibration` (`check_calibration()`), `logPredictiveDensity`
  (`log_predictive_density()`), `checkPosteriorPredictive` (`check_posterior_predictive()`, also with your own statistics), `checkSurvivalPredictions`
  (`check_survival_predictions()`), `checkCausalAssumptions` (`check_causal_assumptions()`), `checkSystematicErrorRegions` (`check_systematic_error_regions()`) and
  `checkExtrapolation` (`check_extrapolation()`). Their result, `ModelCheck`, has R's tables and arrays, the text that R prints and R's plots.
- The check of the calibration also shows whether the 90% prediction intervals (`coverageLevel`) hold for small and for large predictions: `coverageByPrediction()`, their coverage in
  4 groups (`numGroups`) by the size of the held-out prediction, below the tests in the text and in the plot, and a test, `coverage`, of whether it differs between them.
- The checks of R's assumptions about the noise: `checkAssumptionHomoskedasticity` (`check_assumption_homoskedasticity()`), `checkAssumptionIndependence`
  (`check_assumption_independence()`) and `checkAssumptionErrorNormality` (`check_assumption_error_normality()`), whose results are
  `AssumptionChecks`. Those of normality and homoskedasticity have R's plot as `figure` unless `plot` is false.
- Tuning, tests, importance and selection for ordinal responses, also with linear covariates and random intercepts: forms of `Bart.kFoldCv` (an `OrdinalCrossValidation`),
  `bartMachineCV`, `covImportanceTest`, `investigateVarImportance`, `interactionInvestigator`, `varSelectionByPermute` and `varSelectionByPermuteCv` with the labels and
  `ExtendedOptions`; `ExtendedModel.pdPlot` (an `OrdinalPartialDependence`). The loss is
  the ranked probability score, `CvOptions.Loss.RPS`, unless another is given.
- `summaryValues`, the list that R's `summary()` returns (plain, multiclass and extended models); `glance` and `tidy` of R's generics, `tidy`
  and `augment` of a causal model; `Bart.bartMachineBuildInfo` (`bart_machine_build_info()`).
- Prediction on a GPU by NVIDIA, AMD, Intel or Apple (R's functions of these names): `Bart.setBartMachineGpu` chooses it, `Bart.bartMachineGpuStatus` says what is used
  and why, `Bart.bartMachineGpuDevices` lists the GPUs. Off by default; it needs a library that is built separately (`gpu/README.md` in the repository).
- With `verbose` the fits of an `ExtendedModel` and a `BcfModel` print R's messages too.
- Multiclass models: `MulticlassModel.pdPlot` (`pd_plot()`), `MulticlassModel.investigateVarImportance` (`investigate_var_importance()`,
  a `MulticlassImportance`) and `MulticlassModel.covImportanceTest` (`cov_importance_test()`; `Bart.covImportanceTest` passes three or more classes on to it),
  with their plots. `checkAssumptionErrorNormality` also for a regression that is an `ExtendedModel`.
- `ExtendedModel` and `ExtendedOptions`: the models whose sampler does more than the trees, as R's `bartMachine()` with `linear_covariates`,
  `random_intercepts`, `censored` or `y_upper`, `heteroskedastic`, or an ordered factor as the response (`bartMachineOrdinal`, with the probit or cloglog link):
  predictions with intervals and draws, `getLinearPart`, `getCutpoints`, `bartMachineAftSurvival` (`bart_machine_aft_survival()`), `trees`, `predictClass`, R's `summary`.
- `BartOptions.ResponseTransform.LOG` (`BartOptions.Builder.responseTransform`, R's `response_transform`): `Bart.bartMachineExtended` fits a model of log(y), y > 0, that predicts
  on the scale of y (`ExtendedModel.isLogResponse`, `ModelKind.LOG_RESPONSE`), `Bart.kFoldCv` gives errors on that scale, and `Bart.bartMachineExtendedCV` is `bartMachineCV`
  for such a model.
- `BcfModel` and `BcfOptions`: Bayesian causal forests, R's `bart_machine_bcf()`, with given or estimated propensity scores: `summaryValues`, `fitResults`,
  `bcfEffects` at new rows, R's text (`summary`). Its options start from `BcfModel.defaultOptions()`, which are not those of a plain model.
- Both are saved in the model file that R reads, and `Bart.bartMachineLoad` recognizes them (`ModelKind` has six new kinds). `ExtendedModel` and `BcfModel` are new
  cases of the sealed `SavedModel`, so a `switch` over it without `default` must name them.
- `bartMachineCV` with `verbose` also prints the messages of the model it builds, after the chosen setting, as R does.
- **`Bart.kFoldCv` is R's `k_fold_cv()` now, and its default loss for classification is the Brier score**, as in R: `CrossValidation.best()`
  and `errors()` were by the misclassification error, which `kFoldCv(..., CvOptions.Loss.MISCLASSIFICATION, 0.5, run)` still gives. The
  engine computes the errors and the best point: `l1Err`, `l2Err`, `rmse`, `pseudoRsq`, or `confusionMatrix` (`ConfusionMatrix`),
  `misclassificationError`, `brierScore`, `logLoss`; `oosError` (`errors()` is the same), `folds`. A fold's model of a regression has one chain unless
  `numChains` is set, as in R (it had one per thread). A response of three or more classes is refused; its codes were taken for numbers before, and also
  by variable selection and the other functions of `Bart` for regression and two classes.
- `Bart.bartMachineClassesCV`, `Bart.bartMachineCV` and `Bart.bartMachineMulticlassCV`, R's `bartMachineCV()`: the model of all rows with the best setting, the table of the
  settings tried, the folds and the trials of a search (`CvFit`). `CvOptions`: the values to try, the folds, the loss, and the search (all combinations,
  random, successive halving, Bayesian optimization). `Bart.varSelectionByPermuteCv`, R's `var_selection_by_permute_cv()` (`SelectionCvOptions`,
  `VariableSelectionCv`, `SelectionRule`).
- `RunOptions.withVerbose(true)` prints R's messages (`Bart.bartMachineClasses`, `Bart.bartMachineClassesCV`) and warnings (variable selection with too few permutations; new data with
  columns or levels that the training data did not have). It is off by default. The functions that predict take a `RunOptions` for it.
- `splitProbabilities()` and
  `splitConcentrations()` of the sparse prior; `getProjectionWeights` with the response (`get_projection_weights(regression_kludge = TRUE)`);
  `MulticlassModel.bartMachineConvergenceDiagnostics` with R's text.
- `ExtendedModel.bartMachineConvergenceDiagnostics`, as R's: f(x) is that of the whole model, with the linear part and the random intercepts, not of its `trees()` alone.
- Every index counts from 0, as Java's do (README, Indexing): the rows of `ConvergenceOptions.withRows` and the `row`, `rows` and
  `chains_f` of `bartMachineConvergenceDiagnostics` (they counted from 1, as R's), and the folds given to `Bart.kFoldCv`, now 0 to k - 1 (they
  were 1 to k). The node table and the leaves already counted trees, nodes and features from 0.
- `record_time`, the position in the grid of times of each person-time record (`WrapperModel.fitResults()` of the survival, competing-risks
  and recurrent-event models, and `WrapperModel.predictRecurrent`), counts from 0 like every other index (it counted from 1, as the C interface's).
- `BartModel.bartMachineConvergenceDiagnostics()` (and with the training data and `ConvergenceOptions`): R's `bart_machine_convergence_diagnostics()` and its
  printed text, as a `ConvergenceDiagnostics` (the values and the text). `Bart.linearityTest` (R's `linearity_test()`), `Bart.olsResiduals`,
  `Bart.covImportanceTest(..., stopAlpha, run)` and `Bart.permutationStopAfter` (R's `stop_alpha`), `Bart.dummifyData` (`dummify_data()`), and
  the nodes: `BartModel.leaves`, `nodePredictionTrainingDataIndices` (`node_prediction_training_data_indices()`), `getProjectionWeights` (`get_projection_weights()`) and
  `extractRawNodeData` (`extract_raw_node_data()`), with the option `keepLeafYAvg` for its leaf averages and posterior moments.
- `Bart.linearityTest` calls the engine's `bart_linearity_test`, as R's `linearity_test()` now does: its null draws are sign flips of the
  least-squares residuals, each divided by sqrt(1 - its leverage), and the residuals of the same regression taken again, not permutations of the
  residuals, so it keeps its level under heteroskedastic noise. `y` is still the response; seeded p-values differ from before.
- The functions and their arguments have R's names, in this language's case: `Bart.bartMachine`, `bartMachineCV`, `kFoldCv`, `varSelectionByPermute`,
  `covImportanceTest`, `investigateVarImportance`, `interactionInvestigator`, `calcCredibleIntervals`, `bartMachineGetPosterior`, ...; `confLevel`, `numDrawsPerRow`,
  `numReplicates`, `holdoutShare`, `probRuleClass`, `kFolds`, `foldsVec`, `lossFunction`. `Bart.bartMachineClasses` makes the type of model that the response asks for.
- `pdPlot` of a plain and of a multiclass model (`pd_plot()`): the averages and the figure. `Plots.plotConvergenceDiagnostics` (`plot_convergence_diagnostics()`): R's four figures.
- `bartPredictForTestData` (`bart_predict_for_test_data()`) of a plain and of a multiclass model: the predictions of new data and their errors.
- `ExtendedModel.bartMachineGetSdPosterior` (`bart_machine_get_sd_posterior()`): the draws of the standard deviation of the noise.
- `CountType` (R's `type`): whether `getVarCountsOverChain`, `getVarPropsOverChain`, `investigateVarImportance` and `tidy` count splits or trees.
- `BartModel.summary()` and `summary(labels, probRuleClass)`: the text of R's `summary()` and `print()`, line for line, made by the engine (the
  settings, the build time and cores, sigma^2, R-hat, the in-sample fit or the confusion matrix; a loaded model says it has no training data).
  `toString()` stays one line. `numRows()`: the rows of the training data, 0 for a loaded model.
- `WrapperModel.summary()`: R's `print()` of the models built on the fits (causal, survival, competing risks, recurrent events, hurdle), and
  `MulticlassModel.summary()`: R's `summary()` / `print()` of a multiclass model, line for line, made by the engine.
- The engine's new defaults (sparse prior on, `sampleK` drawn for classification only) come from the engine: `BartOptions.sampleK()` is
  now a `Boolean`, null for that default, and the builder's `sampleK(Boolean)` takes null for it.
- `BartOptions.sparse()` is a `Boolean`, null by default, which means the default of the model: the sparse prior is on, but off for
  `bartMachineCausal`, whose small average effects it shrinks (engine 2.3.0).
- `WrapperModel`: the models built on BART fits, as R's `bart_machine_causal()`, `bart_machine_survival()`,
  `bart_machine_competing_risks()`, `bart_machine_recurrent()` and `bart_machine_hurdle()` (`bartMachineCausal`, `bartMachineSurvival`, `bartMachineCompetingRisks`,
  `bartMachineRecurrent`, `bartMachineHurdle`), with every option of `BartOptions` and the new `WrapperOptions`; summaries, the results of fitting, causal
  effects at new rows, survival curves, RMST and median survival, hazard ratios, recurrent events of new subjects, hurdle predictions, all as
  `Results` (arrays by R's names); save and load (version 3 of the model file).
- `MulticlassModel` and `MulticlassOptions`: three or more classes, as R's `bartMachine()` with a factor of more than two levels (the
  methods `PROBIT_INDEPENDENT`, the default, `SEQUENTIAL` and `PROBIT`): probabilities, their draws and credible intervals, classes, the
  results of fitting, the covariances of the probit, `MulticlassModel.errors`; save and load with the class labels. `Response.classes` takes
  three or more classes, and `Bart.bartMachineClasses` makes a `BartModel` or a `MulticlassModel` as R does.
- `Bart.bartMachineLoad` and `Bart.fromBytes` read a model file of any kind and return a `SavedModel` (`BartModel`, `WrapperModel` or `MulticlassModel`); `Bart.kindOf`
  and `ModelKind` tell the kind.
- `BartModel.bartMachineSave` and `toBytes` write version 2 of the model file (compact trees); `bartMachineSave(file, version)` and `toBytes(version)` also write
  version 1, the layout of 2.2. Files of version 1 still load.
- `BartModel`: regression and classification with every option of the engine, predictions, posterior draws, credible and prediction intervals,
  partial dependence, draws of sigma^2, split and interaction counts, inclusion proportions, convergence diagnostics, the shapes of the trees
  and the record of the sampler.
- `DataTable`: numbers and factors with names and missing values.
- `Bart`: cross-validation over a grid, the permutation test, variable selection, variable importance and interactions over several models,
  the error by the number of trees, the Shapiro-Wilk test.
- `Plots` and `Figure`: the plots of the R package as PNG files, `BufferedImage` and JSON.
- Models are saved in the engine's format, which the packages for all languages read.
- Calls stop when their thread is interrupted or their progress function asks for it.
- `Grid.concat` (grids whose points are not all combinations, such as R's pairs of nu and q, in one cross-validation) and `Matrix.of`.
- The vignette (`docs/vignette.md`): the counterpart of R's, with R's numbers.
- The file of a classification of two classes holds the names of its classes, as text, so a loaded model has them. `BartModel.withClassLabels` takes names for files without
  them, such as those of bartMachine 2.2; names that contradict the file, also the same two in the other order, are an error. The version of the file is by default
  the one that holds all of the model (3 for a classification with names, else 2); versions 1 and 2 have no names.
