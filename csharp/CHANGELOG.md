# Changelog

The versions of this package follow the engine's major.minor: 2.3.x runs the engine of bartMachine 2.3, gives the same results for a seed as every
other package of 2.3, and reads and writes its model file. The patch number is this package's own. `Bart.EngineVersion` gives the engine's full
version.

## 2.3.0 (unreleased)

The first release, with the engine of bartMachine 2.3 and its model file. Versions follow the engine's major.minor.

- The checks of R's assumptions about the noise: `CheckAssumptionHomoskedasticity` (`check_assumption_homoskedasticity()`), `CheckAssumptionIndependence`
  (`check_assumption_independence()`) and `CheckAssumptionErrorNormality` (`check_assumption_error_normality()`), whose results are
  `AssumptionChecks`. Those of normality and homoskedasticity have R's plot as `Figure` unless `Plot` is false; `Plots.Residuals`, which made both, is gone.
- `SummaryValues`, the list that R's `summary()` returns (plain, multiclass and extended models); `Glance` and `Tidy` of R's generics, `Tidy`
  and `Augment` of a causal model; `Bart.BuildInfo` (`bart_machine_build_info()`).
- With `verbose` the fits of an `ExtendedModel` and a `BcfModel` print R's messages too.
- Multiclass models: `MulticlassModel.PartialDependence` (`pd_plot()`), `MulticlassModel.VariableImportance` (`investigate_var_importance()`,
  a `MulticlassImportance`) and `MulticlassModel.PermutationTest` (`cov_importance_test()`; `Bart.PermutationTest` passes three or more classes on to it),
  with their plots. `CheckAssumptionErrorNormality` also for a regression that is an `ExtendedModel`.
- `ExtendedModel` and `ExtendedOptions`: the models whose sampler does more than the trees, as R's `bartMachine()` with `linear_covariates`,
  `random_intercepts`, `censored` or `y_upper`, `heteroskedastic`, or an ordered factor as the response (`FitOrdinal`, with the probit or cloglog link):
  predictions with intervals and draws, `LinearPart`, `Cutpoints`, `AftSurvival` (`bart_machine_aft_survival()`), `Trees`, `Classify`, R's `Summary`.
- `BcfModel` and `BcfOptions`: Bayesian causal forests, R's `bart_machine_bcf()`, with given or estimated propensity scores: `Results`, `FitResults`,
  `CausalEffects` at new rows, R's text (`SummaryText`). Its options start from `BcfModel.DefaultOptions`, which are not those of a plain model.
- Both are saved in the model file that R reads, and `Bart.Load` recognizes them (`ModelKind` has six new kinds).
- `FitCv` with `verbose` also prints the messages of the model it builds, after the chosen setting, as R does.
  The functions that fit a `WrapperModel` take `verbose` like the others; as in R, they print nothing.
- **`Bart.CrossValidate` is R's `k_fold_cv()` now, and its default loss for classification is the Brier score**, as in R: `CrossValidation.Best` and
  `Errors` were by the misclassification error, which `loss: CvLoss.Misclassification` still gives. The engine computes the errors and the best point:
  `L1Err`, `L2Err`, `Rmse`, `PseudoRsq`, or `ConfusionMatrix`, `MisclassificationError`, `BrierScore`, `LogLoss`; `OosError` (`Errors` is the same),
  `Folds`. A fold's model of a regression has one chain unless `NumChains` is set, as in R (it had one per thread). A response of three or more classes is
  refused; its codes were taken for numbers before, and also by variable selection and the other functions of `Bart` for regression
  and two classes. `CrossValidation` has no public constructor any more.
- `Bart.FitCv`, `BartModel.FitCv` and `MulticlassModel.FitCv`, R's `bartMachineCV()`: the model of all rows with the best setting, the table of the
  settings tried, the folds and the trials of a search (`CvFit<TModel>`). `CvOptions`: the values to try, the folds, the loss (`CvLoss`), and the search
  (`CvSearch`: all combinations, random, successive halving, Bayesian optimization). `Bart.SelectVariablesCv`, R's `var_selection_by_permute_cv()`
  (`VariableSelectionCv`, `SelectionRule`).
- `verbose: true` prints R's messages (`Fit`, `FitAsync`, `FitCv`) to the standard output and its warnings (variable selection with too few permutations;
  predictions for new data with columns or levels that the training data did not have) to the standard error. It is off by default.
- `SplitCounts(countTrees: true)` and `InclusionProportions(countTrees: true)` count the trees that use a feature instead of the splits;
  `SplitProbabilities()` and `SplitConcentrations()` of the sparse prior; `ScaledProjectionWeights` (`get_projection_weights(regression_kludge = TRUE)`);
  `MulticlassModel.ConvergenceDiagnostics` with R's text.
- Every index counts from 0, as C#'s do (README, Indexing): `ConvergenceOptions.Rows` and the `row`, `rows` and `chains_f` of
  `ConvergenceDiagnostics` (they counted from 1, as R's), and the folds given to `Bart.CrossValidate`, now 0 to k - 1 (they were 1 to k).
  The node table and the leaves already counted trees, nodes and features from 0.
- `record_time`, the position in the grid of times of each person-time record (`WrapperModel.FitResults()` of the survival, competing-risks
  and recurrent-event models, and `WrapperModel.Recurrent`), counts from 0 like every other index (it counted from 1, as the C interface's).
- `BartModel.ConvergenceDiagnostics(training, options, numThreads)`: R's `bart_machine_convergence_diagnostics()` and its printed text, as a
  `ConvergenceDiagnostics` (the values and the text; `ConvergenceOptions` holds R's defaults). `Bart.LinearityTest` (R's `linearity_test()`),
  `Bart.OlsResiduals`, `Bart.PermutationTest(..., stopAlpha:)` and `Bart.PermutationStopAfter` (R's `stop_alpha`), `Bart.ModelMatrix`
  (`dummify_data()`), and the nodes: `BartModel.Leaves`, `SameLeaf` (`node_prediction_training_data_indices()`), `ProjectionWeights`
  (`get_projection_weights()`) and `NodeTable` (`extract_raw_node_data()`), with the option `KeepLeafYAvg` for its leaf averages and posterior moments.
- `Bart.LinearityTest` calls the engine's `bart_linearity_test`, as R's `linearity_test()` now does: its null draws are sign flips of the
  least-squares residuals, each divided by sqrt(1 - its leverage), and the residuals of the same regression taken again, not permutations of the
  residuals, so it keeps its level under heteroskedastic noise. `y` is still the response; seeded p-values differ from before.
- Argument names follow R's 2.1.0 scheme: `confLevel` (was `coverage`) in the intervals, plots and the models built on the fits;
  `numDrawsPerRow` (was `drawsPerRow`); `numReplicates` in `VariableImportance`, `Interactions` (and `Interactions.NumReplicates`) and
  `SelectVariables` (was `numModels`, `numForAverage`); `treeCounts` and `holdoutShare` in `RmseByNumTrees` (were `numTrees`, `heldOut`);
  `probRule` in `Classify` (was `threshold`), as in `Summary` and `ClassificationErrors`. `Bart.Replicates` no longer needs the settings:
  `options` defaults to null and `numModels` to 9 (with the model itself, R's 10).
- `BartModel.Summary(labels, probRule)`: the text of R's `summary()` and `print()`, line for line, made by the engine (the settings, the
  build time and cores, sigma^2, R-hat, the in-sample fit or the confusion matrix; a loaded model says it has no training data). `ToString()`
  stays one line. `NumRows`: the rows of the training data, 0 for a loaded model.
- `WrapperModel.SummaryText()`: R's `print()` of the models built on the fits (causal, survival, competing risks, recurrent events, hurdle), and
  `MulticlassModel.Summary()`: R's `summary()` / `print()` of a multiclass model, line for line, made by the engine.
- The engine's new defaults (sparse prior on, `SampleK` drawn for classification only) come from the engine: `BartOptions.SampleK` is now a
  `bool?`, null for that default.
- `WrapperModel`: the models built on BART fits, as R's `bart_machine_causal()`, `bart_machine_survival()`,
  `bart_machine_competing_risks()`, `bart_machine_recurrent()` and `bart_machine_hurdle()` (`FitCausal`, `FitSurvival`, `FitCompetingRisks`,
  `FitRecurrent`, `FitHurdle`, `FitAsync`), with every option of `BartOptions` and the new `WrapperOptions`, progress and cancellation;
  summaries, the results of fitting, causal effects at new rows, survival curves, RMST and median survival, hazard ratios, recurrent events
  of new subjects, hurdle predictions, all as `NamedArrays` (arrays by R's names); save and load (version 3 of the model file).
- `MulticlassModel` and `MulticlassOptions`: three or more classes, as R's `bartMachine()` with a factor of more than two levels (the
  methods `ProbitIndependent`, the default, `Sequential` and `Probit`): probabilities, their draws and credible intervals, classes, the
  results of fitting, the covariances of the probit, `MulticlassModel.Errors`; save and load with the class labels. `Response.Classes` takes
  three or more classes (`AllClasses`), and `Bart.Fit` makes a `BartModel` or a `MulticlassModel` as R does.
- `Bart.Load` and `Bart.FromBytes` read a model file of any kind and return an `ISavedModel` (`BartModel`, `WrapperModel` or `MulticlassModel`); `Bart.KindOf`,
  `Bart.KindName` and `ModelKind` tell the kind.
- `BartModel.Save` and `ToBytes` write version 2 of the model file (compact trees); `Save(path, version)` and `ToBytes(version)` also write
  version 1, the layout of 2.2. Files of version 1 still load.
- `BartModel`: regression and classification with every option of the engine, `Fit` and `FitAsync` with `IProgress<double>` and
  `CancellationToken`, predictions, posterior draws, credible and prediction intervals, partial dependence, draws of sigma^2, split and
  interaction counts, inclusion proportions, convergence diagnostics, the shapes of the trees and the record of the sampler.
- `BartData`: numbers and factors with names and missing values.
- `Bart`: cross-validation over a grid, the permutation test, variable selection, variable importance and interactions over several models,
  the error by the number of trees, the Shapiro-Wilk test.
- `Plots` and `Figure`: the plots of the R package as PNG files, RGBA pixels (`BartImage`) and JSON.
- Models are saved in the engine's format, which the packages for all languages read.
- `Grid.Concat` (grids whose points are not all combinations, such as R's pairs of nu and q, in one cross-validation).
- The vignette (`docs/vignette.md`): the counterpart of R's, with R's numbers.
