# Changelog

The versions of this package follow the engine's major.minor: 2.3.x runs the engine of bartMachine 2.3, gives the same results for a seed as every
other package of 2.3, and reads and writes its model file. The patch number is this package's own. `Bart::engineVersion()` gives the engine's full
version.

## 2.3.0 (unreleased)

The first release, with the engine of bartMachine 2.3 and its model file. Versions follow the engine's major.minor.

- The checks of R's assumptions about the noise: `checkAssumptionHomoskedasticity` (`check_assumption_homoskedasticity()`), `checkAssumptionIndependence`
  (`check_assumption_independence()`) and `checkAssumptionErrorNormality` (`check_assumption_error_normality()`), whose results are
  `AssumptionChecks`. Those of normality and homoskedasticity have R's plot as `figure` unless `plot` is false; `Plots::residuals()`, which made both, is gone.
- `summaryValues`, the list that R's `summary()` returns (plain, multiclass and extended models); `glance` and `tidy` of R's generics, `tidy`
  and `augment` of a causal model; `Bart::buildInfo` (`bart_machine_build_info()`).
- With `verbose` the fits of an `ExtendedModel` and a `BcfModel` print R's messages too.
- Multiclass models: `MulticlassModel::partialDependence` (`pd_plot()`), `MulticlassModel::variableImportance` (`investigate_var_importance()`,
  a `MulticlassImportance`) and `MulticlassModel::permutationTest` (`cov_importance_test()`; `Bart::permutationTest` passes three or more classes on to it),
  with their plots. `checkAssumptionErrorNormality` also for a regression that is an `ExtendedModel`.
- `ExtendedModel` and `ExtendedOptions`: the models whose sampler does more than the trees, as R's `bartMachine()` with `linear_covariates`,
  `random_intercepts`, `censored` or `y_upper`, `heteroskedastic`, or an ordered factor as the response (`fitOrdinal`, with the probit or cloglog link):
  predictions with intervals and draws, `linearPart`, `cutpoints`, `aftSurvival` (`bart_machine_aft_survival()`), `trees`, `classify`, R's `summary`.
- `BcfModel` and `BcfOptions`: Bayesian causal forests, R's `bart_machine_bcf()`, with given or estimated propensity scores: `results`, `fitResults`,
  `causalEffects` at new rows, R's text (`summaryText`). Its options start from `BcfModel::defaultOptions()`, which are not those of a plain model.
- Both are saved in the model file that R reads, and `Bart::load` recognizes them (`ModelKind` has six new kinds).
- `fitCv` with `verbose` also prints the messages of the model it builds, after the chosen setting, as R does.
  The functions that fit a `WrapperModel` take `$verbose` like the others; as in R, they print nothing.
- **`Bart::crossValidate()` is R's `k_fold_cv()` now, and its default loss for classification is the Brier score**, as in R: `$best` and `$errors` were by
  the misclassification error, which `loss: 'misclassification'` still gives. The engine computes the errors and the best point: `$l1Err`, `$l2Err`, `$rmse`,
  `$pseudoRsq`, or `$confusionMatrix` (`ConfusionMatrix`), `$misclassificationError`, `$brierScore`, `$logLoss`; `$oosError` (`$errors` is the same),
  `$folds`. `$best` is null if no error is defined. A fold's model of a regression has one chain unless `numChains` is set, as in R (it had one per
  thread). A response of three or more classes is refused; its codes were taken for numbers before, and also by variable selection
  and the other functions of `Bart` for regression and two classes.
- `Bart::fitCv()`, `Model::fitCv()` and `MulticlassModel::fitCv()`, R's `bartMachineCV()`: the model of all rows with the best setting, the table of the
  settings tried, the folds and the trials of a search (`CvFit`). `CvOptions`: the values to try, the folds, the loss, and the search (`'grid'`, `'random'`,
  `'halving'`, `'bayesopt'`). `Bart::selectVariablesCv()`, R's `var_selection_by_permute_cv()` (`VariableSelectionCv`).
- `verbose: true` prints R's messages (`fit()`, `fitCv()`) and raises its warnings as `E_USER_WARNING` (variable selection with too few permutations;
  predictions for new data with columns or levels that the training data did not have). It is off by default. A response of integers gets R's message that a
  regression is run (`Response::$integers`).
- `splitCounts(countTrees: true)` and `inclusionProportions(countTrees: true)` count the trees that use a feature instead of the splits;
  `splitProbabilities()` and `splitConcentrations()` of the sparse prior; `scaledProjectionWeights()` (`get_projection_weights(regression_kludge = TRUE)`);
  `MulticlassModel::convergenceDiagnostics()` with R's text.
- Every index counts from 0, as PHP's lists do (README, Indexing): the `rows` of `Model::convergenceDiagnostics()` and the `row`, `rows` and
  `chains_f` of its results (they counted from 1, as R's), and the folds given to `Bart::crossValidate()`, now 0 to k - 1 (they were 1 to k).
  The node table and the leaves already counted trees, nodes and features from 0.
- `record_time`, the position in the grid of times of each person-time record (`WrapperModel::fitResults()` of the survival, competing-risks
  and recurrent-event models, and `WrapperModel::recurrent()`), counts from 0 like every other index (it counted from 1, as the C interface's).
- `Model::convergenceDiagnostics()`: R's `bart_machine_convergence_diagnostics()` and its printed text, as a `ConvergenceDiagnostics` (the values
  and the text; `echo` prints it). `Bart::linearityTest()` (R's `linearity_test()`), `Bart::olsResiduals()`, `Bart::permutationTest(...,
  stopAlpha:)` and `Bart::permutationStopAfter()` (R's `stop_alpha`), `Bart::modelMatrix()` (`dummify_data()`), and the nodes: `Model::leaves()`,
  `sameLeaf()` (`node_prediction_training_data_indices()`), `projectionWeights()` (`get_projection_weights()`) and `nodeTable()`
  (`extract_raw_node_data()`), with the option `keepLeafYAvg` for its leaf averages and posterior moments.
- `Bart::linearityTest()` draws its null by sign flips of the leverage-scaled OLS residuals, re-projected on the design, as R's
  `linearity_test()` now does (`bart_linearity_test()`), not by permuting the residuals, so it keeps its level under heteroskedastic noise.
- Argument names follow R's 2.1.0 scheme: `$confLevel` (was `$coverage`) in the intervals, plots and the models built on the fits;
  `$numDrawsPerRow` (was `$drawsPerRow`); `$numReplicates` in `variableImportance()`, `interactions()` (and `Interactions::$numReplicates`)
  and `selectVariables()` (was `$numModels`, `$numForAverage`); `$treeCounts` and `$holdoutShare` in `rmseByNumTrees()` (were `$numTrees`,
  `$heldOut`); `$probRule` in `classify()` (was `$threshold`), as in `summary()` and `classificationErrors()`. `Bart::replicates()` no
  longer needs the settings: `$options` defaults to null and `$numModels` to 9 (with the model itself, R's 10).
- `Model::summary($classLabels, $probRule)`: the text of R's `summary()` and `print()`, line for line, made by the engine (the settings, the
  build time and cores, sigma^2, R-hat, the in-sample fit or the confusion matrix; a loaded model says it has no training data). `Model` is
  now `Stringable`: `echo $model` prints one line. `numRows()`: the rows of the training data, 0 for a loaded model.
- `WrapperModel::summaryText()`: R's `print()` of the models built on the fits (causal, survival, competing risks, recurrent events, hurdle), and
  `MulticlassModel::summary()`: R's `summary()` / `print()` of a multiclass model, line for line, made by the engine.
- The engine's new defaults (sparse prior on, `sampleK` drawn for classification only) come from the engine: `Options::$sampleK` is now
  `?bool`, null for that default.
- `WrapperModel`: the models built on BART fits, as R's `bart_machine_causal()`, `bart_machine_survival()`,
  `bart_machine_competing_risks()`, `bart_machine_recurrent()` and `bart_machine_hurdle()` (`fitCausal()`, `fitSurvival()`,
  `fitCompetingRisks()`, `fitRecurrent()`, `fitHurdle()`), with every option of `Options` and the new `WrapperOptions`, progress functions
  and time limits; summaries, the results of fitting, causal effects at new rows, survival curves, RMST and median survival, hazard ratios,
  recurrent events of new subjects, hurdle predictions, all as `Results` (arrays by R's names); save, load and `serialize()` (version 3 of
  the model file).
- `MulticlassModel` and `MulticlassOptions`: three or more classes, as R's `bartMachine()` with a factor of more than two levels (the
  methods `probit_independent`, the default, `sequential` and `probit`): probabilities, their draws and credible intervals, classes, the results
  of fitting, the covariances of the probit, `MulticlassModel::errors()`; save and load with the class labels. `Response::classes()` takes
  three or more classes, and `Bart::fit()` makes a `Model` or a `MulticlassModel` as R does.
- `Bart::load()` and `Bart::fromBytes()` read a model file of any kind and return a `Model`, a `WrapperModel` or a `MulticlassModel`; `Bart::kindOf()` and the
  enum `ModelKind` tell the kind.
- `Model::save()` and `toBytes()` write version 2 of the model file (compact trees); their new argument `$version` also writes version 1,
  the layout of 2.2. Files of version 1 still load.
- `Model`: regression and classification with every option of the engine, predictions, posterior draws, credible and prediction intervals,
  partial dependence, draws of sigma^2, split and interaction counts, inclusion proportions, convergence diagnostics, the shapes of the trees
  and the record of the sampler; `serialize()` works.
- `DataTable`: numbers and factors with names and missing values, from columns or rows.
- `Bart`: cross-validation over a grid, the permutation test, variable selection, variable importance and interactions over several models,
  the error by the number of trees, the Shapiro-Wilk test.
- `Plots` and `Figure`: the plots of the R package as PNG files, `GdImage`, RGBA pixels and JSON.
- Time limits without callbacks on Linux, progress functions, and `preload.php` for web servers.
- Models are saved in the engine's format, which the packages for all languages read.
- `Bart::crossValidate` takes a list of grids (points that are not all combinations, such as R's pairs of nu and q, in one cross-validation).
- The vignette (`docs/vignette.md`): the counterpart of R's, with R's numbers.
