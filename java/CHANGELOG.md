# Changelog

The versions of this package follow the engine's major.minor: 2.3.x runs the engine of bartMachine 2.3, gives the same results for a seed as every
other package of 2.3, and reads and writes its model file. The patch number is this package's own. `Bart.engineVersion()` gives the engine's full
version.

## 2.3.0 (unreleased)

The first release, with the engine of bartMachine 2.3 and its model file. Versions follow the engine's major.minor.

- Every index counts from 0, as Java's do (README, Indexing): the rows of `ConvergenceOptions.withRows` and the `row`, `rows` and
  `chains_f` of `convergenceDiagnostics` (they counted from 1, as R's), and the folds given to `Bart.crossValidate`, now 0 to k - 1 (they
  were 1 to k). The node table and the leaves already counted trees, nodes and features from 0.
- `record_time`, the position in the grid of times of each person-time record (`WrapperModel.fitResults()` of the survival, competing-risks
  and recurrent-event models, and `WrapperModel.recurrent`), counts from 0 like every other index (it counted from 1, as the C interface's).
- `BartModel.convergenceDiagnostics()` (and with the training data and `ConvergenceOptions`): R's `bart_machine_convergence_diagnostics()` and its
  printed text, as a `ConvergenceDiagnostics` (the values and the text). `Bart.linearityTest` (R's `linearity_test()`), `Bart.olsResiduals`,
  `Bart.permutationTest(..., stopAlpha, run)` and `Bart.permutationStopAfter` (R's `stop_alpha`), `Bart.modelMatrix` (`dummify_data()`), and
  the nodes: `BartModel.leaves`, `sameLeaf` (`node_prediction_training_data_indices()`), `projectionWeights` (`get_projection_weights()`) and
  `nodeTable` (`extract_raw_node_data()`), with the option `keepLeafYAvg` for its leaf averages and posterior moments.
- `Bart.linearityTest` calls the engine's `bart_linearity_test`, as R's `linearity_test()` now does: its null draws are sign flips of the
  least-squares residuals, each divided by sqrt(1 - its leverage), and the residuals of the same regression taken again, not permutations of the
  residuals, so it keeps its level under heteroskedastic noise. `y` is still the response; seeded p-values differ from before.
- Argument names follow R's 2.1.0 scheme: `confLevel` (was `coverage`) in the intervals, plots and the models built on the fits;
  `numDrawsPerRow` (was `drawsPerRow`); `numReplicates` in `variableImportance`, `interactions` (and `Interactions.numReplicates()`) and
  `SelectionOptions` (was `numModels`, `numForAverage`); `treeCounts` and `holdoutShare` in `rmseByNumTrees` (were `numTrees`, `heldOut`);
  `probRule` in `classify` (was `threshold`), as in `summary` and `classificationErrors`.
- `BartModel.summary()` and `summary(labels, probRule)`: the text of R's `summary()` and `print()`, line for line, made by the engine (the
  settings, the build time and cores, sigma^2, R-hat, the in-sample fit or the confusion matrix; a loaded model says it has no training data).
  `toString()` stays one line. `numRows()`: the rows of the training data, 0 for a loaded model.
- `WrapperModel.summaryText()`: R's `print()` of the models built on the fits (causal, survival, competing risks, recurrent events, hurdle), and
  `MulticlassModel.summary()`: R's `summary()` / `print()` of a multiclass model, line for line, made by the engine.
- The engine's new defaults (sparse prior on, `sampleK` drawn for classification only) come from the engine: `BartOptions.sampleK()` is
  now a `Boolean`, null for that default, and the builder's `sampleK(Boolean)` takes null for it.
- `WrapperModel`: the models built on BART fits, as R's `bart_machine_causal()`, `bart_machine_survival()`,
  `bart_machine_competing_risks()`, `bart_machine_recurrent()` and `bart_machine_hurdle()` (`fitCausal`, `fitSurvival`, `fitCompetingRisks`,
  `fitRecurrent`, `fitHurdle`), with every option of `BartOptions` and the new `WrapperOptions`; summaries, the results of fitting, causal
  effects at new rows, survival curves, RMST and median survival, hazard ratios, recurrent events of new subjects, hurdle predictions, all as
  `Results` (arrays by R's names); save and load (version 3 of the model file).
- `MulticlassModel` and `MulticlassOptions`: three or more classes, as R's `bartMachine()` with a factor of more than two levels (the
  methods `PROBIT_INDEPENDENT`, the default, `SEQUENTIAL` and `PROBIT`): probabilities, their draws and credible intervals, classes, the
  results of fitting, the covariances of the probit, `MulticlassModel.errors`; save and load with the class labels. `Response.classes` takes
  three or more classes, and `Bart.fit` makes a `BartModel` or a `MulticlassModel` as R does.
- `Bart.load` and `Bart.fromBytes` read a model file of any kind and return a `SavedModel` (`BartModel`, `WrapperModel` or `MulticlassModel`); `Bart.kindOf`
  and `ModelKind` tell the kind.
- `BartModel.save` and `toBytes` write version 2 of the model file (compact trees); `save(file, version)` and `toBytes(version)` also write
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
