# Changelog

## 2.3.0 (unreleased)

The first release, with the engine of bartMachine 2.3 and its model file. Versions follow the engine's major.minor: every 2.3.x holds the
engine of 2.3, gives the same results for a given seed and reads and writes R 2.3's model file; the patch number is this package's own.

- The assumptions about the noise: `checkAssumptionHomoskedasticity(model, X)`, `checkAssumptionIndependence(model, 'Order', ..., 'Groups', ..., 'Coordinates', ...)` and
  `checkAssumptionErrorNormality(model)` of a fitted regression (R's `check_assumption_*()`). The checks of the variance and of normality
  draw R's plots of the residuals (`'Plot', false`: they do not); `plotErrorAssumptions`, which drew both, is gone.
- The numbers of R's `summary()`, `summaryValues`, of plain, multiclass and extended models; R's `tidy` and `glance`; `tidy` and `augment` of a causal model and a causal forest;
  `bartmachine.buildInfo` (R's `bart_machine_build_info()`).
- More than two classes: `partialDependence`, `plotPartialDependence` and `varImportance` of a `MulticlassModel`, and `bartmachine.permutationTest` (R's `pd_plot()`,
  `investigate_var_importance()` and `cov_importance_test()`).
- `plotYVsYhat` also of an `ExtendedModel` that is a regression.
- `'Verbose'`, true of `fitExtended`, `fitOrdinal` and `fitBcf` prints R's lines too.
- `bartmachine.fitExtended` and `bartmachine.fitOrdinal`:
  the models whose sampler does more than the trees, as R's `bartMachine()` with `linear_covariates`, `random_intercepts`, `censored` or `y_upper`,
  `heteroskedastic`, or an ordered factor (probit or cumulative cloglog): a `bartmachine.ExtendedModel` with `predict`,
  `predictClass`, `linearPart`, `cutpoints`, `aftSurvival`, `treeModel`, `summary`, `fitResults`. Changed: `bartmachine.fit` of an ordinal categorical of more
  than two categories makes such a model, as R of an ordered factor, and no longer a `MulticlassModel`.
- Bayesian causal forests, R's `bart_machine_bcf()`: `bartmachine.fitBcf`: a `bartmachine.BcfModel` with `predict`, `estimates`, `summary`,
  `summaryText`, `fitResults`. `bartmachine.load` reads these files too (kinds 30 to 35).
- `bartmachine.fitCv` with `'Verbose'`, true also prints what R prints of the model that it builds with the chosen setting.
- `bartmachine.crossValidate` is now R's `k_fold_cv()`: besides `Points` and `Predictions` the result has `Folds`, R's errors by point (`L1_err`, `L2_err`,
  `rmse`, `PseudoRsq`; or `Classes`, `confusion_matrix`, `misclassification_error`, `brier_score`, `log_loss`), `oos_error` and `Best`, with the
  options `'Loss'` (`'brier'` by default) and `'ProbRule'`. Changed: without `'NumChains'` a fold's model of a regression has one chain, as in R, instead
  of one per thread, so such predictions differ from before; with `'NumChains'` they are the same.
- `bartmachine.fitCv`: R's `bartMachineCV()`, with a grid or a search (`'Search'`: `'random'`, `'halving'`, `'bayesopt'`), for regression, two classes and
  more. `bartmachine.selectVariablesCv`: R's `var_selection_by_permute_cv()`.
- `'Verbose'`, true (off by default) prints R's messages (`fit`, `fitArray`, `fitMulticlass`, `fitCv`) and gives R's warnings: features of new data that the
  training data did not have (every method that predicts at new data) and too few permutations (`selectVariables`, `selectVariablesCv`).
- `splitCounts` and `inclusionProportions` have `'CountTrees'`; `splitProbabilities` and `splitConcentrations` of the sparse prior; `projectionWeights` has
  `'RegressionKludge'`. `convergenceDiagnostics` also of a `MulticlassModel`, with the class of every quantity and R's text.
- Fixed: the summary of a classification of a categorical response names its classes and not their numbers.
- `bartmachine.linearityTest`'s null draws are sign flips of the leverage-scaled residuals, re-projected (R 2.3.0's), not permutations: the
  test keeps its level under heteroskedastic noise. The engine does it (`bart::linearity_test`); `olsResiduals` is unchanged.
- Every index is from 1, as MATLAB indexes (README, "Indexing"): the `record_subject` of `fitResults` and of `predict` of a recurrent model now
  counts the subjects from 1 (it counted from 0); the rest already did.
- An Octave package: each release has `bartmachine-X.Y.Z.tar.gz`, which `pkg install` compiles and installs (the MEX file into
  `+bartmachine/+internal`), then `pkg load bartmachine`; built from the same sources (`matlab/octave/`).
- Option names follow R's 2.1.0 scheme: `'ConfLevel'` (was `'Coverage'`) in the intervals, plots and wrapper models (and the property
  `WrapperModel.ConfLevel`, was `Coverage`), `'NumDrawsPerRow'` (was `'DrawsPerRow'`), `treeCounts` in `rmseByNumTrees` (the argument, and
  the result's field `TreeCounts`, was `NumTrees`), and `'ProbRule'` in `predictClass` (was `'Threshold'`).
- `summary(model, 'Labels', ..., 'ProbRule', ...)` and `disp(model)` (and typing its name): R's `summary()` / `print()` of a model, line for
  line, from the engine. The vignette shows it for R's summaries.
- `summaryText(model)` of a `WrapperModel`: R's `print()` of the models built on the fits (causal, survival, competing risks, recurrent events, hurdle), and
  `summary(model)` of a `MulticlassModel`: R's `summary()` / `print()` of a multiclass model, line for line, from the engine; `disp(model)` shows them.
- `convergenceDiagnostics(model, X, 'NumRows', ..., 'Rows', ..., 'RhatThreshold', ..., 'GewekeFrac1', ..., 'GewekeFrac2', ...,
  'GewekeZThreshold', ...)`: R's `bart_machine_convergence_diagnostics()` with R's defaults, a `bartmachine.ConvergenceDiagnostics` whose
  `disp` (and `text(d, 'MaxRowsShown', n)`) is R's `print()` of it, line for line; X is the training data, as a model does not keep them.
- `'StopAlpha'` of `bartmachine.permutationTest`: R's `stop_alpha`, the early stop of the sequential p-value of Besag and Clifford.
  `bartmachine.linearityTest(X, y, ...)` (R's `linearity_test()`), `bartmachine.olsResiduals(X, y)` and `[M, features] =
  bartmachine.modelMatrix(X, ...)` (R's `dummify_data()`).
- The nodes: `leaves(model, X)`, `sameLeaf(model, Xtrain, Xnew)` (R's `node_prediction_training_data_indices()`), `projectionWeights(model,
  Xtrain, Xnew)` (R's `get_projection_weights()`) and `nodeTable(model, Xtrain, 'Sample', g)` (R's `extract_raw_node_data()`, a struct of 13
  columns; the numbers of trees, nodes and features count from 1). The option `'KeepLeafYAvg'` keeps the leaves' average responses for the
  posterior means of `nodeTable`; it changes no draw and not the file.
- `bartmachine.fitArray(X, y, numModels, ...)`: R's `bartMachineArr(bartMachine(X, y, ...), R = numModels)`, the fit and the engine's
  replicates, bit for bit; with `averagePrediction` R's `predict_bartMachineArr`. The vignette now has R's "Averaging Several Models".
- `bartmachine.averagePrediction(models, X)`: the average of the predictions of several models, by the engine (R's `predict()` of a
  `bartMachineArr`).
- `bartmachine.regressionErrors` and `bartmachine.classificationErrors`: the errors of predictions as R computes them (L1, L2, RMSE, pseudo
  R^2; the counts, misclassification, Brier score and log loss, with a probability rule), by the engine, so they have R's bits. The vignette and
  the guide use them.
- The averages that R also shows are the engine's (`bart_reduce`), so they have R's bits: `Mean` of `bartmachine.varImportance`. The
  vignette's average of the sigma^2 draws and its partial-dependence prices use it too (`bartmachine.internal.reduce`).
- The groups of the interaction constraints of the models built on the fits may name the columns that a model adds (`treatment`,
  `propensity_score`, `time`, `num_previous`, `time_since`), as R's do, or number them after the covariates.

- Three or more classes: `bartmachine.fit` makes a `bartmachine.MulticlassModel` when y has more than two classes (as R's `bartMachine`), and
  `bartmachine.fitMulticlass` with `'Method'`, `'ClassOrder'`, `'ReferenceClass'`, `'GammaVariance'`, `'PhiDf'`, `'PhiScale'`, `'NumMc'`;
  `predict`, `predictClass`, `posterior`, `credibleIntervals`, `errors`, `fitResults`, `covariances`. The file holds the labels of the classes.
- The models built on the fits of bartMachine 2.3.0: `bartmachine.fitCausal`, `fitSurvival`, `fitCompetingRisks`, `fitRecurrent` and `fitHurdle`,
  with every option of `fit` and of the engine's wrapper options, `'Progress'` and Ctrl+C; `bartmachine.WrapperModel` with `predict`, `hazardRatio`,
  `estimates`, `summary`, `fitResults`, `toBytes`, `save`, `delete`.
- `bartmachine.load` and `fromBytes` return the class of a file's kind.
- `toBytes(model, version)` and `save(model, path, 'Version', v)`: 2, the default, writes compact trees; 1 the layout of bartMachine 2.2.
- `'SampleK'` takes -1 (the engine's new default: for classification only), 0 or 1; `'Sparse'` is on by default (engine 2.3.0).

The first version, on the engine of bartMachine 2.2.0, for MATLAB and GNU Octave.

- `bartmachine.fit` for regression and classification with every option of the engine, a progress function, and Ctrl+C.
- Data as a matrix, a table or a struct of columns; factors from cellstr, string and categorical columns; missing values.
- `bartmachine.BartMachine`: predictions, posterior draws, credible and prediction intervals, partial dependence, the draws of sigma^2, split
  counts, inclusion proportions, interaction counts, convergence diagnostics, the shapes of the trees and the record of the sampler.
- Models in the engine's file format, which every language reads, and in MAT-files (MATLAB).
- Cross-validation over a grid or over a list of points (a struct array, e.g. to pair `Nu` and `Q` as R's `nu_q_cvs`), the permutation test, variable selection, variable importance, interactions and the error by number of trees.
- The plots of the R package with MATLAB's or Octave's graphics.
- `doc/Vignette.m`, the counterpart of R's vignette, with R's data, settings and seeds; `doc/check_vignette.py` runs it and compares its numbers
  with R's.
