# Changelog

## 2.4.0 (unreleased)

The first release, with the engine of bartMachine 2.4 and its model file. Versions follow the engine's major.minor: every 2.4.x holds the
engine of 2.4, gives the same results for a given seed and reads and writes R 2.4's model file; the patch number is this package's own.

- `'SummarizePosteriorVia'` (`'mean'`, `'median'` or `'mode'`), R's `summarize_posterior_via`: whether the prediction of a regression is the mean (the default), the median or the mode of the
  posterior draws of a row, for `predict`, `bartPredictForTestData` and `kFoldCv`, whose errors are then those of these predictions. Use the median for a
  model of log(y) with heteroskedastic noise, of which a few extreme draws can make the mean far too large: `unreliable_means` of the results counts the rows where they
  do, and the warning `bartmachine:unreliableMeans` says so, always, as in R. The held-out errors of `summary` and `summaryValues` have both too.
- Models built in the background, as in R: `'Wait', false` of all the functions that build a model (`bartMachine` and its relatives, `bartMachineCV`, and those for causal effects, survival,
  competing risks, recurrent events, hurdle models and counts) returns a `bartmachine.BartMachineBuild` at once. Its `bartMachineProgress` tells how far it is, with the convergence of the chains
  and the sampling error of the mean prediction so far, `bartMachineStop` ends it early with the draws that there are, and `bartMachineWait` gives the model.
- `bartMachineWatch` of a `BartMachineBuild`, R's `bart_machine_watch()`: plots sigma^2 (or the number of leaves) of every chain in a figure window while the model is built, and renews the
  plot every `'TimeDelayInSeconds'` until the build has ended; with `'Once', true` it plots once.
- The summary has R's line on the sampling error of the mean prediction, a share of the variance of the response, for a model of two chains or more, and `summaryValues` has the number, `sampling_error`.
- The convergence diagnostics of a model with random intercepts also check the variance between the groups, as R's: `tau_sq` in the text, quantity 5 in the results.
- `bartMachineBcf` takes missing values of the covariates: with `'Impute', true` (the default) each covariate that has some is predicted from the other covariates, never from the treatment or
  the response, by a model of its own, also in new data. With `'Impute', false` they are an error.
- A covariate of numbers with the name of a column that the model adds (`time`, `num_previous`, `time_since`, `treatment`, `propensity_score`, `propensity`) is called `x_<name>` in the trees, with a
  warning (`bartmachine:renamed`), and is no longer an error. New data keep the name.
- `'SparseCovariatesOnly', true` for `bartMachineCausal`, as in R: the sparse prior for the covariates, but not for the treatment and the propensity score, whose small effects it would shrink. For observational studies
  with a numeric response and many covariates of which few matter; off by default.
- Quantile BART, as in R: the option `'Quantile'`, a probability strictly between 0 and 1, makes a regression of that quantile of the response instead of its mean, alone or with linear
  covariates and random intercepts. `'K'` is then 5 unless it is given. The errors, also of `bartPredictForTestData` and `kFoldCv`, are the check loss, the pseudo-R^1 and the share of
  the responses at most their predictions (`check_loss`, `PseudoR1`, `share_below`); there are credible but no prediction intervals.
- `'NonparametricErrors', true` of `bartMachine` and `bartMachineExtended`, with `'ErrorPrior'`, as in R: the errors of a regression are a Dirichlet-process mixture of normals
  instead of normal. It gives an `ExtendedModel` (`NonparametricErrors`) whose prediction intervals are those of the mixture, with `getErrorDensity`; its file has a
  kind of its own (38).
- `bartmachine.bartMachineCount` (R's `bart_machine_count()`): Poisson and negative binomial regression of counts with log-linear BART (Murray 2021), with exposures; its predictions have the
  expected count with its interval, the exact prediction interval of a new count and the probability of a zero. The multiclass method `'logit'`: multinomial logistic
  regression. Model files of both, as R's.
- `rhat` of the summary's text and numbers and of glance is, as in R, the largest split R-hat of f(x) at 50 training rows (`f(x)`, the whole one with a linear part or random intercepts); NaN
  (missing) for a model from a file. `summary(model, 'NewData', X, 'NewY', y)` and `summaryValues` with these options: also the errors at test data (RMSE and
  coverage of the 95% prediction intervals, or the share misclassified and the Brier score), R's `summary(new_data = , new_y = )`.
- The noise in cross-validation, as in R: the losses `'rmse'` and `'log_density'` of `kFoldCv` and `bartMachineCV` for regression, `'Heteroskedastic'` and `'NumVarianceTrees'` of both, and
  `'HeteroskedasticCvs'` of `bartMachineCV`, whose model is an `ExtendedModel` when the chosen one is heteroskedastic.
- The option `'VariancePriorSd'` of `bartMachineExtended`, `kFoldCv` and `bartMachineCV`, as R's `variance_prior_sd`: how much the standard deviation s(x) of heteroskedastic noise may vary a priori, the prior standard deviation of
  log s²(x) (1.5). With a probability of about 95% s(x) is a priori within a factor of its exponential of the prior estimate of sigma. The default changes nothing.
- `'PrintTreeIllustrations', true` of `bartMachine`, `bartMachineExtended`, `bartMachineOrdinal` and `bartMachineCV`: R's option of
  this name, off by default, which draws the trees of the new model to PNG files in the working directory, a file per posterior sample (`BART_sample_00001.png`,
  ...), with R's nodes, rules and values.
- Tuning, tests, importance and selection for ordinal responses, also with linear covariates and random intercepts: the option `'Levels'` (or an ordinal categorical) of
  `kFoldCv`, `bartMachineCV`, `covImportanceTest`, `investigateVarImportance`, `interactionInvestigator`, `varSelectionByPermute` and `varSelectionByPermuteCv`, with
  `'OrdinalLink'`, `'LinearCovariates'` and `'RandomIntercepts'`; `pdPlot` of an `ExtendedModel`. The loss is
  the ranked probability score, `'LossFunction', 'rps'`, unless another is given.
- The checks of a fitted model, R's functions of 2.4.0 with R's numbers and texts, as methods of every model: `checkCalibration`, `logPredictiveDensity`, `checkPosteriorPredictive` (also with
  function handles of your own as statistics), `checkSurvivalPredictions`, `checkCausalAssumptions`, `checkSystematicErrorRegions` and `checkExtrapolation`. They return a `bartmachine.ModelCheck` with R's
  tables, whose `disp` and `text(check, 'Digits', n)` are what R prints, and draw R's figures (`'Plot', false`: none; `plot(check)` later).
- The check of the calibration also shows whether the 90% prediction intervals (`'CoverageLevel'`) hold for small and for large predictions: `CoverageByPrediction`, their coverage in
  4 groups (`'NumGroups'`) by the size of the held-out prediction, below the tests in the text and in the plot, and a test, `coverage`, of whether it differs between them.
- In Octave with gnuplot, titles and labels of several lines are drawn whole, and the names of variables keep their underscores.
- The assumptions about the noise: `checkAssumptionHomoskedasticity(model, X)`, `checkAssumptionIndependence(model, 'Order', ..., 'Groups', ..., 'Coordinates', ...)` and
  `checkAssumptionErrorNormality(model)` of a fitted regression (R's `check_assumption_*()`). The checks of the variance and of normality
  draw R's plots of the residuals (`'Plot', false`: they do not).
- The numbers of R's `summary()`, `summaryValues`, of every kind of model, whose `summary` is the text that R prints; R's `tidy` and `glance`; `tidy` and `augment` of a causal model and a causal forest;
  `bartmachine.bartMachineBuildInfo` (R's `bart_machine_build_info()`).
- Prediction on a GPU by NVIDIA, AMD, Intel or Apple (R's functions of these names): `bartmachine.setBartMachineGpu` chooses it, `bartmachine.bartMachineGpuStatus` says what is used
  and why, `bartmachine.bartMachineGpuDevices` lists the GPUs. Off by default; it needs a library that is built separately (`gpu/README.md` in the repository).
- `pdPlot` returns the values and averages of R's `pd_plot()` and draws them (`'Plot', false`: it does not); `bartPredictForTestData` of plain and multiclass
  models (R's `bart_predict_for_test_data()`); `bartMachineGetSdPosterior` of a heteroskedastic model (R's `bart_machine_get_sd_posterior()`).
- More than two classes: `pdPlot` and `investigateVarImportance` of a `MulticlassModel`, and `bartmachine.covImportanceTest` (R's `pd_plot()`,
  `investigate_var_importance()` and `cov_importance_test()`).
- `plotYVsYhat` also of an `ExtendedModel` that is a regression.
- `'Verbose'`, true of `bartMachineExtended`, `bartMachineOrdinal` and `bartMachineBcf` prints R's lines too.
- `bartmachine.bartMachineExtended` and `bartmachine.bartMachineOrdinal`:
  the models whose sampler does more than the trees, as R's `bartMachine()` with `linear_covariates`, `random_intercepts`, `censored` or `y_upper`,
  `heteroskedastic`, or an ordered factor (probit or cumulative cloglog): a `bartmachine.ExtendedModel` with `predict`,
  `predictClass`, `getLinearPart`, `getCutpoints`, `bartMachineAftSurvival`, `treeModel`, `summary`, `fitResults`. Changed: `bartmachine.bartMachine` of an ordinal categorical of more
  than two categories makes such a model, as R of an ordered factor, and no longer a `MulticlassModel`.
- Bayesian causal forests, R's `bart_machine_bcf()`: `bartmachine.bartMachineBcf`: a `bartmachine.BcfModel` with `bcfEffects`, `estimates`, `summary`,
  `summaryValues`, `fitResults`. `bartmachine.bartMachineLoad` reads these files too (kinds 30 to 36).
- `'ResponseTransform', 'log'` of `bartMachine`, `bartMachineExtended`, `bartMachineCV` and `kFoldCv`, as in R: a model of log(y) for a response above 0 that predicts on the
  scale of y. It is a `bartmachine.ExtendedModel` (`LogResponse`).
- `bartmachine.bartMachineCV` with `'Verbose'`, true also prints what R prints of the model that it builds with the chosen setting.
- `bartmachine.kFoldCv` is now R's `k_fold_cv()`: besides `Points` and `Predictions` the result has `Folds`, R's errors by point (`L1_err`, `L2_err`,
  `rmse`, `PseudoRsq`; or `Classes`, `confusion_matrix`, `misclassification_error`, `brier_score`, `log_loss`), `oos_error` and `Best`, with the
  options `'LossFunction'` (`'brier'` by default) and `'ProbRuleClass'`. Changed: without `'NumChains'` a fold's model of a regression has one chain, as in R, instead
  of one per thread, so such predictions differ from before; with `'NumChains'` they are the same.
- `bartmachine.bartMachineCV`: R's `bartMachineCV()`, with a grid or a search (`'Search'`: `'random'`, `'halving'`, `'bayesopt'`), for regression, two classes and
  more. `bartmachine.varSelectionByPermuteCv`: R's `var_selection_by_permute_cv()`.
- `'Verbose'`, true (off by default) prints R's messages (`bartMachine`, `bartMachineArr`, `bartMachineMulticlass`, `bartMachineCV`) and gives R's warnings: features of new data that the
  training data did not have (every method that predicts at new data) and too few permutations (`varSelectionByPermute`, `varSelectionByPermuteCv`).
- `getVarCountsOverChain` and `getVarPropsOverChain` have `'Type'`, `'splits'` or `'trees'`; `splitProbabilities` and `splitConcentrations` of the sparse prior; `getProjectionWeights` has
  `'RegressionKludge'`. `bartMachineConvergenceDiagnostics` also of a `MulticlassModel`, with the class of every quantity and R's text.
- `bartMachineConvergenceDiagnostics` also of an `ExtendedModel`, as R's: f(x) is that of the whole model, with the linear part and the random intercepts, not of its `treeModel` alone.
- Fixed: the summary of a classification of a categorical response names its classes and not their numbers.
- `bartmachine.linearityTest`'s null draws are sign flips of the leverage-scaled residuals, re-projected (R 2.3.0's), not permutations: the
  test keeps its level under heteroskedastic noise. The engine does it (`bart::linearity_test`); `olsResiduals` is unchanged.
- Every index is from 1, as MATLAB indexes (README, "Indexing"): the `record_subject` of `fitResults` and of `predict` of a recurrent model now
  counts the subjects from 1 (it counted from 0); the rest already did.
- Two builds of the MATLAB toolbox: `bartmachine-X.Y.Z-full.mltbx` has the compiled MEX files for Windows, Linux and macOS inside, so nothing needs
  compiling; `bartmachine-X.Y.Z-sources-only.mltbx` is compiled with `make`. They are one toolbox to MATLAB:
  uninstall one before installing the other. If the MEX file is missing or does
  not load, the error says so and how to compile it.
- An Octave package: each release has `bartmachine-X.Y.Z.tar.gz`, which `pkg install` compiles and installs (the MEX file into
  `+bartmachine/+internal`), then `pkg load bartmachine`; built from the same sources (`matlab/octave/`).
- Option names follow R's 2.1.0 scheme: `'ConfLevel'` in the intervals, plots and wrapper models (and the property `WrapperModel.ConfLevel`),
  `'NumDrawsPerRow'`, `'KFolds'`, `'FoldsVec'`, `'LossFunction'`, `'Covariates'`, `'RmstHorizon'`, `'NewPropensity'` and `'ProbRuleClass'`. So do the functions:
  R's `calc_credible_intervals()` is `calcCredibleIntervals`, its `bartMachineCV()` is `bartmachine.bartMachineCV`.
- `summary(model, 'Labels', ..., 'ProbRuleClass', ...)` and `disp(model)` (and typing its name): R's `summary()` / `print()` of a model, line for
  line, from the engine. The vignette shows it for R's summaries.
- `summary(model)` of a `WrapperModel`: R's `print()` of the models built on the fits (causal, survival, competing risks, recurrent events, hurdle), and
  `summary(model)` of a `MulticlassModel`: R's `summary()` / `print()` of a multiclass model, line for line, from the engine; `disp(model)` shows them.
- `bartMachineConvergenceDiagnostics(model, X, 'NumRows', ..., 'Rows', ..., 'RhatThreshold', ..., 'GewekeFrac1', ..., 'GewekeFrac2', ...,
  'GewekeZThreshold', ...)`: R's `bart_machine_convergence_diagnostics()` with R's defaults, a `bartmachine.ConvergenceDiagnostics` whose
  `disp` (and `text(d, 'MaxRowsShown', n)`) is R's `print()` of it, line for line; X is the training data, as a model does not keep them.
- `'StopAlpha'` of `bartmachine.covImportanceTest`: R's `stop_alpha`, the early stop of the sequential p-value of Besag and Clifford.
  `bartmachine.linearityTest(X, y, ...)` (R's `linearity_test()`), `bartmachine.olsResiduals(X, y)` and `[M, features] =
  bartmachine.dummifyData(X, ...)` (R's `dummify_data()`).
- The nodes: `leaves(model, X)`, `nodePredictionTrainingDataIndices(model, Xtrain, Xnew)` (R's `node_prediction_training_data_indices()`), `getProjectionWeights(model,
  Xtrain, Xnew)` (R's `get_projection_weights()`) and `extractRawNodeData(model, Xtrain, 'G', g)` (R's `extract_raw_node_data()`, a struct of 13
  columns; the numbers of trees, nodes and features count from 1). The option `'KeepLeafYAvg'` keeps the leaves' average responses for the
  posterior means of `extractRawNodeData`; it changes no draw and not the file.
- `bartmachine.bartMachineArr(X, y, numModels, ...)`: R's `bartMachineArr(bartMachine(X, y, ...), R = numModels)`, the fit and the engine's
  replicates, bit for bit; with `predictBartMachineArr` R's `predict_bartMachineArr`. The vignette now has R's "Averaging Several Models".
- `bartmachine.predictBartMachineArr(models, X)`: the average of the predictions of several models, by the engine (R's `predict()` of a
  `bartMachineArr`).
- `bartmachine.regressionErrors` and `bartmachine.classificationErrors`: the errors of predictions as R computes them (L1, L2, RMSE, pseudo
  R^2; the counts, misclassification, Brier score and log loss, with a probability rule), by the engine, so they have R's bits. The vignette and
  the guide use them.
- The averages that R also shows are the engine's (`bart_reduce`), so they have R's bits: `Mean` of `bartmachine.investigateVarImportance`. The
  vignette's average of the sigma^2 draws and its partial-dependence prices use it too (`bartmachine.internal.reduce`).
- The groups of the interaction constraints of the models built on the fits may name the columns that a model adds (`treatment`,
  `propensity_score`, `time`, `num_previous`, `time_since`), as R's do, or number them after the covariates.

- Three or more classes: `bartmachine.bartMachine` makes a `bartmachine.MulticlassModel` when y has more than two classes (as R's `bartMachine`), and
  `bartmachine.bartMachineMulticlass` with `'MulticlassMethod'`, `'ClassOrder'`, `'ReferenceClass'`, `'GammaVariance'`, `'PhiDf'`, `'PhiScale'`, `'NumMc'`;
  `predict`, `predictClass`, `bartMachineGetPosterior`, `calcCredibleIntervals`, `errors`, `fitResults`, `covariances`. The file holds the labels of the classes.
- The models built on the fits of bartMachine 2.3.0: `bartmachine.bartMachineCausal`, `bartMachineSurvival`, `bartMachineCompetingRisks`, `bartMachineRecurrent` and `bartMachineHurdle`,
  with every option of `bartMachine` and of the engine's wrapper options, `'Progress'` and Ctrl+C; `bartmachine.WrapperModel` with `predict`, `bartMachineHazardRatio`,
  `estimates`, `summary`, `fitResults`, `toBytes`, `bartMachineSave`, `delete`.
- `bartmachine.bartMachineLoad` and `fromBytes` return the class of a file's kind.
- `toBytes(model, version)` and `bartMachineSave(model, path, 'Version', v)`: 2, the default, writes compact trees; 1 the layout of bartMachine 2.2.
- `'SampleK'` takes -1 (the engine's new default: for classification only), 0 or 1; `'Sparse'` is on by default (engine 2.3.0).
- `'Sparse'` takes -1, 0 or 1 and is -1 by default, which means the default of the model: the sparse prior is on, but off for
  `bartMachineCausal`, whose small average effects it shrinks (engine 2.3.0).

The first version, on the engine of bartMachine 2.2.0, for MATLAB and GNU Octave.

- `bartmachine.bartMachine` for regression and classification with every option of the engine, a progress function, and Ctrl+C.
- Data as a matrix, a table or a struct of columns; factors from cellstr, string and categorical columns; missing values.
- `bartmachine.BartModel`: predictions, posterior draws, credible and prediction intervals, partial dependence, the draws of sigma^2, split
  counts, inclusion proportions, interaction counts, convergence diagnostics, the shapes of the trees and the record of the sampler.
- Models in the engine's file format, which every language reads, and in MAT-files (MATLAB).
- Cross-validation over a grid or over a list of points (a struct array, e.g. to pair `Nu` and `Q` as R's `nu_q_cvs`), the permutation test, variable selection, variable importance, interactions and the error by number of trees.
- The plots of the R package with MATLAB's or Octave's graphics.
- `doc/Vignette.m`, the counterpart of R's vignette, with R's data, settings and seeds; `doc/check_vignette.py` runs it and compares its numbers
  with R's.
- The file of a classification of two classes holds the names of its classes, as text, so a loaded model has them. `bartMachineLoad(path, 'Classes', ...)` and `fromBytes` take names for files without
  them, such as those of bartMachine 2.2; names that contradict the file, also the same two in the other order, are an error. The version of the file is by default
  the one that holds all of the model (3 for a classification with names, else 2); versions 1 and 2 have no names.
