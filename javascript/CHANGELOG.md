# Changelog

## 2.4.0 (unreleased)

The first release, with the engine of bartMachine 2.4 and its model file. Versions follow the engine's major.minor: every 2.4.x holds the
engine of 2.4, gives the same results for a given seed and reads and writes R 2.4's model file; the patch number is this package's own.

- `summarizePosteriorVia` (`"mean"`, `"median"` or `"mode"`), R's `summarize_posterior_via`: whether the prediction of a regression is the mean (the default), the median or the mode of the
  posterior draws of a row, for `predict`, `bartPredictForTestData` and `kFoldCv`, whose errors are then those of these predictions. Use the median for a
  model of log(y) with heteroskedastic noise, of which a few extreme draws can make the mean far too large: `unreliable_means` of the results counts the rows where they
  do, and with `verbose: true` R's warning says so. The held-out errors of `summary` and `summaryValues` have both too, and the result of `kFoldCv` has `unreliableMeans`.
- `bartMachineBcf` takes missing values of the covariates, as R's `bart_machine_bcf()`: with `impute: true` (the default) each covariate that has some is predicted from the other covariates, never from the
  treatment or the response, by a model of its own, also in new data.
- A covariate of numbers may have the name of a column that the model adds (`time`, `num_previous`, `time_since`, `treatment`, `propensity_score`, or `propensity` of `bartMachineBcf`): it is called
  `x_<name>` in the trees, with a warning by `console.warn`; the data, also new data, keep the name.
- Models built in the background, as in R, in Node: `wait: false` of all the functions that build a model (`bartMachine` and its relatives, `bartMachineCV`, and those for causal effects,
  survival, competing risks, recurrent events, hurdle models and counts) gives a `BartMachineBuild` at once. Its `bartMachineProgress` tells how far it is, with the convergence of the chains and
  the sampling error of the mean prediction so far, `bartMachineStop` ends it early with the draws that there are, and `bartMachineWait` gives the model. WebAssembly has no threads for it.
- `bartMachineWatch` of a `BartMachineBuild`, R's `bart_machine_watch()`: plots sigma^2 (or the number of leaves) of every chain while the model is built. `onPlot` gets the plot, a `Figure`,
  with the progress and the draws so far, every `timeDelayInSeconds` until the build has ended; with `null` it plots once. JavaScript is not blocked meanwhile.
- The summary has R's line on the sampling error of the mean prediction, a share of the variance of the response, for a model of two chains or more, and `summaryValues()` has the number, `sampling_error`.
- The convergence diagnostics of a model with random intercepts also check the variance between the groups, as R's: `tau_sq` in the text, quantity 5 in the results.
- R's checks of fitted models, as methods of every class of models: `checkCalibration`, `logPredictiveDensity`, `checkPosteriorPredictive` (its `statistics` may be functions),
  `checkSurvivalPredictions`, `checkCausalAssumptions`, `checkSystematicErrorRegions` and `checkExtrapolation`. A `ModelCheck` has R's tables as arrays of records, R's text (`text(digits)`,
  `String()`) and R's plots (`figure` or `figures`, and `plot()`).
- The check of the calibration also shows whether the 90% prediction intervals (`coverageLevel`) hold for small and for large predictions: `coverageByPrediction`, their coverage in
  4 groups (`numGroups`) by the size of the held-out prediction, below the tests in the text and in the plot, and a test, `coverage`, of whether it differs between them.
- `sparseCovariatesOnly: true` for `bartMachineCausal`, as in R: the sparse prior for the covariates, but not for the treatment and the propensity score, whose small effects it would shrink. For observational studies
  with a numeric response and many covariates of which few matter; off by default.
- Quantile BART, as in R: the option `quantile`, a probability strictly between 0 and 1, makes a regression of that quantile of the response instead of its mean, alone or with linear
  covariates and random intercepts. `k` is then 5 unless it is given. The errors, also of `bartPredictForTestData` and `kFoldCv`, are the check loss, the pseudo-R^1 and the share of
  the responses at most their predictions (`check_loss`, `PseudoR1`, `share_below`); there are credible but no prediction intervals.
- `nonparametricErrors: true` of `bartMachine` and `bartMachineExtended`, with `errorPrior`, as in R: the errors of a regression are a Dirichlet-process mixture of normals
  instead of normal. It gives an `ExtendedModel` (`nonparametricErrors`) whose prediction intervals are those of the mixture, with `getErrorDensity`; its file has a
  kind of its own (38).
- `bartMachineCount` (R's `bart_machine_count()`): Poisson and negative binomial regression of counts with log-linear BART (Murray 2021), with exposures; its predictions have the
  expected count with its interval, the exact prediction interval of a new count and the probability of a zero. The multiclass method `"logit"`: multinomial logistic
  regression. Model files of both, as R's.
- `rhat` of the summary's text and numbers and of glance is, as in R, the largest split R-hat of f(x) at 50 training rows (`f(x)`, the whole one with a linear part or random intercepts); NaN
  (missing) for a model from a file. `summary({ newData, newY })` and `summaryValues({ newData, newY })`: also the errors at test data (RMSE and
  coverage of the 95% prediction intervals, or the share misclassified and the Brier score), R's `summary(new_data = , new_y = )`.
- The noise in cross-validation, as in R: the losses `"rmse"` and `"log_density"` of `kFoldCv` and `bartMachineCV` for regression, `heteroskedastic` and `numVarianceTrees` of both, and
  `heteroskedasticCvs` of `bartMachineCV`, whose model is an `ExtendedModel` when the chosen one is heteroskedastic.
- The option `variancePriorSd` of `bartMachineExtended`, `kFoldCv` and `bartMachineCV`, as R's `variance_prior_sd`: how much the standard deviation s(x) of heteroskedastic noise may vary a priori, the prior standard deviation of
  log s²(x) (1.5). With a probability of about 95% s(x) is a priori within a factor of its exponential of the prior estimate of sigma. The default changes nothing.
- `printTreeIllustrations: true` of `bartMachine`, `bartMachineExtended`, `bartMachineOrdinal` and `bartMachineCV`: R's option of
  this name, off by default, which draws the trees of the new model to PNG files in the working directory, a file per posterior sample (`BART_sample_00001.png`,
  ...), with R's nodes, rules and values. A browser has no files and refuses it.
- Tuning, tests, importance and selection for ordinal responses, also with linear covariates and random intercepts: the option `levels` of `kFoldCv`, `bartMachineCV`, `covImportanceTest`,
  `investigateVarImportance`, `interactionInvestigator`, `varSelectionByPermute` and `varSelectionByPermuteCv` (in `model` for the last two), with `ordinalLink`,
  `linearCovariates` and `randomIntercepts`; `ExtendedModel.pdPlot()`. The loss is
  the ranked probability score, `lossFunction: "rps"`, unless another is given.
- The assumptions about the noise: `checkAssumptionHomoskedasticity(x)`, `checkAssumptionIndependence({ order, groups, coordinates })` and `checkAssumptionErrorNormality()` of a fitted
  regression (R's `check_assumption_*()`). The first and the last have R's plot as `figure`, unless `plot: false`: that of
  `checkAssumptionHomoskedasticity` shows the residuals that were tested.
- Models of three or more classes: `MulticlassModel.pdPlot()`, `MulticlassModel.investigateVarImportance()`, `MulticlassModel.bartPredictForTestData()` and
  `covImportanceTest` of such a response (of the Brier score).
- `pdPlot` of a model gives `{ values, averages, figure }`, `bartPredictForTestData(newData, newY)` the predictions and their errors in one call.
- `ExtendedModel.checkAssumptionErrorNormality()`: that test also for the regressions with additions to the sampler.
- `summary()` of every kind of model is the text that R prints, `summaryValues()` the numbers; R's `tidy()` and `glance()`; `tidy({ confLevel })` and
  `augment(x, treatment)` of a `CausalModel` and a `BcfModel`; `bartMachineBuildInfo()`.
- Prediction on a GPU by NVIDIA, AMD, Intel or Apple (R's functions of these names): `setBartMachineGpu` chooses it, `bartMachineGpuStatus` says what is used
  and why, `bartMachineGpuDevices` lists the GPUs. Off by default; it needs a library that is built separately (`gpu/README.md` in the repository).
- `plots.plotYVsYhat` also takes a regression that is an `ExtendedModel`.
- `verbose: true` of `bartMachineExtended`, `bartMachineOrdinal` and `bartMachineBcf` prints R's lines too.
- The models whose sampler does more than the trees: `bartMachineExtended` (R's `bartMachine()` with `linear_covariates`, `random_intercepts`, `censored` or `y_upper`,
  `heteroskedastic`) and `bartMachineOrdinal` (an ordered factor; `ordinalLink: "probit"` or `"cloglog"`) make an `ExtendedModel`: `predict`, `predictClass`,
  `bartMachineGetSdPosterior`, `getLinearPart`, `getCutpoints`, `bartMachineAftSurvival`, `trees`, `fitResults`, `summary` (R's text), saving and loading.
- Bayesian causal forests, R's `bart_machine_bcf()`: `bartMachineBcf`, with given or estimated propensity scores, makes a `BcfModel`: `estimates`, `bcfEffects`,
  `fitResults`, `summary` (R's text), `summaryValues`, saving and loading.
- `bartMachineLoad` and `fromBytes` read the files of these models too (kinds 30 to 36).
- `responseTransform: "log"` of `bartMachine`, `bartMachineExtended`, `bartMachineCV` and `kFoldCv`, as in R: a model of log(y) for a response above 0 that predicts on the scale
  of y. It is an `ExtendedModel` (`logResponse`).
- `bartMachineCV` with `verbose` also prints R's lines about the model that it builds, after the chosen setting.
- R's messages and warnings: `verbose: true` (off by default) of `bartMachine`, `bartMachineMulticlass`, `bartMachineArr` and `bartMachineCV` prints R's lines before a model is built; of
  the predictions of every kind of model it warns (`console.warn`) of columns and levels that the training data did not have; of `varSelectionByPermute` and
  `varSelectionByPermuteCv` of too few permutations. `bartMachineCausal` and the other models built on the fits take it and print nothing, as R.
- `bartMachineCV` (R's `bartMachineCV()`): the model with the setting that cross-validates best, with `cvStats`, the folds and, for `search: "random"`,
  `"halving"` or `"bayesopt"`, `cvTrials`; for three or more classes too. `varSelectionByPermuteCv`.
- `kFoldCv` is R's: its result has the predictions, the `folds`, R's `errors`, `oosError` by the chosen `lossFunction` (`"brier"` by default, with
  `probRuleClass`), the `best` point, and the confusion matrices of a classification. Without `numChains`, the folds' models of a regression
  have one chain, as in R.
- `getVarCountsOverChain({ type: "trees" })` and `getVarPropsOverChain({ type: "trees" })`: the trees that use a feature instead of its splits; `splitProbabilities()` and
  `splitConcentrations()` of the sparse prior; `getProjectionWeights(xTrain, xNew, { regressionKludge: true, yTrain })`;
  `MulticlassModel.bartMachineConvergenceDiagnostics()`, with R's text.
- `ExtendedModel.bartMachineConvergenceDiagnostics()`, as R's: f(x) is that of the whole model, with the linear part and the random intercepts, not of its `trees()` alone.
- `linearityTest`'s null draws are sign flips of the leverage-scaled residuals, re-projected (R 2.3.0's), not permutations: the test keeps its
  level under heteroskedastic noise. The engine does it (`bart::linearity_test`, in the addon and in WebAssembly); `olsResiduals` is unchanged.
- Indexes are from 0 everywhere, as JavaScript's (README, "Indexing"): `bartMachineConvergenceDiagnostics(x, { rows })` takes rows from 0 and its results
  `row`, `rows` and `chains_f` are from 0 (the printed text numbers rows from 1, as R's), `kFoldCv`'s `foldsVec`
  has folds 0, ..., `kFolds` - 1, and `extractRawNodeData` and `leaves` count from 0.
- `record_time`, the position in the grid `times` of each person-time record (`fitResults()` of the survival, competing-risks and
  recurrent-event models, and `RecurrentModel.predict`), is from 0 like every other index: `times[record_time]`.
- Functions and options have R's names in camelCase (`confLevel`, `numDrawsPerRow`, `kFolds`, `foldsVec`, `lossFunction`, `probRuleClass`, `covariates`,
  `rmstHorizon`, ...).
- `model.summary({ labels, probRuleClass })`: R's `summary()` / `print()` of a model, line for line, from the engine; `numRows`. The vignette shows
  it for R's summaries.
- `summary()` of the models built on the fits (causal, survival, competing risks, recurrent events, hurdle),
  and `MulticlassModel`'s `summary()`: R's `summary()` / `print()` of a multiclass model, line for line, from the engine.
- `model.bartMachineConvergenceDiagnostics(x, { numRows, rows, rhatThreshold, gewekeFrac1, gewekeFrac2, gewekeZThreshold })`: R's
  `bart_machine_convergence_diagnostics()` with R's defaults, a `ConvergenceDiagnostics` whose `results` are R's numbers (rows and chains
  numbered from 0, see below) and whose `text(maxRowsShown)` / `String()` is R's `print()`, line for line.
- The nodes: `model.leaves(x)`, `model.nodePredictionTrainingDataIndices(xTrain, xNew)`, `model.getProjectionWeights(xTrain,
  xNew)` and `model.extractRawNodeData(g, xTrain)` (`g` from 0), with the option
  `keepLeafYAvg` for the posterior means of the leaves (it changes neither a draw nor the model's bytes).
- `covImportanceTest`'s `stopAlpha` (R's `stop_alpha`): the sequential early stop; `linearityTest(x, y, options)` (R's `linearity_test()`),
  `olsResiduals(x, y)` and `dummifyData(x, options)` (R's `dummify_data()`), all R's numbers bit for bit.
- `bartMachineArr(x, y, numModels = 10, options)`: R's `bartMachineArr(bartMachine(x, y, ...), R = numModels)`, the fit and the engine's replicates,
  bit for bit; with `predictBartMachineArr` R's `predict_bartMachineArr`. The vignette now has R's "Averaging Several Models".
- `predictBartMachineArr(models, x)`: the average of the predictions of several models, by the engine (R's `predict()` of a `bartMachineArr`).
- `regressionErrors` and `classificationErrors`: the errors of predictions as R computes them (L1, L2, RMSE, pseudo R^2; the counts,
  misclassification, Brier score and log loss, with `probRuleClass`), by the engine, so they have R's bits. The vignette and README use them.
- The averages that R also shows are the engine's (`bart_reduce`), so they have R's bits: the mean shares of `investigateVarImportance` (an internal
  helper over the engine's sums and means, not exported). The vignette's partial-dependence prices use it too.
- The groups of the interaction constraints of the models built on the fits may name the columns that a model adds (`treatment`,
  `propensity_score`, `time`, `num_previous`, `time_since`), as R's do, or number them after the covariates.

- Classification with three or more classes: `bartMachine` makes a `MulticlassModel` when y has more than two classes (as R's `bartMachine()`), and
  `bartMachineMulticlass` with `multiclassMethod` (`probit_independent`, the default; `sequential`, `probit`), `classOrder`, `referenceClass`, `gammaVariance`,
  `phiDf`, `phiScale`, `numMc`; probabilities, their draws and intervals, `predictClass`, `fitResults`, `errors`, `covariances`. The file holds the
  labels of the classes.
- The models built on the fits of bartMachine 2.3.0: `bartMachineCausal`, `bartMachineSurvival`, `bartMachineCompetingRisks`, `bartMachineRecurrent` and `bartMachineHurdle`, with every
  option of `bartMachine` and of the engine's wrapper options, `onProgress` and `signal`; `CausalModel`, `SurvivalModel` (also competing risks),
  `RecurrentModel` and `HurdleModel` with `predict`, `bartMachineHazardRatio`, `summary()`, `summaryValues()`, `fitResults()`, `estimates()`, `toBytes`, `bartMachineSave` and `free`. In Node
  and in WebAssembly.
- `bartMachineLoad` and `fromBytes` return the class of a file's kind.
- `toBytes({ version })` and `bartMachineSave(path, { version })`: 2, the default, writes compact trees; 1 the layout of bartMachine 2.2. Files of both
  versions load.
- `sampleK` takes -1 (the engine's new default: for classification only), 0 or 1 as well as booleans; `sparse` is on by default (engine 2.3.0).
- `sparse` takes -1, 0 or 1 as well as booleans and is -1 by default, which means the default of the model: the sparse prior is on, but off for
  `bartMachineCausal`, whose small average effects it shrinks (engine 2.3.0).

The first version, on the engine of bartMachine 2.2.0.

- A Node addon (Node-API) whose long calls run on a thread of Node's pool, and a WebAssembly build for browsers, with one API.
- `bartMachine` for regression and classification with every option of the engine, `onProgress`, and stopping with an `AbortSignal`.
- Data as rows of numbers, columns by name or records; factors from strings; missing values.
- `BartMachine`: predictions, posterior draws, credible and prediction intervals, partial dependence, the draws of sigma^2, split counts,
  inclusion proportions, interaction counts, convergence diagnostics, the shapes of the trees and the record of the sampler.
- Models as bytes in the engine's format, which every language reads; `bartMachineSave` and `bartMachineLoad` (files in Node, URLs in a browser).
- Cross-validation over a grid, the permutation test, variable selection, variable importance, interactions and the error by number of trees.
- The plots of the R package as `Figure`: pixels for a canvas and PNG files.
- TypeScript declarations.
- `kFoldCv` also takes a list of points as its grid, e.g. to pair `nu` with `q` as R's `nu_q_cvs` does.
- `docs/vignette.md`, the counterpart of R's vignette, made by `scripts/build_vignette.mjs` with real outputs and checked against R's numbers by
  `scripts/check_vignette.py`. TypeDoc now writes the API pages into `docs/api` and includes the vignette.
- The file of a classification of two classes holds the names of its classes, as text, so a loaded model has them. `bartMachineLoad(path, { classes })` and `fromBytes` take names for files without
  them, such as those of bartMachine 2.2; names that contradict the file, also the same two in the other order, are an error. The version of the file is by default
  the one that holds all of the model (3 for a classification with names, else 2); versions 1 and 2 have no names.
