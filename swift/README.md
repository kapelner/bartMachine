# BartMachine for Swift

Bayesian Additive Regression Trees (BART) for regression and classification: predictions with credible and prediction intervals, missing values
handled inside the trees, variable importance and selection, cross-validation, partial dependence and plots. The computation is done by the C++
engine of the R package [bartMachine](https://github.com/kapelner/bartMachine), which Swift calls through its C interface, so the results are
the same, to the last bit, as in R and every other language the engine has a package for.

```swift
import BartMachine

var x = DataTable()
try x.append("age", numbers: age)
try x.append("region", factor: region)
var options = BartOptions()
options.numChains = 4
options.seed = 1
let model = try await Bart.bartMachineAsync(x, .numeric(y), options: options)
let mean = try model.predict(newData)
let future = try model.calcPredictionIntervals(newData, confLevel: 0.95)
print(try model.summary(), terminator: "")   // R's summary(): the settings, the fit, the convergence
try model.bartMachineSave(to: URL(fileURLWithPath: "model.bart"))
```

## Causal effects, survival, competing risks, recurrent events, hurdle models, counts, three or more classes

`WrapperModel` has the models of bartMachine 2.3.0 that are built on BART fits, as R's `bart_machine_causal()`, `bart_machine_survival()`,
`bart_machine_competing_risks()`, `bart_machine_recurrent()`, `bart_machine_hurdle()` and `bart_machine_count()`; their results are `Results`, arrays by R's names. A
response of three or more classes makes a `MulticlassModel` (`Bart.bartMachineClasses` or `Bart.bartMachineMulticlass`), as in R's `bartMachine()`. The files they
save are read by R and every other package, and `Bart.bartMachineLoad(contentsOf:)` reads a file of any kind. A multiclass model has R's other studies too: `pdPlot` (its figure has a panel per
class), `investigateVarImportance` by forest, and `MulticlassModel.covImportanceTest`.

```swift
let causal = try Bart.bartMachineCausal(x, treatment: treatment, y: y, options: options)
let estimates = try causal.summaryValues().matrix("estimates")   // ATE, ATT, ATC by mean, sd, lower, upper
let cate = try causal.predictCausal(newData).vector("cate_mean")
try causal.bartMachineSave(to: URL(fileURLWithPath: "causal.bart"))
if case .wrapper(let loaded) = try Bart.bartMachineLoad(contentsOf: URL(fileURLWithPath: "causal.bart")) {
    print(loaded.kind.label)                                // causal
}
var own = WrapperOptions()
(own.family, own.exposure) = (.negativeBinomial, years)
let counts = try Bart.bartMachineCount(x, y: claims, options: options, wrapperOptions: own)
let upper = try counts.predictCount(newData, exposure: [10]).vector("pi_upper")   // of a new count over 10 years
```

- [The vignette](Sources/BartMachine/BartMachine.docc/Vignette.md), an article of the DocC documentation: the counterpart of the R package's
  vignette, every example of R's article with the same data, seeds and numbers, in Swift; its formulas are in [docs/theory.md](docs/theory.md)
  (`python3 Scripts/run_vignette.py` runs it and compares its numbers with R's).
- [The guide](Sources/BartMachine/BartMachine.docc/Guide.md), an article of the DocC documentation: a worked regression, classification,
  missing values, variable selection, cross-validation, partial dependence, plots, saving models, the models built on the fits, three or more classes, threads and cancellation.
- The API documentation: `docc convert Sources/BartMachine/BartMachine.docc ...` (see TESTED.md for the command that was run).
- [TESTED.md](TESTED.md): what was tested, where, and what was not.

## Linear parts, random intercepts, censored and ordinal responses, heteroskedastic noise, causal forests

`ExtendedModel` has R's `bartMachine()` with `linear_covariates`, `random_intercepts`, `censored` or `y_upper`, `heteroskedastic`, `quantile`, `nonparametric_errors` (`getErrorDensity()`), or an ordered factor
as the response; `BcfModel` is a Bayesian causal forest, R's `bart_machine_bcf()`. Their results are `Results`, and `Bart.bartMachineLoad(contentsOf:)` reads their
files too.
Missing values of the covariates of a causal forest, also of new rows, are predicted from the other covariates; with `BcfOptions.impute` false they are an error.
A covariate of numbers with the name of a column that a model adds, such as `time`, is called `x_time` in the trees, with a warning; new data keep the name.
Only `Bart.bartMachineExtended` takes nonparametric errors (`BartOptions.nonparametricErrors`): `Bart.bartMachine` and all other functions refuse them.
A quantile of the response instead of its mean (`BartOptions.quantile`) is for `Bart.bartMachineExtended` and `Bart.kFoldCv`, whose errors are then the check loss; it has credible but no prediction intervals.

```swift
var parts = ExtendedOptions()
(parts.linearCovariates, parts.randomIntercepts) = (["age"], "clinic")
let mixed = try Bart.bartMachineExtended(x, .numeric(y), options: options, extendedOptions: parts)
let predicted = try mixed.predict(newData).vector("mean")
let bcf = try Bart.bartMachineBcf(x, treatment: treatment, y: y)            // options start from BcfModel.defaultOptions, R's: 200 trees
let effects = try bcf.summaryValues().matrix("estimates")                  // ATE, ATT, ATC by mean, sd, lower, upper
```

`mixed.bartMachineConvergenceDiagnostics(training: x)` checks the chains as R does, f(x) with the linear part and the intercepts.
`Bart.bartMachineOrdinal` takes the labels in their order, `bartMachineAftSurvival` gives the survival curves of a censored model, and
`bartMachineGetSdPosterior` the draws of the standard deviation of heteroskedastic noise.

What R does with many ordinal models takes the same labels: `kFoldCv`, `bartMachineCV`, `covImportanceTest`, `investigateVarImportance`, `interactionInvestigator`,
`varSelectionByPermute` and `varSelectionByPermuteCv` have a form with `labels:` and `extendedOptions:`. They compare models by the ranked probability score, which is aware
of the order of the labels.

```swift
let tuned = try Bart.bartMachineCV(x, grade, labels: ["low", "middle", "high"], options: options).model
let test = try Bart.covImportanceTest(x, grade, labels: ["low", "middle", "high"], options: options, covariates: ["age"], numPermutations: 100)
let shown = try tuned.pdPlot(x, j: "age", values: [30, 50, 70])    // shown.averages["high"], shown.figure
```

## Building in the background

R's `bartMachine(wait = FALSE)` is `Bart.bartMachineNoWait`, as it returns another type: a `BartMachineBuild`, at once, while threads of the engine build the model. Every function that builds a
model has such a relative: `bartMachineMulticlassNoWait`, `bartMachineCVNoWait`, `bartMachineCausalNoWait`, `bartMachineSurvivalNoWait`, ...

```swift
let build = try Bart.bartMachineNoWait(x, .numeric(y), options: options)
let share = try build.bartMachineProgress().progress    // also numSamplesCompleted, timeRemainingEstimate, convergence, samplingError; print(build)
try build.bartMachineStop()                             // enough: use the draws that there are
let model = try build.bartMachineWait()                 // its StopFlag ends the waiting, not the build
```

A stopped model has the draws made after the burn-in, the same number from every chain: it is the model that a run with its samples and chains gives. Stopped in the burn-in there is none, and
`bartMachineWait` throws. The forests of several classes, types of event or parts of a hurdle model stop with the same draws. A causal model needs its propensity scores and a cross-validation
its choice of the setting: stopped before, there is no model; stopped later, only the outcome model or the last model has fewer draws. The convergence and the sampling error, which
`bartMachineProgress(convergence: false)` leaves out, are those of a `BartModel` and an `ExtendedModel` without a cross-validation. A build that nothing refers to is given up.
(`Bart.bartMachineAsync` waits for the whole model in a task, and cancelling it gives the fit up.)

`bartMachineWatch`, R's `bart_machine_watch()`, is for the same models as the convergence. Its function gets the plot of sigma^2, or the number of leaves, of every chain by iteration, a `Figure`,
with the progress and the draws, until the build has ended or the function returns `false`: to show it in a view, or to write a file again and again. `timeDelayInSeconds: nil` plots once.

```swift
try build.bartMachineWatch(timeDelayInSeconds: 1) { now in
    try now.figure!.png(width: 800, height: 550).write(to: file)
    return true
}
```

## Cross-validation as in R, and R's messages

`Bart.bartMachineCV` is R's `bartMachineCV()`: it tries settings by cross-validation and builds the model of all rows with the best one.

```swift
var tries = CvOptions()
(tries.numTreesCvs, tries.kCvs, tries.kFolds) = ([50, 200], [2, 3, 5], 5)                // or tries.search = .bayesopt; also sampleKCvs, sparseCvs, heteroskedasticCvs
let tuned = try Bart.bartMachineCV(x, .numeric(y), options: options, cvOptions: tries, run: RunOptions(verbose: true))
let errors = try tuned.cvStats.vector("oos_error")                 // of the settings tried, best first
let mean = try tuned.model.predict(newData)
```

`Bart.kFoldCv` is `k_fold_cv()` at every point of a grid (for two classes the Brier score decides, as in R), and `Bart.varSelectionByPermuteCv` is
`var_selection_by_permute_cv()`. `verbose` prints R's messages and warnings; without it nothing is printed.

For regression, the loss `.logDensity` of both chooses by minus the mean log predictive density of the held-out responses, on the scale of the response, which judges the whole
predictive distribution, not only its mean (`logDensity` and `pointwiseLogDensity` of `kFoldCv`). `CvOptions.heteroskedasticCvs = [false, true]` compares models with a constant
variance of the noise with heteroskedastic ones, by that loss unless another is given. The chosen model can then be of two kinds, so this is for `Bart.bartMachineClassesCV`, whose
model is `.bart` or `.extended`. `ExtendedOptions.heteroskedastic` as `extendedOptions:` of `kFoldCv`, `bartMachineClassesCV` or `bartMachineExtendedCV` makes all models
heteroskedastic.
`RunOptions(printTreeIllustrations: true)` draws the trees of a new model to PNG files in the working directory, one per posterior
sample.

## Adding it to a package

```swift
dependencies: [.package(url: "https://github.com/kapelner/bartMachine-swift.git", from: "2.3.0")],
targets: [.target(name: "MyTarget", dependencies: [.product(name: "BartMachine", package: "bartMachine-swift")])]
```

That repository does not exist yet: the Swift package manager needs `Package.swift` at the root of a repository, and this folder is a part of
the repository of bartMachine. Until the package has a repository of its own, use it by path (`.package(path: "…/bartMachine/swift")`).

## The engine: two ways

The package builds in one of two ways, chosen by what is on disk when `Package.swift` is read:

| | The engine's sources are in `Sources/CBartEngine` | They are not |
|---|---|---|
| What is built | the engine, as a C++ target of the package | nothing: the package links the library `libbart` of the machine |
| Needs | a C++17 compiler, which every Swift toolchain has | `libbart` built with CMake (`../bindings/c`), and `swift build -Xlinker -L<its directory>`; at run time the library must be found (`LD_LIBRARY_PATH`, `DYLD_LIBRARY_PATH`, or installed) |
| Threads | **one**: the package manager cannot ask for OpenMP, so `threads` has no effect | as many as given |
| For | apps, also on iOS; releases of the package have the sources | servers and command-line tools that want the speed |

`python3 ../bindings/vendor.py Sources/CBartEngine` copies the sources in the repository of bartMachine (the folder is git-ignored there).
Results do not depend on the way: the same seed gives the same model for any number of threads.

Because the package links the engine when it is built, the environment variable `BARTMACHINE_LIBRARY`, which the packages for other languages
read at run time, has no meaning here.

## The assumptions about the noise, and a model as numbers

R's `check_assumption_homoskedasticity()`, `check_assumption_independence()` and `check_assumption_error_normality()` test, for a regression that was just fitted,
whether its noise is as the model assumes; a small p-value speaks against it. The checks of homoskedasticity and normality also make R's plot of the
residuals, `figure` of the result, unless `plot` is false.

```swift
let p = try model.checkAssumptionHomoskedasticity(training: x, seed: 1)["white"]?.pValue   // and breusch_pagan, bart
let groups = try model.checkAssumptionIndependence(groups: clinic)             // or order:, coordinates:
let normal = try model.checkAssumptionErrorNormality()
let row = try model.glance()                                         // rmse, rSquared, rhat, ...
let use = try model.tidy()                                           // how much the trees use every feature
```

`summaryValues()` is the list that R's `summary()` returns; a causal `WrapperModel` has R's `tidy` and `augment`.

## Checks of a fitted model

R's seven checks of 2.4.0 are methods of every kind of model (`FittedModel`), which refuse, with R's reason, the kinds they are not for. Except for `checkExtrapolation` they
predict each fold of the training data by a model of the others, or new data that you give, and all return a `ModelCheck`.

```swift
let check = try model.checkCalibration(training: x, kFolds: 5, seed: 1)     // x: the data the model was fitted to; R's arguments and defaults
print(check)                                                              // what R prints; check.text(digits: 5) with 5 digits
let pValues = try check.table?.numbers("p_value")                         // R's tables and arrays by name; those that a check does not have are nil
let png = try check.figure?.png(width: 800, height: 700)                  // R's plot, unless plot is false
```

| Method | Question |
|---|---|
| `checkCalibration` | Are the predictive distributions, or the probabilities of the classes, right? |
| `logPredictiveDensity` | How likely are new responses? To compare models with |
| `checkPosteriorPredictive` | Are statistics of the responses, also your own (`Statistic(name: "name") { y in ... }`), like those of simulated ones? |
| `checkSurvivalPredictions` | How good are predicted survival curves? |
| `checkCausalAssumptions` | Do the propensity scores overlap, are the covariates balanced, how strong would a hidden confounder have to be? |
| `checkSystematicErrorRegions` | Where are the predictions wrong on average? |
| `checkExtrapolation` | Which new rows are unlike the training data? |

A model loaded from a file has no training data: leave `training` out and give new data, `newData` with `newY` (`checkSurvivalPredictions`: `newTime` and `newEvent`).
The other three checks need a model that was fitted in this program.

## Indexing

Every index the package takes or returns counts from 0, as Swift does: posterior draws, trees, nodes (0 is the root) and their `left`
daughters, `split_feature` and other features, the leaves of `BartModel.leaves`, the folds given as `foldsVec` (0, 1, ..., k - 1), and the
rows and chains of `BartModel.bartMachineConvergenceDiagnostics` (its `rows:`, and `row`, `rows`, `chains_f` in its values), and `record_time` of the
person-time records of `WrapperModel.fitResults()` and `WrapperModel.recurrent` (the position in the grid `times` of `summary()`). Where R or
the C interface counts from 1 the package converts. The depth of a node is a count, 0 at the root, not an index. "None", as the `left` and `split_feature` of a
leaf, is NaN. The printed text of the convergence diagnostics is R's, so it numbers rows from 1. `nearest` of `checkExtrapolation` is an index of a training row, from 0; the folds and the regions of a `ModelCheck` are numbers as
R prints them, from 1.

## For AI coding agents

- This package runs the engine of R's bartMachine: for the same data, options and seed it gives R's numbers bit for bit, and its model
  files are read by every other language of bartMachine. R's documentation and its [`llms.txt`](https://kapelner.github.io/bartMachine/llms.txt)
  carry over, with this package's names: see [the name map](https://github.com/kapelner/bartMachine/blob/master/bindings/LANGUAGES.md#names).
- What R has that this package doesn't yet: [the list](https://github.com/kapelner/bartMachine/blob/master/bindings/LANGUAGES.md#what-only-r-has-as-of-230). Check it before promising a user a feature.
- Assistants that don't write code can use bartMachine's [MCP server](https://github.com/kapelner/bartMachine/tree/master/mcp) instead.

## Notes

- `BartModel` is a class whose memory is freed with it; it can be used by several threads and tasks at once (`Sendable`).
- Functions throw `BartError` with the engine's message. A cancelled `Bart.bartMachineAsync` throws `CancellationError`.
- A synchronous call is stopped by a `StopFlag` (which another thread raises) or by its progress function returning `false`.
- A file of a model does not hold the record of the sampler; see the guide.
- `BartImage.cgImage` exists on Apple platforms only (`#if canImport(CoreGraphics)`).

## License and citation

MIT, as bartMachine. The engine contains code of Eigen (MPL 2.0) and Boost (BSL 1.0); see `THIRD_PARTY`.

Kapelner, A. and Bleich, J. (2016). bartMachine: Machine Learning with Bayesian Additive Regression Trees. *Journal of Statistical Software*,
70(4), 1-40. [doi:10.18637/jss.v070.i04](https://doi.org/10.18637/jss.v070.i04)
