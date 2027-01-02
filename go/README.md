# bartmachine for Go

Bayesian additive regression trees (BART): regression and classification with a sum of many small trees, whose posterior distribution gives
predictions with credible and prediction intervals, the importance of variables, variable selection, partial dependence and more. A thin layer over
the C++ engine of the R package [bartMachine](https://github.com/kapelner/bartMachine).

```sh
go get github.com/kapelner/bartMachine/go/v2
```

```go
import bartmachine "github.com/kapelner/bartMachine/go/v2"

x := bartmachine.NewTable().Numbers("area", area).Factor("city", city)
opts := bartmachine.DefaultOptions()
opts.NumChains, opts.Seed = 4, bartmachine.Seed(1)
model, err := bartmachine.BartMachine(ctx, x, bartmachine.Values(price), opts)
if err != nil { ... }
defer model.Close()
summary, err := model.Summary()       // R's print() of the model

mean, err := model.Predict(ctx, newHomes)
intervals, err := model.CalcPredictionIntervals(ctx, newHomes, 0.95, 0)
err = model.BartMachineSave("homes.bart")          // read by R, Python, Julia, ... too
```

## Tuning, and R's messages

```go
opts.Verbose = true                                                           // prints what R prints, and its warnings to the standard error
cv := bartmachine.DefaultCVOptions()
cv.NumTreesCVs, cv.KCVs = []int{50, 200}, []float64{2, 3, 5}                  // cv.Search: also RandomSearch, HalvingSearch, BayesoptSearch
tuned, err := bartmachine.BartMachineCV(ctx, x, bartmachine.Values(price), opts, cv)  // R's bartMachineCV()
mean, err := tuned.Model.Predict(ctx, newHomes)                               // a model of all rows, like any other
fmt.Println(tuned.CVStats)                                                    // the settings tried, best first

grid := []bartmachine.GridPoint{{K: 2}, {K: 3}, {K: 5}}
out, err := bartmachine.KFoldCv(ctx, x, bartmachine.Values(price), opts, grid, bartmachine.Folds{KFolds: 5})
fmt.Println(out.OOSError, out.Best)                                           // R's k_fold_cv() of every point: predictions, errors, the best
```

`CVOptions` also has `NuQCVs`, `AlphaCVs`, `NumCutsCVs`, `SampleKCVs`, `SparseCVs` and `HeteroskedasticCVs`. For regression the RMSE decides or, with
`LossFunction: LogDensityLoss`, minus the mean log predictive density of the held-out responses, which judges the noise too, not only the mean.
`HeteroskedasticCVs: []bool{false, true}` compares models with a constant variance of the noise with heteroskedastic ones, by that density unless another loss is given; if
one of these is chosen, `tuned.Extended`, an `*ExtendedModel`, has it and `tuned.Model` is nil. `KFoldCvWith` takes the loss, `KFoldCvExtended` heteroskedastic models.

`Options.PrintTreeIllustrations` draws the trees of a new model to PNG files in the working directory, one per posterior sample.

## Causal effects, survival, competing risks, recurrent events, hurdles, counts

The models of bartMachine 2.3.0 that are built on the same forests, as R's `bart_machine_causal()`, `bart_machine_survival()`, ...:

```go
causal, err := bartmachine.BartMachineCausal(ctx, x, treatment, y, opts, nil)       // nil: the default WrapperOptions
summary, err := causal.SummaryValues()
ate := summary.Get("estimates").Matrix().Row(0)                              // mean, sd, lower, upper of the ATE

w := bartmachine.DefaultWrapperOptions()
w.NumTimePoints = 8
survival, err := bartmachine.BartMachineSurvival(ctx, x, time, event, opts, w)
curves, err := survival.PredictSurvival(ctx, newRows, math.NaN(), 0.95)          // curves.Get("survival_mean"), "rmst", ...
err = survival.BartMachineSave("survival.bart")                                         // version 3 of the model file, which R reads too
model, err := bartmachine.BartMachineLoad("survival.bart")                     // a *Model, a *WrapperModel, ..., by the file's kind
```

Also `BartMachineCompetingRisks`, `BartMachineRecurrent`, `BartMachineHurdle` and `BartMachineCount` (Poisson and negative binomial counts with exposures). Three or more classes: `BartMachineClasses(ctx, x, labels, opts)` gives a `*MulticlassModel`
as R's `bartMachine()` does, and `BartMachineMulticlass` takes `MulticlassOptions` (method `ProbitIndependent` by default, `Probit`, `Logit` or `Sequential`).
What the features do in it: `PdPlot` and `InvestigateVarImportance` of the model and `CovImportanceTestMulticlass`, R's `pd_plot()`, `investigate_var_importance()` and
`cov_importance_test()`, with the plots `MulticlassPartialDependence.Figure`, `MulticlassImportance.Plot` and `PermutationTest.PlotMulticlass`. `Model.SaveVersion(path, 1)` writes a plain model for readers of bartMachine 2.2.

## Linear parts, groups, censored and ordinal responses, unequal noise, causal forests

R's `bartMachine()` with `linear_covariates`, `random_intercepts`, `censored` / `y_upper`, `heteroskedastic`, `quantile`, `nonparametric_errors` or an ordered factor, and `bart_machine_bcf()`.
Only `BartMachineExtended` takes nonparametric errors (`Options.NonparametricErrors`): `BartMachine` and all other functions refuse them.
A quantile of the response instead of its mean (`Options.Quantile`) is for `BartMachineExtended` and `KFoldCv`, whose errors are then the check loss; it has credible but no prediction intervals.

```go
parts := bartmachine.DefaultExtendedOptions()
parts.LinearCovariates, parts.RandomIntercepts = []string{"dose"}, "clinic"
mixed, err := bartmachine.BartMachineExtended(ctx, x, bartmachine.Values(y), opts, parts)
r, err := mixed.Predict(ctx, newRows, 0.95, false)       // r.Values("mean"), lower, upper, prediction_lower, prediction_upper, sd_mean
part, err := mixed.GetLinearPart()                          // part.Get("beta"): the draws of the slopes; mixed.Trees() is the model of the trees
chains, err := mixed.BartMachineConvergenceDiagnostics(ctx, x, nil)   // R's; f(x) has the linear part and the intercepts

skewed := bartmachine.DefaultOptions()
skewed.NonparametricErrors = true                                      // errors that are not normal; skewed.ErrorPrior.Nu = 3 sets a part of their prior
free, err := bartmachine.BartMachineExtended(ctx, x, bartmachine.Values(y), skewed, nil)
errors, err := free.GetErrorDensity(ctx, nil, 0.95)                    // errors.Values("density") at errors.Values("grid")

censored := bartmachine.DefaultExtendedOptions()
censored.Censored = lost
aft, err := bartmachine.BartMachineExtended(ctx, x, bartmachine.Values(logTime), opts, censored)
curves, err := aft.BartMachineAftSurvival(ctx, newRows, []float64{1, 2, 5}, nil)          // curves.Get("survival_mean"): times x rows
levels := []string{"low", "middle", "high"}
ordinal, err := bartmachine.BartMachineOrdinal(ctx, x, grade, levels, opts, nil)
shown, err := ordinal.PdPlot(ctx, x, "dose", []float64{0, 1, 2}, 0.95, true)          // the partial dependence of every level's probability, and shown.Figure
tuned, err := bartmachine.BartMachineOrdinalCV(ctx, x, grade, levels, opts, nil, nil)                             // tuned.Model
test, err := bartmachine.CovImportanceTestOrdinal(ctx, x, grade, levels, opts, nil, []string{"dose"}, 100, 0)

forest, err := bartmachine.BartMachineBcf(ctx, x, treatment, y, nil, nil)              // propensity scores estimated by default
averages, err := forest.SummaryValues()                                              // averages.Get("estimates"): ATE, ATT, ATC by mean, sd, lower, upper
effects, err := forest.BcfEffects(ctx, newRows, nil, 0.95)                        // effects.Values("cate_mean")
```

A causal forest imputes missing values of the covariates, also of new rows, from the other covariates (`BCFOptions.Impute`, on in `DefaultBCFOptions`). In it and in the other causal
models, those of survival and those of recurrent events, a covariate of numbers with the name of a column that the model adds, such as `time`, is called `x_time` in the trees, with a
warning on the standard error; new data keep the name.

What R does with many ordinal models has functions with `Ordinal` in their names, which take the labels, the levels and the additions as `BartMachineOrdinal` does:
`KFoldCvOrdinal`, `BartMachineOrdinalCV`, `CovImportanceTestOrdinal`, `InvestigateVarImportanceOrdinal`, `InteractionInvestigatorOrdinal`,
`VarSelectionByPermuteOrdinal` and `VarSelectionByPermuteCvOrdinal`. They compare models by the ranked probability score, which is aware of the order of the levels.

The documentation, with a guide and examples that are tests, is at <https://pkg.go.dev/github.com/kapelner/bartMachine/go/v2>. The
[vignette](docs/vignette.md) is the counterpart of R's, with the same numbers; its code is the test `vignette_test.go` (build tag `vignette`).

## Building in the background

R's `wait = FALSE` is a function of its own, as it returns another type: a `BartMachineBuild`, at once, while threads of the engine build the model. Every function that builds one has it, its name
followed by `NoWait`: `BartMachineNoWait`, `BartMachineMulticlassNoWait`, `BartMachineCausalNoWait`, `BartMachineSurvivalNoWait`, `BartMachineCVNoWait`, ... `BartMachineWait` gives what the function without
`NoWait` returns, a `*CVFit` for a cross-validation.

```go
build, err := bartmachine.BartMachineNoWait(x, y, opts)
now, err := build.BartMachineProgress()         // now.Progress, now.NumSamplesCompleted, now.TimeRemainingEstimate; fmt.Println(build)
                                                // now.Convergence: R-hat and effective sizes so far; BartMachineProgressWith(false) in a loop, without them
last, err := build.BartMachineWatch(ctx, time.Second, func(now *bartmachine.BuildProgress) error {
	return show(now.Figure.Image(800, 550, 1))  // a plot of the draws of every chain, again and again until they are done
})
err = build.BartMachineStop()                   // enough: use the draws that there are
model, err := build.BartMachineWait(ctx)        // a done ctx ends the waiting, not the build
```

A stopped model has the draws made after the burn-in, the same number from every chain: it is the model that a run with its samples and chains gives. Stopped in the burn-in, while
propensity scores are estimated or during a cross-validation there is none, and `BartMachineWait` returns an error that says so. `Close` gives a build up.

`BartMachineWatch`, R's `bart_machine_watch()`, is for the models of `BartMachineNoWait`, `BartMachineExtendedNoWait` and `BartMachineOrdinalNoWait`, as the convergence is. It gives your function the
plot of sigma^2, or the number of leaves, of every chain by iteration, until the build has ended or the function returns an error; with a delay of 0 it plots once. `last.Figure` and `last.Draws` are the last ones.

## The assumptions about the noise, and a model as numbers

R's `check_assumption_homoskedasticity()`, `check_assumption_independence()` and `check_assumption_error_normality()` test, for a regression that was just fitted,
whether its noise is as the model assumes; a small p-value speaks against it.

```go
constant, err := model.CheckAssumptionHomoskedasticity(ctx, x, nil)            // constant.Test("white").PValue; and breusch_pagan, bart
along := bartmachine.DefaultIndependenceOptions()
along.Groups = clinic                                                          // or Order, Coordinates
independent, err := model.CheckAssumptionIndependence(ctx, along)
normal, err := model.CheckAssumptionErrorNormality(nil)
qq, err := normal.Figure.PNG(600, 450, 1)                                      // as R, the first and the last draw a plot; Plot false: none
row, err := model.Glance()                                                     // RMSE, RSquared, Rhat, ...
use, err := model.Tidy(bartmachine.CountSplits)                                            // how much the trees use every feature
```

`SummaryValues` is the list that R's `summary()` returns; a causal `WrapperModel` has R's `Tidy` and `Augment`.

## The checks of a fitted model

R's `check_calibration()`, `log_predictive_density()`, `check_posterior_predictive()`, `check_survival_predictions()`, `check_causal_assumptions()`,
`check_systematic_error_regions()` and `check_extrapolation()`, methods of the kinds of model that each is for. Printed, a result is what R prints; `Figure` (or `Figures`) is R's plot.

A calibration check that is passed is an average over the records: prediction intervals that are too wide for small predictions and too narrow for large
ones can pass it. Where that matters, also compute the coverage on held-out records by the size of the prediction (by quarters of the
predictions, say), or fit a heteroskedastic model, whose intervals follow the noise.

```go
calibration, err := model.CheckCalibration(ctx, x, nil)                        // by cross-validation; or NewData and NewY in the options
fmt.Println(calibration)                                                       // calibration.Table.PValue, .Pit, .Coverage, ...
density, err := model.LogPredictiveDensity(ctx, x, nil)                        // to compare models: larger is better
own := bartmachine.DefaultPosteriorPredictiveOptions()
own.Statistics = []bartmachine.Statistic{{Statistic: "mean"}, {Name: "largest", Function: func(y []float64) float64 { return slices.Max(y) }}}
simulated, err := model.CheckPosteriorPredictive(ctx, x, own)
regions, err := model.CheckSystematicErrorRegions(ctx, x, nil)
far, err := model.CheckExtrapolation(ctx, x, newHomes, nil)                    // far.Table.Flagged
ofSurvival, err := survival.CheckSurvivalPredictions(ctx, covariates, nil)
ofEffects, err := causal.CheckCausalAssumptions(ctx, covariates, nil)
```

A model from a file does not have its training data: it can check its predictions of new data (nil for the training data), and refuses the rest.

## Indexing

Every index the package takes or returns counts from 0, as Go does: posterior samples, trees, nodes (0 is the root) and their `left` daughters,
`split_feature` and other features, the leaves of `Leaves`, the fold labels of `Folds.FoldsVec` (0, 1, ..., k - 1), and the rows and chains of
`BartMachineConvergenceDiagnostics` (`Rows`, and `row`, `rows`, `chains_f` in its results), and `record_time` of the person-time records of
`WrapperModel.FitResults` and `WrapperModel.PredictRecurrent` (the position in the grid `times` of `WrapperModel.SummaryValues`). Where R or the C interface
counts from 1 the package converts.
The depth of a node is a count, 0 at the root, not an index. "None", as the `left` and `split_feature` of a leaf, is NaN. The printed text of
the convergence diagnostics is R's, so it numbers rows from 1. In the checks of a fitted model `Nearest` of `CheckExtrapolation` is a row from 0, while the numbers of
folds and regions (`Folds`, `RegionOfRecord`) are R's, from 1.

## For AI coding agents

- This package runs the engine of R's bartMachine: for the same data, options and seed it gives R's numbers bit for bit, and its model
  files are read by every other language of bartMachine. R's documentation and its [`llms.txt`](https://kapelner.github.io/bartMachine/llms.txt)
  carry over, with this package's names: see [the name map](https://github.com/kapelner/bartMachine/blob/master/bindings/LANGUAGES.md#names).
- What R has that this package doesn't yet: [the list](https://github.com/kapelner/bartMachine/blob/master/bindings/LANGUAGES.md#what-only-r-has-as-of-230). Check it before promising a user a feature.
- Assistants that don't write code can use bartMachine's [MCP server](https://github.com/kapelner/bartMachine/tree/master/mcp) instead.

## How the engine gets to you

`go get` downloads files and runs nothing, and cgo compiles only the C and C++ files in the directory of the package. So the module, as its release
tags (`go/v2.3.0`, ...) have it, contains the engine's C++ sources (`internal/engine`, with the parts of Boost it needs) and compiles them
with the package: you need a C++17 compiler and `CGO_ENABLED=1`, nothing else, and the first build takes a few minutes. `go mod vendor` works: every
directory of the engine is a Go package for that reason.

In a checkout of the repository these sources are not there (they are generated and git-ignored). Make them with

```sh
python3 go/vendor_engine.py
```

To link a library that you built yourself instead (`cmake -S bindings/c -B build && cmake --build build`), use the build tag `bart_system` and
tell cgo where the header and the library are:

```sh
CGO_CFLAGS="-I/path/to/bindings/c" CGO_LDFLAGS="-L/path/to/build -Wl,-rpath,/path/to/build" go build -tags bart_system ./...
```

(The other languages find a library through the environment variable `BARTMACHINE_LIBRARY` when they start. Go links when it builds, so the
variable has no meaning here.)

On Linux and Windows the engine uses OpenMP (`-fopenmp`). On macOS, whose compiler has none, it runs on one thread; the results are the same.

MIT license. The headers of Boost (BSL 1.0) in `internal/engine/include` keep theirs: see `internal/engine/LICENSES`.
