# BartMachine for .NET

Bayesian Additive Regression Trees (BART) for regression and classification: predictions with credible and prediction intervals, missing values
handled inside the trees, variable importance and selection, cross-validation, partial dependence and plots. The computation is done by the C++
engine of the R package [bartMachine](https://github.com/kapelner/bartMachine), so the results are the same, to the last bit, as in R and every
other language the engine has a package for.

```csharp
using BartMachine;

var x = new BartData { { "age", age }, { "income", income }, { "region", region } };
var options = new BartOptions { NumChains = 4, Seed = 1 };
using BartModel model = await Bart.BartMachineAsync(x, y, options, cancellationToken: token);
double[] mean = model.Predict(newData);
Intervals future = model.CalcPredictionIntervals(newData, 0.95);
Console.Write(model.Summary());   // R's summary(): the settings, the fit, the convergence
model.BartMachineSave("model.bart");
```

The functions and their arguments have R's names, with capitals instead of underscores: `Bart.BartMachine` is `bartMachine()`, `model.CalcCredibleIntervals`
is `calc_credible_intervals()`, `Bart.VarSelectionByPermute` is `var_selection_by_permute()`.

## Causal effects, survival, competing risks, recurrent events, hurdle models, counts

`WrapperModel` has the models of bartMachine 2.3.0 that are built on BART fits, as R's `bart_machine_causal()`, `bart_machine_survival()`,
`bart_machine_competing_risks()`, `bart_machine_recurrent()`, `bart_machine_hurdle()` and `bart_machine_count()`. Their results are `NamedArrays`, arrays by R's
names; the files they save are read by R and every other package, and `Bart.BartMachineLoad` reads a file of any kind.

```csharp
using WrapperModel causal = Bart.BartMachineCausal(x, treatment, y, options);
double[,] estimates = causal.SummaryValues().Matrix("estimates");        // ATE, ATT, ATC by mean, sd, lower, upper
double[] cate = causal.PredictCausal(newData).Vector("cate_mean");
causal.BartMachineSave("causal.bart");
if (Bart.BartMachineLoad("causal.bart") is WrapperModel loaded)
{
    Console.WriteLine(loaded.Kind);                                 // Causal
}
using WrapperModel counts = Bart.BartMachineCount(x, claims, options, new WrapperOptions { Family = CountFamily.NegativeBinomial, Exposure = years });
double[] upper = counts.PredictCount(newData, exposure: [10]).Vector("pi_upper");   // of a new count over 10 years
```

A response of three or more classes makes a `MulticlassModel` (`Bart.BartMachineClasses` or `Bart.BartMachineMulticlass`), as in R's `bartMachine()`, whose file
holds its class labels. It has R's other studies too: `PdPlot`, whose figure has a panel per
class, `InvestigateVarImportance` by forest, and `MulticlassModel.CovImportanceTest`.

- [The guide](docs/guide.md) (the article of the DocFX site): a worked regression, classification, missing values, variable selection,
  cross-validation, partial dependence, plots, saving models, the models built on the fits, threads and cancellation. Its code is run and its outputs are real.
- [The vignette](docs/vignette.md) (an article of the DocFX site): the counterpart of the R package's vignette, every example of R's article
  with the same data, seeds and numbers, in C# (`python3 docs/run_vignette.py` runs it and compares its numbers with R's).
- The API documentation is the XML documentation of the assembly; `docfx docs/docfx.json` makes a site of it and the guide.
- [TESTED.md](TESTED.md): what was tested, where, and what was not.

## Linear parts, random intercepts, censored and ordinal responses, heteroskedastic noise, causal forests

`ExtendedModel` has R's `bartMachine()` with `linear_covariates`, `random_intercepts`, `censored` or `y_upper`, `heteroskedastic`, `quantile`, `nonparametric_errors` (`GetErrorDensity()`), or an ordered factor
as the response; `BcfModel` is a Bayesian causal forest, R's `bart_machine_bcf()`. Their results are `NamedArrays`, and `Bart.BartMachineLoad` reads their files too.
Missing values of the covariates of a causal forest, also of new rows, are predicted from the other covariates; with `BcfOptions.Impute` false they are an error.
A covariate of numbers with the name of a column that a model adds, such as `time`, is called `x_time` in the trees, with a warning; new data keep the name.
Only `Bart.BartMachineExtended` takes nonparametric errors (`BartOptions.NonparametricErrors`): `Bart.BartMachine` and all other functions refuse them.
A quantile of the response instead of its mean (`BartOptions.Quantile`) is for `Bart.BartMachineExtended` and `Bart.KFoldCv`, whose errors are then the check loss; it has credible but no prediction intervals.

```csharp
using ExtendedModel mixed = Bart.BartMachineExtended(x, y, options, new ExtendedOptions { LinearCovariates = ["age"], RandomIntercepts = "clinic" });
double[] mean = mixed.Predict(newData).Vector("mean");
using BcfModel bcf = Bart.BartMachineBcf(x, treatment, y, BcfModel.DefaultOptions with { Seed = 1 });   // R's defaults for causal forests: 200 trees
double[,] effects = bcf.SummaryValues().Matrix("estimates");               // ATE, ATT, ATC by mean, sd, lower, upper
```

`mixed.BartMachineConvergenceDiagnostics(x)` checks the chains as R does, f(x) with the linear part and the intercepts.
`Bart.BartMachineOrdinal` takes the labels in their order, and `BartMachineAftSurvival` gives the survival curves of a censored model.

What R does with many ordinal models takes the same labels: `Bart.KFoldCv`, `BartMachineCV`, `CovImportanceTest`, `InvestigateVarImportance`, `InteractionInvestigator`,
`VarSelectionByPermute` and `VarSelectionByPermuteCv` have forms with the labels and the `ExtendedOptions`, and `ExtendedModel.PdPlot` gives the partial dependence of every
label's probability. They compare models by the ranked probability score (`CvLoss.Rps`), which is aware of the order of the labels.

## Building in the background

R's `wait = FALSE` is a method of its own, as it returns another type: `Bart.BartMachineNoWait` returns a `BartMachineBuild` at once, while threads of the engine build the model.
Every kind of model has one: `BartMachineExtendedNoWait`, `BartMachineOrdinalNoWait`, `BartMachineMulticlassNoWait`, `BartMachineCausalNoWait`, `BartMachineBcfNoWait`,
`BartMachineSurvivalNoWait`, `BartMachineCompetingRisksNoWait`, `BartMachineRecurrentNoWait`, `BartMachineHurdleNoWait` and `BartMachineCountNoWait`, and the cross-validations
`BartMachineCVNoWait`, `BartMachineMulticlassCVNoWait` and `BartMachineExtendedCVNoWait`, whose builds give a `CvFit`.

```csharp
using var build = Bart.BartMachineNoWait(x, y, options);
double share = build.BartMachineProgress().Progress;      // also NumSamplesCompleted, TimeRemainingEstimate; Console.WriteLine(build)
build.BartMachineWatch(1, now => { now.Figure!.SavePng("build.png", 800, 550); return true; });   // plots of the draws until the build has ended, see below
build.BartMachineStop();                                  // enough: use the draws that there are
using BartModel model = build.BartMachineWait();          // its cancellation token ends the waiting, not the build
```

A stopped model has the draws made after the burn-in, the same number from every chain and in all of its forests: it is the model that a run with its samples and chains gives. Stopped in the
burn-in, while the propensity scores of a causal model are estimated or during a cross-validation there is no model, and `BartMachineWait` throws. Disposing of a build gives it up.

For plain, extended and ordinal models the progress also has `Convergence`, the split R-hat and the effective sample sizes of the draws so far, and `SamplingError`, that of the mean prediction.
They can take a second or two when there are many draws: a loop that only looks whether the build is done calls `BartMachineProgress(false)`. For models with several forests `Models` names
them and `IterationsByModel` has a column for each; `CrossValidated` is the share of a cross-validation that is done (null without one).

`BartMachineWatch`, R's `bart_machine_watch()`, plots the draws of these models while they are made: sigma^2, or the number of leaves, of every chain by iteration. The function that it is given gets
the plot, a `Figure`, with the progress and the draws, at every plot until the build has ended, or it returns `false`: to show it in a window or to write a file again and again. With `null`
instead of the seconds between two plots there is one. It returns the last progress, with its `Figure` and `Draws`.

## Cross-validation as in R, and R's messages

`Bart.BartMachineClassesCV` is R's `bartMachineCV()`: it tries settings by cross-validation and builds the model of all rows with the best one.

```csharp
var tries = new CvOptions { NumTreesCvs = [50, 200], KCvs = [2, 3, 5], KFolds = 5 };           // or Search = CvSearch.Bayesopt
using CvFit<BartModel> tuned = Bart.BartMachineCV(x, y, options, tries, verbose: true);
double[] errors = tuned.CvStats.Vector("oos_error");               // of the settings tried, best first
double[] mean = tuned.Model.Predict(newData);
```

`CvOptions` also has `AlphaCvs`, `NumCutsCvs`, `SampleKCvs`, `SparseCvs` and `HeteroskedasticCvs`. For regression the RMSE decides or, with
`LossFunction = CvLoss.LogDensity`, minus the mean log predictive density of the held-out responses, which judges the noise too, not only the mean.
`HeteroskedasticCvs = [false, true]` compares models with a constant variance of the noise with heteroskedastic ones, by that density unless another loss is given.
If a heteroskedastic model is chosen, it is `tuned.Extended`, an `ExtendedModel`, and `tuned.Model` is null; `Bart.BartMachineClassesCV` gives either kind as its `Model`.

`Bart.KFoldCv` is `k_fold_cv()` at every point of a grid (for two classes the Brier score decides, as in R), and `Bart.VarSelectionByPermuteCv` is
`var_selection_by_permute_cv()`. `verbose: true` prints R's messages and warnings; without it nothing is printed.
`printTreeIllustrations: true` draws the trees of a new model to PNG files in the working directory, one per posterior
sample.

## The assumptions about the noise, and a model as numbers

R's `check_assumption_homoskedasticity()`, `check_assumption_independence()` and `check_assumption_error_normality()` test, for a regression that was just fitted,
whether its noise is as the model assumes; a small p-value speaks against it. The checks of homoskedasticity and normality also make R's plot of the
residuals, `Figure` of the result, unless `Plot` is false.

```csharp
AssumptionChecks checks = model.CheckAssumptionHomoskedasticity(x, new HomoskedasticityOptions { Seed = 1 });
double p = checks["white"].PValue;                                   // and breusch_pagan, bart
model.CheckAssumptionIndependence(new IndependenceOptions { Groups = clinic });   // or Order, Coordinates
model.CheckAssumptionErrorNormality();
Glance row = model.Glance();                                         // Rmse, RSquared, Rhat, ...
IReadOnlyList<FeatureUse> use = model.Tidy();                        // how much the trees use every feature
```

`SummaryValues()` is the list that R's `summary()` returns; a causal `WrapperModel` has R's `Tidy` and `Augment`.
`BartPredictForTestData(newData, newY)` gives the predictions of new data and their errors in one call.

## Checks of a fitted model

R's seven checks of 2.4.0 are methods of every kind of model (`ISavedModel`), which refuse, with R's reason, the kinds they are not for. Except for `CheckExtrapolation` they
predict each fold of the training data by a model of the others, or new data that you give, and all return a `ModelCheck`.

```csharp
var options = new CheckOptions { KFolds = 5, Seed = 1 };        // R's arguments; what is not set has R's default
using ModelCheck check = model.CheckCalibration(x, options);    // x: the data the model was fitted to
Console.Write(check);                                           // what R prints; check.Text(5) with 5 digits
double[] pValues = check.Table!.Numbers("p_value");             // R's tables and arrays by name; those that a check does not have are null
check.Figure!.SavePng("calibration.png", 800, 700);             // R's plot, unless Plot is false
```

| Method | Question |
|---|---|
| `CheckCalibration` | Are the predictive distributions, or the probabilities of the classes, right? |
| `LogPredictiveDensity` | How likely are new responses? To compare models with |
| `CheckPosteriorPredictive` | Are statistics of the responses, also your own (`new Statistic("name", y => ...)`), like those of simulated ones? |
| `CheckSurvivalPredictions` | How good are predicted survival curves? |
| `CheckCausalAssumptions` | Do the propensity scores overlap, are the covariates balanced, how strong would a hidden confounder have to be? |
| `CheckSystematicErrorRegions` | Where are the predictions wrong on average? |
| `CheckExtrapolation` | Which new rows are unlike the training data? |

A model loaded from a file has no training data: give null for them and new data, `NewData` with `NewY` (`CheckSurvivalPredictions`: `NewTime` and `NewEvent`).
The other three checks need a model that was fitted in this program.

## Indexing

Every index this package takes or returns counts from 0, as C#'s arrays do: rows (the `Rows` of `ConvergenceOptions`, and the `row`,
`rows` and `chains_f` of `BartMachineConvergenceDiagnostics`), folds (0 to k - 1), posterior draws, trees,
nodes, daughters, features (`ExtractRawNodeData`'s `tree`, `node`, `left`, `split_feature`; the leaves of `Leaves`) and points of a grid. The depth
of a node is a count, 0 at the root. `record_time` of the person-time records (`WrapperModel.FitResults()`, `WrapperModel.PredictRecurrent`) is the
position in the grid of times from 0, as every other index. R's printed texts (`ConvergenceDiagnostics.Text`) keep R's row numbers, from 1.
Event types are codes (1, 2, ...), not indexes. `nearest` of `CheckExtrapolation` is an index of a training row, from 0; the folds and the regions of a `ModelCheck` are numbers as
R prints them, from 1.

## Requirements and installing

.NET 8 or later (the package targets `net8.0`). No dependencies.

```sh
dotnet add package BartMachine
```

Version 2.4.0 is not on nuget.org yet. Until it is, build it here (below).

## The native library

The engine is a native library (`libbart.so`, `libbart.dylib`, `bart.dll`). It is looked for in this order:

1. the file that the environment variable `BARTMACHINE_LIBRARY` names,
2. the copy for this platform in the package (`runtimes/<rid>/native/`), which .NET finds by itself,
3. the library path of the system.

The engine uses OpenMP for its threads, so its runtime (`libgomp` on Linux) must be on the machine.

## For AI coding agents

- This package runs the engine of R's bartMachine: for the same data, options and seed it gives R's numbers bit for bit, and its model
  files are read by every other language of bartMachine. R's documentation and its [`llms.txt`](https://kapelner.github.io/bartMachine/llms.txt)
  carry over, with this package's names: see [the name map](https://github.com/kapelner/bartMachine/blob/master/bindings/LANGUAGES.md#names).
- What R has that this package doesn't yet: [the list](https://github.com/kapelner/bartMachine/blob/master/bindings/LANGUAGES.md#what-only-r-has-as-of-230). Check it before promising a user a feature.
- Assistants that don't write code can use bartMachine's [MCP server](https://github.com/kapelner/bartMachine/tree/master/mcp) instead.

## Building

```sh
./build_native.sh                      # compiles the engine for this machine into runtimes/<rid>/native/ (Python, CMake, a C++17 compiler)
dotnet test                            # builds for net8.0 and runs the tests on the newest runtime that is installed
dotnet pack src/BartMachine -c Release # artifacts/BartMachine.2.4.0.nupkg and .snupkg
python3 docs/run_guide.py --check
```

`dotnet test` works without `build_native.sh` if `BARTMACHINE_LIBRARY` names a library. The tests compare with the reference models in
`../bindings/reference`, so they run in the repository of bartMachine only. `dotnet pack -p:AllPlatforms=true` refuses to make a package that
lacks the library of a platform.

## Plots and image libraries

.NET has no image type in its base library. `Figure.Png()` gives a PNG file, which everything reads, and `Figure.Render()` a `BartImage` with
`Width`, `Height` and the RGBA bytes (not premultiplied, top row first). This package depends on no image library:

```csharp
BartImage image = figure.Render(800, 600);

// SkiaSharp (MIT)
var info = new SKImageInfo(image.Width, image.Height, SKColorType.Rgba8888, SKAlphaType.Unpremul);
using var bitmap = new SKBitmap(info);
Marshal.Copy(image.Rgba, 0, bitmap.GetPixels(), image.Rgba.Length);

// ImageSharp (Six Labors Split License: free for open source and small companies, otherwise commercial; read it before you depend on it)
using var picture = SixLabors.ImageSharp.Image.LoadPixelData<Rgba32>(image.Rgba, image.Width, image.Height);
```

These two snippets were not compiled here: neither library is a dependency of the package or of its tests.

## Notes

- A model's memory is outside the managed heap: dispose of models (`using`) instead of leaving them to the finalizer.
- `IProgress<double>.Report` is called on the thread of the fit. `Progress<T>` posts to the synchronization context it was made in, as usual.
- A file of a model does not hold the record of the sampler; see the guide.
- With `NumChains` 0 (the default: one chain per thread), a model depends on the number of threads. Set `NumChains` and `Seed` for results that
  are the same everywhere.

## License and citation

MIT, as bartMachine. The native library contains code of Eigen (MPL 2.0) and Boost (BSL 1.0); see `THIRD_PARTY`.

Kapelner, A. and Bleich, J. (2016). bartMachine: Machine Learning with Bayesian Additive Regression Trees. *Journal of Statistical Software*,
70(4), 1-40. [doi:10.18637/jss.v070.i04](https://doi.org/10.18637/jss.v070.i04)
