# bartMachine for Java

Bayesian Additive Regression Trees (BART) for regression and classification: predictions with credible and prediction intervals, missing values
handled inside the trees, variable importance and selection, cross-validation, partial dependence and plots. The computation is done by the C++
engine of the R package [bartMachine](https://github.com/kapelner/bartMachine), called through Java's Foreign Function and Memory API, so the
results are the same, to the last bit, as in R and every other language the engine has a package for.

```java
import io.github.kapelner.bartmachine.*;

DataTable x = DataTable.builder().numbers("age", age).numbers("income", income).factor("region", region).build();
BartOptions options = BartOptions.builder().numChains(4).seed(1).build();
try (BartModel model = Bart.bartMachine(x, Response.numeric(y), options)) {
    double[] mean = model.predict(newData);
    Intervals future = model.calcPredictionIntervals(newData, 0.95);
    System.out.print(model.summary());   // R's summary(): the settings, the fit, the convergence
    model.bartMachineSave(Path.of("model.bart"));
}
```

The functions and their arguments have R's names, with capitals instead of underscores: `Bart.bartMachine` is `bartMachine()`, `model.calcCredibleIntervals`
is `calc_credible_intervals()`, `Bart.varSelectionByPermute` is `var_selection_by_permute()`.

## Causal effects, survival, competing risks, recurrent events, hurdle models, counts

`WrapperModel` has the models of bartMachine 2.3.0 that are built on BART fits, as R's `bart_machine_causal()`, `bart_machine_survival()`,
`bart_machine_competing_risks()`, `bart_machine_recurrent()`, `bart_machine_hurdle()` and `bart_machine_count()`. Their results are `Results`, arrays by R's names;
the files they save are read by R and every other package, and `Bart.bartMachineLoad` reads a file of any kind.

```java
WrapperModel causal = Bart.bartMachineCausal(x, treatment, y, options, WrapperOptions.defaults(), RunOptions.defaults());
Matrix estimates = causal.summaryValues().matrix("estimates");             // ATE, ATT, ATC by mean, sd, lower, upper
double[] cate = causal.predictCausal(newData, null, 0.95, 4).get("cate_mean");
causal.bartMachineSave(Path.of("causal.bart"));
if (Bart.bartMachineLoad(Path.of("causal.bart")) instanceof WrapperModel loaded) {
    System.out.println(loaded.kind());                                // CAUSAL
}
WrapperModel counts = Bart.bartMachineCount(x, claims, options,
        WrapperOptions.builder().family(WrapperOptions.CountFamily.NEGATIVE_BINOMIAL).exposure(years).build(), RunOptions.defaults());
double[] upper = counts.predictCount(newData, new double[] {10}, 0.95, false, 4).get("pi_upper");   // of a new count over 10 years
```

A response of three or more classes makes a `MulticlassModel` (`Bart.bartMachineClasses` or `Bart.bartMachineMulticlass`), as in R's `bartMachine()`, whose file
holds its class labels. It has R's other studies too: `pdPlot`, whose figure has a panel per
class, `investigateVarImportance` by forest, and `MulticlassModel.covImportanceTest`.

- [The guide](docs/guide.md): a worked regression, classification, missing values, variable selection, cross-validation, partial dependence,
  plots, saving models, the models built on the fits, threads. Its code is run and its outputs are real.
- [The vignette](docs/vignette.md): the counterpart of the R package's vignette, every example of R's article with the same data, seeds and
  numbers, in Java (`python3 docs/run_vignette.py` runs it and compares its numbers with R's).
- The API documentation is the Javadoc: `mvn verify` makes `target/bartmachine-2.4.0-javadoc.jar` (and its pages under `target/`).
- [TESTED.md](TESTED.md): what was tested, where, and what was not.

## Linear parts, random intercepts, censored and ordinal responses, heteroskedastic noise, causal forests

`ExtendedModel` has R's `bartMachine()` with `linear_covariates`, `random_intercepts`, `censored` or `y_upper`, `heteroskedastic`, `quantile`, `nonparametric_errors` (`getErrorDensity()`), or an ordered factor
as the response; `BcfModel` is a Bayesian causal forest, R's `bart_machine_bcf()`. Their results are `Results`, and `Bart.bartMachineLoad` reads their files too.
Missing values of the covariates of a causal forest, also of new rows, are predicted from the other covariates; with `BcfOptions.Builder.impute` false they are an error.
A covariate of numbers with the name of a column that a model adds, such as `time`, is called `x_time` in the trees, with a warning; new data keep the name.
Only `Bart.bartMachineExtended` takes nonparametric errors (`BartOptions.Builder.nonparametricErrors`): `Bart.bartMachine` and all other functions refuse them.
A quantile of the response instead of its mean (`BartOptions.Builder.quantile`) is for `Bart.bartMachineExtended` and `Bart.kFoldCv`, whose errors are then the check loss; it has credible but no prediction intervals.

```java
ExtendedOptions parts = ExtendedOptions.builder().linearCovariates("age").randomIntercepts("clinic").build();
ExtendedModel mixed = Bart.bartMachineExtended(x, Response.numeric(y), options, parts, RunOptions.defaults());
double[] mean = mixed.predict(newData, 0.95, false, RunOptions.defaults()).get("mean");
BartOptions forest = BcfModel.defaultOptions().toBuilder().seed(1).build();     // R's defaults for causal forests: 200 trees
BcfModel bcf = Bart.bartMachineBcf(x, treatment, y, forest, BcfOptions.defaults(), RunOptions.defaults());
Matrix effects = bcf.summaryValues().matrix("estimates");                  // ATE, ATT, ATC by mean, sd, lower, upper
```

`mixed.bartMachineConvergenceDiagnostics(x)` checks the chains as R does, f(x) with the linear part and the intercepts.
`Bart.bartMachineOrdinal` takes the labels in their order, and `bartMachineAftSurvival` gives the survival curves of a censored model.

What R does with many ordinal models takes the same labels: `Bart.kFoldCv`, `bartMachineCV`, `covImportanceTest`, `investigateVarImportance`, `interactionInvestigator`,
`varSelectionByPermute` and `varSelectionByPermuteCv` have forms with the labels and the `ExtendedOptions`, and `ExtendedModel.pdPlot` gives the partial dependence of every
label's probability. They compare models by the ranked probability score (`Loss.RPS`), which is aware of the order of the labels.

## Building in the background

R's `wait = FALSE` is a method of its own, as it returns another type: `Bart.bartMachineNoWait` returns a `BartMachineBuild` at once, while threads of the engine build the model.
Every kind of model has one: `bartMachineExtendedNoWait`, `bartMachineOrdinalNoWait`, `bartMachineMulticlassNoWait`, `bartMachineCausalNoWait`, `bartMachineBcfNoWait`,
`bartMachineSurvivalNoWait`, `bartMachineCompetingRisksNoWait`, `bartMachineRecurrentNoWait`, `bartMachineHurdleNoWait` and `bartMachineCountNoWait`, and the cross-validations
`bartMachineCVNoWait`, `bartMachineMulticlassCVNoWait` and `bartMachineExtendedCVNoWait`, whose builds give a `CvFit`.

```java
try (BartMachineBuild<BartModel> build = Bart.bartMachineNoWait(x, Response.numeric(y), options, RunOptions.defaults())) {
    double share = build.bartMachineProgress().progress();     // also numSamplesCompleted(), timeRemainingEstimate(); System.out.println(build)
    build.bartMachineWatch(1.0, now -> { show(now.figure().orElseThrow().toBufferedImage(800, 550)); return true; });    // plots of the draws, in your window
    build.bartMachineStop();                                   // enough: use the draws that there are
    BartModel model = build.bartMachineWait();                 // interrupting the thread ends the waiting, not the build
}
```

A stopped model has the draws made after the burn-in, the same number from every chain and in all of its forests: it is the model that a run with its samples and chains gives. Stopped in the
burn-in, while the propensity scores of a causal model are estimated or during a cross-validation there is no model, and `bartMachineWait` throws. Closing a build gives it up.

For plain, extended and ordinal models the progress also has `convergence()`, the split R-hat and the effective sample sizes of the draws so far, and `samplingError()`, that of the mean prediction.
They can take a second or two when there are many draws: a loop that only looks whether the build is done calls `bartMachineProgress(false)`. For models with several forests `models()` names
them and `iterationsByModel()` has a column for each; `crossValidated()` is the share of a cross-validation that is done (empty without one).

`bartMachineWatch`, R's `bart_machine_watch()`, plots the draws of these models while they are made: sigma^2, or the number of leaves, of every chain by iteration. The function that it is given gets
the plot, a `Figure`, with the progress and the draws, at every plot until the build has ended, or it returns `false`: to show it in a window (`toBufferedImage`) or to write a file again and
again. With `null` instead of the seconds between two plots there is one. It returns the last progress, with its `figure()` and `draws()`.

## Cross-validation as in R, and R's messages

`Bart.bartMachineClassesCV` is R's `bartMachineCV()`: it tries settings by cross-validation and builds the model of all rows with the best one.

```java
CvOptions tries = CvOptions.builder().numTreesCvs(50, 200).kCvs(2, 3, 5).kFolds(5).build();   // or .search(CvOptions.Search.BAYESOPT)
try (CvFit<BartModel> tuned = Bart.bartMachineCV(x, Response.numeric(y), options, tries, RunOptions.defaults().withVerbose(true))) {
    double[] errors = tuned.cvStats().get("oos_error");           // of the settings tried, best first
    double[] mean = tuned.model().predict(newData);
}
```

`CvOptions` also has `alphaCvs`, `numCutsCvs`, `sampleKCvs`, `sparseCvs` and `heteroskedasticCvs`. For regression the RMSE decides or, with
`lossFunction(Loss.LOG_DENSITY)`, minus the mean log predictive density of the held-out responses, which judges the noise too, not only the mean.
`heteroskedasticCvs(false, true)` compares models with a constant variance of the noise with heteroskedastic ones, by that density unless another loss is given. If a
heteroskedastic model is chosen, it is `tuned.extended()`, an `ExtendedModel`, and `tuned.model()` is null; `Bart.bartMachineClassesCV` gives either kind as its `model()`.

`Bart.kFoldCv` is `k_fold_cv()` at every point of a grid (for two classes the Brier score decides, as in R), and `Bart.varSelectionByPermuteCv` is
`var_selection_by_permute_cv()`. `RunOptions.withVerbose(true)` prints R's messages and warnings; without it nothing is printed.
`RunOptions.withPrintTreeIllustrations(true)` draws the trees of a new model to PNG files in the working directory, one per posterior
sample.

## The assumptions about the noise, and a model as numbers

R's `check_assumption_homoskedasticity()`, `check_assumption_independence()` and `check_assumption_error_normality()` test, for a regression that was just fitted,
whether its noise is as the model assumes; a small p-value speaks against it. The checks of homoskedasticity and normality also make R's plot of the
residuals, `figure` of the result, unless `plot` is false.

```java
AssumptionChecks checks = model.checkAssumptionHomoskedasticity(x, HomoskedasticityOptions.defaults().withSeed(1), RunOptions.defaults());
double p = checks.test("white").pValue();                           // and breusch_pagan, bart
model.checkAssumptionIndependence(IndependenceOptions.defaults().withGroups(clinic), RunOptions.defaults());   // or withOrder, withCoordinates
model.checkAssumptionErrorNormality();
Glance row = model.glance();                                        // rmse, rSquared, rhat, ...
List<FeatureUse> use = model.tidy();                                // how much the trees use every feature
```

`summaryValues()` is the list that R's `summary()` returns; a causal `WrapperModel` has R's `tidy` and `augment`.
`bartPredictForTestData(newData, newY)` gives the predictions of new data and their errors in one call.

## Checks of a fitted model

R's seven checks of 2.4.0 are methods of every kind of model (`SavedModel`), which refuse, with R's reason, the kinds they are not for. Except for `checkExtrapolation` they
predict each fold of the training data by a model of the others, or new data that you give, and all return a `ModelCheck`.

```java
CheckOptions options = CheckOptions.builder().kFolds(5).seed(1).build();                    // R's arguments; what is not set has R's default
try (ModelCheck check = model.checkCalibration(x, options, RunOptions.defaults())) {        // x: the data the model was fitted to
    System.out.print(check);                                                                 // what R prints; check.text(5) with 5 digits
    double[] p = check.table().numbers("p_value");                                           // R's tables and arrays by name
    check.figure().savePng(Path.of("calibration.png"), 800, 700);                            // R's plot, unless plot is false
}
```

| Method | Question |
|---|---|
| `checkCalibration` | Are the predictive distributions, or the probabilities of the classes, right? |
| `logPredictiveDensity` | How likely are new responses? To compare models with |
| `checkPosteriorPredictive` | Are statistics of the responses, also your own (`statistic("name", y -> ...)`), like those of simulated ones? |
| `checkSurvivalPredictions` | How good are predicted survival curves? |
| `checkCausalAssumptions` | Do the propensity scores overlap, are the covariates balanced, how strong would a hidden confounder have to be? |
| `checkSystematicErrorRegions` | Where are the predictions wrong on average? |
| `checkExtrapolation` | Which new rows are unlike the training data? |

A model loaded from a file has no training data: give null for them and new data, `newData` with `newY` (`checkSurvivalPredictions`: `newTime` and `newEvent`).
The other three checks need a model that was fitted in this program.

## Indexing

Every index this package takes or returns counts from 0, as Java's arrays do: rows (the rows checked by `bartMachineConvergenceDiagnostics`, its `row`,
`rows` and `chains_f`), folds (0 to k - 1), posterior draws, trees, nodes, daughters, features
(`extractRawNodeData`'s `tree`, `node`, `left`, `split_feature`; the leaves of `leaves`) and points of a grid. The depth of a node is a count, 0 at
the root. `record_time` of the person-time records (`WrapperModel.fitResults()`, `WrapperModel.predictRecurrent`) is the position in the grid of
times from 0, as every other index. `nearest` of `checkExtrapolation` is an index of a training row, from 0; the folds and the regions of a `ModelCheck` are numbers as
R prints them, from 1. R's printed texts (`ConvergenceDiagnostics.text()`) keep R's row numbers, from 1. Event types are codes
(1, 2, ...), not indexes.

## Requirements

- Java 22 or later (the Foreign Function and Memory API is final since Java 22). No other dependency.
- Start Java with `--enable-native-access=ALL-UNNAMED`, or `--enable-native-access=io.github.kapelner.bartmachine` if the jar is on the module
  path. Without it, Java 24 and later print a warning at the first call, and a later Java will refuse.
- `java.desktop` is needed only for `Figure.toBufferedImage()`; the module declares it `requires static`.

## Installing

```xml
<dependency>
  <groupId>io.github.kapelner</groupId>
  <artifactId>bartmachine</artifactId>
  <version>2.4.0</version>
</dependency>
```

Version 2.4.0 is not on Maven Central yet. Until it is, build it here (below) and `mvn install`.

## The native library

The engine is a native library (`libbart.so`, `libbart.dylib`, `bart.dll`). It is looked for in this order:

1. the file that the environment variable `BARTMACHINE_LIBRARY` names,
2. the copy for this platform in the jar (`io/github/kapelner/bartmachine/native/<os>-<arch>/`), which is unpacked into the directory for
   temporary files when it is first used (on Windows the file stays there, as a loaded library cannot be deleted),
3. the library path of the system.

The engine uses OpenMP for its threads, so its runtime (`libgomp` on Linux) must be on the machine; every Linux with GCC's runtime libraries
has it.

## For AI coding agents

- This package runs the engine of R's bartMachine: for the same data, options and seed it gives R's numbers bit for bit, and its model
  files are read by every other language of bartMachine. R's documentation and its [`llms.txt`](https://kapelner.github.io/bartMachine/llms.txt)
  carry over, with this package's names: see [the name map](https://github.com/kapelner/bartMachine/blob/master/bindings/LANGUAGES.md#names).
- What R has that this package doesn't yet: [the list](https://github.com/kapelner/bartMachine/blob/master/bindings/LANGUAGES.md#what-only-r-has-as-of-230). Check it before promising a user a feature.
- Assistants that don't write code can use bartMachine's [MCP server](https://github.com/kapelner/bartMachine/tree/master/mcp) instead.

## Building

```sh
./build_native.sh        # compiles the engine for this machine into native/<os>-<arch>/ (needs Python, CMake, a C++17 compiler; see ../bindings/vendor.py)
mvn verify               # compiles, tests, makes the jar with the native library, the sources and the Javadoc
python3 docs/run_guide.py --check
```

`mvn test` works without `build_native.sh` if `BARTMACHINE_LIBRARY` names a library. The tests compare with the reference models in
`../bindings/reference`, so they run in the repository of bartMachine only. A release has the libraries of all platforms in `native/`
(`mvn -Prelease` refuses to go on without them).

## Notes

- A model's memory is outside the Java heap: close models (try-with-resources) instead of leaving them to the garbage collector.
- A file of a model does not hold the record of the sampler; see the guide.
- Calls made from a virtual thread pin its carrier thread while the engine runs.
- With `numChains` 0 (the default: one chain per thread), a model depends on the number of threads. Set `numChains` and `seed` for results
  that are the same everywhere.

## License and citation

MIT, as bartMachine. The native library contains code of Eigen (MPL 2.0) and Boost (BSL 1.0); see `THIRD_PARTY`.

Kapelner, A. and Bleich, J. (2016). bartMachine: Machine Learning with Bayesian Additive Regression Trees. *Journal of Statistical Software*,
70(4), 1-40. [doi:10.18637/jss.v070.i04](https://doi.org/10.18637/jss.v070.i04)
