# BartMachine for .NET: a guide

Every block of C# in this guide is run by `docs/run_guide.py`, and the block of text after it is what it printed (on .NET 10 on Linux x64;
see [TESTED.md](../TESTED.md)). The blocks are parts of one program, in this order.

## What BART is

Bayesian Additive Regression Trees (Chipman, George and McCulloch 2010) model a response as a sum of many small regression trees plus
noise. A prior keeps every tree weak, so that no single tree explains much, and the trees are fitted together by Markov chain Monte Carlo.
What comes out is not one fit but draws from the posterior distribution of the sum of trees: their average is the prediction, and their
spread says how sure the model is. BART finds nonlinear effects and interactions by itself, needs little tuning, and for classification
models the probability of a class with a probit link. bartMachine (Kapelner and Bleich 2016) is an implementation with missing values handled
inside the trees, variable selection and tests of the predictors. Its engine is written in C++; this package calls it.

## Installing

```sh
dotnet add package BartMachine
```

The package targets .NET 8 and holds the engine for Linux, macOS and Windows under `runtimes/`, from where .NET takes the one for the
machine. To use an engine that you compiled yourself, set the environment variable `BARTMACHINE_LIBRARY` to its file.

```csharp
Console.WriteLine($"engine {Bart.EngineVersion}");
```

```text
engine 2.4.0
```

## A regression

The data of this guide are simulated (Friedman 1991): ten predictors between 0 and 1, of which five matter, and noise with standard
deviation 1.

```csharp
var random = new Random(1);
int n = 300, p = 10;
double[][] columns = Enumerable.Range(0, p).Select(_ => new double[n]).ToArray();
double[] y = new double[n];
for (int i = 0; i < n; i++)
{
    for (int j = 0; j < p; j++)
    {
        columns[j][i] = random.NextDouble();
    }
    // a normal deviate from two uniform ones
    double noise = Math.Sqrt(-2 * Math.Log(1 - random.NextDouble())) * Math.Cos(2 * Math.PI * random.NextDouble());
    y[i] = 10 * Math.Sin(Math.PI * columns[0][i] * columns[1][i]) + 20 * Math.Pow(columns[2][i] - 0.5, 2) + 10 * columns[3][i]
        + 5 * columns[4][i] + noise;
}
// the first 200 rows to build the model, the last 100 to try it
var x = new BartData();
var xNew = new BartData();
for (int j = 0; j < p; j++)
{
    x.Add($"x{j + 1}", columns[j][..200]);
    xNew.Add($"x{j + 1}", columns[j][200..]);
}
double[] yTrain = y[..200], yNew = y[200..];
Console.WriteLine(x);
```

```text
BartData[200 rows, columns x1, x2, x3, x4, x5, x6, x7, x8, x9, x10]
```

A model needs the data, the response and its settings. The defaults of the settings are the engine's; here only the number of chains and a
seed are set, which make the result the same on every machine and for any number of threads.

```csharp
var options = new BartOptions { NumChains = 4, Seed = 1 };
using BartModel model = Bart.BartMachine(x, yTrain, options);
Console.WriteLine(model);

double[] predicted = model.Predict(xNew);
double rmse = Bart.RegressionErrors(yNew, predicted).Rmse;
Console.WriteLine($"RMSE on the held-out rows: {rmse:F3}");
```

```text
BartModel[regression, 50 trees, 1000 draws, 10 features]
RMSE on the held-out rows: 1.279
```

`Summary()` gives the text of R's `summary(model)` and `print(model)`, line for line: the settings, how long the build took, the estimates of sigma^2,
R-hat, and how well the model fits its training data (`ToString()` is the one line above). Optional arguments name the classes of a classification
model and set the probability of its confusion matrix.

`Predict` gives the posterior mean. Two kinds of intervals come with it. A credible interval is for the expected response at a row, and says
how well the model knows it. A prediction interval is for a new response, with its noise, so it is wider.

```csharp
Intervals credible = model.CalcCredibleIntervals(xNew, 0.95);
Intervals prediction = model.CalcPredictionIntervals(xNew, 0.95);
int covered = Enumerable.Range(0, 100).Count(i => prediction.Lower[i] <= yNew[i] && yNew[i] <= prediction.Upper[i]);
Console.WriteLine($"first held-out row: predicted {predicted[0]:F2}, credible [{credible.Lower[0]:F2}, {credible.Upper[0]:F2}], "
    + $"prediction [{prediction.Lower[0]:F2}, {prediction.Upper[0]:F2}], observed {yNew[0]:F2}");
Console.WriteLine($"{covered} of 100 prediction intervals hold the observed response");
```

```text
first held-out row: predicted 11.86, credible [9.08, 14.71], prediction [8.51, 15.25], observed 10.20
99 of 100 prediction intervals hold the observed response
```

All draws are there too, indexed by the row of the data and the draw, and the draws of the error variance:

```csharp
double[,] draws = model.BartMachineGetPosterior(xNew);
Console.WriteLine($"{draws.GetLength(0)} x {draws.GetLength(1)}, the first draws of the first row: {draws[0, 0]:F3}, {draws[0, 1]:F3}, {draws[0, 2]:F3}");
Console.WriteLine($"posterior mean of sigma: {model.GetSigsqs().Average(Math.Sqrt):F3} (the data were made with 1)");
```

```text
100 x 1000, the first draws of the first row: 11.418, 11.622, 10.981
posterior mean of sigma: 0.940 (the data were made with 1)
```

### Did the chains converge?

`Convergence()` compares the chains. R-hat near 1 (below 1.01, or 1.05 for a rough look) says that they agree; the effective sample sizes
say how many independent draws the correlated ones are worth.

```csharp
Convergence c = model.Convergence();
Console.WriteLine($"R-hat {c.Rhat:F3}, effective sample size {c.EssBulk:F0} (bulk) and {c.EssTail:F0} (tail) of {model.NumDraws} draws");
```

```text
R-hat 1.556, effective sample size 7 (bulk) and 51 (tail) of 1000 draws
```

`BartMachineConvergenceDiagnostics(x)` gives all of R's `bart_machine_convergence_diagnostics()`, with its printed text: the same for the number of leaves and for
the predictions at 50 training rows (a model does not keep its data, so they are given), and Geweke's z-scores of every chain:

```csharp
Console.Write(model.BartMachineConvergenceDiagnostics(x));
```

```text
bartMachine convergence diagnostics (rank-normalised split R-hat, bulk / tail ESS; Vehtari et al. 2021)
4 chains of 250 post burn-in draws each, all started from stumps
  sigsq        R-hat   1.556  ESS bulk       7  ESS tail      51  Geweke max|z|  8.22  <-- R-hat > 1.01  <-- Geweke |z| > 1.96
  num_leaves   R-hat   1.093  ESS bulk      31  ESS tail     111  Geweke max|z|  4.16  <-- R-hat > 1.01  <-- Geweke |z| > 1.96
  f(x) at 50 training rows (response scale; 4 chains of 250 draws):
    R-hat: median 1.157, max 1.457;  ESS bulk: min 8;  ESS tail: min 19
    50 of 50 rows with R-hat > 1.01: 123 (1.457), 46 (1.429), 38 (1.382), 107 (1.358), 103 (1.351), 78 (1.344), 176 (1.330), 50 (1.311), 90 (1.299), 17 (1.292), ...
    Geweke max|z|: median 4.66, max 9.35;  46 of 50 rows with |z| > 1.96
Geweke z (within each chain, mean of the first 10% vs the last 50% of the draws): 48 of 52 quantities with max|z| > 1.96 (with many chains and quantities some flags occur by chance).
WARNING: R-hat > 1.01: the chains do not agree. BART chains mix slowly, and a longer burn-in can predict better or worse:
  compare settings by their held-out error (k_fold_cv() or test data), not by R-hat.
```

Such numbers are common for BART, whose chains mix slowly: with 200 rows and the default burn-in of 250 iterations, the chains of sigma^2 have not
settled, and the four chains disagree. That is no reason by itself for a longer burn-in (`NumBurnIn`), which can predict better or worse: compare settings by their error
on held-out data, which `Summary(test: ...)` and `KFoldCv` give. Here a longer burn-in and keeping only every tenth draw (`Thin`) bring R-hat down
somewhat, though it is still above 1.05, and the predictions change by about as much as the noise:

```csharp
using (BartModel settled = Bart.BartMachine(x, yTrain, options with { NumBurnIn = 2000, Thin = 10 }))
{
    Convergence s = settled.Convergence();
    double difference = settled.Predict(xNew).Zip(predicted, (a, b) => Math.Abs(a - b)).Max();
    Console.WriteLine($"burn-in 2000, every 10th draw: R-hat {s.Rhat:F3}, effective sample size {s.EssBulk:F0} (bulk) and {s.EssTail:F0} (tail)");
    Console.WriteLine($"largest change of a prediction: {difference:F2}");
}
```

```text
burn-in 2000, every 10th draw: R-hat 1.213, effective sample size 14 (bulk) and 43 (tail)
largest change of a prediction: 2.11
```

On data like these the level of sigma^2 also keeps falling as the chains run longer (to about half its true value after 5000 iterations), in
R's bartMachine just the same: it is the sampler's behaviour, not this package's. So check the diagnostics before you rely on intervals. The section "Length of the burn-in" of
the help of R's `bartMachine()` has more about this.

## Classification

A response with two classes makes a classification model. Its predictions are the probability of the second class in sorted order, or of
the one that `Response.Classes(values, positive)` names.

```csharp
Response classes = Response.Classes(yTrain.Select(v => v > 14 ? "high" : "low"), "high");
using BartModel classifier = Bart.BartMachine(x, classes, options);
double[] probability = classifier.Predict(xNew);
int[,] counts = Bart.ClassificationErrors(yNew.Select(v => v > 14 ? 1.0 : 0.0).ToArray(), probability).Counts; // [actual, predicted], 0 = "high"
int right = counts[0, 0] + counts[1, 1];
Console.WriteLine(classifier.Labels);
Console.WriteLine($"P(high) of the first held-out row: {probability[0]:F3}; {right} of 100 held-out rows are classified rightly");
```

```text
ClassLabels { Negative = low, Positive = high }
P(high) of the first held-out row: 0.112; 91 of 100 held-out rows are classified rightly
```

## Missing values

`double.NaN` (or null in a `double?`) and null in factors are missing values. With `UseMissingData`, a split sends them to the side that fits
better, so rows with missing values are used as they are and can be predicted (Kapelner and Bleich 2015). `MissingIndicators` adds a feature
per column that says whether the value is missing, for when that carries information itself. Without `UseMissingData`, missing values are an
error.

```csharp
var xHoles = new BartData
{
    { "x1", yTrain.Select((_, i) => i % 10 == 0 ? (double?)null : columns[0][i]) },
    { "region", yTrain.Select((_, i) => i % 17 == 0 ? null : new[] { "north", "south", "west" }[i % 3]) },
    { "x2", columns[1][..200] }, { "x3", columns[2][..200] }, { "x4", columns[3][..200] }, { "x5", columns[4][..200] },
};
try
{
    Bart.BartMachine(xHoles, yTrain, options);
}
catch (ArgumentException e)
{
    Console.WriteLine($"refused: {e.Message}");
}
using (BartModel m = Bart.BartMachine(xHoles, yTrain, options with { UseMissingData = true, MissingIndicators = true }))
{
    Console.WriteLine(string.Join(", ", m.FeatureNames));
    var one = new BartData
    {
        { "x1", [double.NaN] }, { "region", new string?[] { null } }, { "x2", [0.5] }, { "x3", [0.5] }, { "x4", [0.5] }, { "x5", [0.5] },
    };
    Console.WriteLine($"a row without x1 and region: {m.Predict(one)[0]:F3}");
}
```

```text
refused: the data have missing values: set use_missing_data
x1, x2, x3, x4, x5, region_north, region_south, region_west, M_x1, M_region_north, M_region_south, M_region_west
a row without x1 and region: 12.391
```

A factor becomes an indicator per level (`region_north`, ...). Levels are sorted by the bytes of their UTF-8 text, as in every language of
bartMachine. A level in new data that the training data did not have is none of the known levels; that is not the same as a missing value.

## Which predictors matter

The inclusion proportions are the shares of the predictors among all splits of the model:

```csharp
double[] share = model.GetVarPropsOverChain();
for (int j = 0; j < p; j++)
{
    Console.WriteLine($"{model.FeatureNames[j],-4} {share[j]:F3}");
}
```

```text
x1   0.251
x2   0.256
x3   0.157
x4   0.195
x5   0.089
x6   0.009
x7   0.005
x8   0.009
x9   0.012
x10  0.017
```

They vary from model to model. `Bart.InvestigateVarImportance` builds several models and gives the shares of each, and `Bart.VarSelectionByPermute` asks
which shares are larger than they would be if the response had nothing to do with the predictors, by building models of a permuted response
(Bleich et al. 2014). Its three rules differ in how strict they are. R's defaults are 10 models to average, 100 permutations and 20 trees;
the numbers here are smaller to keep the guide fast.

```csharp
VariableSelection selection = Bart.VarSelectionByPermute(x, yTrain, options, numReplicates: 5, numPermutations: 40, numTrees: 20, alpha: 0.05);
Console.WriteLine($"local:      {string.Join(", ", selection.Local)}");
Console.WriteLine($"global SE:  {string.Join(", ", selection.GlobalSe)}");
Console.WriteLine($"global max: {string.Join(", ", selection.GlobalMax)}");
```

```text
local:      x1, x2, x3, x4
global SE:  x1, x2, x3, x4
global max: x1, x2, x3, x4
```

`Bart.CovImportanceTest` tests whether a group of columns helps to predict the response at all, by comparing the fit of the model with the fits
of models in which the rows of these columns are permuted:

```csharp
PermutationTestResult useless = Bart.CovImportanceTest(x, yTrain, options, ["x6", "x7", "x8", "x9", "x10"], 20);
PermutationTestResult useful = Bart.CovImportanceTest(x, yTrain, options, ["x4"], 20);
Console.WriteLine($"x6 to x10: p = {useless.PValue:F3}; x4: p = {useful.PValue:F3} (the smallest possible with 20 permutations is {1.0 / 21:F3})");
```

```text
x6 to x10: p = 0.905; x4: p = 0.048 (the smallest possible with 20 permutations is 0.048)
```

## Cross-validation

`Bart.KFoldCv` predicts every row by models that did not see it, for every combination of the values of a grid, and gives the error
of each. Build the final model with the best settings.

```csharp
var grid = new Grid { K = [2, 3, 5], NumTrees = [20, 50] };
CrossValidation cv = Bart.KFoldCv(x, yTrain, options, grid, kFolds: 5);
for (int g = 0; g < grid.Count; g++)
{
    BartOptions at = grid.At(g, options);
    Console.WriteLine($"k = {at.K}, {at.NumTrees,2} trees: RMSE {cv.Errors[g]:F3}{(g == cv.Best ? "  <- best" : "")}");
}
using (BartModel best = Bart.BartMachine(x, yTrain, grid.At(cv.Best, options)))
{
    Console.WriteLine(best);
}
```

```text
k = 2, 20 trees: RMSE 1.833
k = 2, 50 trees: RMSE 1.612
k = 3, 20 trees: RMSE 1.782
k = 3, 50 trees: RMSE 1.562  <- best
k = 5, 20 trees: RMSE 1.855
k = 5, 50 trees: RMSE 1.644
BartModel[regression, 50 trees, 1000 draws, 10 features]
```

`Bart.BartMachineClassesCV`, R's `bartMachineCV()`, does both: it tries the settings and builds the model of all rows with the best one. Its `CvOptions` can also
search between the values given instead of trying them all (`Search`), and `verbose` prints what R prints:

```csharp
var tries = new CvOptions { NumTreesCvs = [20, 50], KCvs = [2, 3], NuQCvs = [(3, 0.9)], KFolds = 3 };
using (CvFit<BartModel> tuned = Bart.BartMachineCV(x, yTrain, options, tries, verbose: true))
{
    Console.WriteLine($"RMSE {tuned.CvStats.Vector("oos_error")[0]:F3} with {tuned.Model.NumTrees} trees");
}
```

```text
  bartMachine CV try: k: 2 nu, q: 3, 0.9 m: 20 
  bartMachine CV try: k: 2 nu, q: 3, 0.9 m: 50 
  bartMachine CV try: k: 3 nu, q: 3, 0.9 m: 20 
  bartMachine CV try: k: 3 nu, q: 3, 0.9 m: 50 
  bartMachine CV win: k: 2 nu, q: 3, 0.9 m: 50 
bartMachine initializing with 50 trees...
bartMachine vars checked...
bartMachine factors created...
bartMachine before preprocess...
bartMachine after preprocess... 10 total features...
bartMachine sigsq estimated...
Now building bartMachine for regression...
RMSE 1.622 with 50 trees
```

For classification the Brier score chooses, as in R, unless `LossFunction` names another error. For regression the RMSE does, or `CvLoss.LogDensity`,
minus the mean log predictive density of the held-out responses on the scale of y, which judges the whole predictive distribution, not only the mean.
`HeteroskedasticCvs = [false, true]` also tries models whose noise depends on the predictors, by that density unless another loss is given; if one of them is
chosen, `tuned.Extended` has it and `tuned.Model` is null. `Bart.VarSelectionByPermuteCv` chooses among the three rules
of variable selection by cross-validation.

## Checking a fitted model

The RMSE says how large the errors are, not whether the intervals and probabilities are right. The checks of R 2.4.0 answer that and more, for every kind of model they make sense for.
`CheckCalibration` predicts each fold of the training data by a model of the others, and tests whether the responses are spread as the predictive distributions say: large p-values and a
flat histogram speak for the model. The README lists all seven checks.

The tests but `coverage` are averages over the records: prediction intervals that are too wide for small predictions and too narrow for large
ones can pass them. `coverage` and the table `CoverageByPrediction` look at groups of records by the size of the prediction. If the 90% intervals do
not hold in each, fit a heteroskedastic model, whose intervals follow the noise.

```csharp
using (ModelCheck check = model.CheckCalibration(x, new CheckOptions { KFolds = 5, Seed = 1 }))
{
    Console.Write(check);
    double[] inside = check.Coverage!.Numbers("coverage");          // of the intervals of 1%, 2%, ..., 99%
    Console.WriteLine($"{inside[94]:F3} of the responses are in their 95% intervals");
    check.Figure!.SavePng(Path.GetTempFileName(), 800, 700);         // the histogram and the coverage
}
```

```text
      test  statistic df   p_value   n
1 location -1.2746894 NA 0.2024192 200
2   spread -0.9349042 NA 0.3498377 200
3 skewness  0.2849472 NA 0.7756846 200
4  omnibus  2.5800739  3 0.4609936 200
5 coverage  1.2214722  3 0.7478591 200

share of the responses in the 90% prediction interval, by the size of the prediction:
  from   to  n coverage lower upper
  2.87 10.7 50     0.92 0.812 0.968
 10.71 13.4 50     0.92 0.812 0.968
 13.45 17.0 50     0.88 0.762 0.944
 17.14 26.0 50     0.94 0.838 0.979
0.940 of the responses are in their 95% intervals
```

## Partial dependence

How does the prediction depend on one predictor, averaged over the others? `PdPlot` sets the feature to each of some values in
all rows and averages the predictions, once per posterior draw, so the curve comes with its uncertainty. x3 enters the simulated response as
`20 (x3 - 0.5)^2`, a parabola with its lowest point at 0.5:

```csharp
double[] values = [0.1, 0.3, 0.5, 0.7, 0.9];
PartialDependence dependence = model.PdPlot(x, "x3", values);
for (int v = 0; v < values.Length; v++)
{
    Console.WriteLine($"x3 = {values[v]:F1}: {Bart.RowMeans(dependence.Averages)[v]:F2}");
}
```

```text
x3 = 0.1: 14.54
x3 = 0.3: 12.77
x3 = 0.5: 11.53
x3 = 0.7: 13.30
x3 = 0.9: 15.32
```

## Plots

The plots of the R package are drawn by the engine: `Plots` makes a `Figure`, which becomes a PNG file, pixels of any size, or a description
in JSON for programs that draw themselves. .NET has no image type of its own, so `Render` gives a `BartImage` with the RGBA bytes, which
SkiaSharp (`SKBitmap.InstallPixels` with `SKColorType.Rgba8888` and `SKAlphaType.Unpremul`), ImageSharp (`Image.LoadPixelData<Rgba32>`; mind its
license) and `System.Drawing` take; all of them also read the PNG. This package depends on none of them.

```csharp
string folder = Directory.CreateTempSubdirectory("bartmachine-guide").FullName;
using (Figure fit = Plots.PlotYVsYhat(model, x, yTrain, IntervalKind.Prediction))
using (Figure curve = dependence.Figure!)
using (Figure trace = Plots.PlotConvergenceDiagnostics(model, "sigsqs").Sigsqs!)
using (Figure rules = Plots.VarSelectionByPermute(selection))
{
    fit.SavePng(Path.Combine(folder, "fit.png"), 800, 600);
    curve.SavePng(Path.Combine(folder, "x3.png"), 800, 600);
    BartImage image = trace.Render(800, 600);
    Console.WriteLine($"{image.Width} x {image.Height} pixels, {image.Rgba.Length} bytes; the description of the selection plot has "
        + $"{rules.Json().Split("\"layers\"").Length - 1} panels");
}
Console.WriteLine(string.Join(", ", Directory.GetFiles(folder).Select(Path.GetFileName).Order()));
```

```text
800 x 600 pixels, 1920000 bytes; the description of the selection plot has 2 panels
fit.png, x3.png
```

`Plots` has the residual plots (`CheckAssumptionErrorNormality`, `CheckAssumptionHomoskedasticity`; the model's methods of the same names draw them with their tests), the four
plots of the sampler (`PlotConvergenceDiagnostics`: `Sigsqs`, `MhAcceptance`, `NumNodes`, `TreeDepths`), `PlotYVsYhat`, `SigsqsHistogram`,
`InvestigateVarImportance`, `InteractionInvestigator`, `RmseByNumTrees`, `CovImportanceTest` and `VarSelectionByPermute`; `PdPlot` of a model makes its own.

## Saving a model, and sharing it with other languages

`BartMachineSave` writes a file that the packages of bartMachine for every language read (Python, R through `bart_machine_import()`, Java, PHP, Swift,
...), and that gives the same predictions there, to the last bit. The file holds the trees, not the training data. It has the names
of the classes of a classification model (`Labels`). The record of the sampler, of which
`Plots.PlotConvergenceDiagnostics` draws sigma^2 and the acceptance, is not in the file. `BartMachineSave(file, 1)` and `ToBytes(1)` write version 1 of the file, the layout of bartMachine 2.2,
for programs that read only that; it has no names of classes: give them to `Bart.BartMachineLoad`.

```csharp
string file = Path.Combine(folder, "model.bart");
model.BartMachineSave(file);
using (BartModel loaded = (BartModel)Bart.BartMachineLoad(file))
{
    Console.WriteLine($"{new FileInfo(file).Length} bytes; the same predictions: {loaded.Predict(xNew).SequenceEqual(predicted)}");
}
byte[] bytes = classifier.ToBytes();
using (BartModel loaded = BartModel.FromBytes(bytes))
{
    Console.WriteLine($"{loaded.Labels} -> {loaded.PredictClass(xNew)[0]}");
}
```

```text
1327861 bytes; the same predictions: True
ClassLabels { Negative = low, Positive = high } -> low
```

## The models built on the fits: causal effects, survival, recurrent events, hurdle, counts

`WrapperModel` holds the models of bartMachine 2.3.0 that are built on BART fits, as R's `bart_machine_causal()`,
`bart_machine_survival()`, `bart_machine_competing_risks()`, `bart_machine_recurrent()`, `bart_machine_hurdle()` and `bart_machine_count()`:
`Bart.BartMachineCausal`, `BartMachineSurvival`, `BartMachineCompetingRisks`, `BartMachineRecurrent`, `BartMachineHurdle` and `BartMachineCount`. Each takes the covariates as `BartData`, its responses, the
`BartOptions` of its fits and a `WrapperOptions` (the propensity score, the overlap rule, the grid of times, the log scale of a hurdle
model, ...; the defaults are the engine's), and the threads, progress and cancellation of a plain fit. Results are `NamedArrays`, a
read-only dictionary of arrays by R's names, with `Vector`, `Matrix` and `Scalar`; `bart.h` lists every name. `SummaryValues()` is what R's
`print()` and `$estimates` show and `Summary()` the text of R's `print()`, line for line; `FitResults()` is what only fitting gives. Predictions take the model's `ConfLevel` unless given another.

A causal model of a treatment `z` that helps more when `w1` is large:

```csharp
const int nc = 300;
var causalRandom = new Random(2);
double[] w1 = new double[nc], w2 = new double[nc], z = new double[nc], outcome = new double[nc];
for (int i = 0; i < nc; i++)
{
    w1[i] = causalRandom.NextDouble();
    w2[i] = causalRandom.NextDouble();
    z[i] = causalRandom.NextDouble() < 0.3 + 0.4 * w1[i] ? 1 : 0;
    outcome[i] = 2 * w2[i] + z[i] * (1 + w1[i]) + causalRandom.NextDouble() - 0.5;
}
var w = new BartData { { "w1", w1 }, { "w2", w2 } };
var small = new BartOptions { NumTrees = 50, NumChains = 2, Seed = 7 };
WrapperModel causal = Bart.BartMachineCausal(w, z, outcome, small, numThreads: 2);
Console.WriteLine(causal);
double[,] estimates = causal.SummaryValues().Matrix("estimates"); // ATE, ATT, ATC by mean, sd, lower, upper
string[] effectNames = ["ATE", "ATT", "ATC"];
for (int i = 0; i < 3; i++)
{
    Console.WriteLine($"{effectNames[i]} {estimates[i, 0]:F3} [{estimates[i, 2]:F3}, {estimates[i, 3]:F3}]");
}
var two = new BartData { { "w1", new[] { 0.1, 0.9 } }, { "w2", new[] { 0.5, 0.5 } } };
double[] cate = causal.PredictCausal(two, numThreads: 2).Vector("cate_mean");
Console.WriteLine($"CATE at w1 = 0.1 and 0.9: {cate[0]:F3} {cate[1]:F3}");
```

```text
WrapperModel[causal, forests outcome, propensity, 1000 draws, 2 features]
ATE 1.519 [1.445, 1.597]
ATT 1.576 [1.492, 1.660]
ATC 1.465 [1.387, 1.548]
CATE at w1 = 0.1 and 0.9: 1.097 1.940
```

A survival model on a grid of 10 times; `PredictSurvival` gives the curves, the restricted mean survival time and the median survival time
(infinite where a curve stays above 1/2), and `BartMachineHazardRatio` compares the hazards of two sets of rows:

```csharp
double[] time = new double[nc];
int[] events = new int[nc];
for (int i = 0; i < nc; i++)
{
    time[i] = -Math.Log(causalRandom.NextDouble()) / Math.Exp(w1[i]) + 0.01;
    events[i] = causalRandom.NextDouble() < 0.7 ? 1 : 0;
}
using (WrapperModel survival = Bart.BartMachineSurvival(w, time, events, small, new WrapperOptions { NumTimePoints = 10 }, numThreads: 2))
{
    NamedArrays curves = survival.PredictSurvival(two, numThreads: 2);
    Console.WriteLine($"{curves.Count} results, such as {string.Join(", ", curves.Keys.Take(4))}");
    double[,] s = curves.Matrix("survival_mean"); // times x rows
    int last = s.GetLength(0) - 1;
    double[] rmst = curves.Vector("rmst_mean");
    Console.WriteLine($"S(t) at the last of {last + 1} times: {s[last, 0]:F3} and {s[last, 1]:F3}; RMST {rmst[0]:F3} and {rmst[1]:F3}");
    var high = new BartData { { "w1", new[] { 0.9 } }, { "w2", new[] { 0.5 } } };
    var low = new BartData { { "w1", new[] { 0.1 } }, { "w2", new[] { 0.5 } } };
    double[] ratio = survival.BartMachineHazardRatio(high, low, numThreads: 2).Vector("mean");
    Console.WriteLine($"hazard ratio of w1 = 0.9 to 0.1, over all times: {ratio[^1]:F3}");
}
```

```text
24 results, such as times, survival_mean, survival_lower, survival_upper
S(t) at the last of 10 times: 0.155 and 0.022; RMST 2.064 and 0.707
hazard ratio of w1 = 0.9 to 0.1, over all times: 2.071
```

`BartMachineRecurrent` takes the event times of every subject as a list of lists, `BartMachineCompetingRisks` event codes 1, 2, ... (0 for censoring),
`BartMachineHurdle` a response with many zeros, and `BartMachineCount` counts, Poisson or negative binomial, with the exposures of the rows (`Family` and `Exposure` of
`WrapperOptions`); `PredictCount` gives the expected count, the prediction interval of a new count and the probability that it is 0. These models are saved as version 3 of the model file, which R's `bart_machine_load()` and every
other package read. `Bart.BartMachineLoad` reads a file of any kind and returns an `ISavedModel`, one of the five classes of models.

```csharp
string causalFile = Path.Combine(folder, "causal.bart");
causal.BartMachineSave(causalFile);
causal.Dispose();
using (ISavedModel saved = Bart.BartMachineLoad(causalFile))
{
    switch (saved)
    {
        case BartModel:
            Console.WriteLine("a plain model");
            break;
        case WrapperModel loaded:
            Console.WriteLine($"{Bart.KindName(loaded.Kind)}, forests {string.Join(", ", loaded.Roles)}, fit results after loading: {loaded.FitResults().Count}");
            Console.WriteLine($"CATE at w1 = 0.9 again: {loaded.PredictCausal(two, numThreads: 2).Vector("cate_mean")[1]:F3}");
            break;
    }
}
```

```text
causal, forests outcome, propensity, fit results after loading: 0
CATE at w1 = 0.9 again: 1.940
```

## Three or more classes

A response of more than two classes makes a `MulticlassModel`, as a factor of more than two levels does in R's `bartMachine()`:
`Bart.BartMachineClasses` makes one, and so does `Bart.BartMachineMulticlass`, which also takes a `MulticlassOptions` (the method: `ProbitIndependent`, R's
default, `Sequential`, `Probit` or `Logit`, multinomial logistic regression, and its settings). The file of such a model holds its class labels.

```csharp
string[] labels = w1.Zip(w2, (a, b) => a + 0.5 * b < 0.5 ? "low" : a + 0.5 * b < 0.9 ? "mid" : "high").ToArray();
using (ISavedModel fitted = Bart.BartMachineClasses(w, Response.Classes(labels), small, numThreads: 2))
{
    var multi = (MulticlassModel)fitted;
    Console.WriteLine($"{multi.Method}, classes {string.Join(", ", multi.ClassLabels)}");
    double[,] probs = multi.Predict(two, numThreads: 2); // a row per row, a column per class
    Console.WriteLine($"P(high | w1 = 0.9) = {probs[1, 0]:F3}; classes of the two rows: {string.Join(", ", multi.PredictClass(two))}");
    Console.WriteLine($"in-sample misclassified: {multi.FitResults().Scalar("misclassified"):F3}");
    multi.BartMachineSave(Path.Combine(folder, "multi.bart"));
    using var loaded = (MulticlassModel)Bart.BartMachineLoad(Path.Combine(folder, "multi.bart"));
    Console.WriteLine(string.Join(", ", loaded.ClassLabels));
}
```

```text
ProbitIndependent, classes high, low, mid
P(high | w1 = 0.9) = 0.975; classes of the two rows: low, high
in-sample misclassified: 0.020
high, low, mid
```

## Speed, threads, progress and stopping

- The chains run in parallel, at most one per thread, so `NumChains` should be the number of threads you have. Every chain has its own
  burn-in. `numThreads` limits the threads; 0, the default, is one per processor.
- With `Seed` and `NumChains` set, the result does not depend on the number of threads. With `NumChains` 0 (the default) there is one chain
  per thread, so the result depends on the machine.
- A model lives outside the managed heap. `Dispose` (or `using`) frees it at once; otherwise the finalizer does, late.
- Every long call takes a `CancellationToken`, which the engine looks at about every 0.1 seconds, and an `IProgress<double>`. `FitAsync` runs
  a fit on a thread of its own.

```csharp
using var stop = new CancellationTokenSource();
var shares = new List<double>();
Task<BartModel> fitting = Bart.BartMachineAsync(x, yTrain, options, numThreads: 4, new Progress<double>(shares.Add), stop.Token);
using (BartModel four = await fitting)
using (BartModel one = Bart.BartMachine(x, yTrain, options, numThreads: 1))
{
    Console.WriteLine($"1 and 4 threads give the same model: {one.ToBytes().SequenceEqual(four.ToBytes())}");
}
stop.Cancel();
try
{
    await Bart.BartMachineAsync(x, yTrain, options, cancellationToken: stop.Token);
}
catch (OperationCanceledException)
{
    Console.WriteLine("a cancelled fit throws OperationCanceledException");
}
```

```text
1 and 4 threads give the same model: True
a cancelled fit throws OperationCanceledException
```

## How to cite

Kapelner, A. and Bleich, J. (2016). bartMachine: Machine Learning with Bayesian Additive Regression Trees. *Journal of Statistical
Software*, 70(4), 1-40. doi:10.18637/jss.v070.i04

- Chipman, H. A., George, E. I. and McCulloch, R. E. (2010). BART: Bayesian additive regression trees. *The Annals of Applied Statistics*,
  4(1), 266-298.
- Kapelner, A. and Bleich, J. (2015). Prediction with missing data via Bayesian additive regression trees. *Canadian Journal of
  Statistics*, 43(2), 224-239.
- Bleich, J., Kapelner, A., George, E. I. and Jensen, S. T. (2014). Variable selection for BART: an application to gene regulation. *The
  Annals of Applied Statistics*, 8(3), 1750-1781.
