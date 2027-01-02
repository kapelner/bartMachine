# bartMachine recipes in C# (the `BartMachine` package, 2.4.0)

The .NET package runs the engine of R's bartMachine: for the same data, options and seed it gives R's numbers bit for bit, and its model
files are those of R's `bart_machine_save()`. Names follow `bindings/LANGUAGES.md`: R's names of functions and arguments
with capitals (`Bart.BartMachine`, `probRuleClass`), and `numThreads` on each call instead of `set_bart_machine_num_cores()`. Rows, folds and features count from 0. Every block below is run, in
order, as one program, by `scripts/dev/run test-lang csharp`.

## 0. Setup and example data

```csharp
using BartMachine;

var rng = new Random(1);
double Normal() => Math.Sqrt(-2 * Math.Log(1 - rng.NextDouble())) * Math.Cos(2 * Math.PI * rng.NextDouble());
void Check(bool holds) { if (!holds) { throw new InvalidOperationException("a recipe does not hold"); } }
int n = 200;
double[] Uniform() => Enumerable.Range(0, n).Select(_ => rng.NextDouble()).ToArray();
double[] x1 = Uniform(), x2 = Uniform(), x3 = Uniform();
string[] g = Enumerable.Range(0, n).Select(_ => new[] { "a", "b", "c" }[rng.Next(3)]).ToArray();
double[] y = Enumerable.Range(0, n).Select(i => 10 * Math.Sin(Math.PI * x1[i] * x2[i]) + 20 * Math.Pow(x3[i] - 0.5, 2) + Normal()).ToArray();
BartData Rows(Range r) => new() { { "x1", x1[r] }, { "x2", x2[r] }, { "x3", x3[r] }, { "g", g[r] } };   // texts are a factor, as in R
BartData x = Rows(..), train = Rows(..150), test = Rows(150..);
double[] yTrain = y[..150], yTest = y[150..];
```

## 1. Regression: fit, predict, intervals

```csharp
var options = new BartOptions { Seed = 1, NumChains = 2 };              // defaults: 50 trees, 250 burn-in, 1000 samples
using BartModel model = Bart.BartMachine(train, yTrain, options, numThreads: 2);
Console.Write(model.Summary());                                         // R's print(), line for line
double[] yHat = model.Predict(test);
Intervals ci = model.CalcCredibleIntervals(test, 0.95);                     // of f(x)
Intervals pi = model.CalcPredictionIntervals(test, 0.95);                   // of a new y
Check(Enumerable.Range(0, test.Rows).All(i => pi.Lower[i] <= ci.Lower[i] && ci.Upper[i] <= pi.Upper[i]));
TestPredictions tested = model.BartPredictForTestData(test, yTest);      // the predictions and their errors in one call
Console.WriteLine($"test RMSE {tested.RegressionErrors!.Rmse:F3}");
```

A model's memory is outside the managed heap: dispose of models with `using`. `Bart.BartMachineAsync` builds one on a thread of its own.

## 2. Classification

```csharp
string[] label = x1.Select(v => v + 0.2 * Normal() > 0.5 ? "high" : "low").ToArray();
Response classes = Response.Classes(label[..150], positive: "high");    // the class whose probability Predict gives
using BartModel classifier = Bart.BartMachine(train, classes, options, numThreads: 2);
double[] pHigh = classifier.Predict(test);
string[] predicted = classifier.PredictClass(test, probRuleClass: 0.5);
Check(pHigh.All(p => p is >= 0 and <= 1) && predicted.All(c => c is "high" or "low"));
// three or more classes: a multiclass model, a column of probabilities per class; its multiclass method logit is multinomial logistic regression
Response levels = Response.Classes(x1[..150].Select(v => v < 1.0 / 3 ? "low" : v < 2.0 / 3 ? "mid" : "high"));
using MulticlassModel multi = Bart.BartMachineMulticlass(train, levels, options with { NumTrees = 20 }, numThreads: 2);
double[,] p3 = multi.Predict(test);
Check(Math.Abs(p3[0, 0] + p3[0, 1] + p3[0, 2] - 1) < 1e-9);
Check(multi.PdPlot(train, "x1", [0.1, 0.5, 0.9]).Averages.GetLength(0) == 3);   // Figure: a panel per class
Check(multi.InvestigateVarImportance().Mean.Length == multi.FeatureNames.Count);             // the average share over the forests
Check(MulticlassModel.CovImportanceTest(train, levels, options, null, ["x1"], numPermutations: 4, numThreads: 2).PValue > 0);
```

## 3. Tuning by cross-validation

```csharp
var grid = new Grid { K = [2, 3], NumTrees = [20, 50] };
CrossValidation cv = Bart.KFoldCv(train, yTrain, options, grid, kFolds: 5, numThreads: 2);   // R's k_fold_cv() at every point
Console.WriteLine($"RMSE {string.Join(", ", cv.Rmse!)}; best k {grid.At(cv.Best, options).K}");
```

For two classes it gives the confusion matrices, the misclassification error, the Brier score and the log loss, and the Brier score decides
unless another `CvLoss` is given. R's `bartMachineCV()` also builds the model with the best setting, and can search between the values instead
of trying them all:

```csharp
var tries = new CvOptions { NumTreesCvs = [20, 50], KCvs = [2, 3], NuQCvs = [(3, 0.9)], KFolds = 3 };
using (CvFit<BartModel> tuned = Bart.BartMachineCV(train, yTrain, options, tries, numThreads: 2))
{
    Console.WriteLine("errors, best first: " + string.Join(", ", tuned.CvStats.Vector("oos_error")));
    Check(tuned.Model.NumTrees == (int)tuned.CvStats.Vector("num_trees")[0]);   // tuned.Model is a model of all rows, like any other
}
var search = new CvOptions { NumTreesCvs = [20, 50], KCvs = [2, 5], KFolds = 3, Search = CvSearch.Random, SearchBudget = 4 };
using (CvFit<BartModel> searched = Bart.BartMachineCV(train, yTrain, options, search, numThreads: 2))
{
    Console.WriteLine("tried k: " + string.Join(", ", searched.CvTrials!.Vector("k")));   // also CvSearch.Halving and CvSearch.Bayesopt
}
// choose by the whole predictive distribution, not by the mean alone: is the noise constant (heteroskedastic), and should k be drawn with the trees (sample_k)?
var density = new CvOptions { NumTreesCvs = [20], KCvs = [2], NuQCvs = [(3, 0.9)], SampleKCvs = [false, true], HeteroskedasticCvs = [false, true],
    LossFunction = CvLoss.LogDensity, KFolds = 3 };
using (CvFit<BartModel> byDensity = Bart.BartMachineCV(train, yTrain, options, density, numThreads: 2))
{
    Console.WriteLine("heteroskedastic, best first: " + string.Join(", ", byDensity.CvStats.Vector("heteroskedastic")));  // for prediction intervals: its RMSE can be worse
    Check((byDensity.Model is null) == (byDensity.Extended is not null));   // Model is null if a heteroskedastic model is chosen: then Extended is the model
}
```

## 4. Which predictors matter

Three questions. What do the trees split on most: `InvestigateVarImportance`, shares and no test, in which a factor's share is spread over its dummies. Which few predictors stand out from noise:
`VarSelectionByPermute`, a strict rule, so that *not selected does not mean unimportant*. Does this column matter, given the others: `CovImportanceTest`, which permutes a factor as a whole. Use the last before
you drop a column or say that it has no effect, and compare the held-out error without it.

```csharp
VariableImportance importance = Bart.InvestigateVarImportance(train, yTrain, options, numReplicates: 5, numThreads: 2);   // investigate_var_importance
Console.WriteLine(string.Join(", ", importance.FeatureNames.Zip(importance.Mean(), (f, m) => $"{f} {m:F3}")));
VariableSelection selection = Bart.VarSelectionByPermute(train, yTrain, options, numReplicates: 5, numPermutations: 20, numTrees: 20, alpha: 0.05,
    numThreads: 2);
Console.WriteLine("selected (local rule): " + string.Join(", ", selection.Local));
PermutationTestResult x3Test = Bart.CovImportanceTest(train, yTrain, options, ["x3"], numPermutations: 20, numThreads: 2);   // cov_importance_test
Console.WriteLine($"p-value for x3: {x3Test.PValue:F3}");
```

Which of the three rules to trust, by cross-validation; the share of the trees (not splits) that use a feature; the sparse prior's split
probabilities:

```csharp
VariableSelectionCv byCv = Bart.VarSelectionByPermuteCv(train, yTrain, options, kFolds: 3, numReplicates: 2, numPermutations: 20, numThreads: 2);
Console.WriteLine($"{byCv.BestMethod}: {string.Join(", ", byCv.ImportantVars)}");       // R's var_selection_by_permute_cv
Console.WriteLine(string.Join(", ", model.GetVarPropsOverChain(CountType.Trees)));
Console.WriteLine(string.Join(", ", model.SplitProbabilities()));
```

## 5. Convergence

```csharp
using BartModel chains = Bart.BartMachine(train, yTrain, options with { NumChains = 4 }, numThreads: 2);
Console.Write(chains.Summary(test: new HeldOutData(test, yTest)));       // R's summary(): the largest R-hat of f(x), often above 1.01, and the held-out error, which decides
Console.Write(chains.BartMachineConvergenceDiagnostics(train).Text);               // R's text; a MulticlassModel has it too
Console.WriteLine(chains.Glance());                                     // size, fit and convergence; SummaryValues() has R's summary() list
AssumptionChecks noise = chains.CheckAssumptionHomoskedasticity(train, new HomoskedasticityOptions { NumPermutations = 19, Seed = 1 });   // constant variance; noise.Figure is the plot
Check(Plots.PlotConvergenceDiagnostics(chains).MhAcceptance != null);   // R's four figures
Console.WriteLine(string.Join("\n", noise.Tests));                      // small p-values: ExtendedOptions.Heteroskedastic
double[] inTime = Enumerable.Range(0, train.Rows).Select(i => (double)i).ToArray();                    // rows in time; also Groups and Coordinates
Console.WriteLine(chains.CheckAssumptionIndependence(new IndependenceOptions { Order = inTime, Tests = ["ljung_box", "durbin_watson"] })["ljung_box"]);
Check(chains.CheckAssumptionErrorNormality()["shapiro_wilk"].PValue <= 1);
```

## 6. Partial dependence

```csharp
double[] values = [0.1, 0.3, 0.5, 0.7, 0.9];
PartialDependence dependence = model.PdPlot(train, "x1", values);       // Averages: an element per value and draw
double[] curve = Bart.RowMeans(dependence.Averages);
Check(curve.Length == values.Length && dependence.Figure != null);      // R's plot, with a 95% band
```

## 7. R's messages and warnings

```csharp
Bart.BartMachine(train, yTrain, options, numThreads: 2, verbose: true).Dispose();   // prints what R prints before the sampler starts
var unseen = new BartData { { "x1", new[] { 0.5 } }, { "x2", new[] { 0.5 } }, { "x3", new[] { 0.5 } }, { "g", new[] { "d" } } };
model.Predict(unseen, verbose: true);                                   // R's warning about the new level "d", on the standard error
```

## 8. Saving and loading (the file R and every other language reads)

```csharp
string path = Path.Combine(Directory.CreateTempSubdirectory().FullName, "model.bart");
model.BartMachineSave(path);                                                       // in R: bart_machine_load(path)
using (var loaded = (BartModel)Bart.BartMachineLoad(path))
{
    Check(loaded.Predict(test).SequenceEqual(yHat));
}
```

## 9. Causal effects of a binary treatment

```csharp
double[] z = x1.Select(v => rng.NextDouble() < 1 / (1 + Math.Exp(-3 * (v - 0.5))) ? 1.0 : 0.0).ToArray();   // more likely when x1 is large
double[] yObserved = y.Select((v, i) => v + z[i] * (1 + 2 * x2[i])).ToArray();                              // average effect 2
using WrapperModel causal = Bart.BartMachineCausal(x, z, yObserved, options, numThreads: 2);
Console.Write(causal.Summary());                                    // R's print(): ATE, ATT, ATC with intervals
double[] cate = causal.PredictCausal(test).Vector("cate_mean");         // effects at new rows
Check(cate.Length == test.Rows);
// many covariates of which few matter, numeric response, not a randomized trial: the sparse prior, but not for the treatment
using WrapperModel sparser = Bart.BartMachineCausal(x, z, yObserved, options, new WrapperOptions { SparseCovariatesOnly = true }, numThreads: 2);
Console.Write(sparser.Summary());
```

## 10. Survival, competing risks and recurrent events

```csharp
double[] failure = x1.Select(v => Math.Ceiling(-Math.Log(1 - rng.NextDouble()) / Math.Exp(-2 + v) * 10)).ToArray();
double[] censored = x1.Select(_ => 5.0 + rng.Next(55)).ToArray();
double[] time = failure.Zip(censored, Math.Min).ToArray();
int[] events = failure.Zip(censored, (t, limit) => t <= limit ? 1 : 0).ToArray();
int[] cause = events.Select((e, i) => e == 0 ? 0 : x2[i] > 0.5 ? 1 : 2).ToArray();
var points = new WrapperOptions { NumTimePoints = 15 };
using WrapperModel survival = Bart.BartMachineSurvival(x, time, events, options, points, numThreads: 2);
Console.WriteLine(string.Join(", ", survival.PredictSurvival(test).Keys));  // survival_mean (times x rows), rmst_mean, ...
double[] hazardRatio = survival.BartMachineHazardRatio(Rows(150..175), Rows(175..)).Vector("mean");   // of two groups of rows
Console.WriteLine(hazardRatio[^1]);                                 // by time, and at last overall
using WrapperModel risks = Bart.BartMachineCompetingRisks(x, time, cause, options, points, numThreads: 2);
double[] endTime = x1.Select(_ => 10.0 + rng.Next(20)).ToArray();
double[][] eventTimes = endTime.Select((end, i) =>
    Enumerable.Range(1, (int)end).Where(_ => rng.NextDouble() < 0.05 + 0.2 * x1[i]).Select(t => (double)t).ToArray()).ToArray();
var everyTime = new WrapperOptions { NumTimePoints = 0 };                // a coarser grid needs at most one event per interval
using WrapperModel recurrent = Bart.BartMachineRecurrent(x, eventTimes, endTime, options, everyTime, numThreads: 2);
NamedArrays expected = recurrent.PredictRecurrent(test, eventTimes[150..], endTime[150..]);    // new rows need their histories
Check(expected.Vector("expected_mean").Length == test.Rows);
```

## 11. Zeros and positive values: hurdle models

```csharp
double[] amount = Enumerable.Range(0, 150).Select(i =>
    rng.NextDouble() < 1 / (1 + Math.Exp(-2 * (2 * x1[i] - 1))) ? Math.Exp(1 + x2[i] + 0.5 * Normal()) : 0).ToArray();
using WrapperModel hurdle = Bart.BartMachineHurdle(train, amount, options, numThreads: 2);
NamedArrays h = hurdle.PredictHurdle(test);                                    // mean = E(y | x) with intervals, prob_zero, positive_mean
Check(h.Vector("prob_zero").All(p => p is >= 0 and <= 1));
```

## 12. Groups, linear terms, censored and ordinal responses, noise that varies

`PdPlot` refuses these models, but the ordinal ones, and the functions of recipe 4 and `InteractionInvestigator` don't take these options either: use models without them there.
The printed summary of a model of varying noise gives the range and the median of the noise's standard deviation over the training rows.
Whether the noise varies: compare both models by `HeteroskedasticCvs` (recipe 3) or by the coverage in recipe 15. Not for a response with many equal values, such as zeros, and the RMSE can be worse.
Its size at a row is in the draws of the standard deviation below, not in the `sigsq` of the summary.

```csharp
var parts = new ExtendedOptions { LinearCovariates = ["x3"], RandomIntercepts = "g" };  // the trees split on neither
using ExtendedModel mixed = Bart.BartMachineExtended(train, yTrain, options, parts, numThreads: 2);
NamedArrays at = mixed.Predict(test);                                   // mean, lower, upper, prediction_lower, prediction_upper, sd_mean
double slope = Bart.ColumnMeans(mixed.GetLinearPart().Matrix("beta"))[0];  // of x3; random_intercepts are by mixed.Groups
Console.WriteLine($"{string.Join(", ", mixed.Groups)}: {slope}; noise {at.Vector("sd_mean")[0]}");
double[] logTime = time.Select(v => Math.Log(v)).ToArray();                     // right censored: an accelerated failure time model; YUpper for intervals
var censoring = new ExtendedOptions { Censored = events.Select(e => e == 0).ToArray() };
using ExtendedModel aft = Bart.BartMachineExtended(x, logTime, options, censoring, numThreads: 2);
NamedArrays curves = aft.BartMachineAftSurvival(test, [5, 10, 20], logScale: true); // names as PredictSurvival
var varying = new ExtendedOptions { Heteroskedastic = true };                   // VariancePriorSd = 0.75 (default 1.5) lets the noise vary less
using ExtendedModel noisy = Bart.BartMachineExtended(train, yTrain, options, varying, numThreads: 2);
Check(noisy.BartMachineGetSdPosterior(test).GetLength(0) == test.Rows);          // the draws of the noise's standard deviation at each row
using ExtendedModel free = Bart.BartMachineExtended(train, yTrain, options with { NonparametricErrors = true }, new(), numThreads: 2);
Check(free.GetErrorDensity().Vector("density").Length == 201);   // of errors of any distribution, the same at every x; the prediction intervals are of it too
string[] ordered = x1[..150].Select(v => v < 1.0 / 3 ? "low" : v < 2.0 / 3 ? "mid" : "high").ToArray();
using ExtendedModel ordinal = Bart.BartMachineOrdinal(train, ordered, ["low", "mid", "high"], options, numThreads: 2);
Check(ordinal.PredictClass(test).Length == test.Rows && curves.Matrix("survival_mean").GetLength(0) == 3);   // also ordinal.GetCutpoints()
using ExtendedModel q90 = Bart.BartMachineExtended(train, yTrain, options with { Quantile = 0.9 }, new ExtendedOptions(), numThreads: 2);  // not the mean of y; K is 5 by default here
Check(q90.BartPredictForTestData(test, yTest).Errors.CheckLoss > 0);    // instead of the RMSE; no prediction intervals:
// models of two quantiles give an interval for a new y, but check its coverage on held-out rows: with few rows it can be well below
```

## 13. A Bayesian causal forest

R's `bart_machine_bcf()`: a forest for the response and a smaller one, more strongly shrunk, for the effect of the treatment.

```csharp
BartOptions muOptions = BcfModel.DefaultOptions with { NumTrees = 50, Seed = 1, NumChains = 2 };   // R's defaults, not those of a plain model
using BcfModel bcf = Bart.BartMachineBcf(x, z, yObserved, muOptions, numThreads: 2);
Console.Write(bcf.Summary());                                       // R's print()
double[,] estimates = bcf.SummaryValues().Matrix("estimates");                // ATE, ATT, ATC by mean, sd, lower, upper
Check(bcf.BcfEffects(test).Vector("cate_mean").Length == test.Rows && estimates[0, 2] < estimates[0, 3]);
```

## 14. Counts: Poisson and negative binomial models

```csharp
double[] years = Enumerable.Range(0, 150).Select(i => 1 + 3 * rng.NextDouble()).ToArray();   // the exposure: the time, or the population, of a count
double[] claims = years.Select((t, i) => Math.Floor(t * Math.Exp(x1[i] + x2[i]) + rng.NextDouble())).ToArray();
using WrapperModel counts = Bart.BartMachineCount(train, claims, options, new WrapperOptions { Family = CountFamily.NegativeBinomial, Exposure = years }, numThreads: 2);
NamedArrays c = counts.PredictCount(test, exposure: [10]);                     // of a new count over 10 years: mean, lower, upper, pi_lower, ...
Check(c.Vector("mean").Zip(c.Vector("pi_upper")).All(p => p.First <= p.Second));
```

## 15. Checking a model before its numbers are reported

Every model has `CheckCalibration`, `LogPredictiveDensity`, `CheckPosteriorPredictive`, `CheckSurvivalPredictions`, `CheckCausalAssumptions`,
`CheckSystematicErrorRegions` and `CheckExtrapolation`; those that a check is not for are refused with R's reason. The first argument is the training data (null for a loaded model, with new data).

A passed `CheckCalibration` is an average over the rows: intervals of constant noise can be too wide where the predictions are small and too narrow where they are large, and pass. So look at the
coverage by quarter of the prediction too, with enough rows in each. If it is uneven, compare with a model of noise that varies (`Heteroskedastic = true`, recipe 12).

```csharp
using ModelCheck calibration = model.CheckCalibration(train, new CheckOptions { KFolds = 3, Seed = 1 }, numThreads: 2);   // or NewData = test, NewY = yTest instead of folds
Console.Write(calibration);                                          // R's table: small p-values speak against the model
Check(calibration.Coverage!.Rows == 99 && calibration.Figure != null);   // also Pit, Histogram; R's plot
using ModelCheck ownStatistic = model.CheckPosteriorPredictive(train,
    new CheckOptions { Statistics = ["mean", "max", new Statistic("above_10", v => v.Count(a => a > 10))], Seed = 1 }, numThreads: 2);
Console.WriteLine(string.Join(", ", ownStatistic.Table!.Texts("statistic").Zip(ownStatistic.Table.Numbers("p_value"))));
bool?[] far = model.CheckExtrapolation(train, test).Table!.Truths("flagged");   // rows unlike the training data
Check(far.Length == test.Rows);
var outOfFold = new CheckOptions { KFolds = 3, Seed = 1 };
using ModelCheck regions = model.CheckSystematicErrorRegions(train, outOfFold, numThreads: 2);
Console.Write(regions);                                              // where the predictions are too low or too high
int[] lowestFirst = Enumerable.Range(0, 150).OrderBy(i => yTrain[i] - regions.Errors![i]).ToArray();   // by the predictions of the folds (the same seed: the same folds)
for (int q = 0; q < 4; q++)                                          // the share of y inside its 90% interval, by quarter of the prediction, from the lowest
{
    Console.Write($"{lowestFirst[(q * 150 / 4)..((q + 1) * 150 / 4)].Average(i => Math.Abs(calibration.Pit![i] - 0.5) <= 0.45 ? 1.0 : 0.0):F2} ");
}
Console.WriteLine();
Console.Write(model.LogPredictiveDensity(train, outOfFold, numThreads: 2));          // to compare models, with the same seed: larger is better
Console.Write(survival.CheckSurvivalPredictions(x, outOfFold, numThreads: 2));       // concordance, Brier score, observed and expected events by group of risk
Console.Write(causal.CheckCausalAssumptions(x, new CheckOptions { Seed = 1 }, numThreads: 2));   // overlap, balance, and how strong a confounder would explain the effect away
```

## 16. Building in the background: progress, and stopping early

For a fit of minutes or hours: `Bart.BartMachineNoWait` gives a build at once, threads of the engine work on it, and your program goes on. The model is the one that waiting
gives. After `BartMachineStop` it has the draws made until then, as a shorter run with the same seed; stopped in the burn-in there is none, and `BartMachineWait` fails.
The other functions that build a model have such a method too. Here 1,000,000 draws are asked for, and the build is stopped once there are 1,000.

```csharp
using (var inBackground = Bart.BartMachineNoWait(train, yTrain, options with { NumSamples = 1_000_000 }, numThreads: 2))
{
    while (inBackground.BartMachineProgress(convergence: false).NumSamplesCompleted < 1000)   // without the convergence, which takes longer
    {
        Thread.Sleep(10);                                                // or other work
    }
    Console.WriteLine(inBackground);                                     // how far it is, as text
    BuildProgress soFar = inBackground.BartMachineProgress();            // also TimeRemainingEstimate (minutes), Convergence (R-hat so far), Done
    Console.WriteLine($"{soFar.Progress} {soFar.SamplingError}");
    inBackground.BartMachineStop();                                      // enough; leave it out for all draws
    using BartModel early = inBackground.BartMachineWait();              // waits for the end, and gives the model
    Check(early.NumDraws > 0 && early.NumDraws < 1_000_000 && early.Predict(test).Length == test.Rows);
}
```

## 17. Missing predictor values: no imputation needed

Don't impute and don't drop rows: a split sends missing values to one side, or splits on whether a value is missing. Without `UseMissingData` a missing value is an error, but in
`BartMachineBcf`, which has no such option and predicts missing covariates from the others by default.
`MissingIndicators` adds a column per predictor with missing values, for when being missing may itself say something about the response.

```csharp
double[] holed = x1.Select(v => rng.NextDouble() < 0.2 ? double.NaN : v).ToArray();        // NaN is missing; in a factor null
BartData HoledRows(Range r) => new() { { "x1", holed[r] }, { "x2", x2[r] }, { "g", g[r] } };
using BartModel ofMissing = Bart.BartMachine(HoledRows(..150), yTrain, options with { UseMissingData = true, MissingIndicators = true }, numThreads: 2);
Console.WriteLine(string.Join(", ", ofMissing.FeatureNames));           // M_x1 is the indicator
Check(ofMissing.Predict(HoledRows(150..)).All(double.IsFinite));        // new data may have missing values too
```

## 18. A positive response with multiplicative effects: a model of its logarithm

For prices, costs or durations, where effects and noise are percentages. `ResponseTransform = ResponseTransform.Log` models `log(y)`, and predictions and intervals are of `y` itself: don't take
`exp` of them, and don't model `log(y)` yourself and take `exp` of the prediction, which is no mean of `y`. Where effects add up it predicts worse, so compare.

```csharp
double[] price = Enumerable.Range(0, n).Select(i => Math.Exp(1 + 2 * x1[i] + x2[i] + 0.3 * Normal())).ToArray();
BartOptions ofLog = options with { ResponseTransform = ResponseTransform.Log };
using ExtendedModel logModel = Bart.BartMachineExtended(train, price[..150], ofLog, new ExtendedOptions(), numThreads: 2);
NamedArrays ofPrice = logModel.Predict(test);                           // mean (of price, not of its logarithm), lower, upper, prediction_lower, ...
Check(ofPrice.Vector("mean").All(v => v > 0) && ofPrice.Vector("prediction_lower").All(v => v > 0));
foreach (BartOptions o in new[] { ofLog, options })                     // both errors are on the scale of price
{
    Console.WriteLine($"{o.ResponseTransform}: {Bart.KFoldCv(x, price, o, new Grid(), kFolds: 3, numThreads: 2).Rmse![0]}");
}
double[] priceMedian = logModel.Predict(test, summarizePosteriorVia: SummarizePosteriorVia.Median).Vector("y_hat");
// with Heteroskedastic = true as well always take the median of the draws, also in KFoldCv and BartPredictForTestData: a few extreme draws can make the mean far too large
```

## 19. Interactions, constraints on them, and whether a linear model is enough

Constraints and weights are for what you know before you see the data (an additive model, a predictor that must not interact), not for what a first fit suggested.

```csharp
Interactions pairs = Bart.InteractionInvestigator(train, yTrain, options, numReplicates: 3, numThreads: 2);   // Mean: features x features, the upper triangle
int p = pairs.FeatureNames.Count;
int top = Enumerable.Range(0, p * p).Where(i => !double.IsNaN(pairs.Mean[i / p, i % p])).MaxBy(i => pairs.Mean[i / p, i % p]);
Console.WriteLine($"split on together most often: {pairs.FeatureNames[top / p]} {pairs.FeatureNames[top % p]}");    // counts, no test
// x1 and x2 may interact, the others only add up; a group per column gives an additive model
BartOptions constrained = options with { InteractionConstraints = [["x1", "x2"], ["x3"], ["g"]] };
// prior weights of the predictors in the splits, one per column of the data; the dummies of a factor share its weight (in R: one per dummy). By
// default the data change them (Sparse = true); Sparse = false keeps them as they are
BartOptions weighted = options with { CovPriorVec = [3, 3, 1, 1], Sparse = false };
foreach (BartOptions o in new[] { constrained, weighted })
{
    using BartModel m = Bart.BartMachine(train, yTrain, o, numThreads: 2);
    Console.WriteLine($"test RMSE {m.BartPredictForTestData(test, yTest).RegressionErrors!.Rmse}");
}
PermutationTestResult linear = Bart.LinearityTest(train, yTrain, options, numPermutations: 20, numThreads: 2);
Console.WriteLine(linear.PValue);                                       // small: y depends on x in a way that a linear model misses. Large: a linear model may do
Check(linear.PValue is > 0 and <= 1);
```

## 20. Posterior draws, averages of several models, and the training rows behind a prediction

The draws answer what the intervals do not: an interval for a difference, or the probability that one row's mean is larger than another's. Don't subtract the ends of two intervals.

```csharp
double[,] draws = model.BartMachineGetPosterior(test);                  // rows x draws of f(x)
double[] difference = Enumerable.Range(0, draws.GetLength(1)).Select(d => draws[0, d] - draws[1, d]).Order().ToArray();
Console.WriteLine($"{difference[(int)(0.025 * difference.Length)]} {difference[(int)(0.975 * difference.Length)]}");   // a credible interval of f(row 0) - f(row 1)
Console.WriteLine(difference.Count(v => v > 0) / (double)difference.Length);                                          // the probability that it is positive
BartModel[] several = Bart.BartMachineArr(train, yTrain, options, numModels: 3, numThreads: 2);   // 3 models of the same data: predictions that depend less on the seed
double[] averaged = Bart.PredictBartMachineArr(several, test);          // for intervals use NumChains = 4 instead: more draws of one model
foreach (BartModel m in several) { m.Dispose(); }
double[,] weights = model.GetProjectionWeights(train, newData: Rows(150..153));    // new rows x training rows: how much each training row counts in a prediction
Console.WriteLine(string.Join(", ", Enumerable.Range(0, 150).OrderByDescending(i => weights[0, i]).Take(5)));          // those of the first row
Check(draws.GetLength(0) == test.Rows && averaged.Length == test.Rows && weights.GetLength(0) == 3 && weights.GetLength(1) == 150);
```

## 21. Predicting on a GPU

Only for predictions (also draws and credible intervals) of many rows: below 1,000 the CPU does it, and models are always fitted on the CPU. It needs a library that is not part of the
package: `gpu/README.md` of the repository says how to build it, and the environment variable `BARTMACHINE_GPU_LIBRARY` is its path, set before the program starts. Whenever the GPU
cannot be used, the CPU predicts and no error says so: look at the status.

```csharp
Bart.SetBartMachineGpu("auto");                                         // or "nvidia", "amd", "intel", "apple"; for all models of the process
Console.WriteLine(string.Join(", ", Bart.BartMachineGpuDevices()));     // the GPUs found: empty without the library
double[] yHatGpu = model.Predict(test);
Console.WriteLine(Bart.BartMachineGpuStatus());                         // the GPU that the last prediction used, or "CPU" and why: no library, no GPU, too few rows ...
Bart.SetBartMachineGpu("off");                                          // the default
Check(yHatGpu.Zip(model.Predict(test)).All(t => Math.Abs(t.First - t.Second) < 1e-4));
```
