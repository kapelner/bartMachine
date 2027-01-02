# bartMachine recipes in Java (`io.github.kapelner:bartmachine`, 2.4.0)

The Java package runs the engine of R's bartMachine: for the same data, options and seed it gives R's numbers bit for bit, and its model
files are those of R's `bart_machine_save()`. Names follow `bindings/LANGUAGES.md`: R's names of functions and arguments in
camel case (`Bart.bartMachine`, `probRuleClass`), and `RunOptions.threads(n)` on each call instead of `set_bart_machine_num_cores()`. Rows, folds and features count from 0.
It needs Java 22 or later, started with `--enable-native-access=ALL-UNNAMED`. Every block below is run, in order, as the body of one `main`
method, by `scripts/dev/run test-lang java`.

## 0. Setup and example data

```java
import io.github.kapelner.bartmachine.*;
import java.nio.file.*;
import java.util.*;
import java.util.function.*;
import java.util.stream.*;

Random rng = new Random(1);
int n = 200;
double[] x1 = rng.doubles(n).toArray(), x2 = rng.doubles(n).toArray(), x3 = rng.doubles(n).toArray();
String[] g = rng.ints(n, 0, 3).mapToObj(i -> List.of("a", "b", "c").get(i)).toArray(String[]::new);
double[] y = IntStream.range(0, n).mapToDouble(i ->
        10 * Math.sin(Math.PI * x1[i] * x2[i]) + 20 * Math.pow(x3[i] - 0.5, 2) + rng.nextGaussian()).toArray();
BiFunction<Integer, Integer, DataTable> rows = (from, to) -> DataTable.builder().numbers("x1", Arrays.copyOfRange(x1, from, to))
        .numbers("x2", Arrays.copyOfRange(x2, from, to)).numbers("x3", Arrays.copyOfRange(x3, from, to))
        .factor("g", Arrays.copyOfRange(g, from, to)).build();                  // texts are a factor, as in R
DataTable x = rows.apply(0, n), train = rows.apply(0, 150), test = rows.apply(150, n);
Response yTrain = Response.numeric(Arrays.copyOfRange(y, 0, 150));
double[] yTest = Arrays.copyOfRange(y, 150, n);
RunOptions run = RunOptions.threads(2);
```

## 1. Regression: fit, predict, intervals

```java
BartOptions options = BartOptions.builder().seed(1).numChains(2).build();       // defaults: 50 trees, 250 burn-in, 1000 samples
BartModel model = Bart.bartMachine(train, yTrain, options, run);
System.out.print(model.summary());                                              // R's print(), line for line
double[] yHat = model.predict(test);
Intervals ci = model.calcCredibleIntervals(test, 0.95);                             // of f(x)
Intervals pi = model.calcPredictionIntervals(test, 0.95);                           // of a new y
for (int i = 0; i < yHat.length; i++) {
    assert pi.lower()[i] <= ci.lower()[i] && ci.upper()[i] <= pi.upper()[i];
}
TestPredictions tested = model.bartPredictForTestData(test, yTest);              // the predictions and their errors in one call
System.out.println("test RMSE " + tested.regressionErrors().rmse());
```

A model's memory is outside the Java heap: `close()` it, or use try-with-resources.

## 2. Classification

```java
String[] label = Arrays.stream(x1).mapToObj(v -> v + 0.2 * rng.nextGaussian() > 0.5 ? "high" : "low").toArray(String[]::new);
Response classes = Response.classes(Arrays.copyOf(label, 150), "high");         // the class whose probability predict() gives
BartModel classifier = Bart.bartMachine(train, classes, options, run);
double[] pHigh = classifier.predict(test);
String[] predicted = classifier.predictClass(test, 0.5);
assert Arrays.stream(pHigh).allMatch(p -> 0 <= p && p <= 1) && Set.of("high", "low").containsAll(List.of(predicted));
// three or more classes: a multiclass model, a column of probabilities per class; its multiclass method logit is multinomial logistic regression
String[] level = Arrays.stream(x1).limit(150).mapToObj(v -> v < 1.0 / 3 ? "low" : v < 2.0 / 3 ? "mid" : "high").toArray(String[]::new);
MulticlassModel multi = Bart.bartMachineMulticlass(train, Response.classes(level), options.toBuilder().numTrees(20).build(),
        MulticlassOptions.defaults(), run);
assert Math.abs(Arrays.stream(multi.predict(test, 2).row(0)).sum() - 1) < 1e-9;
assert multi.pdPlot(train, "x1", new double[] {0.1, 0.5, 0.9}).averages().get("low").rows() == 3; // figure(): a panel per class
assert multi.investigateVarImportance().mean().length == multi.featureNames().size();   // the average share over the forests
assert MulticlassModel.covImportanceTest(train, Response.classes(level), options, MulticlassOptions.defaults(), List.of("x1"), 4, run).pValue() > 0;
```

## 3. Tuning by cross-validation

```java
Grid grid = Grid.builder().k(2, 3).numTrees(20, 50).build();
CrossValidation cv = Bart.kFoldCv(train, yTrain, options, grid, 5, run);  // R's k_fold_cv() at every point
System.out.println("RMSE " + Arrays.toString(cv.rmse()) + ", best k " + grid.at(cv.best(), options).k());
```

For two classes it gives the confusion matrices, the misclassification error, the Brier score and the log loss, and the Brier score decides
unless another `CvOptions.Loss` is given. R's `bartMachineCV()` also builds the model with the best setting, and can search between the values
instead of trying them all:

```java
CvOptions tries = CvOptions.builder().numTreesCvs(20, 50).kCvs(2, 3).nuQCvs(new double[] {3, 0.9}).kFolds(3).build();
try (CvFit<BartModel> tuned = Bart.bartMachineCV(train, yTrain, options, tries, run)) {
    System.out.println("errors, best first: " + Arrays.toString(tuned.cvStats().get("oos_error")));
    assert tuned.model().numTrees() == (int) tuned.cvStats().get("num_trees")[0]; // tuned.model() is a model of all rows, like any other
}
CvOptions search = CvOptions.builder().numTreesCvs(20, 50).kCvs(2, 5).kFolds(3).search(CvOptions.Search.RANDOM).searchBudget(4).build();
try (CvFit<BartModel> searched = Bart.bartMachineCV(train, yTrain, options, search, run)) {
    System.out.println("tried k: " + Arrays.toString(searched.cvTrials().get("k")));   // also Search.HALVING and Search.BAYESOPT
}
// choose by the whole predictive distribution, not by the mean alone: is the noise constant (heteroskedastic), and should k be drawn with the trees (sample_k)?
CvOptions density = CvOptions.builder().numTreesCvs(20).kCvs(2).nuQCvs(new double[] {3, 0.9}).sampleKCvs(false, true).heteroskedasticCvs(false, true)
        .lossFunction(CvOptions.Loss.LOG_DENSITY).kFolds(3).build();
try (CvFit<BartModel> byDensity = Bart.bartMachineCV(train, yTrain, options, density, run)) {
    System.out.println("heteroskedastic, best first: " + Arrays.toString(byDensity.cvStats().get("heteroskedastic")));   // for prediction intervals: its RMSE can be worse
    assert (byDensity.model() == null) == (byDensity.extended() != null);       // model() is null if a heteroskedastic model is chosen: then extended() is the model
}
```

## 4. Which predictors matter

Three questions. What do the trees split on most: `investigateVarImportance`, shares and no test, in which a factor's share is spread over its dummies. Which few predictors stand out from noise:
`varSelectionByPermute`, a strict rule, so that *not selected does not mean unimportant*. Does this column matter, given the others: `covImportanceTest`, which permutes a factor as a whole. Use the last before
you drop a column or say that it has no effect, and compare the held-out error without it.

```java
VariableImportance importance = Bart.investigateVarImportance(train, yTrain, options, 5, run);       // R's investigate_var_importance
System.out.println(importance.featureNames() + " " + Arrays.toString(importance.mean()));
VariableSelection selection = Bart.varSelectionByPermute(train, yTrain, options, new SelectionOptions(5, 20, 20, 0.05), run);
System.out.println("selected (local rule): " + selection.local());
PermutationTest x3Test = Bart.covImportanceTest(train, yTrain, options, List.of("x3"), 20, run);  // R's cov_importance_test
System.out.println("p-value for x3: " + x3Test.pValue());
```

Which of the three rules to trust, by cross-validation; the share of the trees (not splits) that use a feature; the sparse prior's split
probabilities:

```java
VariableSelectionCv byCv = Bart.varSelectionByPermuteCv(train, yTrain, options, new SelectionCvOptions(3, null, 2, 20, 20, 0.05, 50, 0.5), run);
System.out.println(byCv.bestMethod() + ": " + byCv.importantVars());            // R's var_selection_by_permute_cv
System.out.println(Arrays.toString(model.getVarPropsOverChain(CountType.TREES)));
System.out.println(Arrays.toString(model.splitProbabilities()));
```

## 5. Convergence

```java
BartModel chains = Bart.bartMachine(train, yTrain, options.toBuilder().numChains(4).build(), run);
System.out.print(chains.summary(HeldOutData.of(test, yTest)));       // R's summary(): the largest R-hat of f(x), often above 1.01, and the held-out error, which decides
System.out.print(chains.bartMachineConvergenceDiagnostics(train).text());                  // R's text; a MulticlassModel has it too
System.out.println(chains.glance());                                            // size, fit and convergence; summaryValues() has R's summary() list
AssumptionChecks noise = chains.checkAssumptionHomoskedasticity(train, HomoskedasticityOptions.defaults().withPermutations(19, 20).withSeed(1),
        run);                                                                   // constant variance; noise.figure() is the plot
assert Plots.plotConvergenceDiagnostics(chains).mhAcceptance() != null;         // R's four figures
System.out.println(noise.tests());                                              // small p-values: ExtendedOptions.heteroskedastic
double[] inTime = IntStream.range(0, train.rows()).asDoubleStream().toArray();    // rows in time; also withGroups and withCoordinates
System.out.println(chains.checkAssumptionIndependence(IndependenceOptions.defaults().withOrder(inTime).withTests("ljung_box", "durbin_watson"), run).tests());
assert chains.checkAssumptionErrorNormality().test("shapiro_wilk").pValue() <= 1;
```

## 6. Partial dependence

```java
double[] values = {0.1, 0.3, 0.5, 0.7, 0.9};
PartialDependence dependence = model.pdPlot(train, "x1", values);               // averages(): a row per value, a column per draw
double[] curve = dependence.averages().rowMeans();
assert curve.length == values.length && dependence.figure() != null;            // R's plot, with a 95% band
```

## 7. R's messages and warnings

```java
RunOptions verbose = run.withVerbose(true);
Bart.bartMachine(train, yTrain, options, verbose).close();                         // prints what R prints before the sampler starts
DataTable unseen = DataTable.builder().numbers("x1", new double[] {0.5}).numbers("x2", new double[] {0.5}).numbers("x3", new double[] {0.5})
        .factor("g", new String[] {"d"}).build();                               // a level that the training data did not have
model.predict(unseen, verbose);                                                 // R's warning about it, on the standard error
```

## 8. Saving and loading (the file R and every other language reads)

```java
Path file = Files.createTempDirectory("bart").resolve("model.bart");
model.bartMachineSave(file);                                                               // in R: bart_machine_load(path)
if (Bart.bartMachineLoad(file) instanceof BartModel loaded) {
    assert Arrays.equals(loaded.predict(test), yHat);
}
```

## 9. Causal effects of a binary treatment

```java
double[] z = Arrays.stream(x1).map(v -> rng.nextDouble() < 1 / (1 + Math.exp(-3 * (v - 0.5))) ? 1 : 0).toArray(); // more likely when x1 is large
double[] yObserved = IntStream.range(0, n).mapToDouble(i -> y[i] + z[i] * (1 + 2 * x2[i])).toArray();             // average effect 2
WrapperModel causal = Bart.bartMachineCausal(x, z, yObserved, options, WrapperOptions.defaults(), run);
System.out.print(causal.summary());                                         // R's print(): ATE, ATT, ATC with intervals
double[] cate = causal.predictCausal(test, null, 0.95, 2).get("cate_mean");     // effects at new rows
assert cate.length == test.rows();
// many covariates of which few matter, numeric response, not a randomized trial: the sparse prior, but not for the treatment
WrapperModel sparser = Bart.bartMachineCausal(x, z, yObserved, options, WrapperOptions.builder().sparseCovariatesOnly(true).build(), run);
System.out.print(sparser.summary());
```

## 10. Survival, competing risks and recurrent events

```java
double[] time = new double[n], endTime = new double[n];
int[] event = new int[n], cause = new int[n];
double[][] eventTimes = new double[n][];
for (int i = 0; i < n; i++) {
    double t = Math.ceil(-Math.log(1 - rng.nextDouble()) / Math.exp(-2 + x1[i]) * 10);
    double censored = 5 + rng.nextInt(55);
    time[i] = Math.min(t, censored);
    event[i] = t <= censored ? 1 : 0;
    cause[i] = event[i] == 0 ? 0 : x2[i] > 0.5 ? 1 : 2;
    endTime[i] = 10 + rng.nextInt(20);
    double rate = 0.05 + 0.2 * x1[i];
    eventTimes[i] = IntStream.rangeClosed(1, (int) endTime[i]).filter(s -> rng.nextDouble() < rate).asDoubleStream().toArray();
}
WrapperOptions points = WrapperOptions.builder().numTimePoints(15).build();
WrapperModel survival = Bart.bartMachineSurvival(x, time, event, options, points, run);
System.out.println(survival.predictSurvival(test, Double.NaN, 0.95, 2).names());    // survival_mean (times x rows), rmst_mean, ...
double[] hazardRatio = survival.bartMachineHazardRatio(rows.apply(150, 175), rows.apply(175, n), 1, 0.95, run).get("mean");   // of two groups of rows
System.out.println(hazardRatio[hazardRatio.length - 1]);                        // by time, and at last overall
WrapperModel risks = Bart.bartMachineCompetingRisks(x, time, cause, options, points, run);
WrapperOptions everyTime = WrapperOptions.builder().numTimePoints(0).build();    // a coarser grid needs at most one event per interval
WrapperModel recurrent = Bart.bartMachineRecurrent(x, eventTimes, endTime, options, everyTime, run);
Results expected = recurrent.predictRecurrent(test, Arrays.copyOfRange(eventTimes, 150, n), Arrays.copyOfRange(endTime, 150, n), 0.95, 2);
assert expected.get("expected_mean").length == test.rows();                     // new rows need their histories
```

## 11. Zeros and positive values: hurdle models

```java
double[] amount = IntStream.range(0, 150).mapToDouble(i ->
        rng.nextDouble() < 1 / (1 + Math.exp(-2 * (2 * x1[i] - 1))) ? Math.exp(1 + x2[i] + 0.5 * rng.nextGaussian()) : 0).toArray();
WrapperModel hurdle = Bart.bartMachineHurdle(train, amount, options, WrapperOptions.defaults(), run);
Results h = hurdle.predictHurdle(test, 0.95, null, false, 2);                          // mean = E(y | x) with intervals, prob_zero, positive_mean
assert Arrays.stream(h.get("prob_zero")).allMatch(p -> 0 <= p && p <= 1);
```

## 12. Groups, linear terms, censored and ordinal responses, noise that varies

`pdPlot` refuses these models, but the ordinal ones, and the functions of recipe 4 and `interactionInvestigator` don't take these options either: use models without them there.
The printed summary of a model of varying noise gives the range and the median of the noise's standard deviation over the training rows.
Whether the noise varies: compare both models by `heteroskedasticCvs` (recipe 3) or by the coverage in recipe 15. Not for a response with many equal values, such as zeros, and the RMSE can be worse.
Its size at a row is in the draws of the standard deviation below, not in the `sigsq` of the summary.

```java
ExtendedOptions parts = ExtendedOptions.builder().linearCovariates("x3").randomIntercepts("g").build();  // the trees split on neither
ExtendedModel mixed = Bart.bartMachineExtended(train, yTrain, options, parts, run);
Results at = mixed.predict(test, 0.95, false, run);                             // mean, lower, upper, prediction_lower, prediction_upper, sd_mean
double[] slope = mixed.getLinearPart().matrix("beta").columnMeans();               // of x3; random_intercepts are by mixed.groups()
System.out.println(mixed.groups() + " " + slope[0] + " " + mixed.trees().featureNames());
double[] logTime = Arrays.stream(time).map(Math::log).toArray();                // right censored: an accelerated failure time model; yUpper() for intervals
boolean[] censored = new boolean[n];
for (int i = 0; i < n; i++) {
    censored[i] = event[i] == 0;
}
ExtendedModel aft = Bart.bartMachineExtended(x, Response.numeric(logTime), options, ExtendedOptions.builder().censored(censored).build(), run);
Results curves = aft.bartMachineAftSurvival(test, new double[] {5, 10, 20}, true, Double.NaN, 0.95, false, run);  // names as predictSurvival()
ExtendedOptions varying = ExtendedOptions.builder().heteroskedastic(true).build();   // variancePriorSd(0.75) (default 1.5) lets the noise vary less
ExtendedModel noisy = Bart.bartMachineExtended(train, yTrain, options, varying, run);
System.out.println(Arrays.toString(noisy.bartMachineGetSdPosterior(rows.apply(150, 153)).rowMeans()));    // the noise's standard deviation at each row
BartOptions free = options.toBuilder().nonparametricErrors(true).build();      // errors of any distribution, the same at every x
ExtendedModel mixture = Bart.bartMachineExtended(train, yTrain, free, ExtendedOptions.defaults(), run);
assert mixture.getErrorDensity().get("density").length == 201;                   // at "grid"; the prediction intervals are of the same mixture
ExtendedModel ordinal = Bart.bartMachineOrdinal(train, level, List.of("low", "mid", "high"), options, ExtendedOptions.defaults(), run);
assert ordinal.predictClass(test, run).length == test.rows();                       // also ordinal.getCutpoints() and class_probs of predict()
BartOptions ofQuantile = BartOptions.builder().seed(1).numChains(2).quantile(0.9).build();     // the 0.9 quantile of y instead of its mean; k is 5 by default here
ExtendedModel q90 = Bart.bartMachineExtended(train, yTrain, ofQuantile, ExtendedOptions.defaults(), run);
assert q90.bartPredictForTestData(test, yTest, run).errors().checkLoss() > 0;       // instead of the RMSE; no prediction intervals:
// models of two quantiles give an interval for a new y, but check its coverage on held-out rows: with few rows it can be well below
```

## 13. A Bayesian causal forest

R's `bart_machine_bcf()`: a forest for the response and a smaller one, more strongly shrunk, for the effect of the treatment.

```java
BartOptions muOptions = BcfModel.defaultOptions().toBuilder().numTrees(50).seed(1).numChains(2).build();  // R's defaults, not those of a plain model
BcfModel bcf = Bart.bartMachineBcf(x, z, yObserved, muOptions, BcfOptions.defaults(), run);
System.out.print(bcf.summary());                                            // R's print()
Matrix estimates = bcf.summaryValues().matrix("estimates");                           // ATE, ATT, ATC by mean, sd, lower, upper
assert bcf.bcfEffects(test, null, 0.95, run).get("cate_mean").length == test.rows() && estimates.get(0, 2) < estimates.get(0, 3);
```

## 14. Counts: Poisson and negative binomial models

```java
double[] years = IntStream.range(0, 150).mapToDouble(i -> 1 + 3 * rng.nextDouble()).toArray();   // the exposure: the time, or the population, of a count
double[] claims = IntStream.range(0, 150).mapToDouble(i -> Math.floor(years[i] * Math.exp(x1[i] + x2[i]) + rng.nextDouble())).toArray();
WrapperModel counts = Bart.bartMachineCount(train, claims, options,
        WrapperOptions.builder().family(WrapperOptions.CountFamily.NEGATIVE_BINOMIAL).exposure(years).build(), run);
Results c = counts.predictCount(test, new double[] {10}, 0.95, false, 2);             // of a new count over 10 years: mean, lower, upper, pi_lower, ...
assert IntStream.range(0, test.rows()).allMatch(i -> c.get("pi_lower")[i] <= c.get("mean")[i] && c.get("mean")[i] <= c.get("pi_upper")[i]);
```

## 15. Checking a model before its numbers are reported

Every model has `checkCalibration`, `logPredictiveDensity`, `checkPosteriorPredictive`, `checkSurvivalPredictions`, `checkCausalAssumptions`,
`checkSystematicErrorRegions` and `checkExtrapolation`; those that a check is not for are refused with R's reason. The first argument is the training data (null for a loaded model, with new data).

A passed `checkCalibration` is an average over the rows: intervals of constant noise can be too wide where the predictions are small and too narrow where they are large, and pass. So look at the
coverage by quarter of the prediction too, with enough rows in each. If it is uneven, compare with a model of noise that varies (`heteroskedastic(true)`, recipe 12).

```java
CheckOptions outOfFold = CheckOptions.builder().kFolds(3).seed(1).build();                       // or newData(test).newY(yTest) instead of folds
ModelCheck calibration = model.checkCalibration(train, outOfFold, run);
System.out.print(calibration);                                                                   // R's table: small p-values speak against the model
assert calibration.coverage().rows() == 99 && calibration.figure() != null;                      // also .pit(), .histogram(); R's plot
ModelCheck ownStatistic = model.checkPosteriorPredictive(train,
        CheckOptions.builder().statistics("mean", "max").statistic("above_10", v -> Arrays.stream(v).filter(a -> a > 10).count()).seed(1).build(), run);
System.out.println(ownStatistic.table().texts("statistic") + " " + Arrays.toString(ownStatistic.table().numbers("p_value")));
Boolean[] far = model.checkExtrapolation(train, test).table().truths("flagged");                 // rows unlike the training data
assert far.length == test.rows();
ModelCheck regions = model.checkSystematicErrorRegions(train, outOfFold, run);
System.out.print(regions);                                                                       // where the predictions are too low or too high
int[] lowestFirst = IntStream.range(0, 150).boxed().sorted(Comparator.comparingDouble(i -> y[i] - regions.errors()[i])).mapToInt(i -> i).toArray();  // the same seed: the same folds
for (int q = 0; q < 4; q++) {                                                                     // the share of y inside its 90% interval, by quarter of the prediction, from the lowest
    System.out.printf("%.2f ", Arrays.stream(lowestFirst, q * 150 / 4, (q + 1) * 150 / 4).mapToDouble(i -> Math.abs(calibration.pit()[i] - 0.5) <= 0.45 ? 1 : 0).average().getAsDouble());
}
System.out.println();
System.out.print(model.logPredictiveDensity(train, outOfFold, run));                              // to compare models, with the same seed: larger is better
System.out.print(survival.checkSurvivalPredictions(x, outOfFold, run));                           // concordance, Brier score, observed and expected events by risk
System.out.print(causal.checkCausalAssumptions(x, CheckOptions.builder().seed(1).build(), run));  // overlap, balance, and how strong a confounder would explain the effect away
```

## 16. Building in the background: progress, and stopping early

For a fit of minutes or hours: `Bart.bartMachineNoWait` gives a build at once, threads of the engine work on it, and your program goes on. The model is the one that waiting
gives. After `bartMachineStop` it has the draws made until then, as a shorter run with the same seed; stopped in the burn-in there is none, and `bartMachineWait` fails.
The other functions that build a model have such a method too. Here 1,000,000 draws are asked for, and the build is stopped once there are 1,000.

```java
try (BartMachineBuild<BartModel> inBackground = Bart.bartMachineNoWait(train, yTrain, options.toBuilder().numSamples(1_000_000).build(), run)) {
    while (inBackground.bartMachineProgress(false).numSamplesCompleted() < 1000) {               // false: without the convergence, which takes longer
        Thread.sleep(10);                                                                        // or other work
    }
    System.out.println(inBackground);                                                            // how far it is, as text
    BuildProgress soFar = inBackground.bartMachineProgress();                                    // also timeRemainingEstimate() (minutes), convergence(), done()
    System.out.println(soFar.progress() + " " + soFar.samplingError());
    inBackground.bartMachineStop();                                                              // enough; leave it out for all draws
    try (BartModel early = inBackground.bartMachineWait()) {                                     // waits for the end, and gives the model
        assert early.numDraws() > 0 && early.numDraws() < 1_000_000 && early.predict(test).length == test.rows();
    }
}
```

## 17. Missing predictor values: no imputation needed

Don't impute and don't drop rows: a split sends missing values to one side, or splits on whether a value is missing. Without `useMissingData` a missing value is an error, but in
`bartMachineBcf`, which has no such option and predicts missing covariates from the others by default.
`missingIndicators` adds a column per predictor with missing values, for when being missing may itself say something about the response.

```java
double[] holed = Arrays.stream(x1).map(v -> rng.nextDouble() < 0.2 ? Double.NaN : v).toArray();         // NaN is missing; in a factor null
BiFunction<Integer, Integer, DataTable> holedRows = (from, to) -> DataTable.builder().numbers("x1", Arrays.copyOfRange(holed, from, to))
        .numbers("x2", Arrays.copyOfRange(x2, from, to)).factor("g", Arrays.copyOfRange(g, from, to)).build();
BartOptions missing = options.toBuilder().useMissingData(true).missingIndicators(true).build();
try (BartModel ofMissing = Bart.bartMachine(holedRows.apply(0, 150), yTrain, missing, run)) {
    System.out.println(ofMissing.featureNames());                               // M_x1 is the indicator
    assert Arrays.stream(ofMissing.predict(holedRows.apply(150, n))).allMatch(Double::isFinite);   // new data may have missing values too
}
```

## 18. A positive response with multiplicative effects: a model of its logarithm

For prices, costs or durations, where effects and noise are percentages. `responseTransform(BartOptions.ResponseTransform.LOG)` models `log(y)`, and predictions and intervals are of `y` itself: don't take
`exp` of them, and don't model `log(y)` yourself and take `exp` of the prediction, which is no mean of `y`. Where effects add up it predicts worse, so compare.

```java
double[] price = IntStream.range(0, n).mapToDouble(i -> Math.exp(1 + 2 * x1[i] + x2[i] + 0.3 * rng.nextGaussian())).toArray();
BartOptions log = options.toBuilder().responseTransform(BartOptions.ResponseTransform.LOG).build();
try (ExtendedModel ofLog = Bart.bartMachineExtended(train, Response.numeric(Arrays.copyOfRange(price, 0, 150)), log, ExtendedOptions.defaults(), run)) {
    Results ofPrice = ofLog.predict(test, 0.95, false, run);                    // mean (of price, not of its logarithm), lower, upper, prediction_lower, ...
    assert Arrays.stream(ofPrice.get("mean")).allMatch(v -> v > 0) && Arrays.stream(ofPrice.get("prediction_lower")).allMatch(v -> v > 0);
    double[] priceMedian = ofLog.predict(test, 0.95, false, SummarizePosteriorVia.MEDIAN, run).get("y_hat");
    // with heteroskedastic(true) as well always take the median of the draws, also in kFoldCv and bartPredictForTestData: a few extreme draws can make the mean far too large
}
for (BartOptions o : List.of(log, options)) {                                   // both errors are on the scale of price
    System.out.println(o.responseTransform() + " " + Bart.kFoldCv(x, Response.numeric(price), o, Grid.builder().build(), 3, run).rmse()[0]);
}
```

## 19. Interactions, constraints on them, and whether a linear model is enough

Constraints and weights are for what you know before you see the data (an additive model, a predictor that must not interact), not for what a first fit suggested.

```java
Interactions pairs = Bart.interactionInvestigator(train, yTrain, options, 3, run);      // mean(): features x features, the upper triangle; the rest NaN
int p = pairs.featureNames().size();
int top = IntStream.range(0, p * p).filter(i -> !Double.isNaN(pairs.mean().get(i / p, i % p))).boxed()
        .max(Comparator.comparingDouble(i -> pairs.mean().get(i / p, i % p))).get();
System.out.println("split on together most often: " + pairs.featureNames().get(top / p) + " " + pairs.featureNames().get(top % p));    // counts, no test
// x1 and x2 may interact, the others only add up; a group per column gives an additive model
BartOptions constrained = options.toBuilder().interactionConstraints(List.of(List.of("x1", "x2"), List.of("x3"), List.of("g"))).build();
// prior weights of the predictors in the splits, one per column of the data; the dummies of a factor share its weight (in R: one per dummy). By
// default the data change them (sparse(true)); sparse(false) keeps them as they are
BartOptions weighted = options.toBuilder().covPriorVec(3, 3, 1, 1).sparse(false).build();
for (BartOptions o : List.of(constrained, weighted)) {
    try (BartModel m = Bart.bartMachine(train, yTrain, o, run)) {
        System.out.println("test RMSE " + m.bartPredictForTestData(test, yTest).regressionErrors().rmse());
    }
}
PermutationTest linear = Bart.linearityTest(train, Arrays.copyOfRange(y, 0, 150), options, 20, Double.NaN, run);
System.out.println(linear.pValue());                                            // small: y depends on x in a way that a linear model misses. Large: a linear model may do
assert linear.pValue() > 0 && linear.pValue() <= 1;
```

## 20. Posterior draws, averages of several models, and the training rows behind a prediction

The draws answer what the intervals do not: an interval for a difference, or the probability that one row's mean is larger than another's. Don't subtract the ends of two intervals.

```java
Matrix draws = model.bartMachineGetPosterior(test);                             // rows x draws of f(x)
double[] difference = IntStream.range(0, draws.columns()).mapToDouble(d -> draws.get(0, d) - draws.get(1, d)).sorted().toArray();
System.out.println(difference[(int) (0.025 * difference.length)] + " " + difference[(int) (0.975 * difference.length)]      // a credible interval of f(row 0) - f(row 1)
        + " " + Arrays.stream(difference).filter(v -> v > 0).count() / (double) difference.length);                        // the probability that it is positive
List<BartModel> several = Bart.bartMachineArr(train, yTrain, options, 3, run);   // 3 models of the same data: predictions that depend less on the seed
double[] averaged = Bart.predictBartMachineArr(several, test, 2);               // for intervals use numChains(4) instead: more draws of one model
several.forEach(BartModel::close);
Matrix weights = model.getProjectionWeights(train, rows.apply(150, 153), 2);    // new rows x training rows: how much each training row counts in a prediction
System.out.println(IntStream.range(0, 150).boxed().sorted(Comparator.comparingDouble(i -> -weights.get(0, i))).limit(5).toList());   // those of the first row
assert draws.rows() == test.rows() && averaged.length == test.rows() && weights.rows() == 3 && weights.columns() == 150;
```

## 21. Predicting on a GPU

Only for predictions (also draws and credible intervals) of many rows: below 1,000 the CPU does it, and models are always fitted on the CPU. It needs a library that is not part of the
package: `gpu/README.md` of the repository says how to build it, and the environment variable `BARTMACHINE_GPU_LIBRARY` is its path, set before the program starts. Whenever the GPU
cannot be used, the CPU predicts and no error says so: look at the status.

```java
Bart.setBartMachineGpu("auto");                                                 // or "nvidia", "amd", "intel", "apple"; for all models of the process
System.out.println(Bart.bartMachineGpuDevices());                               // the GPUs found: empty without the library
double[] yHatGpu = model.predict(test);
System.out.println(Bart.bartMachineGpuStatus());                                // the GPU that the last prediction used, or "CPU" and why: no library, no GPU, too few rows ...
Bart.setBartMachineGpu("off");                                                  // the default
double[] yHatCpu = model.predict(test);
assert IntStream.range(0, yHatCpu.length).allMatch(i -> Math.abs(yHatGpu[i] - yHatCpu[i]) < 1e-4);
```
