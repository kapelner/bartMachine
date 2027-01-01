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
```

## 4. Which predictors matter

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

## 12. A linear part, random intercepts, censored and ordinal responses, heteroskedastic noise

```java
ExtendedOptions parts = ExtendedOptions.builder().linearCovariates("x3").randomIntercepts("g").build();  // the trees split on neither
ExtendedModel mixed = Bart.bartMachineExtended(train, yTrain, options, parts, run);
Results at = mixed.predict(test, 0.95, false, run);                             // mean, lower, upper, prediction_lower, prediction_upper, sd_mean
double[] slope = mixed.getLinearPart().matrix("beta").columnMeans();               // of x3; random_intercepts are by mixed.groups()
System.out.println(mixed.groups() + " " + slope[0] + " " + mixed.trees().featureNames());
double[] logTime = Arrays.stream(time).map(Math::log).toArray();                // right censored: an accelerated failure time model
boolean[] censored = new boolean[n];
for (int i = 0; i < n; i++) {
    censored[i] = event[i] == 0;
}
ExtendedModel aft = Bart.bartMachineExtended(x, Response.numeric(logTime), options, ExtendedOptions.builder().censored(censored).build(), run);
Results curves = aft.bartMachineAftSurvival(test, new double[] {5, 10, 20}, true, Double.NaN, 0.95, false, run);  // names as predictSurvival()
BartOptions free = options.toBuilder().nonparametricErrors(true).build();      // errors of any distribution, the same at every x
ExtendedModel mixture = Bart.bartMachineExtended(train, yTrain, free, ExtendedOptions.defaults(), run);
assert mixture.getErrorDensity().get("density").length == 201;                   // at "grid"; the prediction intervals are of the same mixture
ExtendedModel ordinal = Bart.bartMachineOrdinal(train, level, List.of("low", "mid", "high"), options, ExtendedOptions.defaults(), run);
assert ordinal.predictClass(test, run).length == test.rows();                       // also ordinal.getCutpoints() and class_probs of predict()
BartOptions ofQuantile = BartOptions.builder().seed(1).numChains(2).quantile(0.9).build();     // the 0.9 quantile of y instead of its mean; k is 5 by default here
ExtendedModel q90 = Bart.bartMachineExtended(train, yTrain, ofQuantile, ExtendedOptions.defaults(), run);
assert q90.bartPredictForTestData(test, yTest, run).errors().checkLoss() > 0;       // instead of the RMSE; no prediction intervals
```

## 13. Bayesian causal forests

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

## 15. Is the fitted model right? Calibration, posterior predictive checks, extrapolation

Every model has `checkCalibration`, `logPredictiveDensity`, `checkPosteriorPredictive`, `checkSurvivalPredictions`, `checkCausalAssumptions`,
`checkSystematicErrorRegions` and `checkExtrapolation`; those that a check is not for are refused with R's reason. The first argument is the training data (null for a loaded model, with new data).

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
