# bartMachine recipes in Java (`io.github.kapelner:bartmachine`, 2.3.0)

The Java package runs the engine of R's bartMachine: for the same data, options and seed it gives R's numbers bit for bit, and its model
files are those of R's `bart_machine_save()`. Names follow `bindings/LANGUAGES.md`: R's statistical names in camel case, `probRule` for
`prob_rule_class`, and `RunOptions.threads(n)` on each call instead of `set_bart_machine_num_cores()`. Rows, folds and features count from 0.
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
BartModel model = BartModel.fit(train, yTrain, options, run);
System.out.print(model.summary());                                              // R's print(), line for line
double[] yHat = model.predict(test);
Intervals ci = model.credibleIntervals(test, 0.95);                             // of f(x)
Intervals pi = model.predictionIntervals(test, 0.95);                           // of a new y
for (int i = 0; i < yHat.length; i++) {
    assert pi.lower()[i] <= ci.lower()[i] && ci.upper()[i] <= pi.upper()[i];
}
System.out.println("test RMSE " + Bart.regressionErrors(yTest, yHat).rmse());
```

A model's memory is outside the Java heap: `close()` it, or use try-with-resources.

## 2. Classification

```java
String[] label = Arrays.stream(x1).mapToObj(v -> v + 0.2 * rng.nextGaussian() > 0.5 ? "high" : "low").toArray(String[]::new);
Response classes = Response.classes(Arrays.copyOf(label, 150), "high");         // the class whose probability predict() gives
BartModel classifier = BartModel.fit(train, classes, options, run);
double[] pHigh = classifier.predict(test);
String[] predicted = classifier.classify(test, 0.5);
assert Arrays.stream(pHigh).allMatch(p -> 0 <= p && p <= 1) && Set.of("high", "low").containsAll(List.of(predicted));
// three or more classes: a multiclass model, a column of probabilities per class
String[] level = Arrays.stream(x1).limit(150).mapToObj(v -> v < 1.0 / 3 ? "low" : v < 2.0 / 3 ? "mid" : "high").toArray(String[]::new);
MulticlassModel multi = MulticlassModel.fit(train, Response.classes(level), options.toBuilder().numTrees(20).build(),
        MulticlassOptions.defaults(), run);
assert Math.abs(Arrays.stream(multi.probabilities(test, 2).row(0)).sum() - 1) < 1e-9;
assert multi.partialDependence(train, "x1", new double[] {0.1, 0.5, 0.9}, 2).get("low").rows() == 3; // Plots.partialDependence draws a panel per class
assert multi.variableImportance(false).mean().length == multi.featureNames().size();   // the average share over the forests
assert MulticlassModel.permutationTest(train, Response.classes(level), options, MulticlassOptions.defaults(), List.of("x1"), 4, run).pValue() > 0;
```

## 3. Tuning by cross-validation

```java
Grid grid = Grid.builder().k(2, 3).numTrees(20, 50).build();
CrossValidation cv = Bart.crossValidate(train, yTrain, options, grid, 5, run);  // R's k_fold_cv() at every point
System.out.println("RMSE " + Arrays.toString(cv.rmse()) + ", best k " + grid.at(cv.best(), options).k());
```

For two classes it gives the confusion matrices, the misclassification error, the Brier score and the log loss, and the Brier score decides
unless another `CvOptions.Loss` is given. R's `bartMachineCV()` also builds the model with the best setting, and can search between the values
instead of trying them all:

```java
CvOptions tries = CvOptions.builder().numTreesCvs(20, 50).kCvs(2, 3).nuQCvs(new double[] {3, 0.9}).numFolds(3).build();
try (CvFit<BartModel> tuned = BartModel.fitCv(train, yTrain, options, tries, run)) {
    System.out.println("errors, best first: " + Arrays.toString(tuned.cvStats().get("oos_error")));
    assert tuned.model().numTrees() == (int) tuned.cvStats().get("num_trees")[0]; // tuned.model() is a model of all rows, like any other
}
CvOptions search = CvOptions.builder().numTreesCvs(20, 50).kCvs(2, 5).numFolds(3).search(CvOptions.Search.RANDOM).searchBudget(4).build();
try (CvFit<BartModel> searched = BartModel.fitCv(train, yTrain, options, search, run)) {
    System.out.println("tried k: " + Arrays.toString(searched.cvTrials().get("k")));   // also Search.HALVING and Search.BAYESOPT
}
```

## 4. Which predictors matter

```java
VariableImportance importance = Bart.variableImportance(train, yTrain, options, 5, false, run); // R's investigate_var_importance
System.out.println(importance.featureNames() + " " + Arrays.toString(importance.mean()));
VariableSelection selection = Bart.selectVariables(train, yTrain, options, new SelectionOptions(5, 20, 20, 0.05), run);
System.out.println("selected (local rule): " + selection.local());
PermutationTest x3Test = Bart.permutationTest(train, yTrain, options, List.of("x3"), 20, run);  // R's cov_importance_test
System.out.println("p-value for x3: " + x3Test.pValue());
```

Which of the three rules to trust, by cross-validation; the share of the trees (not splits) that use a feature; the sparse prior's split
probabilities:

```java
VariableSelectionCv byCv = Bart.selectVariablesCv(train, yTrain, options, new SelectionCvOptions(3, null, 2, 20, 20, 0.05, 50, 0.5), run);
System.out.println(byCv.bestMethod() + ": " + byCv.importantVars());            // R's var_selection_by_permute_cv
System.out.println(Arrays.toString(model.inclusionProportions(true)));
System.out.println(Arrays.toString(model.splitProbabilities()));
```

## 5. Convergence

```java
BartModel chains = BartModel.fit(train, yTrain, options.toBuilder().numChains(4).build(), run);
Convergence c = chains.convergence();                                           // R-hat and effective sample sizes
if (c.rhat() > 1.05) {
    System.out.println("not converged: raise numBurnIn and numSamples");
}
System.out.print(chains.convergenceDiagnostics(train).text());                  // R's text; a MulticlassModel has it too
System.out.println(chains.glance());                                            // size, fit and convergence; summaryValues() has R's summary() list
AssumptionChecks noise = chains.checkAssumptionHomoskedasticity(train, HomoskedasticityOptions.defaults().withPermutations(19, 20).withSeed(1),
        run);                                                                   // constant variance; noise.figure() is the plot
System.out.println(noise.tests());                                              // small p-values: ExtendedOptions.heteroskedastic
double[] inTime = IntStream.range(0, train.rows()).asDoubleStream().toArray();    // rows in time; also withGroups and withCoordinates
System.out.println(chains.checkAssumptionIndependence(IndependenceOptions.defaults().withOrder(inTime).withTests("ljung_box", "durbin_watson"), run).tests());
assert chains.checkAssumptionErrorNormality().test("shapiro_wilk").pValue() <= 1;
```

## 6. Partial dependence

```java
double[] values = {0.1, 0.3, 0.5, 0.7, 0.9};
Matrix dependence = model.partialDependence(train, "x1", values);               // a row per value, a column per draw
double[] curve = dependence.rowMeans();
assert curve.length == values.length;
```

## 7. R's messages and warnings

```java
RunOptions verbose = run.withVerbose(true);
BartModel.fit(train, yTrain, options, verbose).close();                         // prints what R prints before the sampler starts
DataTable unseen = DataTable.builder().numbers("x1", new double[] {0.5}).numbers("x2", new double[] {0.5}).numbers("x3", new double[] {0.5})
        .factor("g", new String[] {"d"}).build();                               // a level that the training data did not have
model.predict(unseen, verbose);                                                 // R's warning about it, on the standard error
```

## 8. Saving and loading (the file R and every other language reads)

```java
Path file = Files.createTempDirectory("bart").resolve("model.bart");
model.save(file);                                                               // in R: bart_machine_load(path)
if (Bart.load(file) instanceof BartModel loaded) {
    assert Arrays.equals(loaded.predict(test), yHat);
}
```

## 9. Causal effects of a binary treatment

```java
double[] z = Arrays.stream(x1).map(v -> rng.nextDouble() < 1 / (1 + Math.exp(-3 * (v - 0.5))) ? 1 : 0).toArray(); // more likely when x1 is large
double[] yObserved = IntStream.range(0, n).mapToDouble(i -> y[i] + z[i] * (1 + 2 * x2[i])).toArray();             // average effect 2
WrapperModel causal = WrapperModel.fitCausal(x, z, yObserved, options, WrapperOptions.defaults(), run);
System.out.print(causal.summaryText());                                         // R's print(): ATE, ATT, ATC with intervals
double[] cate = causal.causalEffects(test, null, 0.95, 2).get("cate_mean");     // effects at new rows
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
WrapperModel survival = WrapperModel.fitSurvival(x, time, event, options, points, run);
System.out.println(survival.eventCurves(test, Double.NaN, 0.95, 2).names());    // survival_mean (times x rows), rmst_mean, ...
WrapperModel risks = WrapperModel.fitCompetingRisks(x, time, cause, options, points, run);
WrapperOptions everyTime = WrapperOptions.builder().numTimePoints(0).build();    // a coarser grid needs at most one event per interval
WrapperModel recurrent = WrapperModel.fitRecurrent(x, eventTimes, endTime, options, everyTime, run);
Results expected = recurrent.recurrent(test, Arrays.copyOfRange(eventTimes, 150, n), Arrays.copyOfRange(endTime, 150, n), 0.95, 2);
assert expected.get("expected_mean").length == test.rows();                     // new rows need their histories
```

## 11. Zeros and positive values: hurdle models

```java
double[] amount = IntStream.range(0, 150).mapToDouble(i ->
        rng.nextDouble() < 1 / (1 + Math.exp(-2 * (2 * x1[i] - 1))) ? Math.exp(1 + x2[i] + 0.5 * rng.nextGaussian()) : 0).toArray();
WrapperModel hurdle = WrapperModel.fitHurdle(train, amount, options, WrapperOptions.defaults(), run);
Results h = hurdle.hurdle(test, 0.95, null, false, 2);                          // mean = E(y | x) with intervals, prob_zero, positive_mean
assert Arrays.stream(h.get("prob_zero")).allMatch(p -> 0 <= p && p <= 1);
```

## 12. A linear part, random intercepts, censored and ordinal responses, heteroskedastic noise

```java
ExtendedOptions parts = ExtendedOptions.builder().linearCovariates("x3").randomIntercepts("g").build();  // the trees split on neither
ExtendedModel mixed = ExtendedModel.fit(train, yTrain, options, parts, run);
Results at = mixed.predict(test, 0.95, false, run);                             // mean, lower, upper, prediction_lower, prediction_upper, sd_mean
double[] slope = mixed.linearPart().matrix("beta").columnMeans();               // of x3; random_intercepts are by mixed.groups()
System.out.println(mixed.groups() + " " + slope[0] + " " + mixed.trees().featureNames());
double[] logTime = Arrays.stream(time).map(Math::log).toArray();                // right censored: an accelerated failure time model
boolean[] censored = new boolean[n];
for (int i = 0; i < n; i++) {
    censored[i] = event[i] == 0;
}
ExtendedModel aft = ExtendedModel.fit(x, Response.numeric(logTime), options, ExtendedOptions.builder().censored(censored).build(), run);
Results curves = aft.aftSurvival(test, new double[] {5, 10, 20}, true, Double.NaN, 0.95, false, run);  // names as eventCurves()
ExtendedModel ordinal = ExtendedModel.fitOrdinal(train, level, List.of("low", "mid", "high"), options, ExtendedOptions.defaults(), run);
assert ordinal.classify(test, run).length == test.rows();                       // also ordinal.cutpoints() and class_probs of predict()
```

## 13. Bayesian causal forests

R's `bart_machine_bcf()`: a forest for the response and a smaller one, more strongly shrunk, for the effect of the treatment.

```java
BartOptions muOptions = BcfModel.defaultOptions().toBuilder().numTrees(50).seed(1).numChains(2).build();  // R's defaults, not those of a plain model
BcfModel bcf = BcfModel.fit(x, z, yObserved, muOptions, BcfOptions.defaults(), run);
System.out.print(bcf.summaryText());                                            // R's print()
Matrix estimates = bcf.results().matrix("estimates");                           // ATE, ATT, ATC by mean, sd, lower, upper
assert bcf.causalEffects(test, null, 0.95, run).get("cate_mean").length == test.rows() && estimates.get(0, 2) < estimates.get(0, 3);
```
