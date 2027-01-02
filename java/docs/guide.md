# bartMachine for Java: a guide

Every block of Java code in this guide is run by `docs/run_guide.py`, and the block of text after it is what it printed (with Java 25 on
Linux x86-64; see [TESTED.md](../TESTED.md)). The blocks are parts of one program, in this order.

## What BART is

Bayesian Additive Regression Trees (Chipman, George and McCulloch 2010) model a response as a sum of many small regression trees plus
noise. A prior keeps every tree weak, so that no single tree explains much, and the trees are fitted together by Markov chain Monte Carlo.
What comes out is not one fit but draws from the posterior distribution of the sum of trees: their average is the prediction, and their
spread says how sure the model is. BART finds nonlinear effects and interactions by itself, needs little tuning, and for classification
models the probability of a class with a probit link. bartMachine (Kapelner and Bleich 2016) is an implementation with missing values handled
inside the trees, variable selection and tests of the predictors. Its engine is written in C++; this package calls it.

## Installing

Java 22 or later. With Maven:

```xml
<dependency>
  <groupId>io.github.kapelner</groupId>
  <artifactId>bartmachine</artifactId>
  <version>2.4.0</version>
</dependency>
```

The jar holds the engine for Linux, macOS and Windows and unpacks the right one when it is first used. Start Java with
`--enable-native-access=ALL-UNNAMED` (with the jar on the module path: `--enable-native-access=io.github.kapelner.bartmachine`), since the
engine is native code. To use an engine that you compiled yourself, set the environment variable `BARTMACHINE_LIBRARY` to its file.

```java
System.out.println("engine " + Bart.engineVersion());
```

```text
engine 2.4.0
```

## A regression

The data of this guide are simulated (Friedman 1991): ten predictors between 0 and 1, of which five matter, and noise with standard
deviation 1.

```java
Random random = new Random(1);
int n = 300, p = 10;
double[][] columns = new double[p][n];
double[] y = new double[n];
for (int i = 0; i < n; i++) {
    for (int j = 0; j < p; j++) {
        columns[j][i] = random.nextDouble();
    }
    y[i] = 10 * Math.sin(Math.PI * columns[0][i] * columns[1][i]) + 20 * Math.pow(columns[2][i] - 0.5, 2) + 10 * columns[3][i]
            + 5 * columns[4][i] + random.nextGaussian();
}
// the first 200 rows to build the model, the last 100 to try it
DataTable.Builder training = DataTable.builder(), heldOut = DataTable.builder();
for (int j = 0; j < p; j++) {
    training.numbers("x" + (j + 1), Arrays.copyOfRange(columns[j], 0, 200));
    heldOut.numbers("x" + (j + 1), Arrays.copyOfRange(columns[j], 200, n));
}
DataTable x = training.build(), xNew = heldOut.build();
double[] yTrain = Arrays.copyOfRange(y, 0, 200), yNew = Arrays.copyOfRange(y, 200, n);
System.out.println(x);
```

```text
DataTable[200 rows, columns [x1, x2, x3, x4, x5, x6, x7, x8, x9, x10]]
```

A model needs the data, the response and its settings. The defaults of the settings are the engine's; here only the number of chains and a
seed are set, which make the result the same on every machine and for any number of threads.

```java
BartOptions options = BartOptions.builder().numChains(4).seed(1).build();
BartModel model = Bart.bartMachine(x, Response.numeric(yTrain), options);
System.out.println(model);

double[] predicted = model.predict(xNew);
System.out.printf("RMSE on the held-out rows: %.3f%n", Bart.regressionErrors(yNew, predicted).rmse());
```

```text
BartModel[regression, 50 trees, 1000 draws, 10 features]
RMSE on the held-out rows: 1.401
```

`summary()` gives the text of R's `summary(model)` and `print(model)`, line for line: the settings, how long the build took, the estimates of sigma^2,
R-hat, and how well the model fits its training data (`toString()` is the one line above). Optional arguments name the classes of a classification
model and set the probability of its confusion matrix.

`predict` gives the posterior mean. Two kinds of intervals come with it. A credible interval is for the expected response at a row, and says
how well the model knows it. A prediction interval is for a new response, with its noise, so it is wider.

```java
Intervals credible = model.calcCredibleIntervals(xNew, 0.95);
Intervals prediction = model.calcPredictionIntervals(xNew, 0.95);
int covered = 0;
for (int i = 0; i < yNew.length; i++) {
    covered += prediction.lower()[i] <= yNew[i] && yNew[i] <= prediction.upper()[i] ? 1 : 0;
}
System.out.printf("first held-out row: predicted %.2f, credible [%.2f, %.2f], prediction [%.2f, %.2f], observed %.2f%n", predicted[0],
        credible.lower()[0], credible.upper()[0], prediction.lower()[0], prediction.upper()[0], yNew[0]);
System.out.println(covered + " of 100 prediction intervals hold the observed response");
```

```text
first held-out row: predicted 7.29, credible [5.16, 9.94], prediction [4.52, 10.33], observed 10.08
95 of 100 prediction intervals hold the observed response
```

All draws are there too, a row per row of the data and a column per draw, and the draws of the error variance:

```java
Matrix draws = model.bartMachineGetPosterior(xNew);
System.out.println(draws + ", the first draws of the first row: "
        + Arrays.stream(draws.row(0)).limit(3).mapToObj(v -> String.format("%.3f", v)).collect(Collectors.joining(", ")));
System.out.printf("posterior mean of sigma: %.3f (the data were made with 1)%n",
        Bart.mean(Arrays.stream(model.getSigsqs()).map(Math::sqrt).toArray()));
```

```text
Matrix[100 x 1000], the first draws of the first row: 7.530, 6.871, 6.671
posterior mean of sigma: 0.857 (the data were made with 1)
```

### Did the chains converge?

`convergence()` compares the chains. R-hat near 1 (below 1.01, or 1.05 for a rough look) says that they agree; the effective sample sizes
say how many independent draws the correlated ones are worth.

```java
Convergence c = model.convergence();
System.out.printf("R-hat %.3f, effective sample size %.0f (bulk) and %.0f (tail) of %d draws%n", c.rhat(), c.essBulk(), c.essTail(),
        model.numDraws());
```

```text
R-hat 1.263, effective sample size 12 (bulk) and 52 (tail) of 1000 draws
```

`bartMachineConvergenceDiagnostics(x)` gives all of R's `bart_machine_convergence_diagnostics()`, with its printed text: the same for the number of leaves and for
the predictions at 50 training rows (a model does not keep its data, so they are given), and Geweke's z-scores of every chain:

```java
System.out.print(model.bartMachineConvergenceDiagnostics(x));
```

```text
bartMachine convergence diagnostics (rank-normalised split R-hat, bulk / tail ESS; Vehtari et al. 2021)
4 chains of 250 post burn-in draws each, all started from stumps
  sigsq        R-hat   1.263  ESS bulk      12  ESS tail      52  Geweke max|z|  8.36  <-- R-hat > 1.01  <-- Geweke |z| > 1.96
  num_leaves   R-hat   1.126  ESS bulk      25  ESS tail     103  Geweke max|z|  3.47  <-- R-hat > 1.01  <-- Geweke |z| > 1.96
  f(x) at 50 training rows (response scale; 4 chains of 250 draws):
    R-hat: median 1.154, max 1.506;  ESS bulk: min 8;  ESS tail: min 17
    50 of 50 rows with R-hat > 1.01: 98 (1.506), 127 (1.358), 172 (1.320), 21 (1.319), 159 (1.311), 38 (1.298), 123 (1.289), 147 (1.284), 74 (1.272), 131 (1.264), ...
    Geweke max|z|: median 3.97, max 9.08;  45 of 50 rows with |z| > 1.96
Geweke z (within each chain, mean of the first 10% vs the last 50% of the draws): 47 of 52 quantities with max|z| > 1.96 (with many chains and quantities some flags occur by chance).
WARNING: R-hat > 1.01: the chains do not agree. BART chains mix slowly, and a longer burn-in can predict better or worse:
  compare settings by their held-out error (k_fold_cv() or test data), not by R-hat.
```

Such numbers are common for BART, whose chains mix slowly: with 200 rows and the default burn-in of 250 iterations, the chains of sigma^2 have not
settled, and the four chains disagree. That is no reason by itself for a longer burn-in (`numBurnIn`), which can predict better or worse: compare settings by their error
on held-out data, which `summary(HeldOutData)` and `kFoldCv` give. Here a longer burn-in and keeping only every tenth draw (`thin`) bring R-hat down
somewhat, though it is still above 1.05, and the predictions change by about as much as the noise:

```java
BartOptions longer = options.toBuilder().numBurnIn(2000).thin(10).build();
try (BartModel settled = Bart.bartMachine(x, Response.numeric(yTrain), longer)) {
    Convergence s = settled.convergence();
    double[] again = settled.predict(xNew);
    double difference = 0;
    for (int i = 0; i < again.length; i++) {
        difference = Math.max(difference, Math.abs(again[i] - predicted[i]));
    }
    System.out.printf("burn-in 2000, every 10th draw: R-hat %.3f, effective sample size %.0f (bulk) and %.0f (tail)%n", s.rhat(), s.essBulk(),
            s.essTail());
    System.out.printf("largest change of a prediction: %.2f%n", difference);
}
```

```text
burn-in 2000, every 10th draw: R-hat 1.242, effective sample size 13 (bulk) and 73 (tail)
largest change of a prediction: 1.64
```

On data like these the level of sigma^2 also keeps falling as the chains run longer (to about half its true value after 5000 iterations), in
R's bartMachine just the same: it is the sampler's behaviour, not this package's. So check the diagnostics before you rely on intervals. The section "Length of the burn-in" of
the help of R's `bartMachine()` has more about this.

## Classification

A response with two classes makes a classification model. Its predictions are the probability of the second class in sorted order, or of
the one that `Response.classes(values, positive)` names.

```java
String[] label = new String[200];
for (int i = 0; i < 200; i++) {
    label[i] = yTrain[i] > 14 ? "high" : "low";
}
Response classes = Response.classes(label, "high");
BartModel classifier = Bart.bartMachine(x, classes, options);
double[] probability = classifier.predict(xNew);
double[] isHigh = Arrays.stream(yNew).map(v -> v > 14 ? 1 : 0).toArray();
int[][] counts = Bart.classificationErrors(isHigh, probability, 0.5).counts(); // [actual][predicted], 0 = "high"
int right = counts[0][0] + counts[1][1];
System.out.println(classifier.classLabels());
System.out.printf("P(high) of the first held-out row: %.3f; %d of 100 held-out rows are classified rightly%n", probability[0], right);
```

```text
ClassLabels[negative=low, positive=high]
P(high) of the first held-out row: 0.006; 88 of 100 held-out rows are classified rightly
```

## Missing values

`NaN` in numbers and `null` in factors are missing values. With `useMissingData`, a split sends them to the side that fits better, so rows
with missing values are used as they are and can be predicted (Kapelner and Bleich 2015). `missingIndicators` adds a feature per column
that says whether the value is missing, for when that carries information itself. Without `useMissingData`, missing values are an error.

```java
double[] x1WithHoles = Arrays.copyOfRange(columns[0], 0, 200);
String[] region = new String[200];
for (int i = 0; i < 200; i++) {
    region[i] = i % 17 == 0 ? null : List.of("north", "south", "west").get(i % 3);
    if (i % 10 == 0) {
        x1WithHoles[i] = Double.NaN;
    }
}
DataTable.Builder holes = DataTable.builder().numbers("x1", x1WithHoles).factor("region", region);
for (int j = 1; j < 5; j++) {
    holes.numbers("x" + (j + 1), Arrays.copyOfRange(columns[j], 0, 200));
}
DataTable xHoles = holes.build();
try {
    Bart.bartMachine(xHoles, Response.numeric(yTrain), options);
} catch (IllegalArgumentException e) {
    System.out.println("refused: " + e.getMessage());
}
BartOptions withMissing = options.toBuilder().useMissingData(true).missingIndicators(true).build();
try (BartModel m = Bart.bartMachine(xHoles, Response.numeric(yTrain), withMissing)) {
    System.out.println(m.featureNames());
    DataTable one = DataTable.builder().numbers("x1", new double[] {Double.NaN}).factor("region", new String[] {null})
            .numbers("x2", new double[] {0.5}).numbers("x3", new double[] {0.5}).numbers("x4", new double[] {0.5})
            .numbers("x5", new double[] {0.5}).build();
    System.out.printf("a row without x1 and region: %.3f%n", m.predict(one)[0]);
}
```

```text
refused: the data have missing values: set use_missing_data
[x1, x2, x3, x4, x5, region_north, region_south, region_west, M_x1, M_region_north, M_region_south, M_region_west]
a row without x1 and region: 14.747
```

A factor becomes an indicator per level (`region_north`, ...). Levels are sorted by the bytes of their UTF-8 text, as in every language of
bartMachine. A level in new data that the training data did not have is none of the known levels; that is not the same as a missing value.

## Which predictors matter

The inclusion proportions are the shares of the predictors among all splits of the model:

```java
double[] share = model.getVarPropsOverChain();
for (int j = 0; j < p; j++) {
    System.out.printf("%-4s %.3f%n", model.featureNames().get(j), share[j]);
}
```

```text
x1   0.295
x2   0.267
x3   0.135
x4   0.167
x5   0.116
x6   0.003
x7   0.002
x8   0.003
x9   0.003
x10  0.008
```

They vary from model to model. `Bart.investigateVarImportance` builds several models and gives the shares of each, and `Bart.varSelectionByPermute` asks
which shares are larger than they would be if the response had nothing to do with the predictors, by building models of a permuted response
(Bleich et al. 2014). Its three rules differ in how strict they are. R's defaults are 10 models to average, 100 permutations and 20 trees;
the numbers here are smaller to keep the guide fast.

```java
RunOptions run = RunOptions.defaults();
VariableSelection selection = Bart.varSelectionByPermute(x, Response.numeric(yTrain), options, new SelectionOptions(5, 40, 20, 0.05), run);
System.out.println("local:      " + selection.local());
System.out.println("global SE:  " + selection.globalSe());
System.out.println("global max: " + selection.globalMax());
```

```text
local:      [x1, x2, x3, x4]
global SE:  [x1, x2, x4]
global max: [x1, x2, x4]
```

`Bart.covImportanceTest` tests whether a group of columns helps to predict the response at all, by comparing the fit of the model with the fits
of models in which the rows of these columns are permuted:

```java
PermutationTest useless = Bart.covImportanceTest(x, Response.numeric(yTrain), options, List.of("x6", "x7", "x8", "x9", "x10"), 20, run);
PermutationTest useful = Bart.covImportanceTest(x, Response.numeric(yTrain), options, List.of("x4"), 20, run);
System.out.printf("x6 to x10: p = %.3f; x4: p = %.3f (the smallest possible with 20 permutations is %.3f)%n", useless.pValue(),
        useful.pValue(), 1.0 / 21);
```

```text
x6 to x10: p = 0.714; x4: p = 0.048 (the smallest possible with 20 permutations is 0.048)
```

## Cross-validation

`Bart.kFoldCv` predicts every row by models that did not see it, for every combination of the values of a grid, and gives the error
of each. Build the final model with the best settings.

```java
Grid grid = Grid.builder().k(2, 3, 5).numTrees(20, 50).build();
CrossValidation cv = Bart.kFoldCv(x, Response.numeric(yTrain), options, grid, 5, run);
for (int g = 0; g < grid.size(); g++) {
    BartOptions at = grid.at(g, options);
    System.out.printf("k = %.0f, %2d trees: RMSE %.3f%s%n", at.k().getAsDouble(), at.numTrees(), cv.errors()[g], g == cv.best() ? "  <- best" : "");
}
try (BartModel best = Bart.bartMachine(x, Response.numeric(yTrain), grid.at(cv.best(), options))) {
    System.out.println(best);
}
```

```text
k = 2, 20 trees: RMSE 1.524
k = 2, 50 trees: RMSE 1.527
k = 3, 20 trees: RMSE 1.614
k = 3, 50 trees: RMSE 1.408  <- best
k = 5, 20 trees: RMSE 1.567
k = 5, 50 trees: RMSE 1.440
BartModel[regression, 50 trees, 1000 draws, 10 features]
```

`Bart.bartMachineClassesCV`, R's `bartMachineCV()`, does both: it tries the settings and builds the model of all rows with the best one. Its `CvOptions` can also
search between the values given instead of trying them all (`search`), and `RunOptions.withVerbose` prints what R prints:

```java
CvOptions tries = CvOptions.builder().numTreesCvs(20, 50).kCvs(2, 3).nuQCvs(new double[] {3, 0.9}).kFolds(3).build();
try (CvFit<BartModel> tuned = Bart.bartMachineCV(x, Response.numeric(yTrain), options, tries, run.withVerbose(true))) {
    System.out.printf("RMSE %.3f with %d trees%n", tuned.cvStats().get("oos_error")[0], tuned.model().numTrees());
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
RMSE 1.528 with 50 trees
```

For classification the Brier score chooses, as in R, unless `lossFunction` names another error. For regression the RMSE does, or `Loss.LOG_DENSITY`,
minus the mean log predictive density of the held-out responses on the scale of y, which judges the whole predictive distribution, not only the mean.
`heteroskedasticCvs(false, true)` also tries models whose noise depends on the predictors, by that density unless another loss is given; if one of them is
chosen, `tuned.extended()` has it and `tuned.model()` is null. `Bart.varSelectionByPermuteCv` chooses among the three rules
of variable selection by cross-validation.

## Checking a fitted model

The RMSE says how large the errors are, not whether the intervals and probabilities are right. The checks of R 2.4.0 answer that and more, for every kind of model they make sense for.
`checkCalibration` predicts each fold of the training data by a model of the others, and tests whether the responses are spread as the predictive distributions say: large p-values and a
flat histogram speak for the model. The README lists all seven checks.

The tests but `coverage` are averages over the records: prediction intervals that are too wide for small predictions and too narrow for large
ones can pass them. `coverage` and the table `coverageByPrediction()` look at groups of records by the size of the prediction. If the 90% intervals do
not hold in each, fit a heteroskedastic model, whose intervals follow the noise.

```java
CheckOptions outOfFold = CheckOptions.builder().kFolds(5).seed(1).build();
try (ModelCheck check = model.checkCalibration(x, outOfFold, run)) {
    System.out.print(check);
    double[] inside = check.coverage().numbers("coverage");         // of the intervals of 1%, 2%, ..., 99%
    System.out.printf("%.3f of the responses are in their 95%% intervals%n", inside[94]);
    check.figure().savePng(Files.createTempFile("calibration", ".png"), 800, 700);  // the histogram and the coverage
}
```

```text
      test  statistic df    p_value   n
1 location -0.3303785 NA 0.74111397 200
2   spread -2.2368574 NA 0.02529566 200
3 skewness -0.5150721 NA 0.60650262 200
4  omnibus  5.3779804  3 0.14612165 200
5 coverage  2.7173913  3 0.43727991 200

share of the responses in the 90% prediction interval, by the size of the prediction:
  from   to  n coverage lower upper
  1.86 11.0 50     0.88 0.762 0.944
 11.01 14.7 50     0.94 0.838 0.979
 14.68 17.8 50     0.96 0.865 0.989
 17.85 25.9 50     0.90 0.786 0.957
0.945 of the responses are in their 95% intervals
```

## Partial dependence

How does the prediction depend on one predictor, averaged over the others? `pdPlot` sets the feature to each of some values in
all rows and averages the predictions, once per posterior draw, so the curve comes with its uncertainty. x3 enters the simulated response as
`20 (x3 - 0.5)^2`, a parabola with its lowest point at 0.5:

```java
double[] values = {0.1, 0.3, 0.5, 0.7, 0.9};
PartialDependence dependence = model.pdPlot(x, "x3", values);
double[] curve = dependence.averages().rowMeans();
for (int v = 0; v < values.length; v++) {
    System.out.printf("x3 = %.1f: %.2f%n", values[v], curve[v]);
}
```

```text
x3 = 0.1: 15.72
x3 = 0.3: 13.67
x3 = 0.5: 13.03
x3 = 0.7: 13.37
x3 = 0.9: 16.52
```

## Plots

The plots of the R package are drawn by the engine: `Plots` makes a `Figure`, which becomes a PNG file, a `BufferedImage` of any size, or a
description in JSON for programs that draw themselves.

```java
Path folder = Files.createTempDirectory("bartmachine-guide");
try (Figure fit = Plots.plotYVsYhat(model, x, yTrain, Plots.IntervalKind.PREDICTION, 0.95);
        Figure curveFigure = dependence.figure();
        Figure trace = Plots.plotConvergenceDiagnostics(model, "sigsqs").sigsqs();
        Figure rules = Plots.varSelectionByPermute(selection, 0)) {
    fit.savePng(folder.resolve("fit.png"), 800, 600);
    curveFigure.savePng(folder.resolve("x3.png"), 800, 600);
    java.awt.image.BufferedImage image = trace.toBufferedImage(800, 600);
    javax.imageio.ImageIO.write(image, "png", folder.resolve("sigsqs.png").toFile());
    System.out.println(image.getWidth() + " x " + image.getHeight() + " pixels; the description of the selection plot has "
            + (rules.json().split("\"layers\"", -1).length - 1) + " panels");
}
try (Stream<Path> files = Files.list(folder)) {
    System.out.println(files.map(f -> f.getFileName().toString()).sorted().toList());
}
```

```text
800 x 600 pixels; the description of the selection plot has 2 panels
[fit.png, sigsqs.png, x3.png]
```

`Plots` has the residual plots (`checkAssumptionErrorNormality`, `checkAssumptionHomoskedasticity`; the model's methods of the same names draw them with their tests), the four
plots of the sampler (`plotConvergenceDiagnostics`: `sigsqs`, `mhAcceptance`, `numNodes`, `treeDepths`), `plotYVsYhat`, `sigsqsHistogram`,
`investigateVarImportance`, `interactionInvestigator`, `rmseByNumTrees`, `covImportanceTest` and `varSelectionByPermute`; `pdPlot` of a model makes its own.

## Saving a model, and sharing it with other languages

`bartMachineSave` writes a file that the packages of bartMachine for every language read (Python, R through `bart_machine_import()`, C#, PHP, Swift,
...), and that gives the same predictions there, to the last bit. The file holds the trees, not the training data. It has the names
of the classes of a classification model. The record of the sampler,
of which `Plots.plotConvergenceDiagnostics` draws sigma^2 and the acceptance, is not in the file. `bartMachineSave(file, 1)` and `toBytes(1)` write version 1 of the file, the
layout of bartMachine 2.2, for programs that read only that; it has no names of classes: give them to `withClassLabels` after loading.

```java
Path file = folder.resolve("model.bart");
model.bartMachineSave(file);
try (BartModel loaded = (BartModel) Bart.bartMachineLoad(file)) {
    System.out.println(Files.size(file) + " bytes; the same predictions: " + Arrays.equals(loaded.predict(xNew), predicted));
}
byte[] bytes = classifier.toBytes();
try (BartModel loaded = BartModel.fromBytes(bytes)) {
    System.out.println(loaded.classLabels() + " -> " + loaded.predictClass(xNew, 0.5)[0]);
}
```

```text
1297165 bytes; the same predictions: true
ClassLabels[negative=low, positive=high] -> low
```

## The models built on the fits: causal effects, survival, recurrent events, hurdle, counts

`WrapperModel` holds the models of bartMachine 2.3.0 that are built on BART fits, as R's `bart_machine_causal()`,
`bart_machine_survival()`, `bart_machine_competing_risks()`, `bart_machine_recurrent()`, `bart_machine_hurdle()` and `bart_machine_count()`:
`Bart.bartMachineCausal`, `bartMachineSurvival`, `bartMachineCompetingRisks`, `bartMachineRecurrent`, `bartMachineHurdle` and `bartMachineCount`. Each takes the covariates as a `DataTable`, its responses, the
`BartOptions` of its fits and a `WrapperOptions` (the propensity score, the overlap rule, the grid of times, the log scale of a hurdle
model, ...; the defaults are the engine's). Results are `Results`: arrays of numbers by R's names, vectors as `double[]` and matrices as
`Matrix`; `bart.h` lists every name. `summaryValues()` is what R's `print()` and `$estimates` show and `summary()` the text of
R's `print()`, line for line; `fitResults()` is what only fitting gives.

A causal model of a treatment `z` that helps more when `w1` is large:

```java
int nc = 300;
double[] w1 = new double[nc], w2 = new double[nc], z = new double[nc], outcome = new double[nc];
Random causalRandom = new Random(2);
for (int i = 0; i < nc; i++) {
    w1[i] = causalRandom.nextDouble();
    w2[i] = causalRandom.nextDouble();
    z[i] = causalRandom.nextDouble() < 0.3 + 0.4 * w1[i] ? 1 : 0;
    outcome[i] = 2 * w2[i] + z[i] * (1 + w1[i]) + 0.3 * causalRandom.nextGaussian();
}
DataTable w = DataTable.builder().numbers("w1", w1).numbers("w2", w2).build();
BartOptions small = BartOptions.builder().numTrees(50).numChains(2).seed(7).build();
WrapperModel causal = Bart.bartMachineCausal(w, z, outcome, small, WrapperOptions.defaults(), RunOptions.threads(2));
System.out.println(causal);
Matrix estimates = causal.summaryValues().matrix("estimates"); // ATE, ATT, ATC by mean, sd, lower, upper
for (int i = 0; i < 3; i++) {
    System.out.printf("%s %.3f [%.3f, %.3f]%n", List.of("ATE", "ATT", "ATC").get(i), estimates.get(i, 0), estimates.get(i, 2),
            estimates.get(i, 3));
}
DataTable two = DataTable.builder().numbers("w1", new double[] {0.1, 0.9}).numbers("w2", new double[] {0.5, 0.5}).build();
Results effects = causal.predictCausal(two, null, 0.95, 2);
System.out.printf("CATE at w1 = 0.1 and 0.9: %.3f %.3f%n", effects.get("cate_mean")[0], effects.get("cate_mean")[1]);
```

```text
WrapperModel[causal, forests [outcome, propensity], 1000 draws, 2 features]
ATE 1.550 [1.470, 1.628]
ATT 1.613 [1.522, 1.696]
ATC 1.483 [1.397, 1.572]
CATE at w1 = 0.1 and 0.9: 1.225 1.989
```

A survival model on a grid of 10 times; `predictSurvival` gives the curves, the restricted mean survival time and the median survival time
(infinite where a curve stays above 1/2), and `bartMachineHazardRatio` compares the hazards of two sets of rows:

```java
double[] time = new double[nc];
int[] event = new int[nc];
for (int i = 0; i < nc; i++) {
    time[i] = -Math.log(causalRandom.nextDouble()) / Math.exp(w1[i]) + 0.01;
    event[i] = causalRandom.nextDouble() < 0.7 ? 1 : 0;
}
try (WrapperModel survival = Bart.bartMachineSurvival(w, time, event, small, WrapperOptions.builder().numTimePoints(10).build(),
        RunOptions.threads(2))) {
    Results curves = survival.predictSurvival(two, Double.NaN, 0.95, 2);
    System.out.println(curves.names().size() + " results, such as " + curves.names().subList(0, 4));
    Matrix s = curves.matrix("survival_mean"); // times x rows
    System.out.printf("S(t) at the last of %d times: %.3f and %.3f; RMST %.3f and %.3f%n", s.rows(), s.get(s.rows() - 1, 0),
            s.get(s.rows() - 1, 1), curves.get("rmst_mean")[0], curves.get("rmst_mean")[1]);
    DataTable high = DataTable.builder().numbers("w1", new double[] {0.9}).numbers("w2", new double[] {0.5}).build();
    DataTable low = DataTable.builder().numbers("w1", new double[] {0.1}).numbers("w2", new double[] {0.5}).build();
    double[] ratio = survival.bartMachineHazardRatio(high, low, 1, 0.95, 2).get("mean");
    System.out.printf("hazard ratio of w1 = 0.9 to 0.1, over all times: %.3f%n", ratio[ratio.length - 1]);
}
```

```text
24 results, such as [times, survival_mean, survival_lower, survival_upper]
S(t) at the last of 10 times: 0.167 and 0.047; RMST 1.747 and 0.885
hazard ratio of w1 = 0.9 to 0.1, over all times: 1.665
```

`bartMachineRecurrent` takes the event times of every subject as a `double[][]`, `bartMachineCompetingRisks` event codes 1, 2, ... (0 for censoring),
`bartMachineHurdle` a response with many zeros, and `bartMachineCount` counts, Poisson or negative binomial, with the exposures of the rows
(`WrapperOptions.Builder.family` and `exposure`); `predictCount` gives the expected count, the prediction interval of a new count and the probability that it is 0.
These models are saved as version 3 of the model file, which R's `bart_machine_load()` and every
other package read. `Bart.bartMachineLoad` reads a file of any kind and returns a `SavedModel`, whose five classes a `switch` tells apart.

```java
Path causalFile = folder.resolve("causal.bart");
causal.bartMachineSave(causalFile);
causal.close();
switch (Bart.bartMachineLoad(causalFile)) {
    case BartModel plain -> System.out.println("a plain model");
    case MulticlassModel multiclass -> System.out.println("a model of classes " + multiclass.classLabels());
    case ExtendedModel extended -> System.out.println("a model with more than trees");
    case BcfModel bcf -> System.out.println("a causal forest");
    case WrapperModel loaded -> {
        System.out.println(loaded.kind().label() + ", forests " + loaded.roles() + ", fit results after loading: " + loaded.fitResults().names());
        System.out.printf("CATE at w1 = 0.9 again: %.3f%n", loaded.predictCausal(two, null, 0.95, 2).get("cate_mean")[1]);
        loaded.close();
    }
}
```

```text
causal, forests [outcome, propensity], fit results after loading: []
CATE at w1 = 0.9 again: 1.989
```

## Three or more classes

A response of more than two classes makes a `MulticlassModel`, as a factor of more than two levels does in R's `bartMachine()`:
`Bart.bartMachineClasses` makes one, and so does `Bart.bartMachineMulticlass`, which also takes a `MulticlassOptions` (the method: `PROBIT_INDEPENDENT`, R's
default, `SEQUENTIAL`, `PROBIT` or `LOGIT`, multinomial logistic regression, and its settings). The file of such a model holds its class labels.

```java
String[] labels = new String[nc];
for (int i = 0; i < nc; i++) {
    double score = w1[i] + 0.5 * w2[i];
    labels[i] = score < 0.5 ? "low" : score < 0.9 ? "mid" : "high";
}
try (SavedModel fitted = Bart.bartMachineClasses(w, Response.classes(labels), small, RunOptions.threads(2))) {
    MulticlassModel multi = (MulticlassModel) fitted;
    System.out.println(multi.method() + ", classes " + multi.classLabels());
    Matrix probs = multi.predict(two, 2); // a row per row, a column per class
    System.out.printf("P(high | w1 = 0.9) = %.3f; classes of the two rows: %s%n", probs.get(1, 0), String.join(", ", multi.predictClass(two, 2)));
    System.out.printf("in-sample misclassified: %.3f%n", multi.fitResults().scalar("misclassified"));
    multi.bartMachineSave(folder.resolve("multi.bart"));
    System.out.println(((MulticlassModel) Bart.bartMachineLoad(folder.resolve("multi.bart"))).classLabels());
}
```

```text
PROBIT_INDEPENDENT, classes [high, low, mid]
P(high | w1 = 0.9) = 0.981; classes of the two rows: low, high
in-sample misclassified: 0.047
[high, low, mid]
```

## Speed, threads and memory

- The chains run in parallel, at most one per thread, so `numChains` should be the number of threads you have. Every chain has its own
  burn-in. `RunOptions.threads(n)` and the `numThreads` arguments limit the threads; the default is one per processor.
- With `seed` and `numChains` set, the result does not depend on the number of threads. With `numChains` 0 (the default) there is one chain
  per thread, so the result depends on the machine.
- A model lives outside the Java heap. `close()` (or try-with-resources) frees it at once; otherwise the garbage collector does, late.
- Interrupting the thread (`Thread.interrupt()`, `Future.cancel(true)`) stops any call within about 0.1 seconds with a
  `BartInterruptedException`. A `Progress` function is told how far a call is, and can stop it too.

```java
try (BartModel one = Bart.bartMachine(x, Response.numeric(yTrain), options, RunOptions.threads(1));
        BartModel four = Bart.bartMachine(x, Response.numeric(yTrain), options, RunOptions.threads(4))) {
    System.out.println("1 and 4 threads give the same model: " + Arrays.equals(one.toBytes(), four.toBytes()));
}
model.close();
classifier.close();
```

```text
1 and 4 threads give the same model: true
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
