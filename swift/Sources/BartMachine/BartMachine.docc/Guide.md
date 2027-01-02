# A guide to BartMachine

A worked regression with intervals and checks of convergence, classification, missing values, variable selection, cross-validation, partial
dependence, plots, saving models, threads and cancellation.

## Overview

Every block of Swift in this guide is run by `Scripts/run_guide.py`, and the block of text after it is what it printed (with Swift 6.1 on
Linux x86-64; see TESTED.md). The blocks are parts of one program, in this order, which starts with `import BartMachine` and
`import Foundation`.

### What BART is

Bayesian Additive Regression Trees (Chipman, George and McCulloch 2010) model a response as a sum of many small regression trees plus
noise. A prior keeps every tree weak, so that no single tree explains much, and the trees are fitted together by Markov chain Monte Carlo.
What comes out is not one fit but draws from the posterior distribution of the sum of trees: their average is the prediction, and their
spread says how sure the model is. BART finds nonlinear effects and interactions by itself, needs little tuning, and for classification
models the probability of a class with a probit link. bartMachine (Kapelner and Bleich 2016) is an implementation with missing values handled
inside the trees, variable selection and tests of the predictors. Its engine is written in C++; this package calls it.

### Installing

Add the package to the dependencies of yours, and `BartMachine` to those of your target; the README says how the engine comes with it.

```swift
print("engine \(Bart.engineVersion)")
```

```text
engine 2.4.0
```

## A regression

The data of this guide are simulated (Friedman 1991): ten predictors between 0 and 1, of which five matter, and noise with standard
deviation 1. Swift's own random numbers cannot be seeded, so a small generator is written out.

```swift
struct Generator {
    var state: UInt64 = 1
    mutating func uniform() -> Double { // SplitMix64
        state &+= 0x9E3779B97F4A7C15
        var z = state
        z = (z ^ (z >> 30)) &* 0xBF58476D1CE4E5B9
        z = (z ^ (z >> 27)) &* 0x94D049BB133111EB
        return Double((z ^ (z >> 31)) >> 11) / 9007199254740992
    }
}
var generator = Generator()
let n = 300, p = 10
var columns = [[Double]](repeating: [], count: p)
var y: [Double] = []
for _ in 0..<n {
    let row = (0..<p).map { _ in generator.uniform() }
    for j in 0..<p {
        columns[j].append(row[j])
    }
    // a normal deviate from two uniform ones
    let noise = (-2 * log(1 - generator.uniform())).squareRoot() * cos(2 * Double.pi * generator.uniform())
    y.append(10 * sin(Double.pi * row[0] * row[1]) + 20 * (row[2] - 0.5) * (row[2] - 0.5) + 10 * row[3] + 5 * row[4] + noise)
}
// the first 200 rows to build the model, the last 100 to try it
var x = DataTable(), xNew = DataTable()
for j in 0..<p {
    try x.append("x\(j + 1)", numbers: Array(columns[j][..<200]))
    try xNew.append("x\(j + 1)", numbers: Array(columns[j][200...]))
}
let yTrain = Array(y[..<200]), yNew = Array(y[200...])
print("\(x.rowCount) rows, columns \(x.names.joined(separator: ", "))")
```

```text
200 rows, columns x1, x2, x3, x4, x5, x6, x7, x8, x9, x10
```

A model needs the data, the response and its settings. The defaults of the settings are the engine's; here only the number of chains and a
seed are set, which make the result the same on every machine and for any number of threads.

```swift
var options = BartOptions()
options.numChains = 4
options.seed = 1
let model = try Bart.bartMachine(x, .numeric(yTrain), options: options)
print(model)

func text(_ value: Double, _ digits: Int = 3) -> String { String(format: "%.\(digits)f", value) }
let predicted = try model.predict(xNew)
print("RMSE on the held-out rows: \(text(try Bart.regressionErrors(yNew, predicted).rmse))")
```

```text
BartModel(regression, 50 trees, 1000 draws, 10 features)
RMSE on the held-out rows: 1.475
```

`summary()` gives the text of R's `summary(model)` and `print(model)`, line for line: the settings, how long the build took, the estimates of σ²,
R-hat, and how well the model fits its training data (`print(model)` is the one line above). Optional arguments name the classes of a classification
model and set the probability of its confusion matrix.

`predict` gives the posterior mean. Two kinds of intervals come with it. A credible interval is for the expected response at a row, and says
how well the model knows it. A prediction interval is for a new response, with its noise, so it is wider.

```swift
let credible = try model.calcCredibleIntervals(xNew, confLevel: 0.95)
let prediction = try model.calcPredictionIntervals(xNew, confLevel: 0.95)
let covered = (0..<100).filter { prediction.lower[$0] <= yNew[$0] && yNew[$0] <= prediction.upper[$0] }.count
print("first held-out row: predicted \(text(predicted[0], 2)), credible [\(text(credible.lower[0], 2)), \(text(credible.upper[0], 2))], "
    + "prediction [\(text(prediction.lower[0], 2)), \(text(prediction.upper[0], 2))], observed \(text(yNew[0], 2))")
print("\(covered) of 100 prediction intervals hold the observed response")
```

```text
first held-out row: predicted 7.86, credible [6.05, 9.63], prediction [5.23, 10.48], observed 9.40
94 of 100 prediction intervals hold the observed response
```

All draws are there too, as a ``Matrix`` with a row per row of the data and a column per draw, and the draws of the error variance:

```swift
let draws = try model.bartMachineGetPosterior(xNew)
print("\(draws.rowCount) x \(draws.columnCount), the first draws of the first row: \(draws.row(0).prefix(3).map { text($0) }.joined(separator: ", "))")
let sigma = Bart.mean(try model.getSigsqs().map { $0.squareRoot() })
print("posterior mean of sigma: \(text(sigma)) (the data were made with 1)")
```

```text
100 x 1000, the first draws of the first row: 6.528, 7.598, 7.695
posterior mean of sigma: 0.939 (the data were made with 1)
```

### Did the chains converge?

``BartModel/convergence()`` compares the chains. R-hat near 1 (below 1.01, or 1.05 for a rough look) says that they agree; the effective
sample sizes say how many independent draws the correlated ones are worth.

```swift
let c = try model.convergence()
print("R-hat \(text(c.rhat)), effective sample size \(text(c.essBulk, 0)) (bulk) and \(text(c.essTail, 0)) (tail) of \(model.numDraws) draws")
```

```text
R-hat 1.466, effective sample size 8 (bulk) and 22 (tail) of 1000 draws
```

`bartMachineConvergenceDiagnostics(training: x)` gives all of R's `bart_machine_convergence_diagnostics()`, with its printed text: the same for the number of leaves and for
the predictions at 50 training rows (a model does not keep its data, so they are given), and Geweke's z-scores of every chain:

```swift
print(try model.bartMachineConvergenceDiagnostics(training: x), terminator: "")
```

```text
bartMachine convergence diagnostics (rank-normalised split R-hat, bulk / tail ESS; Vehtari et al. 2021)
4 chains of 250 post burn-in draws each, all started from stumps
  sigsq        R-hat   1.466  ESS bulk       8  ESS tail      22  Geweke max|z|  4.64  <-- R-hat > 1.01  <-- Geweke |z| > 1.96
  num_leaves   R-hat   1.170  ESS bulk      17  ESS tail      38  Geweke max|z|  2.32  <-- R-hat > 1.01  <-- Geweke |z| > 1.96
  f(x) at 50 training rows (response scale; 4 chains of 250 draws):
    R-hat: median 1.180, max 1.413;  ESS bulk: min 9;  ESS tail: min 19
    50 of 50 rows with R-hat > 1.01: 66 (1.413), 13 (1.337), 54 (1.330), 82 (1.330), 94 (1.320), 1 (1.291), 172 (1.280), 98 (1.278), 168 (1.274), 143 (1.271), ...
    Geweke max|z|: median 3.86, max 10.47;  47 of 50 rows with |z| > 1.96
Geweke z (within each chain, mean of the first 10% vs the last 50% of the draws): 49 of 52 quantities with max|z| > 1.96 (with many chains and quantities some flags occur by chance).
WARNING: R-hat > 1.01: the chains do not agree. BART chains mix slowly, and a longer burn-in can predict better or worse:
  compare settings by their held-out error (k_fold_cv() or test data), not by R-hat.
```

Such numbers are common for BART, whose chains mix slowly: with 200 rows and the default burn-in of 250 iterations, the chains of sigma^2 have not
settled, and the four chains disagree. That is no reason by itself for a longer burn-in (``BartOptions/numBurnIn``), which can predict better or worse: compare settings
by their error on held-out data, which `summary(test:)` and `kFoldCv` give. Here a longer burn-in and keeping only every tenth draw (``BartOptions/thin``) bring
R-hat down somewhat, though it is still above 1.05, and the predictions change by about as much as the noise:

```swift
var longer = options
longer.numBurnIn = 2000
longer.thin = 10
let settled = try Bart.bartMachine(x, .numeric(yTrain), options: longer)
let s = try settled.convergence()
let difference = zip(try settled.predict(xNew), predicted).map { abs($0 - $1) }.max()!
print("burn-in 2000, every 10th draw: R-hat \(text(s.rhat)), effective sample size \(text(s.essBulk, 0)) (bulk) and \(text(s.essTail, 0)) (tail)")
print("largest change of a prediction: \(text(difference, 2))")
```

```text
burn-in 2000, every 10th draw: R-hat 1.330, effective sample size 11 (bulk) and 40 (tail)
largest change of a prediction: 1.72
```

On data like these the level of sigma^2 also keeps falling as the chains run longer (to about half its true value after 5000 iterations), in
R's bartMachine just the same: it is the sampler's behaviour, not this package's. So check the diagnostics before you rely on intervals. The
section "Length of the burn-in" of the help of R's `bartMachine()` has more about this.

## Classification

A response with two classes makes a classification model. Its predictions are the probability of the second class in sorted order, or of
the one that `Response.classes(_:positive:)` names.

```swift
let classes = try Response.classes(yTrain.map { $0 > 14 ? "high" : "low" }, positive: "high")
let classifier = try Bart.bartMachine(x, classes, options: options)
let probability = try classifier.predict(xNew)
let classCounts = try Bart.classificationErrors(yNew.map { $0 > 14 ? 1 : 0 }, probability).counts // [actual][predicted], 0 = "high"
let right = classCounts[0][0] + classCounts[1][1]
print(classifier.classLabels!)
print("P(high) of the first held-out row: \(text(probability[0])); \(right) of 100 held-out rows are classified rightly")
```

```text
ClassLabels(negative: "low", positive: "high")
P(high) of the first held-out row: 0.006; 89 of 100 held-out rows are classified rightly
```

## Missing values

`Double.nan` and `nil` are missing values. With ``BartOptions/useMissingData``, a split sends them to the side that fits better, so rows with
missing values are used as they are and can be predicted (Kapelner and Bleich 2015). ``BartOptions/missingIndicators`` adds a feature per
column that says whether the value is missing, for when that carries information itself. Without `useMissingData`, missing values are an
error.

```swift
var xHoles = DataTable()
try xHoles.append("x1", numbers: (0..<200).map { $0 % 10 == 0 ? nil : columns[0][$0] } as [Double?])
try xHoles.append("region", factor: (0..<200).map { $0 % 17 == 0 ? nil : ["north", "south", "west"][$0 % 3] })
for j in 1..<5 {
    try xHoles.append("x\(j + 1)", numbers: Array(columns[j][..<200]))
}
do {
    _ = try Bart.bartMachine(xHoles, .numeric(yTrain), options: options)
} catch {
    print("refused: \(error)")
}
var withMissing = options
withMissing.useMissingData = true
withMissing.missingIndicators = true
let m = try Bart.bartMachine(xHoles, .numeric(yTrain), options: withMissing)
print(m.featureNames.joined(separator: ", "))
var one = DataTable()
try one.append("x1", numbers: [Double.nan])
try one.append("region", factor: [nil])
for j in 2...5 {
    try one.append("x\(j)", numbers: [0.5])
}
print("a row without x1 and region: \(text(try m.predict(one)[0]))")
```

```text
refused: the data have missing values: set use_missing_data
x1, x2, x3, x4, x5, region_north, region_south, region_west, M_x1, M_region_north, M_region_south, M_region_west
a row without x1 and region: 16.569
```

A factor becomes an indicator per level (`region_north`, ...). Levels are sorted by the bytes of their UTF-8 text, as in every language of
bartMachine. A level in new data that the training data did not have is none of the known levels; that is not the same as a missing value.

## Which predictors matter

The inclusion proportions are the shares of the predictors among all splits of the model:

```swift
for (feature, share) in zip(model.featureNames, try model.getVarPropsOverChain()) {
    print(feature.padding(toLength: 4, withPad: " ", startingAt: 0), text(share))
}
```

```text
x1   0.288
x2   0.298
x3   0.122
x4   0.149
x5   0.082
x6   0.019
x7   0.005
x8   0.013
x9   0.015
x10  0.008
```

They vary from model to model. `Bart.investigateVarImportance` builds several models and gives the shares of each, and `Bart.varSelectionByPermute` asks
which shares are larger than they would be if the response had nothing to do with the predictors, by building models of a permuted response
(Bleich et al. 2014). Its three rules differ in how strict they are. R's defaults are 10 models to average, 100 permutations and 20 trees;
the numbers here are smaller to keep the guide fast.

```swift
let selection = try Bart.varSelectionByPermute(x, .numeric(yTrain), options: options, numReplicates: 5, numPermutations: 40, numTrees: 20, alpha: 0.05)
print("local:      \(selection.local.joined(separator: ", "))")
print("global SE:  \(selection.globalSe.joined(separator: ", "))")
print("global max: \(selection.globalMax.joined(separator: ", "))")
```

```text
local:      x1, x2, x3, x4
global SE:  x1, x2, x3, x4
global max: x1, x2, x3, x4
```

`Bart.covImportanceTest` tests whether a group of columns helps to predict the response at all, by comparing the fit of the model with the fits
of models in which the rows of these columns are permuted:

```swift
let useless = try Bart.covImportanceTest(x, .numeric(yTrain), options: options, covariates: ["x6", "x7", "x8", "x9", "x10"], numPermutations: 20)
let useful = try Bart.covImportanceTest(x, .numeric(yTrain), options: options, covariates: ["x4"], numPermutations: 20)
print("x6 to x10: p = \(text(useless.pValue)); x4: p = \(text(useful.pValue)) (the smallest possible with 20 permutations is \(text(1.0 / 21)))")
```

```text
x6 to x10: p = 0.381; x4: p = 0.048 (the smallest possible with 20 permutations is 0.048)
```

## Cross-validation

`Bart.kFoldCv` predicts every row by models that did not see it, for every combination of the values of a ``Grid``, and gives the error
of each. Build the final model with the best settings.

```swift
let cv = try Bart.kFoldCv(x, .numeric(yTrain), options: options, grid: Grid(k: [2, 3, 5], numTrees: [20, 50]), kFolds: 5)
for (g, at) in cv.points.enumerated() {
    print("k = \(Int(at.k!)), \(at.numTrees) trees: RMSE \(text(cv.errors[g]))\(g == cv.best ? "  <- best" : "")")
}
let best = try Bart.bartMachine(x, .numeric(yTrain), options: cv.points[cv.best])
print(best)
```

```text
k = 2, 20 trees: RMSE 1.640
k = 2, 50 trees: RMSE 1.567
k = 3, 20 trees: RMSE 1.518
k = 3, 50 trees: RMSE 1.507  <- best
k = 5, 20 trees: RMSE 1.785
k = 5, 50 trees: RMSE 1.554
BartModel(regression, 50 trees, 1000 draws, 10 features)
```

`Bart.bartMachineCV`, R's `bartMachineCV()`, does both: it tries the settings and builds the model of all rows with the best one. Its ``CvOptions`` can
also search between the values given instead of trying them all (`search`), and `verbose` prints what R prints:

```swift
var tries = CvOptions()
(tries.numTreesCvs, tries.kCvs, tries.nuQCvs, tries.kFolds) = ([20, 50], [2, 3], [(nu: 3, q: 0.9)], 3)
let tuned = try Bart.bartMachineCV(x, .numeric(yTrain), options: options, cvOptions: tries, run: RunOptions(verbose: true))
print("RMSE \(text(try tuned.cvStats.vector("oos_error")[0])) with \(tuned.model.numTrees) trees")
```

```text
  bartMachine CV try: k: 2 nu, q: 3, 0.9 m: 20 
  bartMachine CV try: k: 2 nu, q: 3, 0.9 m: 50 
  bartMachine CV try: k: 3 nu, q: 3, 0.9 m: 20 
  bartMachine CV try: k: 3 nu, q: 3, 0.9 m: 50 
  bartMachine CV win: k: 3 nu, q: 3, 0.9 m: 50 
bartMachine initializing with 50 trees...
bartMachine vars checked...
bartMachine factors created...
bartMachine before preprocess...
bartMachine after preprocess... 10 total features...
bartMachine sigsq estimated...
Now building bartMachine for regression...
RMSE 1.704 with 50 trees
```

For classification the Brier score chooses, as in R, unless `lossFunction` names another error. `Bart.varSelectionByPermuteCv` chooses among the three rules of
variable selection by cross-validation.

## Checking a fitted model

The RMSE says how large the errors are, not whether the intervals and probabilities are right. The checks of R 2.4.0 answer that and more, for every kind of model they make sense for.
`checkCalibration` predicts each fold of the training data by a model of the others, and tests whether the responses are spread as the predictive distributions say: large p-values and a
flat histogram speak for the model. The README lists all seven checks.

The tests but `coverage` are averages over the records: prediction intervals that are too wide for small predictions and too narrow for large
ones can pass them. `coverage` and the table `coverageByPrediction` look at groups of records by the size of the prediction. If the 90% intervals do
not hold in each, fit a heteroskedastic model, whose intervals follow the noise.

```swift
let calibration = try model.checkCalibration(training: x, kFolds: 5, seed: 1)
print(calibration, terminator: "")
let inside = try calibration.coverage!.numbers("coverage")          // of the intervals of 1%, 2%, ..., 99%
print(String(format: "%.3f of the responses are in their 95%% intervals", inside[94]))
let histogram = try calibration.figure!.png(width: 800, height: 700)   // the histogram and the coverage
```

```text
      test   statistic df    p_value   n
1 location  0.09063384 NA 0.92778354 200
2   spread -1.90187310 NA 0.05718775 200
3 skewness -2.36762828 NA 0.01790251 200
4  omnibus  9.23099947  3 0.02637217 200
5 coverage  3.17460317  3 0.36548029 200

share of the responses in the 90% prediction interval, by the size of the prediction:
  from   to  n coverage lower upper
  1.63 11.2 50     0.96 0.865 0.989
 11.29 14.1 50     0.92 0.812 0.968
 14.14 18.1 50     0.86 0.738 0.930
 18.22 25.8 50     0.90 0.786 0.957
0.950 of the responses are in their 95% intervals
```

Here the tests of the skewness and of the three together have p-values below 0.05: these responses are a little more lopsided than the model says, although the 95% intervals hold
their share.

## Partial dependence

How does the prediction depend on one predictor, averaged over the others? `pdPlot` sets the feature to each of some values in
all rows and averages the predictions, once per posterior draw, so the curve comes with its uncertainty; `figure` of the result is R's plot of it. x3 enters the simulated response as
`20 (x3 - 0.5)^2`, a parabola with its lowest point at 0.5:

```swift
let values = [0.1, 0.3, 0.5, 0.7, 0.9]
let dependence = try model.pdPlot(x, j: "x3", values: values)
for (value, average) in zip(values, dependence.averages.rowMeans) {
    print("x3 = \(text(value, 1)): \(text(average, 2))")
}
```

```text
x3 = 0.1: 15.62
x3 = 0.3: 13.22
x3 = 0.5: 12.87
x3 = 0.7: 13.20
x3 = 0.9: 16.19
```

## Plots

The plots of the R package are drawn by the engine: ``Plots`` makes a ``Figure``, which becomes PNG data, a ``BartImage`` of any size (with
`cgImage` on Apple platforms, for `NSImage`, `UIImage` and SwiftUI), or a description in JSON for programs that draw themselves, with Swift
Charts for example.

```swift
let folder = FileManager.default.temporaryDirectory.appendingPathComponent("bartmachine-guide-\(UUID().uuidString)")
try FileManager.default.createDirectory(at: folder, withIntermediateDirectories: true)
try Plots.plotYVsYhat(model, data: x, y: yTrain, intervals: .prediction).png(width: 800, height: 600).write(to: folder.appendingPathComponent("fit.png"))
try dependence.figure!.png(width: 800, height: 600)
    .write(to: folder.appendingPathComponent("x3.png"))
let image = try Plots.plotConvergenceDiagnostics(model).sigsqs!.image(width: 800, height: 600)
let json = try Plots.varSelectionByPermute(selection).json()
let panels = (try JSONSerialization.jsonObject(with: Data(json.utf8)) as! [String: Any])["panels"] as! [Any]
print("\(image.width) x \(image.height) pixels, \(image.rgba.count) bytes; the description of the selection plot has \(panels.count) panels")
print(try FileManager.default.contentsOfDirectory(atPath: folder.path).sorted().joined(separator: ", "))
```

```text
800 x 600 pixels, 1920000 bytes; the description of the selection plot has 2 panels
fit.png, x3.png
```

``Plots`` has the residual plots, the four plots of the sampler (`plotConvergenceDiagnostics`), `plotYVsYhat`,
`sigsqsHistogram`, `investigateVarImportance`, `interactionInvestigator`, `rmseByNumTrees`, `covImportanceTest` and `varSelectionByPermute`;
that of the partial dependence is the `figure` of `pdPlot`.

## Saving a model, and sharing it with other languages

`bartMachineSave(to:)` writes a file that the packages of bartMachine for every language read (Python, R through `bart_machine_load()`, Java, C#,
PHP, ...), and that gives the same predictions there, to the last bit. The file holds the trees, not the training data. It has the
names of the classes of a classification model (``BartModel/classLabels``). The record of the sampler,
which `Plots.plotConvergenceDiagnostics` draws, is not in the file. `bartMachineSave(to:version: 1)` and `serialized(version: 1)` write version 1 of
the file, the layout of bartMachine 2.2, for programs that read only that; it has no names of classes: give them when loading.

```swift
let file = folder.appendingPathComponent("model.bart")
try model.bartMachineSave(to: file)
let loaded = try BartModel(contentsOf: file)
let size = try FileManager.default.attributesOfItem(atPath: file.path)[.size] as! Int
print("\(size) bytes; the same predictions: \(try loaded.predict(xNew) == predicted)")
let bytes = try classifier.serialized()
let named = try BartModel(serialized: bytes)
print("\(named.classLabels!) -> \(try named.predictClass(xNew)[0])")
```

```text
1310923 bytes; the same predictions: true
ClassLabels(negative: "low", positive: "high") -> low
```

## The models built on the fits: causal effects, survival, recurrent events, hurdle, counts

``WrapperModel`` holds the models of bartMachine 2.3.0 that are built on BART fits, as R's `bart_machine_causal()`,
`bart_machine_survival()`, `bart_machine_competing_risks()`, `bart_machine_recurrent()`, `bart_machine_hurdle()` and `bart_machine_count()`: `Bart.bartMachineCausal`,
`Bart.bartMachineSurvival`, `Bart.bartMachineCompetingRisks`, `Bart.bartMachineRecurrent`, `Bart.bartMachineHurdle` and `Bart.bartMachineCount`. Each takes the covariates as a ``DataTable``, its responses, the
``BartOptions`` of its fits and a ``WrapperOptions`` (the propensity score, the overlap rule, the grid of times, the log scale of a hurdle
model, ...; the defaults are the engine's), and the ``RunOptions`` of a plain fit. Results are ``Results``: arrays by R's names, with
`vector`, `matrix` and `scalar`; `bart.h` lists every name. `summaryValues()` is what R's `print()` and `$estimates` show, `summary()` the text of `print()`; `fitResults()` what
only fitting gives. Predictions take the model's ``WrapperModel/confLevel`` unless given another.

A causal model of a treatment `z` that helps more when `w1` is large:

```swift
var causalGenerator = Generator(state: 2)
let nc = 300
var w1: [Double] = [], w2: [Double] = [], z: [Double] = [], outcome: [Double] = []
for i in 0..<nc {
    w1.append(causalGenerator.uniform())
    w2.append(causalGenerator.uniform())
    z.append(causalGenerator.uniform() < 0.3 + 0.4 * w1[i] ? 1 : 0)
    outcome.append(2 * w2[i] + z[i] * (1 + w1[i]) + causalGenerator.uniform() - 0.5)
}
var w = DataTable()
try w.append("w1", numbers: w1)
try w.append("w2", numbers: w2)
var small = BartOptions()
(small.numTrees, small.numChains, small.seed) = (50, 2, 7)
let causal = try Bart.bartMachineCausal(w, treatment: z, y: outcome, options: small, run: RunOptions(threads: 2))
print(causal)
let estimates = try causal.summaryValues().matrix("estimates") // ATE, ATT, ATC by mean, sd, lower, upper
for (i, name) in ["ATE", "ATT", "ATC"].enumerated() {
    print(name, String(format: "%.3f [%.3f, %.3f]", estimates[i, 0], estimates[i, 2], estimates[i, 3]))
}
var two = DataTable()
try two.append("w1", numbers: [0.1, 0.9])
try two.append("w2", numbers: [0.5, 0.5])
let cate = try causal.predictCausal(two, threads: 2).vector("cate_mean")
print(String(format: "CATE at w1 = 0.1 and 0.9: %.3f %.3f", cate[0], cate[1]))
```

```text
WrapperModel(causal, forests outcome, propensity, 1000 draws, 2 features)
ATE 1.475 [1.395, 1.546]
ATT 1.529 [1.440, 1.610]
ATC 1.425 [1.340, 1.507]
CATE at w1 = 0.1 and 0.9: 1.067 1.879
```

A survival model on a grid of 10 times; `predictSurvival` gives the curves, the restricted mean survival time and the median survival time
(infinite where a curve stays above 1/2), and `hazardRatio` compares the hazards of two sets of rows:

```swift
var time: [Double] = [], events: [Int] = []
for i in 0..<nc {
    time.append(-log(1 - causalGenerator.uniform()) / exp(w1[i]) + 0.01)
    events.append(causalGenerator.uniform() < 0.7 ? 1 : 0)
}
var grid = WrapperOptions()
grid.numTimePoints = 10
let survival = try Bart.bartMachineSurvival(w, time: time, event: events, options: small, wrapperOptions: grid, run: RunOptions(threads: 2))
let curves = try survival.predictSurvival(two, threads: 2)
print("\(curves.count) results, such as \(curves.names.prefix(4).joined(separator: ", "))")
let curve = try curves.matrix("survival_mean") // times x rows
let rmst = try curves.vector("rmst_mean")
let last = curve.rowCount - 1
print(String(format: "S(t) at the last of %d times: %.3f and %.3f; RMST %.3f and %.3f", curve.rowCount, curve[last, 0], curve[last, 1], rmst[0], rmst[1]))
var high = DataTable(), low = DataTable()
try high.append("w1", numbers: [0.9])
try high.append("w2", numbers: [0.5])
try low.append("w1", numbers: [0.1])
try low.append("w2", numbers: [0.5])
let ratio = try survival.bartMachineHazardRatio(high, low, threads: 2).vector("mean")
print(String(format: "hazard ratio of w1 = 0.9 to 0.1, over all times: %.3f", ratio.last!))
```

```text
24 results, such as times, survival_mean, survival_lower, survival_upper
S(t) at the last of 10 times: 0.226 and 0.094; RMST 1.900 and 1.226
hazard ratio of w1 = 0.9 to 0.1, over all times: 1.604
```

`Bart.bartMachineRecurrent` takes the event times of every subject as an array of arrays, `Bart.bartMachineCompetingRisks` event codes 1, 2, ... (0 for censoring),
`Bart.bartMachineHurdle` a response with many zeros, and `Bart.bartMachineCount` counts, Poisson or negative binomial, with the exposures of the rows (`family` and
`exposure` of ``WrapperOptions``); `predictCount` gives the expected count, the prediction interval of a new count and the probability that it is 0. These models are saved as version 3 of the model file, which R's `bart_machine_load()` and every
other package read. ``Bart/bartMachineLoad(contentsOf:)`` reads a file of any kind and returns a ``SavedModel``.

```swift
let causalFile = folder.appendingPathComponent("causal.bart")
try causal.bartMachineSave(to: causalFile)
switch try Bart.bartMachineLoad(contentsOf: causalFile) {
case .wrapper(let loaded):
    print("\(loaded.kind.label), forests \(loaded.roles.joined(separator: ", ")), fit results after loading: \(try loaded.fitResults().count)")
    print(String(format: "CATE at w1 = 0.9 again: %.3f", try loaded.predictCausal(two, threads: 2).vector("cate_mean")[1]))
default:
    print("another kind")
}
```

```text
causal, forests outcome, propensity, fit results after loading: 0
CATE at w1 = 0.9 again: 1.879
```

## Three or more classes

A response of more than two classes makes a ``MulticlassModel``, as a factor of more than two levels does in R's `bartMachine()`:
``Bart/bartMachineClasses(_:_:options:run:)`` makes one, and so does `Bart.bartMachineMulticlass`, which also takes a ``MulticlassOptions`` (the method:
`probitIndependent`, R's default, `sequential`, `probit` or `logit`, multinomial logistic regression, and its settings). The file of such a model holds its class labels.

```swift
let labels = zip(w1, w2).map { $0 + 0.5 * $1 < 0.5 ? "low" : $0 + 0.5 * $1 < 0.9 ? "mid" : "high" }
if case .multiclass(let multi) = try Bart.bartMachineClasses(w, try Response.classes(labels), options: small, run: RunOptions(threads: 2)) {
    print("\(multi.method), classes \(multi.classLabels.joined(separator: ", "))")
    let probabilities = try multi.predict(two, threads: 2) // a row per row, a column per class
    print(String(format: "P(high | w1 = 0.9) = %.3f; ", probabilities[1, 0]) + "classes of the two rows: \(try multi.predictClass(two).joined(separator: ", "))")
    print(String(format: "in-sample misclassified: %.3f", try multi.fitResults().scalar("misclassified")))
    try multi.bartMachineSave(to: folder.appendingPathComponent("multi.bart"))
    print(try MulticlassModel(contentsOf: folder.appendingPathComponent("multi.bart")).classLabels.joined(separator: ", "))
}
```

```text
probitIndependent, classes high, low, mid
P(high | w1 = 0.9) = 0.993; classes of the two rows: low, high
in-sample misclassified: 0.030
high, low, mid
```

## Speed, threads and stopping

- The chains run in parallel, at most one per thread, so ``BartOptions/numChains`` should be the number of threads you have. Every chain has
  its own burn-in. An engine that was compiled with the package uses one thread; see the README.
- With `seed` and `numChains` set, the result does not depend on the number of threads. With `numChains` 0 (the default) there is one chain
  per thread, so the result depends on the machine.
- A model's memory is the engine's and is freed with the object.
- `Bart.bartMachineAsync` runs a fit on a thread of its own and stops when its task is cancelled. Synchronous calls take a ``StopFlag``, which
  another thread raises, and a progress function, which can stop them too.

```swift
let four = try await Bart.bartMachineAsync(x, .numeric(yTrain), options: options, threads: 4)
let single = try Bart.bartMachine(x, .numeric(yTrain), options: options, run: RunOptions(threads: 1))
print("1 and 4 threads give the same model: \(try single.serialized() == four.serialized())")

var slow = options
slow.numBurnIn = 300_000
let slowOptions = slow
let task = Task { try await Bart.bartMachineAsync(x, .numeric(yTrain), options: slowOptions) }
try await Task.sleep(nanoseconds: 300_000_000)
task.cancel()
do {
    _ = try await task.value
} catch is CancellationError {
    print("a cancelled fit throws CancellationError")
}
```

```text
1 and 4 threads give the same model: true
a cancelled fit throws CancellationError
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
