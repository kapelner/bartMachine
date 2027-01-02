# bartMachine recipes in Swift (the `BartMachine` package, 2.4.0)

The Swift package runs the engine of R's bartMachine: for the same data, options and seed it gives R's numbers bit for bit, and its model
files are those of R's `bart_machine_save()`. Names follow `bindings/LANGUAGES.md`: R's statistical names in camel case, `probRuleClass` for
`prob_rule_class`, and `threads` on each call instead of `set_bart_machine_num_cores()` (an engine that the Swift package manager compiles uses
one thread; `swift/README.md` says how to link one that uses more). Rows, folds and features count from 0. Every block below is run, in order,
as one `main.swift`, by `scripts/dev/run test-lang swift`.

## 0. Setup and example data

```swift
import BartMachine
import Foundation

struct Generator {                                   // Swift's own random numbers cannot be seeded
    var state: UInt64 = 1
    mutating func uniform() -> Double {
        state &+= 0x9E3779B97F4A7C15
        var z = state
        z = (z ^ (z >> 30)) &* 0xBF58476D1CE4E5B9
        z = (z ^ (z >> 27)) &* 0x94D049BB133111EB
        return Double((z ^ (z >> 31)) >> 11) / 9007199254740992
    }
    mutating func normal() -> Double { (-2 * log(1 - uniform())).squareRoot() * cos(2 * Double.pi * uniform()) }
}
var rng = Generator()
func check(_ holds: Bool) { precondition(holds, "a recipe does not hold") }
let n = 200
let x1 = (0..<n).map { _ in rng.uniform() }, x2 = (0..<n).map { _ in rng.uniform() }, x3 = (0..<n).map { _ in rng.uniform() }
let g = (0..<n).map { _ in ["a", "b", "c"][Int(3 * rng.uniform())] }
let y = (0..<n).map { i in 10 * sin(Double.pi * x1[i] * x2[i]) + 20 * pow(x3[i] - 0.5, 2) + rng.normal() }
func rows(_ range: Range<Int>) throws -> DataTable {
    var table = DataTable()
    try table.append("x1", numbers: Array(x1[range]))
    try table.append("x2", numbers: Array(x2[range]))
    try table.append("x3", numbers: Array(x3[range]))
    try table.append("g", factor: Array(g[range]))
    return table
}
let x = try rows(0..<n), train = try rows(0..<150), test = try rows(150..<n)
let yTrain = Response.numeric(Array(y[..<150])), yTest = Array(y[150...])
```

## 1. Regression: fit, predict, intervals

```swift
var options = BartOptions()                          // defaults: 50 trees, 250 burn-in, 1000 samples
options.seed = 1
options.numChains = 2
let run = RunOptions(threads: 2)
let model = try Bart.bartMachine(train, yTrain, options: options, run: run)
print(try model.summary())                           // R's print(), line for line
let yHat = try model.predict(test)
let ci = try model.calcCredibleIntervals(test, confLevel: 0.95)       // of f(x)
let pi = try model.calcPredictionIntervals(test, confLevel: 0.95)     // of a new y
check(yHat.indices.allSatisfy { pi.lower[$0] <= ci.lower[$0] && ci.upper[$0] <= pi.upper[$0] })
print("test RMSE", try Bart.regressionErrors(yTest, yHat).rmse)
```

`Bart.bartMachineAsync` builds a model on a thread of its own and stops when its task is cancelled.

## 2. Classification

```swift
let label = x1.map { $0 + 0.2 * rng.normal() > 0.5 ? "high" : "low" }
let classes = try Response.classes(Array(label[..<150]), positive: "high")   // the class whose probability predict gives
let classifier = try Bart.bartMachine(train, classes, options: options, run: run)
let pHigh = try classifier.predict(test)
let predicted = try classifier.predictClass(test, probRuleClass: 0.5)
check(pHigh.allSatisfy { (0...1).contains($0) } && Set(predicted).isSubset(of: ["high", "low"]))
// three or more classes: a multiclass model, a column of probabilities per class; its multiclass method logit is multinomial logistic regression
let level = x1[..<150].map { $0 < 1.0 / 3 ? "low" : $0 < 2.0 / 3 ? "mid" : "high" }
var few = options
few.numTrees = 20
let multi = try Bart.bartMachineMulticlass(train, try Response.classes(level), options: few, run: run)
check(abs(try multi.predict(test).row(0).reduce(0, +) - 1) < 1e-9)
check(try multi.pdPlot(train, j: "x1", values: [0.1, 0.5, 0.9]).averages["low"]!.rowCount == 3)   // its figure has a panel per class
check(try multi.investigateVarImportance().mean.count == multi.featureNames.count)   // the average share over the forests
check(try Bart.covImportanceTest(train, try Response.classes(level), options: few, covariates: ["x1"], numPermutations: 4, run: run).pValue > 0)
```

## 3. Tuning by cross-validation

```swift
let cv = try Bart.kFoldCv(train, yTrain, options: options, grid: Grid(k: [2, 3], numTrees: [20, 50]), kFolds: 5, run: run)
print("RMSE", cv.rmse!, "best k", cv.points[cv.best].k)           // R's k_fold_cv() at every point
```

For two classes it gives the confusion matrices, the misclassification error, the Brier score and the log loss, and the Brier score decides
unless another `lossFunction` is given. R's `bartMachineCV()` also builds the model with the best setting, and can search between the values instead of
trying them all:

```swift
var tries = CvOptions()
tries.numTreesCvs = [20, 50]
tries.kCvs = [2, 3]
tries.nuQCvs = [(nu: 3, q: 0.9)]
tries.kFolds = 3
let tuned = try Bart.bartMachineCV(train, yTrain, options: options, cvOptions: tries, run: run)
print("errors, best first:", try tuned.cvStats.vector("oos_error"))
check(tuned.model.numTrees == Int(try tuned.cvStats.vector("num_trees")[0]))   // tuned.model is a model of all rows, like any other
tries.search = .random                               // also .halving and .bayesopt
tries.searchBudget = 4
let searched = try Bart.bartMachineCV(train, yTrain, options: options, cvOptions: tries, run: run)
print("tried k:", try searched.cvTrials!.vector("k"))
// choose by the whole predictive distribution, not by the mean alone: is the noise constant (heteroskedastic), and should k be drawn with the trees (sample_k)?
var density = CvOptions()
(density.numTreesCvs, density.kCvs, density.nuQCvs, density.kFolds) = ([20], [2], [(nu: 3, q: 0.9)], 3)
(density.sampleKCvs, density.heteroskedasticCvs, density.lossFunction) = ([false, true], [false, true], .logDensity)
let byDensity = try Bart.bartMachineClassesCV(train, yTrain, options: options, cvOptions: density, run: run)   // not bartMachineCV(): the model may be of either kind
if case .extended = byDensity.model { print("the noise varies") } else { print("the noise is constant") }
print(try byDensity.cvStats.vector("heteroskedastic"))       // best first; for prediction intervals: its RMSE can be worse
```

## 4. Which predictors matter

Three questions. What do the trees split on most: `investigateVarImportance`, shares and no test, in which a factor's share is spread over its dummies. Which few predictors stand out from noise:
`varSelectionByPermute`, a strict rule, so that *not selected does not mean unimportant*. Does this column matter, given the others: `covImportanceTest`, which permutes a factor as a whole. Use the last before
you drop a column or say that it has no effect, and compare the held-out error without it.

```swift
let importance = try Bart.investigateVarImportance(train, yTrain, options: options, numReplicates: 5, run: run)   // investigate_var_importance
print(zip(importance.featureNames, importance.mean).map { "\($0) \($1)" })
let selection = try Bart.varSelectionByPermute(train, yTrain, options: options, numReplicates: 5, numPermutations: 20, numTrees: 20, run: run)
print("selected (local rule):", selection.local)
let x3Test = try Bart.covImportanceTest(train, yTrain, options: options, covariates: ["x3"], numPermutations: 20, run: run)   // cov_importance_test
print("p-value for x3:", x3Test.pValue)
```

Which of the three rules to trust, by cross-validation; the share of the trees (not splits) that use a feature; the sparse prior's split
probabilities:

```swift
let byCv = try Bart.varSelectionByPermuteCv(train, yTrain, options: options, kFolds: 3, numReplicates: 2, numPermutations: 20, run: run)
print(byCv.bestMethod.rawValue, byCv.importantVars)               // R's var_selection_by_permute_cv
print(try model.getVarPropsOverChain(type: .trees))
print(try model.splitProbabilities())
```

## 5. Convergence

```swift
var fourChains = options
fourChains.numChains = 4
let chains = try Bart.bartMachine(train, yTrain, options: fourChains, run: run)
print(try chains.summary(test: HeldOutData(test, yTest)))    // R's summary(): the largest R-hat of f(x), often above 1.01, and the held-out error, which decides
print(try chains.bartMachineConvergenceDiagnostics(training: train).text)    // R's text; a MulticlassModel has it too
print(try chains.glance())                           // size, fit and convergence; summaryValues() has R's summary() list
for t in try chains.checkAssumptionHomoskedasticity(training: train, numPermutations: 19, seed: 1, run: run).tests {   // constant variance? .figure is the plot
    print(t.test, t.pValue)                          // small ones: ExtendedOptions.heteroskedastic
}
let inTime = (0..<train.rowCount).map(Double.init)     // rows in time; also groups: and coordinates:
print(try chains.checkAssumptionIndependence(order: inTime, tests: ["ljung_box", "durbin_watson"], run: run).tests)
check(try chains.checkAssumptionErrorNormality()["shapiro_wilk"]!.pValue <= 1)
```

## 6. Partial dependence

```swift
let values = [0.1, 0.3, 0.5, 0.7, 0.9]
let dependence = try model.pdPlot(train, j: "x1", values: values)   // averages: a row per value, a column per draw; figure: R's plot
check(dependence.averages.rowMeans.count == values.count)
```

## 7. R's messages and warnings

```swift
_ = try Bart.bartMachine(train, yTrain, options: options, run: RunOptions(threads: 2, verbose: true))   // prints what R prints before the sampler starts
var unseen = DataTable()
for name in ["x1", "x2", "x3"] {
    try unseen.append(name, numbers: [0.5])
}
try unseen.append("g", factor: ["d"])                // a level that the training data did not have
_ = try model.predict(unseen, verbose: true)         // R's warning about it, on the standard error
```

## 8. Saving and loading (the file R and every other language reads)

```swift
let file = FileManager.default.temporaryDirectory.appendingPathComponent("\(UUID().uuidString).bart")
try model.bartMachineSave(to: file)                            // in R: bart_machine_load(path)
if case .bart(let loaded) = try Bart.bartMachineLoad(contentsOf: file) {
    check(try loaded.predict(test) == yHat)
}
```

## 9. Causal effects of a binary treatment

```swift
let z = x1.map { rng.uniform() < 1 / (1 + exp(-3 * ($0 - 0.5))) ? 1.0 : 0.0 }    // more likely when x1 is large
let yObserved = (0..<n).map { y[$0] + z[$0] * (1 + 2 * x2[$0]) }                 // average effect 2
let causal = try Bart.bartMachineCausal(x, treatment: z, y: yObserved, options: options, run: run)
print(try causal.summary())                      // R's print(): ATE, ATT, ATC with intervals
check(try causal.predictCausal(test).vector("cate_mean").count == test.rowCount)   // effects at new rows
var sparser = WrapperOptions()                       // many covariates of which few matter, numeric response, not a randomized trial:
sparser.sparseCovariatesOnly = true                  // the sparse prior, but not for the treatment
print(try Bart.bartMachineCausal(x, treatment: z, y: yObserved, options: options, wrapperOptions: sparser, run: run).summary())
```

## 10. Survival, competing risks and recurrent events

```swift
let failure = x1.map { (-log(1 - rng.uniform()) / exp(-2 + $0) * 10).rounded(.up) }
let censored = x1.map { _ in Double(5 + Int(55 * rng.uniform())) }
let time = zip(failure, censored).map { min($0, $1) }
let event = zip(failure, censored).map { $0 <= $1 ? 1 : 0 }
let cause = (0..<n).map { event[$0] == 0 ? 0 : x2[$0] > 0.5 ? 1 : 2 }
var points = WrapperOptions()
points.numTimePoints = 15
let survival = try Bart.bartMachineSurvival(x, time: time, event: event, options: options, wrapperOptions: points, run: run)
print(try survival.predictSurvival(test).names)          // survival_mean (times x rows), rmst_mean, ...
let hazardRatio = try survival.bartMachineHazardRatio(rows(150..<175), rows(175..<n)).vector("mean")   // of two groups of rows
print(hazardRatio.last!)                                 // by time, and at last overall
let risks = try Bart.bartMachineCompetingRisks(x, time: time, event: cause, options: options, wrapperOptions: points, run: run)
let endTime = x1.map { _ in Double(10 + Int(20 * rng.uniform())) }
let eventTimes = (0..<n).map { i in (1...Int(endTime[i])).filter { _ in rng.uniform() < 0.05 + 0.2 * x1[i] }.map(Double.init) }
points.numTimePoints = 0                             // every time: a coarser grid needs at most one event per interval
let recurrent = try Bart.bartMachineRecurrent(x, eventTimes: eventTimes, endTime: endTime, options: options, wrapperOptions: points, run: run)
let expected = try recurrent.predictRecurrent(test, eventTimes: Array(eventTimes[150...]), endTime: Array(endTime[150...]))   // new rows need their histories
check(try expected.vector("expected_mean").count == test.rowCount)
```

## 11. Zeros and positive values: hurdle models

```swift
let amount = (0..<150).map { i in rng.uniform() < 1 / (1 + exp(-2 * (2 * x1[i] - 1))) ? exp(1 + x2[i] + 0.5 * rng.normal()) : 0 }
let hurdle = try Bart.bartMachineHurdle(train, y: amount, options: options, run: run)
let h = try hurdle.predictHurdle(test)                      // mean = E(y | x) with intervals, prob_zero, positive_mean
check(try h.vector("prob_zero").allSatisfy { (0...1).contains($0) })
```

## 12. Groups, linear terms, censored and ordinal responses, noise that varies

`pdPlot` refuses these models, but the ordinal ones, and the functions of recipe 4 and `interactionInvestigator` don't take these options either: use models without them there.
The printed summary of a model of varying noise gives the range and the median of the noise's standard deviation over the training rows.
Whether the noise varies: compare both models by `heteroskedasticCvs` (recipe 3) or by the coverage in recipe 15. Not for a response with many equal values, such as zeros, and the RMSE can be worse.
Its size at a row is in the draws of the standard deviation below, not in the `sigsq` of the summary.

```swift
var parts = ExtendedOptions()
(parts.linearCovariates, parts.randomIntercepts) = (["x3"], "g")                 // the trees split on neither
let mixed = try Bart.bartMachineExtended(train, yTrain, options: options, extendedOptions: parts, run: run)
let at = try mixed.predict(test)                     // mean, lower, upper, prediction_lower, prediction_upper, sd_mean
print(mixed.groups, try mixed.getLinearPart().matrix("beta").columnMeans()[0], try at.vector("sd_mean")[0])
var censoring = ExtendedOptions()
censoring.censored = event.map { $0 == 0 }           // right censored: an accelerated failure time model; yUpper for intervals
let aft = try Bart.bartMachineExtended(x, .numeric(time.map { log($0) }), options: options, extendedOptions: censoring, run: run)
let curves = try aft.bartMachineAftSurvival(test, times: [5, 10, 20], logScale: true)       // names as predictSurvival
var varying = ExtendedOptions()
varying.heteroskedastic = true                       // variancePriorSd = 0.75 (default 1.5) lets the noise vary less
let noisy = try Bart.bartMachineExtended(train, yTrain, options: options, extendedOptions: varying, run: run)
check(try noisy.bartMachineGetSdPosterior(test).rowCount == test.rowCount)       // the draws of the noise's standard deviation at each row
var free = options
free.nonparametricErrors = true                      // errors of any distribution, the same at every x
let mixture = try Bart.bartMachineExtended(train, yTrain, options: free, run: run)
check(try mixture.getErrorDensity().vector("density").count == 201)     // at "grid"; the prediction intervals are of the same mixture
let ordinal = try Bart.bartMachineOrdinal(train, level, labels: ["low", "mid", "high"], options: options, run: run)
let labels = try ordinal.predictClass(test)              // also ordinal.getCutpoints() and class_probs of predict
check(labels.count == test.rowCount)
check(try curves.matrix("survival_mean").rowCount == 3)
var ofQuantile = options                             // the 0.9 quantile of y instead of its mean; k is 5 by default here
ofQuantile.quantile = 0.9
let q90 = try Bart.bartMachineExtended(train, yTrain, options: ofQuantile, extendedOptions: ExtendedOptions(), run: run)
check(try q90.bartPredictForTestData(test, yTest).errors.checkLoss > 0)       // instead of the RMSE; no prediction intervals:
// models of two quantiles give an interval for a new y, but check its coverage on held-out rows: with few rows it can be well below
```

## 13. A Bayesian causal forest

R's `bart_machine_bcf()`: a forest for the response and a smaller one, more strongly shrunk, for the effect of the treatment.

```swift
var muOptions = BcfModel.defaultOptions              // R's defaults, not those of a plain model
(muOptions.numTrees, muOptions.seed, muOptions.numChains) = (50, 1, 2)
let bcf = try Bart.bartMachineBcf(x, treatment: z, y: yObserved, options: muOptions, run: run)
print(try bcf.summary())                         // R's print()
let estimates = try bcf.summaryValues().matrix("estimates")                            // ATE, ATT, ATC by mean, sd, lower, upper
check(estimates[0, 2] < estimates[0, 3])
check(try bcf.bcfEffects(test).vector("cate_mean").count == test.rowCount)
```

## 14. Counts: Poisson and negative binomial models

```swift
let years = (0..<150).map { _ in 1 + 3 * rng.uniform() }      // the exposure of each row: the time, or the population, that its count is of
let claims = (0..<150).map { i in (years[i] * exp(x1[i] + x2[i]) + rng.uniform()).rounded(.down) }
var own = WrapperOptions()
(own.family, own.exposure) = (.negativeBinomial, years)
let counts = try Bart.bartMachineCount(train, y: claims, options: options, wrapperOptions: own, run: run)
let c = try counts.predictCount(test, exposure: [10])       // of a new count over 10 years: mean, lower, upper, pi_lower, pi_upper, prob_zero
check(try zip(c.vector("mean"), c.vector("pi_upper")).allSatisfy { $0 <= $1 })
```

## 15. Checking a model before its numbers are reported

Every model has `checkCalibration`, `logPredictiveDensity`, `checkPosteriorPredictive`, `checkSurvivalPredictions`, `checkCausalAssumptions`,
`checkSystematicErrorRegions` and `checkExtrapolation`; those that a check is not for are refused with R's reason. A loaded model has no training data: give new data.

A passed `checkCalibration` is an average over the rows: intervals of constant noise can be too wide where the predictions are small and too narrow where they are large, and pass. So look at the
coverage by quarter of the prediction too, with enough rows in each. If it is uneven, compare with a model of noise that varies (`heteroskedastic = true`, recipe 12).

```swift
let calibration = try model.checkCalibration(training: train, kFolds: 3, seed: 1, run: run)   // or newData: test, newY: yTest instead of folds
print(calibration)                                             // R's table: small p-values speak against the model
check(calibration.coverage?.rowCount == 99 && calibration.figure != nil)         // also pit, histogram; R's plot
let aboveTen = Statistic(name: "above_10") { v in Double(v.filter { $0 > 10 }.count) }
let predictive = try model.checkPosteriorPredictive(training: train, statistics: ["mean", "max", aboveTen], seed: 1, run: run)
print(try predictive.table!.texts("statistic"), try predictive.table!.numbers("p_value"))
let far = try model.checkExtrapolation(training: train, newData: test, run: run).table!.truths("flagged")   // rows unlike the training data
check(far.count == test.rowCount)
let regions = try model.checkSystematicErrorRegions(training: train, kFolds: 3, seed: 1, run: run)
print(regions)                                                 // where the predictions are too low or too high
let lowestFirst = (0..<150).sorted { y[$0] - regions.errors![$0] < y[$1] - regions.errors![$1] }   // by the predictions of the folds (the same seed: the same folds)
for q in 0..<4 {                                                // the share of y inside its 90% interval, by quarter of the prediction, from the lowest
    let quarter = lowestFirst[(q * 150 / 4)..<((q + 1) * 150 / 4)]
    print(Double(quarter.filter { abs(calibration.pit![$0] - 0.5) <= 0.45 }.count) / Double(quarter.count))
}
print(try model.logPredictiveDensity(training: train, kFolds: 3, seed: 1, run: run))          // to compare models, with the same seed: larger is better
print(try survival.checkSurvivalPredictions(training: x, kFolds: 3, seed: 1, run: run))       // concordance, Brier score, observed and expected events by risk
print(try causal.checkCausalAssumptions(training: x, seed: 1, run: run))                      // overlap, balance, and how strong a confounder would explain the effect away
```

## 16. Building in the background: progress, and stopping early

For a fit of minutes or hours: `Bart.bartMachineNoWait` gives a build at once, threads of the engine work on it, and your program goes on. The model is the one that waiting
gives. After `bartMachineStop` it has the draws made until then, as a shorter run with the same seed; stopped in the burn-in there is none, and `bartMachineWait` fails.
The other functions that build a model have such a function too. Here 1,000,000 draws are asked for, and the build is stopped once there are 1,000.

```swift
var many = options
many.numSamples = 1_000_000
let build = try Bart.bartMachineNoWait(train, yTrain, options: many, run: run)
while try build.bartMachineProgress(convergence: false).numSamplesCompleted < 1000 {     // without the convergence, which takes longer
    Thread.sleep(forTimeInterval: 0.01)              // or other work
}
print(build)                                         // how far it is, as text
let soFar = try build.bartMachineProgress()          // also timeRemainingEstimate (minutes), convergence (R-hat so far), done
print(soFar.progress, soFar.samplingError ?? Double.nan)
try build.bartMachineStop()                          // enough; leave it out for all draws
let early = try build.bartMachineWait()              // waits for the end, and gives the model
check(early.numDraws > 0 && early.numDraws < 1_000_000)
check(try early.predict(test).count == test.rowCount)
```

## 17. Missing predictor values: no imputation needed

Don't impute and don't drop rows: a split sends missing values to one side, or splits on whether a value is missing. Without `useMissingData` a missing value is an error, but in
`bartMachineBcf`, which has no such option and predicts missing covariates from the others by default.
`missingIndicators` adds a column per predictor with missing values, for when being missing may itself say something about the response.

```swift
let holed = x1.map { rng.uniform() < 0.2 ? Double.nan : $0 }     // nan is missing; in a factor nil
func holedRows(_ range: Range<Int>) throws -> DataTable {
    var table = DataTable()
    try table.append("x1", numbers: Array(holed[range]))
    try table.append("x2", numbers: Array(x2[range]))
    try table.append("g", factor: Array(g[range]))
    return table
}
var missing = options
(missing.useMissingData, missing.missingIndicators) = (true, true)
let ofMissing = try Bart.bartMachine(holedRows(0..<150), yTrain, options: missing, run: run)
print(ofMissing.featureNames)                        // M_x1 is the indicator
check(try ofMissing.predict(holedRows(150..<n)).allSatisfy { $0.isFinite })      // new data may have missing values too
```

## 18. A positive response with multiplicative effects: a model of its logarithm

For prices, costs or durations, where effects and noise are percentages. `responseTransform = .log` models `log(y)`, and predictions and intervals are of `y` itself: don't take
`exp` of them, and don't model `log(y)` yourself and take `exp` of the prediction, which is no mean of `y`. Where effects add up it predicts worse, so compare.

```swift
let price = (0..<n).map { exp(1 + 2 * x1[$0] + x2[$0] + 0.3 * rng.normal()) }
var logOptions = options
logOptions.responseTransform = .log
let ofLog = try Bart.bartMachineExtended(train, .numeric(Array(price[..<150])), options: logOptions, run: run)
let ofPrice = try ofLog.predict(test)                // mean (of price, not of its logarithm), lower, upper, prediction_lower, prediction_upper, ...
check(try ofPrice.vector("mean").allSatisfy { $0 > 0 } && ofPrice.vector("prediction_lower").allSatisfy { $0 > 0 })
for o in [logOptions, options] {                     // both errors are on the scale of price
    print(o.responseTransform, try Bart.kFoldCv(x, .numeric(price), options: o, grid: Grid(), kFolds: 3, run: run).rmse![0])
}
let priceMedian = try ofLog.predict(test, summarizePosteriorVia: .median).vector("y_hat")
check(priceMedian.allSatisfy { $0 > 0 })
// with heteroskedastic = true as well always take the median of the draws, also in kFoldCv and bartPredictForTestData: a few extreme draws can make the mean far too large
```

## 19. Interactions, constraints on them, and whether a linear model is enough

Constraints and weights are for what you know before you see the data (an additive model, a predictor that must not interact), not for what a first fit suggested.

```swift
let pairs = try Bart.interactionInvestigator(train, yTrain, options: options, numReplicates: 3, run: run)   // mean: features x features, the upper triangle
var pairCounts: [(Double, String)] = []
for i in pairs.featureNames.indices {
    for j in i..<pairs.featureNames.count { pairCounts.append((pairs.mean[i, j], "\(pairs.featureNames[i]) and \(pairs.featureNames[j])")) }
}
print(pairCounts.sorted { $0.0 > $1.0 }.prefix(3))       // the pairs that are split on together most often. Counts, no test
// x1 and x2 may interact, the others only add up; a group per column gives an additive model
var constrained = options
constrained.interactionConstraints = [["x1", "x2"], ["x3"], ["g"]]
// prior weights of the predictors in the splits, one per column of the data; the dummies of a factor share its weight (in R: one per dummy). By
// default the data change them (sparse = true); sparse = false keeps them as they are
var weighted = options
(weighted.covPriorVec, weighted.sparse) = ([3, 3, 1, 1], false)
for o in [constrained, weighted] {
    print("test RMSE", try Bart.bartMachine(train, yTrain, options: o, run: run).bartPredictForTestData(test, yTest).regressionErrors!.rmse)
}
let linear = try Bart.linearityTest(train, Array(y[..<150]), options: options, numPermutations: 20, run: run)
print(linear.pValue)                                 // small: y depends on x in a way that a linear model misses. Large: a linear model may do
check(linear.pValue > 0 && linear.pValue <= 1)
```

## 20. Posterior draws, averages of several models, and the training rows behind a prediction

The draws answer what the intervals do not: an interval for a difference, or the probability that one row's mean is larger than another's. Don't subtract the ends of two intervals.

```swift
let draws = try model.bartMachineGetPosterior(test)  // rows x draws of f(x)
let difference = zip(draws.row(0), draws.row(1)).map { $0 - $1 }.sorted()
let tail = difference.count / 40
print(difference[tail], difference[difference.count - 1 - tail])                 // a 95% credible interval of f(row 0) - f(row 1)
print(Double(difference.filter { $0 > 0 }.count) / Double(difference.count))     // the posterior probability that f(row 0) is the larger
let several = try Bart.bartMachineArr(train, yTrain, options: options, numModels: 3, run: run)   // 3 models of the same data: predictions that depend less on the seed
let averaged = try Bart.predictBartMachineArr(several, test)                     // for intervals use numChains = 4 instead: more draws of one model
let weights = try model.getProjectionWeights(training: train, newData: rows(150..<153))          // new rows x training rows: how much each counts in a prediction
let ofFirst = weights.row(0)
print(ofFirst.indices.sorted { ofFirst[$0] > ofFirst[$1] }.prefix(5))            // the training rows that the prediction of the first row leans on most
check(draws.rowCount == 50 && averaged.count == 50 && weights.rowCount == 3 && weights.columnCount == 150)
```

## 21. Predicting on a GPU

Only for predictions (also draws and credible intervals) of many rows: below 1,000 the CPU does it, and models are always fitted on the CPU. It needs a library that is not part of the
package: `gpu/README.md` of the repository says how to build it, and the environment variable `BARTMACHINE_GPU_LIBRARY` is its path, set before the program starts. Whenever the GPU
cannot be used, the CPU predicts and no error says so: look at the status.

```swift
try Bart.setBartMachineGpu("auto")                   // or "nvidia", "amd", "intel", "apple"; for all models of the process
print(try Bart.bartMachineGpuDevices())              // the GPUs found: empty without the library
let yHatGpu = try model.predict(test)
print(try Bart.bartMachineGpuStatus())               // the GPU that the last prediction used, or "CPU" and why: no library, no GPU, too few rows ...
try Bart.setBartMachineGpu("off")                    // the default
check(try zip(yHatGpu, model.predict(test)).allSatisfy { abs($0 - $1) < 1e-4 })
```
