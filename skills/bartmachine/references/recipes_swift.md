# bartMachine recipes in Swift (the `BartMachine` package, 2.3.0)

The Swift package runs the engine of R's bartMachine: for the same data, options and seed it gives R's numbers bit for bit, and its model
files are those of R's `bart_machine_save()`. Names follow `bindings/LANGUAGES.md`: R's statistical names in camel case, `probRule` for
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
let model = try BartModel.fit(train, yTrain, options: options, run: run)
print(try model.summary())                           // R's print(), line for line
let yHat = try model.predict(test)
let ci = try model.credibleIntervals(test, confLevel: 0.95)       // of f(x)
let pi = try model.predictionIntervals(test, confLevel: 0.95)     // of a new y
check(yHat.indices.allSatisfy { pi.lower[$0] <= ci.lower[$0] && ci.upper[$0] <= pi.upper[$0] })
print("test RMSE", try Bart.regressionErrors(yTest, yHat).rmse)
```

`BartModel.fitAsync` builds a model on a thread of its own and stops when its task is cancelled.

## 2. Classification

```swift
let label = x1.map { $0 + 0.2 * rng.normal() > 0.5 ? "high" : "low" }
let classes = try Response.classes(Array(label[..<150]), positive: "high")   // the class whose probability predict gives
let classifier = try BartModel.fit(train, classes, options: options, run: run)
let pHigh = try classifier.predict(test)
let predicted = try classifier.classify(test, probRule: 0.5)
check(pHigh.allSatisfy { (0...1).contains($0) } && Set(predicted).isSubset(of: ["high", "low"]))
// three or more classes: a multiclass model, a column of probabilities per class
let level = x1[..<150].map { $0 < 1.0 / 3 ? "low" : $0 < 2.0 / 3 ? "mid" : "high" }
var few = options
few.numTrees = 20
let multi = try MulticlassModel.fit(train, try Response.classes(level), options: few, run: run)
check(abs(try multi.probabilities(test).row(0).reduce(0, +) - 1) < 1e-9)
check(try multi.partialDependence(train, feature: "x1", values: [0.1, 0.5, 0.9])["low"]!.rowCount == 3)   // Plots.partialDependence draws a panel per class
check(try multi.variableImportance().mean.count == multi.featureNames.count)   // the average share over the forests
check(try Bart.permutationTest(train, try Response.classes(level), options: few, columns: ["x1"], numPermutations: 4, run: run).pValue > 0)
```

## 3. Tuning by cross-validation

```swift
let cv = try Bart.crossValidate(train, yTrain, options: options, grid: Grid(k: [2, 3], numTrees: [20, 50]), folds: .random(5), run: run)
print("RMSE", cv.rmse!, "best k", cv.points[cv.best].k)           // R's k_fold_cv() at every point
```

For two classes it gives the confusion matrices, the misclassification error, the Brier score and the log loss, and the Brier score decides
unless another `loss` is given. R's `bartMachineCV()` also builds the model with the best setting, and can search between the values instead of
trying them all:

```swift
var tries = CvOptions()
tries.numTreesCvs = [20, 50]
tries.kCvs = [2, 3]
tries.nuQCvs = [(nu: 3, q: 0.9)]
tries.folds = .random(3)
let tuned = try BartModel.fitCv(train, yTrain, options: options, cvOptions: tries, run: run)
print("errors, best first:", try tuned.cvStats.vector("oos_error"))
check(tuned.model.numTrees == Int(try tuned.cvStats.vector("num_trees")[0]))   // tuned.model is a model of all rows, like any other
tries.search = .random                               // also .halving and .bayesopt
tries.searchBudget = 4
let searched = try BartModel.fitCv(train, yTrain, options: options, cvOptions: tries, run: run)
print("tried k:", try searched.cvTrials!.vector("k"))
```

## 4. Which predictors matter

```swift
let importance = try Bart.variableImportance(train, yTrain, options: options, numReplicates: 5, run: run)   // investigate_var_importance
print(zip(importance.featureNames, importance.mean).map { "\($0) \($1)" })
let selection = try Bart.selectVariables(train, yTrain, options: options, numReplicates: 5, numPermutations: 20, numTrees: 20, run: run)
print("selected (local rule):", selection.local)
let x3Test = try Bart.permutationTest(train, yTrain, options: options, columns: ["x3"], numPermutations: 20, run: run)   // cov_importance_test
print("p-value for x3:", x3Test.pValue)
```

Which of the three rules to trust, by cross-validation; the share of the trees (not splits) that use a feature; the sparse prior's split
probabilities:

```swift
let byCv = try Bart.selectVariablesCv(train, yTrain, options: options, folds: .random(3), numReplicates: 2, numPermutations: 20, run: run)
print(byCv.bestMethod.rawValue, byCv.importantVars)               // R's var_selection_by_permute_cv
print(try model.inclusionProportions(countTrees: true))
print(try model.splitProbabilities())
```

## 5. Convergence

```swift
var fourChains = options
fourChains.numChains = 4
let chains = try BartModel.fit(train, yTrain, options: fourChains, run: run)
let c = try chains.convergence()                     // R-hat and effective sample sizes
if c.rhat > 1.05 {
    print("not converged: raise numBurnIn and numSamples")
}
print(try chains.convergenceDiagnostics(training: train).text)    // R's text; a MulticlassModel has it too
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
let dependence = try model.partialDependence(train, feature: "x1", values: values)   // a row per value, a column per draw
check(dependence.rowMeans.count == values.count)
```

## 7. R's messages and warnings

```swift
_ = try BartModel.fit(train, yTrain, options: options, run: RunOptions(threads: 2, verbose: true))   // prints what R prints before the sampler starts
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
try model.write(to: file)                            // in R: bart_machine_load(path)
if case .bart(let loaded) = try Bart.load(contentsOf: file) {
    check(try loaded.predict(test) == yHat)
}
```

## 9. Causal effects of a binary treatment

```swift
let z = x1.map { rng.uniform() < 1 / (1 + exp(-3 * ($0 - 0.5))) ? 1.0 : 0.0 }    // more likely when x1 is large
let yObserved = (0..<n).map { y[$0] + z[$0] * (1 + 2 * x2[$0]) }                 // average effect 2
let causal = try WrapperModel.fitCausal(x, treatment: z, y: yObserved, options: options, run: run)
print(try causal.summaryText())                      // R's print(): ATE, ATT, ATC with intervals
check(try causal.causalEffects(test).vector("cate_mean").count == test.rowCount)   // effects at new rows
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
let survival = try WrapperModel.fitSurvival(x, time: time, event: event, options: options, wrapperOptions: points, run: run)
print(try survival.eventCurves(test).names)          // survival_mean (times x rows), rmst_mean, ...
let risks = try WrapperModel.fitCompetingRisks(x, time: time, event: cause, options: options, wrapperOptions: points, run: run)
let endTime = x1.map { _ in Double(10 + Int(20 * rng.uniform())) }
let eventTimes = (0..<n).map { i in (1...Int(endTime[i])).filter { _ in rng.uniform() < 0.05 + 0.2 * x1[i] }.map(Double.init) }
points.numTimePoints = 0                             // every time: a coarser grid needs at most one event per interval
let recurrent = try WrapperModel.fitRecurrent(x, eventTimes: eventTimes, endTime: endTime, options: options, wrapperOptions: points, run: run)
let expected = try recurrent.recurrent(test, eventTimes: Array(eventTimes[150...]), endTime: Array(endTime[150...]))   // new rows need their histories
check(try expected.vector("expected_mean").count == test.rowCount)
```

## 11. Zeros and positive values: hurdle models

```swift
let amount = (0..<150).map { i in rng.uniform() < 1 / (1 + exp(-2 * (2 * x1[i] - 1))) ? exp(1 + x2[i] + 0.5 * rng.normal()) : 0 }
let hurdle = try WrapperModel.fitHurdle(train, y: amount, options: options, run: run)
let h = try hurdle.hurdle(test)                      // mean = E(y | x) with intervals, prob_zero, positive_mean
check(try h.vector("prob_zero").allSatisfy { (0...1).contains($0) })
```

## 12. A linear part, random intercepts, censored and ordinal responses, heteroskedastic noise

```swift
var parts = ExtendedOptions()
(parts.linearCovariates, parts.randomIntercepts) = (["x3"], "g")                 // the trees split on neither
let mixed = try ExtendedModel.fit(train, yTrain, options: options, extendedOptions: parts, run: run)
let at = try mixed.predict(test)                     // mean, lower, upper, prediction_lower, prediction_upper, sd_mean
print(mixed.groups, try mixed.linearPart().matrix("beta").columnMeans()[0], try at.vector("sd_mean")[0])
var censoring = ExtendedOptions()
censoring.censored = event.map { $0 == 0 }           // right censored: an accelerated failure time model
let aft = try ExtendedModel.fit(x, .numeric(time.map { log($0) }), options: options, extendedOptions: censoring, run: run)
let curves = try aft.aftSurvival(test, times: [5, 10, 20], logScale: true)       // names as eventCurves
let ordinal = try ExtendedModel.fitOrdinal(train, level, labels: ["low", "mid", "high"], options: options, run: run)
let labels = try ordinal.classify(test)              // also ordinal.cutpoints() and class_probs of predict
check(labels.count == test.rowCount)
check(try curves.matrix("survival_mean").rowCount == 3)
```

## 13. Bayesian causal forests

R's `bart_machine_bcf()`: a forest for the response and a smaller one, more strongly shrunk, for the effect of the treatment.

```swift
var muOptions = BcfModel.defaultOptions              // R's defaults, not those of a plain model
(muOptions.numTrees, muOptions.seed, muOptions.numChains) = (50, 1, 2)
let bcf = try BcfModel.fit(x, treatment: z, y: yObserved, options: muOptions, run: run)
print(try bcf.summaryText())                         // R's print()
let estimates = try bcf.results().matrix("estimates")                            // ATE, ATT, ATC by mean, sd, lower, upper
check(estimates[0, 2] < estimates[0, 3])
check(try bcf.causalEffects(test).vector("cate_mean").count == test.rowCount)
```
