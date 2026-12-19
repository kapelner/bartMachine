# bartMachine: Machine Learning with Bayesian Additive Regression Trees, in Swift

*The Swift counterpart of the vignette of the R package bartMachine (Kapelner and Bleich 2016, Journal of Statistical Software 70(4),
doi 10.18637/jss.v070.i04, brought up to date for version 2.3.0). Please cite that article.*

This document follows R's vignette section by section, with the same data, settings and seeds, and Swift code instead of R code. The engine that
does the computation is the same C++ code in both, and it gives the same bits for the same seed on every platform, so the numbers below are the
numbers of R's vignette. Every block of Swift code here was run by `Scripts/run_vignette.py`, and the text block after it is what it printed (with
the versions in [TESTED.md](https://github.com/kapelner/bartMachine/blob/master/swift/TESTED.md)); the same script compares every number that a block marked for it prints with the number that R's
vignette prints, from `bindings/vignette/r_outputs.txt`. Where this package cannot do what R does, the text says so.

## Introduction

Ensemble-of-trees methods such as random forests (Breiman 2001) and stochastic gradient boosting (Friedman 2002) are popular for prediction in
regression and classification. Bayesian additive regression trees (BART; Chipman, George and McCulloch 2010) differ from them in that they rest on
a Bayesian probability model rather than on an algorithm alone: what comes out is a posterior distribution of the sum of trees, which gives
predictions together with their uncertainty. BART has been used, for instance, to predict avalanches on mountain roads, how transcription factors
interact with DNA, and box office revenues.

bartMachine began as an R package. Its engine is written in C++ and needs no other software; this package calls it through its C
interface. Building models is parallel (the Gibbs chains run on several threads), and so are prediction, cross-validation,
the permutation tests and variable selection. Beside the model itself it offers credible and prediction intervals, plots for checking
convergence, variable importance with permutation tests and interaction detection, variable selection (Bleich et al. 2014), informed priors on the
predictors, and missing values handled inside the trees (Kapelner and Bleich 2015).

**Installing.** Add the package to the dependencies of yours, and `BartMachine` to those of your target; the README says how the engine
comes with it. <doc:Guide> is a shorter introduction; this vignette is the long one. The code below is one program, which starts with
`import BartMachine` and `import Foundation`.

**Math.** DocC shows no formulas, so the overview of BART and the appendix, which are mostly formulas, are in
[theory.md](https://github.com/kapelner/bartMachine/blob/master/swift/docs/theory.md), and the formulas of this article are written as plain text.

## Overview of BART

The overview of BART (the model, its priors, the posterior and classification) is in [theory.md](https://github.com/kapelner/bartMachine/blob/master/swift/docs/theory.md), its first part, with its formulas.

## Speed, threads and computing parameters

The engine is the one of the R package, so what R's vignette says about speed holds here too. A model is built by independent Gibbs chains, and
the chains run in parallel, one per thread at a time; each chain has its own burn-in and draws `numSamples / numChains` (rounded up) of the
posterior samples, which are then pooled. Each chain has its own random number generator, started from the seed, so a model with a `seed` and a
`numChains` is the same, to the last bit, for any number of threads. Prediction, intervals and partial dependence work on blocks of rows in
parallel, and the functions that build many models (cross-validation, the permutation tests, variable selection, the replicates of variable
importance) put all their chains in one queue. Every long call checks about ten times a second whether it should stop: a `StopFlag`, a progress function
that returns `false` or the cancellation of the task of `fitAsync` ends it with `BartError.interrupted`.

Two settings matter for speed and for the numbers:

- **Threads** are given per call, as `RunOptions(threads:)`; the default is the number of processors. (An engine compiled by the package
  itself, from `Sources/CBartEngine`, has no OpenMP and uses one.) They change the time, never the result.
- **Chains** are a setting of the model, `numChains` in `BartOptions`. In R, a model has one chain per core unless `num_chains` is set, and
  R's vignette uses four cores. So wherever R's vignette leaves the number of chains to the cores, the code below sets `numChains = 4`: this is
  what makes its numbers R's. (Where R uses one chain, as in the folds of cross-validation for regression, the code sets `numChains = 1`.)

The models live in native memory, which is freed when the last reference to a model goes. The in-sample statistics that R's `bartMachine()` computes while it builds the model are computed here by predicting the
training data, which gives the same numbers.

The first block sets the number of threads and defines two small helpers used below: `Frame`, a data frame read from the CSV files of
`bindings/vignette/data` (the data sets of R's vignette, written by R), and `Report`, which prints a model the way R's `print()` does.

```swift
let run = RunOptions(threads: Int(ProcessInfo.processInfo.environment["BARTMACHINE_THREADS"] ?? "4"))
let data = URL(fileURLWithPath: "../bindings/vignette/data")   // in the repository, from swift/
let figures = URL(fileURLWithPath: "Sources/BartMachine/BartMachine.docc/Resources")   // where DocC finds images
try FileManager.default.createDirectory(at: figures, withIntermediateDirectories: true)

/// Columns read from a CSV file: a column is numeric if all its values are numbers, else a factor; an empty field is a missing value.
struct Frame {
    var names: [String]
    var values: [[String?]]

    static func read(_ file: URL) throws -> Frame {
        let lines = try String(contentsOf: file, encoding: .utf8).split(separator: "\n").map(String.init)
        let names = lines[0].split(separator: ",").map { $0.replacingOccurrences(of: "\"", with: "") }
        var values = [[String?]](repeating: [], count: names.count)
        for line in lines.dropFirst() {
            for (j, field) in line.split(separator: ",", omittingEmptySubsequences: false).enumerated() {
                values[j].append(field.isEmpty ? nil : field.replacingOccurrences(of: "\"", with: ""))
            }
        }
        return Frame(names: names, values: values)
    }
    var rowCount: Int { values[0].count }
    func isNumeric(_ j: Int) -> Bool { values[j].allSatisfy { $0 == nil || Double($0!) != nil } }
    func numbers(_ name: String) -> [Double] { values[names.firstIndex(of: name)!].map { $0.flatMap(Double.init) ?? .nan } }
    func texts(_ name: String) -> [String?] { values[names.firstIndex(of: name)!] }
    func without(_ drop: String...) -> Frame {
        let keep = names.indices.filter { !drop.contains(names[$0]) }
        return Frame(names: keep.map { names[$0] }, values: keep.map { values[$0] })
    }
    /// The rows given, counted from 0
    func rows(_ rows: [Int]) -> Frame { Frame(names: names, values: values.map { v in rows.map { v[$0] } }) }
    /// R's na.omit()
    func completeRows() -> Frame { rows((0..<rowCount).filter { i in values.allSatisfy { $0[i] != nil } }) }
    /// The same rows with these columns missing
    func withMissing(_ columns: String...) -> Frame {
        Frame(names: names, values: zip(names, values).map { columns.contains($0) ? [String?](repeating: nil, count: rowCount) : $1 })
    }
    /// The table for the engine; the levels of a factor are those that occur, as after R's na.omit() and droplevels()
    func table() throws -> DataTable {
        var table = DataTable()
        for (j, name) in names.enumerated() {
            if isNumeric(j) {
                try table.append(name, numbers: numbers(name))
            } else {
                try table.append(name, factor: values[j])
            }
        }
        return table
    }
}

/// Prints what R's print() shows of a model, and R's numbers.
enum Report {
    static func round(_ x: Double, _ digits: Int) -> String {
        var text = String(format: "%.\(digits)f", x)
        if text.contains(".") {
            while text.hasSuffix("0") { text.removeLast() }
            if text.hasSuffix(".") { text.removeLast() }
        }
        return text
    }
    static func signif(_ x: Double, _ digits: Int) -> String { round(x, max(0, digits - 1 - Int(log10(abs(x)).rounded(.down)))) }
    static func residuals(_ model: BartModel, _ x: DataTable, _ y: [Double]) throws -> [Double] {
        zip(y, try model.predict(x)).map { $0 - $1 }
    }
    /// L1, L2, RMSE and pseudo-R^2 of predictions, computed by the engine as R computes them
    static func errors(_ y: [Double], _ yHat: [Double]) -> [Double] {
        let e = try! Bart.regressionErrors(y, yHat)
        return [e.l1, e.l2, e.rmse, e.pseudoRsq]
    }
    static func regression(_ model: BartModel, _ x: DataTable, _ y: [Double]) throws {
        let e = errors(y, try model.predict(x))
        let sigsqs = try model.sigsqs()
        print("bartMachine for regression\n")
        print("training data size: n = \(y.count) and p = \(model.featureNames.count)")
        print("\(model.numChains) chains, \(model.numTrees) trees, \(model.numBurnIn) burn-in and \(model.numDraws) post. samples\n")
        print("avg sigsq estimate after burn-in: \(round(Bart.mean(sigsqs), 5))")
        print("split R-hat for sigsq: \(String(format: "%.3f", try model.convergence().rhat)) (\(model.numChains) chains)\n")
        print("in-sample statistics:\n L1 = \(round(e[0], 2))\n L2 = \(round(e[1], 2))\n rmse = \(round(e[2], 2))\n Pseudo-Rsq = \(round(e[3], 4))")
        print("p-val for shapiro-wilk test of normality of residuals: \(round(try Bart.shapiroWilk(try residuals(model, x, y)).pValue, 5))")
    }
    /// R's confusion matrix: rows the actual classes, columns the predicted ones, with the shares of errors. The counts come from the engine, as
    /// R's: levels[0] is the class whose probability is given, predicted where it is above probRule.
    static func confusion(_ actual: [String?], _ probability: [Double], _ probRule: Double, _ levels: [String]) throws {
        let errors = try Bart.classificationErrors(actual.map { $0 == levels[0] ? 1 : 0 }, probability, probRule: probRule)
        let n = errors.counts
        func row(_ label: String, _ a: Double, _ b: Double, _ c: Double) {
            print(label.padding(toLength: 10, withPad: " ", startingAt: 0) + String(format: " %12.3f %13.3f %12.3f", a, b, c))
        }
        func right(_ text: String, _ width: Int) -> String { String(repeating: " ", count: max(0, width - text.count)) + text }
        print(String(repeating: " ", count: 10) + " " + right("predicted \(levels[0])", 12) + " " + right("predicted \(levels[1])", 13) + " model errors")
        for i in 0..<2 {
            row("actual \(levels[i])", Double(n[i][0]), Double(n[i][1]), Double(n[i][1 - i]) / Double(n[i][0] + n[i][1]))
        }
        row("use errors", Double(n[1][0]) / Double(n[0][0] + n[1][0]), Double(n[0][1]) / Double(n[0][1] + n[1][1]),
            errors.misclassified)
    }
    static func classification(_ model: BartModel, _ x: DataTable, _ y: [String?], _ probRuleClass: Double) throws {
        print("bartMachine for classification\n")
        print("training data size: n = \(y.count) and p = \(model.featureNames.count)")
        print("\(model.numChains) chains, \(model.numTrees) trees, \(model.numBurnIn) burn-in and \(model.numDraws) post. samples\n")
        print("split R-hat for num leaves: \(String(format: "%.3f", try model.convergence().rhat)) (\(model.numChains) chains)\n\nconfusion matrix:\n")
        let labels = model.classLabels!
        try confusion(y, try model.predict(x), probRuleClass, [labels.positive, labels.negative])
    }
    /// R's quantile(), type 7, without repeated values
    static func quantiles(_ v: [Double], _ probabilities: [Double]) -> [Double] {
        let s = v.filter { !$0.isNaN }.sorted()
        var out: [Double] = []
        for p in probabilities {
            let h = Double(s.count - 1) * p
            let lo = Int(h.rounded(.down))
            let q = lo + 1 < s.count ? s[lo] + (h - Double(lo)) * (s[lo + 1] - s[lo]) : s[lo]
            if !out.contains(q) { out.append(q) }
        }
        return out
    }
    static func save(_ figure: Figure, _ name: String, _ width: Int, _ height: Int) throws {
        try figure.png(width: width, height: height).write(to: figures.appendingPathComponent(name))
    }
}

print("bartMachine engine \(Bart.engineVersion)")
```

```text
bartMachine engine 2.3.0
```

The class `ClassLabels` and the order of the levels in `Report.confusion` are explained in the section on classification.

## bartMachine Package Features for Regression

### Computing parameters and the data

R's vignette starts with `set_bart_machine_num_cores(4)`. Here the threads are given to each call (`run` above), and the four chains that
R's four cores imply are set in every model.

The first sections use automobile data from the UCI Machine Learning Repository (Bache and Lichman 2013), which is included in the R package.
The n = 201 observations are automobiles, and the goal is to predict the logarithm of each automobile's price from 25 features (15 continuous
and 10 nominal), first explored by Kibler, Aha and Albert (1989). The data contain missing values. As in R's vignette, we first omit the 41 rows
with missing values (they are kept in the section on missing data) and make the predictors X and the response y. As R's `na.omit()` and model
matrix do, the factors keep only the levels that occur in the remaining rows.

```swift
let automobile = try Frame.read(data.appendingPathComponent("automobile.csv")).completeRows()
let y = automobile.numbers("log_price")
let xFrame = automobile.without("log_price")
let x = try xFrame.table()
print("\(x.rowCount) rows, \(x.names.count) columns")
```

```text
160 rows, 24 columns
```

### Model building

The default hyperparameters follow the recommendations of Chipman, George and McCulloch (2010): m = 50 trees, α = 0.95, β = 2,
k = 2, q = 0.9, ν = 3, and the probabilities of the GROW / PRUNE / CHANGE steps are 28% / 28% / 44%. There are 250 burn-in Gibbs samples
and 1,000 posterior samples, and the predictors are equally important a priori. These defaults are the engine's, which `BartOptions()` holds.
Here is a default model, with a seed and R's four chains:

```swift
var options = BartOptions()
options.numChains = 4
options.seed = 1
let bartMachine = try BartModel.fit(x, .numeric(y), options: options, run: run)
print(bartMachine)
```

```text
BartModel(regression, 50 trees, 1000 draws, 41 features)
```

R prints a summary of the model. `Report.regression` prints the same lines (R's numbers, which the script checks):

<!-- R: 599 -->
```swift
try Report.regression(bartMachine, x, y)
```

```text
bartMachine for regression

training data size: n = 160 and p = 41
4 chains, 50 trees, 250 burn-in and 1000 post. samples

avg sigsq estimate after burn-in: 0.00756
split R-hat for sigsq: 1.259 (4 chains)

in-sample statistics:
 L1 = 7.99
 L2 = 0.64
 rmse = 0.06
 Pseudo-Rsq = 0.9792
p-val for shapiro-wilk test of normality of residuals: 0.03686
```

Line 3 gives the size of the data: p = 41 predictors, as each factor becomes an indicator per level. Line 4 gives the chains, trees and
samples. Line 6 is the estimate of σ² (the average of the draws that go with the kept trees), and line 7 the split R̂ of the
σ² draws across the four chains; values above 1.01 suggest that the chains have not converged to the same distribution (see the section on
convergence). The in-sample statistics follow, and the p value of the Shapiro-Wilk test of the normality of the residuals: here normality is
rejected at the 5% level. Two lines of R's summary are missing: the estimate of σ² by least squares, which sets the prior of σ²
(the engine computes it, but this package does not return it), and the p value of the t-test that the residuals have mean zero (R's 0.98717),
for which Foundation has no t distribution.

Out-of-sample statistics, to see how much the model overfits, come from k-fold cross-validation. `Bart.crossValidate` predicts every row by a
model built without its fold; with a seed, the folds are R's. R builds the models of the folds of a regression with one chain each, so we do too:

<!-- R: 651 -->
```swift
var oneChain = options
oneChain.numChains = 1
let tenFold = try Bart.crossValidate(x, .numeric(y), options: oneChain, grid: Grid(k: [2]), folds: .random(10), run: run)
let oos = Report.errors(y, tenFold.predictions.column(0))
print("L1_err \(Report.signif(oos[0], 7))\nL2_err \(Report.signif(oos[1], 7))\nrmse \(Report.signif(oos[2], 7))\nPseudoRsq \(Report.signif(oos[3], 7))")
```

```text
L1_err 15.78809
L2_err 2.656846
rmse 0.1288615
PseudoRsq 0.9141678
```

The out-of-fold predictions are in `tenFold.predictions`. The pseudo-R² is lower out of sample than in sample, so the model overfits
slightly (the training sets of the folds are also 10% smaller). Folds can also be given, a fold number per row, to keep related rows together or
to compare models on the same folds.

How the number of trees m affects performance can be seen with `Bart.rmseByNumTrees`, which builds models with different numbers of trees on
random splits of the data. R's vignette goes up to 5,000 trees with 200 replicates, which takes about an hour on ten cores; we run the defaults
of R's `rmse_by_num_trees()` instead (up to 200 trees, 4 replicates, 30% held out), so this figure is not that of R's vignette:

```swift
let numTrees = [5, 10, 20, 30, 40, 50, 100, 150, 200]
let rmses = try Bart.rmseByNumTrees(x, .numeric(y), options: options, numTrees: numTrees, numReplicates: 4, heldOut: 0.3, run: run)
try Report.save(try Plots.rmseByNumTrees(numTrees: numTrees, rmses: rmses), "rmse_by_num_trees.png", 700, 500)
```

![Out-of-sample RMSE by the number of trees](rmse_by_num_trees.png)

The error falls quickly up to about m = 50 and only slowly after that; R's vignette finds the RMSE with 5,000 trees about 3% lower than with 50,
at roughly a hundred times the computing time. That is why 50 is the default.

Other hyperparameters can be chosen by cross-validation over a grid (BART-cv in Chipman, George and McCulloch 2010), as R's `bartMachineCV` does.
Its default grid for regression crosses m ∈ {50, 200}, k ∈ {2, 3, 5} and the pairs (ν, q) ∈ {(3, 0.90), (3, 0.99), (10, 0.75)},
with 5 folds. A `Grid` holds every combination of the values it is given, so the pairs of (ν, q) are three grids made one by `Grid.concat`.
That matters for the numbers: settings that differ only in (ν, q) share one model per fold, whose posterior draws are reweighted by the ratio of
the priors of σ², and which model they share depends on the settings in the grid. The winner is then built on all the data:

<!-- R: 737 -->
```swift
let regressionGrid = Grid.concat([
    Grid(k: [2, 3, 5], q: [0.9], nu: [3], numTrees: [50, 200]),
    Grid(k: [2, 3, 5], q: [0.99], nu: [3], numTrees: [50, 200]),
    Grid(k: [2, 3, 5], q: [0.75], nu: [10], numTrees: [50, 200]),
])
let cv = try Bart.crossValidate(x, .numeric(y), options: oneChain, grid: regressionGrid, folds: .random(5), run: run)
var cvOptions = cv.points[cv.best]
cvOptions.numChains = 4
let bartMachineCv = try BartModel.fit(x, .numeric(y), options: cvOptions, run: run)
print("  bartMachine CV win: k: \(Report.round(cvOptions.k, 2)) nu, q: \(Report.round(cvOptions.nu, 2)), \(Report.round(cvOptions.q, 2)) m: \(cvOptions.numTrees)")
```

```text
  bartMachine CV win: k: 2 nu, q: 3, 0.99 m: 200
```

`cv.errors` holds the out-of-fold RMSE of every point of the grid. The cross-validated model has more trees. It fits better in sample
(L1 = 7.30, L2 = 0.56 and pseudo-R² = 0.982, against 7.99, 0.64 and 0.979 for the default model) and slightly better out of sample (this slightly favors it,
as its settings were chosen on the same data). In sample:

```swift
let inSample = Report.errors(y, try bartMachineCv.predict(x))
print("in sample: L1 \(Report.round(inSample[0], 2)), L2 \(Report.round(inSample[1], 2)), pseudo-R^2 \(Report.round(inSample[3], 3))")
```

```text
in sample: L1 7.3, L2 0.56, pseudo-R^2 0.982
```

Out of sample, by 10-fold cross-validation with its settings:

<!-- R: 761 -->
```swift
var cvOneChain = cvOptions
cvOneChain.numChains = 1
let tenFoldCv = try Bart.crossValidate(x, .numeric(y), options: cvOneChain, grid: Grid(k: [2]), folds: .random(10), run: run)
let outOfSample = Report.errors(y, tenFoldCv.predictions.column(0))
print("L1_err \(Report.signif(outOfSample[0], 7))\nL2_err \(Report.signif(outOfSample[1], 7))\nrmse \(Report.signif(outOfSample[2], 7))\n"
      + "PseudoRsq \(Report.signif(outOfSample[3], 7))")
```

```text
L1_err 15.1241
L2_err 2.38429
rmse 0.122073
PseudoRsq 0.922973
```

The hyperparameter α of the tree prior, which sets how likely nodes are to split a priori, can be cross-validated too. By default it
stays at 0.95; here we add 0.5, which favors smaller trees, and print the lowest out-of-fold RMSE at each value:

<!-- R: 776 -->
```swift
let alphaGrid = Grid.concat([
    Grid(k: [2, 3, 5], q: [0.9], nu: [3], alpha: [0.5, 0.95], numTrees: [50, 200]),
    Grid(k: [2, 3, 5], q: [0.99], nu: [3], alpha: [0.5, 0.95], numTrees: [50, 200]),
    Grid(k: [2, 3, 5], q: [0.75], nu: [10], alpha: [0.5, 0.95], numTrees: [50, 200]),
])
let alphaCv = try Bart.crossValidate(x, .numeric(y), options: oneChain, grid: alphaGrid, folds: .random(5), run: run)
var lowest: [Double: Double] = [:]
for (point, error) in zip(alphaCv.points, alphaCv.errors) {
    lowest[point.alpha] = min(lowest[point.alpha] ?? .infinity, error)
}
print(lowest.keys.sorted().map { "\($0)" }.joined(separator: "      "))
print(lowest.keys.sorted().map { Report.signif(lowest[$0]!, 7) }.joined(separator: " "))
```

```text
0.5      0.95
0.136275 0.1283312
```

The default wins on these data. Each additional value multiplies the number of models built (here 36 grid points instead of 18). The search
strategies of R's `bartMachineCV` (`search = "random"`, `"halving"`, `"bayesopt"`) and its shorter chains for the comparison (`cv_chain_share`)
are not in this package; the grid is.

The hyperparameter k can also be drawn along with the trees, so that one model averages over it: `sampleK = true` gives the variance of the
leaf values an inverse gamma prior. On real classification data this lowered the Brier score about as much as cross-validating k, in a few
percent of the time; for regression it made little difference.

Predictions are made with `predict`. Here are the fits of the first seven observations:

<!-- R: 828 -->
```swift
let firstSeven = try bartMachineCv.predict(try xFrame.rows(Array(0..<7)).table())
print(firstSeven.map { Report.round($0, 6) }.joined(separator: " "))
```

```text
9.487417 9.773217 9.801512 10.050428 9.673369 9.693852 9.90826
```

New data are matched to the training columns by name, and their factors by the names of the levels.

### Assumption checking

The residuals should be normal and their variance should not depend on the prediction. `Plots.residuals` draws a QQ-plot and the residuals by
the prediction, as R's `check_bart_error_assumptions` does:

```swift
let (qq, vsFitted) = try Plots.residuals(bartMachineCv, data: x, y: y)
try Report.save(qq, "residuals_qq.png", 600, 450)
try Report.save(vsFitted, "residuals_vs_fitted.png", 600, 450)
print("Shapiro-Wilk p = \(Report.round(try Bart.shapiroWilk(try Report.residuals(bartMachineCv, x, y)).pValue, 2))")
```

```text
Shapiro-Wilk p = 0.05
```

![QQ-plot of the residuals](residuals_qq.png) ![Residuals by prediction](residuals_vs_fitted.png)

The Shapiro-Wilk test just does not reject normality at the 5% level (p = 0.06); the QQ-plot shows a mild departure, mostly in the lower tail,
and the residual plot shows little evidence of heteroskedasticity. (The dashed line of the QQ-plot passes through the quartiles, as R's `qqline`
does.)

R's `linearity_test` checks whether the response is a linear function of the predictors: it fits a linear model and runs the omnibus permutation
test of the section on variable effects on a model of its residuals. This package has no linear model, so it is left out here; with residuals
from a linear model fitted in Swift, `Bart.permutationTest` with no columns runs the same test.

BART also requires its Gibbs sampler to converge. R's `plot_convergence_diagnostics` draws four plots, which are four figures here: the
σ² draws by iteration (the burn-in of the first chain, then the kept draws of each chain), the share of accepted Metropolis-Hastings
proposals by iteration, and the average number of leaves and the average depth of the trees:

```swift
try Report.save(try Plots.sigsqs(bartMachineCv), "convergence_sigsqs.png", 600, 420)
try Report.save(try Plots.acceptance(bartMachineCv), "convergence_acceptance.png", 600, 420)
try Report.save(try Plots.treeNumNodes(bartMachineCv), "convergence_num_nodes.png", 600, 420)
try Report.save(try Plots.treeDepths(bartMachineCv), "convergence_depths.png", 600, 420)
```

![sigma^2 by iteration](convergence_sigsqs.png) ![Acceptance](convergence_acceptance.png)
![Number of nodes](convergence_num_nodes.png) ![Tree depth](convergence_depths.png)

Each looks like a stationary process after the burn-in. Visual inspection can be complemented by numerical diagnostics that compare several
chains, the subject of the next section.

### Multiple chains and convergence diagnostics

Each chain has its own burn-in of `numBurnIn` iterations and draws `numSamples / numChains` (rounded up) samples, which are pooled. With
`dispersedStarts = true`, each chain starts from trees drawn from the tree prior instead of from stumps, so the chains start in different places.
When the training set is large, several chains with fewer draws each are preferable to one long chain: Tan and Roy (2024) show that the number of
iterations that the BART sampler needs to reach the region of high posterior probability grows with n.

We illustrate with the Friedman function (equation (8) in the section on informed priors) with n = 500 and p = 10 predictors, five of which
are noise. R draws these data with its own random numbers, so they are read from the file that R wrote:

<!-- R: 972 -->
```swift
let friedman = try Frame.read(data.appendingPathComponent("friedman_chains.csv"))
let xFr = try friedman.without("y").table()
let yFr = friedman.numbers("y")
var dispersed = options
dispersed.dispersedStarts = true
let bartMachineFr = try BartModel.fit(xFr, .numeric(yFr), options: dispersed, run: run)
let fr = try bartMachineFr.convergence()
print("\(bartMachineFr.numChains) chains of \(bartMachineFr.numDraws / bartMachineFr.numChains) post burn-in draws each, started from trees drawn from the prior")
print("  sigsq       R-hat \(String(format: "%.3f", fr.rhat))  ESS bulk \(Int(fr.essBulk.rounded()))  ESS tail \(Int(fr.essTail.rounded()))")
```

```text
4 chains of 250 post burn-in draws each, started from trees drawn from the prior
  sigsq       R-hat 1.177  ESS bulk 16  ESS tail 42
```

`convergence()` gives the rank-normalized split R̂ and the bulk and tail effective sample sizes (ESS) of Vehtari et al. (2021) for
σ² (for classification, for the number of leaves). R's `bart_machine_convergence_diagnostics` reports more: the same for the number of
leaves and for the posterior draws of f(x) at 50 training rows, and Geweke's z-scores (in R's vignette: number of leaves
R̂ = 1.288; f(x) R̂ up to 1.790). This package does not compute those; the draws they come from are there
(`treeNumNodes()`, `posterior()`).

Here the chains clearly disagree: the default 250 burn-in iterations are not enough for chains that start far apart. BART chains mix slowly, so
R̂ is often above 1.01 at the default chain lengths. A longer burn-in and longer chains are the remedy when R̂ is large. The plot of
σ² shows the slow descent of σ² in the first chain:

```swift
try Report.save(try Plots.sigsqs(bartMachineFr), "convergence_chains_sigsqs.png", 800, 450)
```

![sigma^2 of the four chains](convergence_chains_sigsqs.png)

Successive draws of a chain are strongly autocorrelated. With `thin = 20`, a chain runs 20 Gibbs iterations after burn-in for every draw it
keeps, so the same number of draws covers a longer stretch of the chain. For the model above:

<!-- R: 1086 -->
```swift
var thinned = dispersed
thinned.thin = 20
let bartMachineThin = try BartModel.fit(xFr, .numeric(yFr), options: thinned, run: run)
let thin = try bartMachineThin.convergence()
print("sigsq: rhat \(Report.round(thin.rhat, 2)) ess_bulk \(Report.round(thin.essBulk, 2)) ess_tail \(Report.round(thin.essTail, 2))")
```

```text
sigsq: rhat 1.17 ess_bulk 16.2 ess_tail 68.51
```

The R̂ of σ² hardly changed (1.18 without thinning, 1.17 with it), and its tail effective sample size rose from 42 to
69, with the same 1,000 draws (R's vignette shows the number of leaves too: its R̂ fell from 1.29 to 1.05). The chains still do not agree, so thinning does not replace a longer burn-in. There is also a
faster way to a good start: with `numWarmStart = 5`, the first 5 burn-in iterations draw every tree from the root down, scoring the split values of
all predictors (He and Hahn 2023).

### Credible intervals and prediction intervals

If we believe the priors and the model, the posterior draws give the approximate posterior distribution of f(x), and its quantiles are
Bayesian credible intervals for the conditional expectation E(Y | X). A prediction interval is for a new response: given a posterior
sample, a new response is normal around its prediction with that sample's σ², so the posterior predictive distribution is an equal mixture
of as many normal distributions as there are samples, and the interval has its quantiles as ends. For the 100th observation of the training data:

<!-- R: 1136 -->
```swift
let row100 = try xFrame.rows([99]).table()
let credible = try bartMachineCv.credibleIntervals(row100, coverage: 0.95)
print("ci_lower ci_upper\n\(Report.round(credible.lower[0], 2)) \(Report.round(credible.upper[0], 2))")
```

```text
ci_lower ci_upper
8.75 8.99
```

<!-- R: 1144 -->
```swift
let prediction = try bartMachineCv.predictionIntervals(row100, coverage: 0.95)
print("pi_lower pi_upper\n\(Report.round(prediction.lower[0], 2)) \(Report.round(prediction.upper[0], 2))")
```

```text
pi_lower pi_upper
8.66 9.07
```

The prediction intervals are wider, as they hold the noise too. The draws themselves are returned by `posterior()`, a matrix with a row per row
of the data and a column per draw, from which any posterior summary can be computed.

How often the intervals contain their target can be checked when f is known. A credible interval is for f(x), so it is compared with
the true f(x); a prediction interval is for a new response, so it is compared with responses that were not used to build the model.
We use the model of the Friedman function above and 10,000 new observations (drawn by R, with f):

<!-- R: 1182 -->
```swift
let test = try Frame.read(data.appendingPathComponent("friedman_intervals_test.csv"))
let xTest = try test.without("y", "f").table()
let fTest = test.numbers("f"), yTest = test.numbers("y")
let ci = try bartMachineFr.credibleIntervals(xTest, coverage: 0.95)
print(Double(fTest.indices.filter { ci.lower[$0] <= fTest[$0] && fTest[$0] <= ci.upper[$0] }.count) / Double(fTest.count))
```

```text
0.9733
```

<!-- R: 1189 -->
```swift
let pred = try bartMachineFr.predictionIntervals(xTest, coverage: 0.95)
print(Double(yTest.indices.filter { pred.lower[$0] <= yTest[$0] && yTest[$0] <= pred.upper[$0] }.count) / Double(yTest.count))
```

```text
0.9705
```

The 95% credible intervals contain the true f(x) for 97.33% of the new observations, and the 95% prediction intervals contain the new
response for 97.05%. The plots show the first 500 of them; a blue dot is a value inside its interval, a red cross one outside:

```swift
let xShown = try test.without("y", "f").rows(Array(0..<500)).table()
let yHatShown = try bartMachineFr.predict(xShown)
try Report.save(try Plots.yVsYhat(y: Array(fTest[..<500]), yHat: yHatShown, ends: try bartMachineFr.credibleIntervals(xShown, coverage: 0.95),
                                  intervals: .credible, coverage: 0.95, inSample: false), "y_vs_yhat_credible.png", 600, 500)
try Report.save(try Plots.yVsYhat(y: Array(yTest[..<500]), yHat: yHatShown, ends: try bartMachineFr.predictionIntervals(xShown, coverage: 0.95),
                                  intervals: .prediction, coverage: 0.95, inSample: false), "y_vs_yhat_prediction.png", 600, 500)
```

![Credible intervals against the true f(x)](y_vs_yhat_credible.png)
![Prediction intervals against y](y_vs_yhat_prediction.png)

**Warning: use several chains for intervals.** With a single chain and the default of 50 trees, credible intervals are too narrow. Over 40
simulated data sets of the Friedman function, 95% credible intervals from one chain contained the true f(x) only 89% of the time for
n = 250 and 85% for n = 1,000; with four chains and the same total number of draws this rose to 97% for both. We therefore recommend
`numChains = 4` or more whenever intervals are of interest; the chains do not need several threads, although they run faster on them.

### Variable importance

Which variables are most important? The inclusion proportion of a predictor is the share of the splitting rules among the posterior draws of the
sum of trees that split on it (Chipman, George and McCulloch 2010). `inclusionProportions()` gives them for one model; models built on the same
data differ, so R's `investigate_var_importance` averages over 20 models: the model itself and 19 new ones with its settings, which
`Bart.variableImportance` builds:

```swift
let replicates = try Bart.variableImportance(x, .numeric(y), options: cvOptions, numModels: 19, run: run)
let shares = [try bartMachineCv.inclusionProportions()] + (0..<19).map { replicates.inclusion.row($0) }
let importance = VariableImportance(featureNames: replicates.featureNames, inclusion: Matrix(rows: shares))
try Report.save(try Plots.variableImportance(importance), "variable_importance.png", 1000, 500)
```

![Inclusion proportions](variable_importance.png)

The segments atop the bars are 95% confidence intervals. The predictors with inclusion proportions of zero have a single value in the data (after
the rows with missing values were dropped).

With `countTrees` true, the proportions count, for each predictor, the trees that use it in at least one splitting rule. This counts a predictor
once per tree however many times the tree splits on it, so predictors that trees split on repeatedly (e.g., to fit a nonlinear effect) count for
less. R's vignette averages five models, the first of them the model itself; this package counts trees only in new models (a model's own counts
are by splits), so the average below is over five new models and differs from R's (horsepower 0.089, curb_weight 0.089, width 0.074, city_mpg
0.067, length 0.061):

```swift
let byTrees = try Bart.variableImportance(x, .numeric(y), options: cvOptions, numModels: 5, countTrees: true, run: run)
let meanByTrees = byTrees.mean
print(meanByTrees.indices.sorted { meanByTrees[$0] > meanByTrees[$1] }.prefix(5)
    .map { "\(byTrees.featureNames[$0]) \(Report.round(meanByTrees[$0], 3))" }.joined(separator: "  "))
```

```text
curb_weight 0.085  horsepower 0.063  width 0.062  city_mpg 0.053  highway_mpg 0.045
```

The counts of every draw are in `splitCounts()`.

### Variable effects

Does x_j affect the response, controlling for the other variables? This is roughly analogous to the t-test of ordinary least
squares, without the linearity. We record the pseudo-R² of the model built with the original data, then permute the column x_j,
which destroys any relation between x_j and y, build a model of these data and record its "null" pseudo-R², and repeat to get a
null distribution. The p value is the share of the pseudo-R²'s, the observed one counted among them, that are at least as large as the
observed one: if b of B null samples are, p = (b + 1)/(B + 1), which is never zero (Phipson and Smyth 2010). The test is conditional on the
BART model and its priors being true.

A set of covariates is tested by permuting their rows together, which keeps the relations among them (roughly a partial F-test). Whether
*any* covariate matters is tested by permuting the response (the omnibus test, roughly the overall F-test). `Bart.permutationTest` takes the
names of the columns to permute, none for the omnibus test; a factor is permuted as one column, with all its indicators. The models of the null
samples have the settings of the model, also its number of chains, and are built in parallel:

<!-- R: 1415 -->
```swift
let covariateSets: [(String, [String])] = [("width", ["width"]), ("body_style", ["body_style"]), ("top_10", ["width", "curb_weight", "city_mpg", "length",
    "horsepower", "body_style", "engine_size", "highway_mpg", "peak_rpm", "wheel_base"]), ("omnibus", [])]
for (title, covariates) in covariateSets {
    let covTest = try Bart.permutationTest(x, .numeric(y), options: cvOptions, columns: covariates, numPermutations: 100, run: run)
    print("\(title): p = \(Report.signif(covTest.pValue, 7))")
    try Report.save(try Plots.permutationTest(covTest, classification: false, rowCount: x.rowCount, title: "bartMachine test for importance of \(title)"),
                    "cov_test_\(title).png", 600, 450)
}
```

```text
width: p = 0.980198
body_style: p = 0.5247525
top_10: p = 0.02970297
omnibus: p = 0.00990099
```

![width](cov_test_width.png) ![body_style](cov_test_body_style.png)
![The 10 most split-on variables](cov_test_top_10.png) ![All covariates](cov_test_omnibus.png)

The bars show the pseudo-R² of the 100 null samples and the blue line that of the model. The effect of `width` is not significant
(p = 0.98), although it is among the most split-on variables: this is an easy prediction problem with many collinear predictors, and when
`width` is permuted, the model recovers its information from `length`, `curb_weight`, `wheel_base` and the other size-related predictors. Nor is
that of `body_style` (p = 0.52). The ten most split-on variables together have an effect (p = 0.03), but not a strong one, although they
clearly matter. The reason is the test statistic, the *in-sample* pseudo-R²: a model with 200 trees fits its training data closely whatever
its predictors are. A large p value is therefore no proof that a variable is useless. The omnibus test is significant (p < 0.01), as expected.
R's `stop_alpha`, which ends a test as soon as it cannot reject any more, is not in this package.

### Partial dependence

How does x_j affect the response on average, after controlling for the other predictors? Friedman's (2001) partial dependence function

    f_j(x_j) = E over x_-j of f(x_j, x_-j) = ∫ f(x_j, x_-j) dP(x_-j)

is estimated by f̂_j(x_j) = (1/n) Σ_i f̂(x_j, x_-j,i), the average prediction over the
training data with x_j set to a value. Computed for every posterior draw, it gives credible bands. R plots it at the 5%, 10%, 20%,
..., 90% and 95% quantiles of the predictor (R's default quantiles, which `Report.quantiles` computes):

```swift
let levels = [0.05, 0.1, 0.2, 0.3, 0.4, 0.5, 0.6, 0.7, 0.8, 0.9, 0.95]
for feature in ["horsepower", "stroke"] {
    let at = Report.quantiles(xFrame.numbers(feature), levels)
    let pd = try bartMachineCv.partialDependence(x, feature: feature, values: at)
    try Report.save(try Plots.partialDependence(values: at, averages: pd, feature: feature, classification: false), "pd_\(feature).png", 600, 450)
    let average = pd.rowMeans
    let dollars = NumberFormatter()
    dollars.numberStyle = .decimal
    dollars.maximumFractionDigits = 0
    print("\(feature) from \(Report.round(at[0], 2)) to \(Report.round(at.last!, 2)): price from $\(dollars.string(from: NSNumber(value: exp(average[0])))!) "
          + "to $\(dollars.string(from: NSNumber(value: exp(average.last!)))!)")
}
```

```text
horsepower from 61.9 to 160: price from $9,394 to $11,577
stroke from 2.64 to 3.58: price from $10,799 to $10,217
```

![Partial dependence on horsepower](pd_horsepower.png) ![Partial dependence on stroke](pd_stroke.png)

Over most of the range of `horsepower`, the price is predicted to increase by about $1,750, holding all else constant. `stroke` seemed to be
relatively unimportant by its inclusion proportion, and its partial dependence confirms this, with a very small, yet nonlinear, average partial
effect. The averages of every draw are in `pd` (a row per value and a column per draw), for plots of your own.

### Incorporating missing data

bartMachine handles missing values inside the trees with "Missing Incorporated in Attributes" (Twala, Jones and Hand 2008; Kapelner and Bleich
2015): a splitting rule can also send the missing values to the left or the right, and with `missingIndicators = true` the trees can split on
whether a predictor is missing, through an indicator per predictor with missing values. We now use all 201 automobiles:

```swift
let automobileAll = try Frame.read(data.appendingPathComponent("automobile.csv"))
let yAll = automobileAll.numbers("log_price")
let xAllFrame = automobileAll.without("log_price")
let xAll = try xAllFrame.table()
var missingOptions = options
missingOptions.useMissingData = true
missingOptions.missingIndicators = true
let bartMachineMissing = try BartModel.fit(xAll, .numeric(yAll), options: missingOptions, run: run)
```

<!-- R: 1562 -->
```swift
try Report.regression(bartMachineMissing, xAll, yAll)
```

```text
bartMachine for regression

training data size: n = 201 and p = 50
4 chains, 50 trees, 250 burn-in and 1000 post. samples

avg sigsq estimate after burn-in: 0.00879
split R-hat for sigsq: 1.409 (4 chains)

in-sample statistics:
 L1 = 10.9
 L2 = 0.95
 rmse = 0.07
 Pseudo-Rsq = 0.9811
p-val for shapiro-wilk test of normality of residuals: 0.22953
```

The output reflects all the data: 41 more observations, and p increased from 41 to 50. The nine new predictors are:

```swift
print(bartMachineMissing.featureNames.filter { !bartMachine.featureNames.contains($0) })
```

```text
["engine_location_rear", "engine_type_rotor", "fuel_system_4bbl", "fuel_system_spfi", "M_normalized_losses", "M_bore", "M_stroke", "M_horsepower", "M_peak_rpm"]
```

The first two are levels of `engine_location` and `engine_type` that occur only in the rows with missing values, the next two levels of
`fuel_system`, and the last five indicate missing values of the predictors that have them.

Missing values are also handled in prediction, where they make the credible intervals wider. For the rest of this section we use a model without
the missing-value indicators, as in the replication scripts of the original article. Suppose that `curb_weight` and `symboling` were unavailable
for the 20th automobile:

<!-- R: 1627 -->
```swift
missingOptions.missingIndicators = false
let bartMachineMissing2 = try BartModel.fit(xAll, .numeric(yAll), options: missingOptions, run: run)
let xStar = xAllFrame.rows([19])
let before = try bartMachineMissing2.credibleIntervals(try xStar.table(), coverage: 0.95)
print("ci_lower ci_upper\n\(Report.round(before.lower[0], 2)) \(Report.round(before.upper[0], 2))")
```

```text
ci_lower ci_upper
8.62 8.9
```

<!-- R: 1635 -->
```swift
let after = try bartMachineMissing2.credibleIntervals(try xStar.withMissing("curb_weight", "symboling").table(), coverage: 0.95)
print("ci_lower ci_upper\n\(Report.round(after.lower[0], 2)) \(Report.round(after.upper[0], 2))")
```

```text
ci_lower ci_upper
8.61 9.31
```

To impute missing values instead, do so before building the model.

### Variable selection

The variable selection of Bleich et al. (2014) compares the inclusion proportions of the predictors with their null distribution, which comes
from models of permuted responses; three rules (local, global max and global SE, described in R's vignette) select at three levels of
stringency. `Bart.selectVariables` averages the proportions of 10 models of the data and builds 100 models of permuted responses with 20 trees
each, as R's `var_selection_by_permute`; R builds the permuted models of a regression with one chain:

```swift
var selectionOptions = missingOptions
selectionOptions.numChains = 1
let vs = try Bart.selectVariables(xAll, .numeric(yAll), options: selectionOptions, numForAverage: 10, numPermutations: 100, numTrees: 20, run: run)
try Report.save(try Plots.variableSelection(vs), "variable_selection.png", 1000, 800)
func byInclusion(_ features: [String]) -> [String] {
    features.sorted { vs.inclusion[vs.featureNames.firstIndex(of: $0)!] > vs.inclusion[vs.featureNames.firstIndex(of: $1)!] }
}
print("local:      \(byInclusion(vs.local))")
print("global max: \(byInclusion(vs.globalMax))")
print("global SE:  \(byInclusion(vs.globalSe))")
```

```text
local:      ["body_style_convertible", "engine_type_l"]
global max: []
global SE:  []
```

![Variable selection](variable_selection.png)

These are R's selections (in R's order, by inclusion). In the top panel, the "local" procedure: a predictor is selected (a solid dot) if its
inclusion proportion exceeds the green line, a threshold from its own permutation distribution. In the bottom panel, the red line is the cutoff of
the "global max" procedure, and the blue lines those of the "global SE" procedure. Usually the two global procedures select similarly, as both are
stringent. R chooses between the three by cross-validation (`var_selection_by_permute_cv`, whose "best" here is the local procedure); this
package does not have that function.

### Informed prior information on covariates

Bleich et al. (2014) propose a way to bring prior information about the predictors into the model: covariates believed to influence the response
are proposed more often as candidates for splitting rules. We illustrate it on the Friedman (1991) function

    y = 10 sin(π x1 x2) + 20 (x3 - 0.5)² + 10 x4 + 5 x5 + ε,   ε ~ N(0, σ²)   (8)

with σ = 1, five predictors that matter and 95 that do not, 500 observations for training and 500 for testing (drawn by R). The prior gives
the five true covariates ten times the weight of the others; weights are normalized by the engine:

<!-- R: 1811 -->
```swift
let informedTrain = try Frame.read(data.appendingPathComponent("friedman_informed_train.csv"))
let informedTest = try Frame.read(data.appendingPathComponent("friedman_informed_test.csv"))
let xInf = try informedTrain.without("y").table(), xInfTest = try informedTest.without("y").table()
let yInf = informedTrain.numbers("y"), yInfTest = informedTest.numbers("y")
var fixedWeights = options
fixedWeights.sparse = false
var informed = fixedWeights
informed.covPriorVec = (0..<100).map { $0 < 5 ? 10 : 1 }
let bartMachineDefault = try BartModel.fit(xInf, .numeric(yInf), options: fixedWeights, run: run)
let bartMachineInformed = try BartModel.fit(xInf, .numeric(yInf), options: informed, run: run)
print(Report.signif(Report.errors(yInfTest, try bartMachineDefault.predict(xInfTest))[2], 7))
```

```text
1.570589
```

<!-- R: 1820 -->
```swift
print(Report.signif(Report.errors(yInfTest, try bartMachineInformed.predict(xInfTest))[2], 7))
```

```text
1.247462
```

The test RMSE is much lower with the properly informed prior. (Both fits fix the weights with `sparse = false`; see below for the default.)

Which predictors matter is often unknown. It can be learned: with `sparse = true`, the default since version 2.3.0 (an option since 2.2.0), the
weights are parameters with the sparse Dirichlet prior of Linero (2018), drawn in every Gibbs iteration from the second half of the burn-in on,
and the prior vector gives their prior means:

<!-- R: 1838 -->
```swift
var sparse = options
sparse.sparse = true
let bartMachineSparse = try BartModel.fit(xInf, .numeric(yInf), options: sparse, run: run)
print(Report.signif(Report.errors(yInfTest, try bartMachineSparse.predict(xInfTest))[2], 7))
```

```text
1.230399
```

In R, the posterior means of the weights (`split_probs`) single out the five predictors that matter (0.284, 0.253, 0.158, 0.142 and 0.089 for
x1, x2, x4, x3 and x5); this package does not return them. By default, the prior down-weights the indicators of a factor's levels so
that all of them together weigh as much as a numeric predictor. A split on such an indicator separates one level from all others, which is slow
when many levels behave alike; with `factorOrders = 30`, every factor with more than two levels becomes 30 numeric predictors, each with the
levels in a random order, so that a split separates two random sets of levels (Deshpande 2025).

### Interaction effect detection

Two predictors interact in a tree if they appear together on a path from the root to a leaf. Counting such pairs (a predictor may interact with
itself) over the trees and the posterior draws measures how important each interaction is. On the Friedman function with 10 predictors
(n = 500, the last five noise), averaged over 25 models as in R (the model itself and 24 new ones; the averages and standard deviations of the
new ones are combined with the model's own counts):

```swift
let interTrain = try Frame.read(data.appendingPathComponent("friedman_interactions_train.csv"))
let xIt = try interTrain.without("y").table()
let yIt = interTrain.numbers("y")
let bartMachineIt = try BartModel.fit(xIt, .numeric(yIt), options: options, run: run)
let others = try Bart.interactions(xIt, .numeric(yIt), options: options, numModels: 24, run: run)
let own = try bartMachineIt.interactionCounts()
var mean: [[Double]] = [], sd: [[Double]] = []
for i in own.indices {
    mean.append([])
    sd.append([])
    for j in own.indices {
        let (m, s, o) = (others.mean[i, j], others.sd[i, j], Double(own[i][j]))
        let sum = 24 * m + o, squares = 23 * s * s + 24 * m * m + o * o
        mean[i].append(sum / 25)   // NaN below the diagonal, as m
        sd[i].append(((squares - sum * sum / 25) / 24).squareRoot())
    }
}
let interactions = Interactions(featureNames: others.featureNames, mean: Matrix(rows: mean), sd: Matrix(rows: sd), numModels: 25)
try Report.save(try Plots.interactions(interactions, numPlot: 10), "interactions.png", 1000, 500)
```

![The ten most important interactions](interactions.png)

The interaction between x1 and x2 is far ahead of all others: the model captures the single true interaction, the sin(π x1 x2)
term. Which interactions are *significant* is not addressed here.

### Interaction constraints

`interactionConstraints` restricts which predictors may interact. It is a list of groups of predictors (by name; a factor stands for all its
indicators). Below splits on predictors of the groups, a node may only split on a predictor that shares one group with all of them; predictors
that belong to no group are unconstrained. A group of one predictor makes its effect additive. In the Friedman function only x1 and x2
interact, so we allow this interaction alone and compare with the default model on 1,000 test observations:

<!-- R: 1960 -->
```swift
let interTest = try Frame.read(data.appendingPathComponent("friedman_interactions_test.csv"))
let xItTest = try interTest.without("y").table()
let yItTest = interTest.numbers("y")
var constrained = options
constrained.interactionConstraints = [["X1", "X2"], ["X3"], ["X4"], ["X5"]]
let bartMachineConstrained = try BartModel.fit(xIt, .numeric(yIt), options: constrained, run: run)
print(Report.signif(Report.errors(yItTest, try bartMachineIt.predict(xItTest))[2], 7))
```

```text
1.218388
```

<!-- R: 1971 -->
```swift
print(Report.signif(Report.errors(yItTest, try bartMachineConstrained.predict(xItTest))[2], 7))
```

```text
1.181743
```

The noise predictors x6, …, x10 belong to no group and remain unconstrained. Correct constraints improve out-of-sample performance, as
an informed prior on the covariates does.

### Split values from a grid

By default the split value of a rule is drawn from the distinct values of the predictor in the node. With `numCuts`, it is drawn from a grid of
that many evenly spaced cuts over the range of the predictor, as other BART implementations do. Such a grid has few cuts where the values are dense
and many among the extreme values, so it can help with heavy-tailed predictors. Three log-normal predictors, two with a linear effect (drawn by R):

<!-- R: 1997 -->
```swift
let heavyTrain = try Frame.read(data.appendingPathComponent("heavy_tailed_train.csv"))
let heavyTest = try Frame.read(data.appendingPathComponent("heavy_tailed_test.csv"))
let xHeavy = try heavyTrain.without("y").table(), xHeavyTest = try heavyTest.without("y").table()
let yHeavy = heavyTrain.numbers("y"), yHeavyTest = heavyTest.numbers("y")
var seed2 = options
seed2.seed = 2
var cuts = seed2
cuts.numCuts = 100
let bartMachineHeavy = try BartModel.fit(xHeavy, .numeric(yHeavy), options: seed2, run: run)
let bartMachineGrid = try BartModel.fit(xHeavy, .numeric(yHeavy), options: cuts, run: run)
print(Report.signif(Report.errors(yHeavyTest, try bartMachineHeavy.predict(xHeavyTest))[2], 7))
```

```text
42.26121
```

<!-- R: 2013 -->
```swift
print(Report.signif(Report.errors(yHeavyTest, try bartMachineGrid.predict(xHeavyTest))[2], 7))
```

```text
36.35189
```

Over 20 such data sets the grid had the lower RMSE in all 20, but the RMSE is dominated by a few extreme observations: the median absolute error
was 3% *higher* with the grid. For predictors without heavy tails the grid was neutral or slightly worse, so it is not the default.

### Additions to the sampler of 2.3.0

R's vignette continues with five additions to the sampler of version 2.3.0, which this package does not wrap yet, so they are left out here:

- **A linear part and random intercepts** (R's `linear_covariates` and `random_intercepts`): not in this package yet.
- **Censored responses** (R's `censored` responses with an upper and a lower bound): not in this package yet.
- **Ordinal responses** (R's cumulative probit for an ordered factor): not in this package yet.
- **Heteroskedastic BART** (R's sum of trees for the log variance): not in this package yet.
- **Bayesian causal forests** (R's `bart_machine_bcf`): not in this package yet.

### Averaging several models

The Gibbs sampler can spend a long time near one mode of the posterior of the sum of trees, so models built on the same data can differ somewhat.
Averaging the predictions of several models is a simple way to average over such modes (several chains do this within one model). R's
`bartMachineArr` builds `R` models (10 by default) with the settings of a given model, and `predict_bartMachineArr` averages their predictions. Here
`Bart.replicates` builds the other models, with the same seeds as R's, so that with the model they are R's array to the last bit, and `Bart.averagePrediction` averages
their predictions (both by the engine). On the Friedman data with 10 covariates and the 1,000 test observations of the section on interaction
constraints:

<!-- R: 2285 -->
```swift
let bartMachineArr = [bartMachineIt] + (try Bart.replicates(xIt, .numeric(yIt), options: options, numModels: 9, run: run))
let yHatArr = try Bart.averagePrediction(bartMachineArr, xItTest, threads: run.threads)
print(Report.signif(Report.errors(yItTest, yHatArr)[2], 7))
```

```text
1.187795
```

compared with an RMSE of 1.218 for the single model, at ten times the cost.

### Saving models

A model is saved in the engine's own format, which every bartMachine package reads: a model saved in Swift can be loaded in R (`bart_machine_import`
reads R's export format; the engine's format is read by the packages of the other languages), Python, Julia and the others, and predicts the same
bits. The training data are not saved.

As in R's example, the model of the interaction data above (R's `bartMachine(X, y, seed = 1)`) is saved, loaded again and asked for the first
four rows:

<!-- R: 2319 -->
```swift
let saved = FileManager.default.temporaryDirectory.appendingPathComponent("bart_demo.bart")
try bartMachineIt.write(to: saved)
let loaded = try BartModel(contentsOf: saved)
let firstFour = try loaded.predict(try interTrain.without("y").rows(Array(0..<4)).table())
print(firstFour.map { Report.round($0, 6) }.joined(separator: " "))
try FileManager.default.removeItem(at: saved)
```

```text
11.793451 22.800002 17.371068 4.943553
```

The file is the engine's model file, which R's `bart_machine_save` writes too, with the same bytes for the same model. Its size in megabytes,
and whether the loaded model predicts the same:

<!-- R: 2396 -->
```swift
let demo = FileManager.default.temporaryDirectory.appendingPathComponent("bart_demo_size.bart")
try bartMachineIt.write(to: demo)
let demoSize = try FileManager.default.attributesOfItem(atPath: demo.path)[.size] as! Int
print(Double(demoSize) / 1e6)
let firstFourRows = try interTrain.without("y").rows(Array(0..<4)).table()
print(try BartModel(contentsOf: demo).predict(firstFourRows) == (try bartMachineIt.predict(firstFourRows)))
try FileManager.default.removeItem(at: demo)
```

```text
1.29143
true
```

A loaded model predicts and gives intervals, its draws of σ² and its trees, but the functions that need the training data (partial
dependence over the training data, the permutation tests, cross-validation) need the data again. The format does not hold the class labels of a
classification model: give them to `BartModel(contentsOf:classLabels:)`.

### Reproducibility

A `seed` makes a model reproducible: each chain has its own stream of the xoshiro256++ generator (Blackman and Vigna 2021), started from the
seed. With `numChains` set, a seeded model is the same for any number of threads; the seed also determines every random step of the functions
that work with the data (the folds of cross-validation, the permutations and the replicates). Using the Friedman data from above, with four
threads and with one:

```swift
let bm4 = try BartModel.fit(xIt, .numeric(yIt), options: options, run: RunOptions(threads: 4))
let bm1 = try BartModel.fit(xIt, .numeric(yIt), options: options, run: RunOptions(threads: 1))
print(try bm4.predict(xIt) == bm1.predict(xIt))
```

```text
true
```

Since version 2.2.0 a model with a given seed is the same on every platform, and in every language.

## bartMachine Package Features for Classification

The data are those of 332 Pima Indians (`Pima.te` of the R package MASS), of whom 109 were diagnosed with diabetes, the binary response. There are
seven continuous predictors (blood pressure, glucose concentration and others) and no missing values. MASS is under the GPL, so the data are not
in this repository: the code downloads them, once, from the Rdatasets collection, and checks that they are the data of R's vignette.

```swift
let pimaFile = data.appendingPathComponent("downloaded/Pima.te.csv")
let url = URL(string: "https://vincentarelbundock.github.io/Rdatasets/csv/MASS/Pima.te.csv")!
let expected = "b00bf6540cce6b6bc44ea65a149da3142b2039b37980dbcdf18d3750fc9db032"
if !FileManager.default.fileExists(atPath: pimaFile.path) {
    try FileManager.default.createDirectory(at: pimaFile.deletingLastPathComponent(), withIntermediateDirectories: true)
    try Data(contentsOf: url).write(to: pimaFile)
}
// SHA-256: CryptoKit is Apple's, so the hash comes from sha256sum (Linux) or shasum (macOS)
let hasher = Process()
hasher.executableURL = URL(fileURLWithPath: "/usr/bin/env")
hasher.arguments = FileManager.default.fileExists(atPath: "/usr/bin/sha256sum") ? ["sha256sum", pimaFile.path] : ["shasum", "-a", "256", pimaFile.path]
let hashed = Pipe()
hasher.standardOutput = hashed
try hasher.run()
hasher.waitUntilExit()
let sha256 = String(decoding: hashed.fileHandleForReading.readDataToEndOfFile(), as: UTF8.self).prefix(64)
guard sha256 == expected else {
    fatalError("\(url) has the SHA-256 \(sha256), not \(expected): the numbers below are R's only for those data")
}
let pima = try Frame.read(pimaFile).without("rownames")
let xPima = try pima.without("type").table()
let diabetes = pima.texts("type")
print("\(xPima.rowCount) rows, columns \(xPima.names), \(diabetes.filter { $0 == "Yes" }.count) with diabetes")
```

```text
332 rows, columns ["npreg", "glu", "bp", "skin", "bmi", "ped", "age"], 109 with diabetes
```

A classification model has no prior on σ², so q and ν do not apply. The response is a `Response.classes`: two labels, of which one
is the class whose probability the model predicts. R predicts the probability of the first level of the factor, here "No"; this package takes
the second label in sorted order unless it is told otherwise, so we tell it "No", which makes every probability below R's.

For classification, R's `bartMachineCV` chooses by the out-of-fold Brier score (the mean squared difference between the predicted probability
and the 0/1 outcome), over k = 2 and m ∈ {50, 200} (with `sampleK`, which draws k for classification by default since version 2.3.0, k is only the start of its draws, so R's default grid for classification has the one value 2), with the folds' models built with one chain per core, four:

<!-- R: 2533 -->
```swift
let diabetesResponse = try Response.classes(diabetes.map { $0! }, positive: "No")
let pimaCv = try Bart.crossValidate(xPima, diabetesResponse, options: options, grid: Grid(k: [2], numTrees: [50, 200]), folds: .random(5), run: run)
let isNo = diabetes.map { $0 == "No" ? 1.0 : 0.0 }
let brier = try pimaCv.points.indices.map { try Bart.classificationErrors(isNo, pimaCv.predictions.column($0)).brier }
let pimaOptions = pimaCv.points[brier.firstIndex(of: brier.min()!)!]
let bartMachinePima = try BartModel.fit(xPima, diabetesResponse, options: pimaOptions, run: run)
print("  bartMachine CV win: k: \(Report.round(pimaOptions.k, 2)) m: \(pimaOptions.numTrees)")
```

```text
  bartMachine CV win: k: 2 m: 50
```

(`CrossValidation.errors` is the misclassification rate for classification, R's `loss_function = "misclassification"`; the Brier score and the
log loss are computed from the out-of-fold probabilities.)

<!-- R: 2544 -->
```swift
try Report.classification(bartMachinePima, xPima, diabetes, 0.5)
```

```text
bartMachine for classification

training data size: n = 332 and p = 7
4 chains, 50 trees, 250 burn-in and 1000 post. samples

split R-hat for num leaves: 1.090 (4 chains)

confusion matrix:

           predicted No predicted Yes model errors
actual No       212.000        11.000        0.049
actual Yes       36.000        73.000        0.330
use errors        0.145         0.131        0.142
```

For classification, R̂ is that of the number of leaves, since there is no σ². The out-of-fold Brier score of every grid point,
lowest first:

<!-- R: 2571 -->
```swift
print("  k num_trees oos_error")
for g in brier.indices.sorted(by: { brier[$0] < brier[$1] }) {
    print("\(Report.round(pimaCv.points[g].k, 1)) \(pimaCv.points[g].numTrees) \(Report.round(brier[g], 4))")
}
```

```text
  k num_trees oos_error
2 50 0.1559
2 200 0.1569
```

On these data 50 trees are better than 200.

R's classification models have a threshold, `prob_rule_class`, above which the probability of the target class ("No") classifies a row as "No".
The model has an error rate of 33.0% for "Yes". *Raising* the threshold for "No" predicts "Yes" more often. In this package the threshold is an
argument of `classify`, not a setting of the model. R's example builds a model with the default settings (50 trees) and `prob_rule_class = 0.7`; here that model is
given the threshold when it classifies:

<!-- R: 2609 -->
```swift
let bartMachinePimaDefault = try BartModel.fit(xPima, diabetesResponse, options: options, run: run)
try Report.classification(bartMachinePimaDefault, xPima, diabetes, 0.7)
```

```text
bartMachine for classification

training data size: n = 332 and p = 7
4 chains, 50 trees, 250 burn-in and 1000 post. samples

split R-hat for num leaves: 1.090 (4 chains)

confusion matrix:

           predicted No predicted Yes model errors
actual No       177.000        46.000        0.206
actual Yes       13.000        96.000        0.119
use errors        0.068         0.324        0.178
```

This lowers the error for "Yes" to 11.9%, at the expense of the error for "No". The threshold should be chosen for the problem at hand.

Out-of-sample statistics, by 10-fold cross-validation:

<!-- R: 2639 -->
```swift
let pimaTenFold = try Bart.crossValidate(xPima, diabetesResponse, options: options, grid: Grid(k: [2]), folds: .random(10), run: run)
let oosProbabilities = pimaTenFold.predictions.column(0)
try Report.confusion(diabetes, oosProbabilities, 0.5, ["No", "Yes"])
```

```text
           predicted No predicted Yes model errors
actual No       199.000        24.000        0.108
actual Yes       46.000        63.000        0.422
use errors        0.188         0.276        0.211
```

<!-- R: 2649 -->
```swift
let oosErrors = try Bart.classificationErrors(isNo, oosProbabilities)
print("brier_score \(Report.signif(oosErrors.brier, 7))\nlog_loss \(Report.signif(oosErrors.logLoss, 7))")
```

```text
brier_score 0.1504092
log_loss 0.4653977
```

Probabilities (of "No") and labels can be predicted for any rows:

<!-- R: 2670 -->
```swift
let firstTwo = try pima.without("type").rows([0, 1]).table()
print(try bartMachinePima.predict(firstTwo).map { Report.round($0, 3) }.joined(separator: " "))
```

```text
0.41 0.892
```

```swift
print(try bartMachinePima.classify(firstTwo, threshold: 0.5).joined(separator: " "))
```

```text
Yes No
```

In the covariate tests, the statistic is the misclassification error instead of the pseudo-R², and the p value is the share of the samples,
the model counted among them, with a *lower or equal* error. The test of `age`:

<!-- R: 2698 -->
```swift
let ageTest = try Bart.permutationTest(xPima, diabetesResponse, options: pimaOptions, columns: ["age"], numPermutations: 100, run: run)
print("p = \(Report.signif(ageTest.pValue, 7))")
try Report.save(try Plots.permutationTest(ageTest, classification: true, rowCount: xPima.rowCount, title: "bartMachine test for importance of age"),
                "cov_test_age.png", 600, 450)
```

```text
p = 0.00990099
```

![Test of age](cov_test_age.png)

The effect of `age` on diabetes, controlling for the other predictors, is not significant at the 5% level, although it comes close.

Partial dependence is now on the probit scale of the probability of "No":

```swift
let gluAt = Report.quantiles(pima.numbers("glu"), levels)
try Report.save(try Plots.partialDependence(bartMachinePima, data: xPima, feature: "glu", values: gluAt), "pd_glu.png", 600, 450)
```

![Partial dependence on glucose](pd_glu.png)

As glucose increases, the probit of not having diabetes decreases roughly linearly. Credible intervals are on the probability scale; prediction
intervals do not exist for classification, as the probit model has no noise term:

<!-- R: 2746 -->
```swift
let pimaIntervals = try bartMachinePima.credibleIntervals(firstTwo, coverage: 0.95)
print("ci_lower ci_upper")
for i in 0..<2 {
    print("\(Report.round(pimaIntervals.lower[i], 3)) \(Report.round(pimaIntervals.upper[i], 3))")
}
```

```text
ci_lower ci_upper
0.136 0.737
0.712 0.99
```

`posterior()` gives the draws of the probabilities.

### More than two classes

R's vignette shows a multiclass model of the `iris` data, which is not among the data files of `bindings/vignette/data`, so the example is left out
here. A response with three or more classes makes a `MulticlassModel` in this package too, with R's three methods (`probit_independent` by
default, `sequential` and `probit`) and, for the same data, R's numbers; the guide shows it.

## Models Built on the Fits

Version 2.3.0 adds five models that are built from the regression and classification models of the previous sections: causal effects of a
treatment, survival times, competing risks, recurrent events, and responses with many zeros. Each derives data from the user's, fits one or more
ordinary BART models to them and summarizes their posterior draws. All of this is done by the C++ engine, so the same models are available in every
language that the engine is bound to; in Swift they are ``WrapperModel``, built by `fitCausal`, `fitSurvival`, `fitCompetingRisks`, `fitRecurrent` and
`fitHurdle`. They take the `BartOptions` of the fits (the prior and the chains: `numTrees`, `numSamples`, `seed`, ...), with the same defaults, and
a `WrapperOptions` for their own settings; their results are ``Results``, arrays named as in R. As above, `numChains = 4` makes the numbers R's,
whose vignette runs on four cores. Prior weights of the covariates, interaction constraints and missing covariate values work as in plain models
(the last subsection).

The data that R's vignette draws with R's random numbers are read from `bindings/vignette/data`.

### Causal effects of a treatment

`WrapperModel.fitCausal` estimates the effect of a binary treatment z on a response as Hill (2011) proposed. The response surface f(x, z)
is a BART model with the treatment as one more covariate. Every unit is predicted under treatment and under control, and the differences
f(x_i, 1) - f(x_i, 0) of the posterior draws are draws of the individual (conditional) effects. Their averages over all units, the
treated and the controls are draws of the average effect (ATE), the average effect on the treated (ATT) and on the controls (ATC); they are averages
over the units in the data, the conditional average effects of R's bartCause. By default a probit BART model of the treatment is fit first, and its
posterior mean, the estimated propensity score, becomes a covariate of the response model, which protects against the confounding that the
regularization of the trees can cause (Hahn, Murray and Carvalho 2020). A binary response is fit by classification (``WrapperOptions/binary``), and
the effects are then differences of probabilities.

<!-- R: 2927 -->
```swift
let causalData = try Frame.read(data.appendingPathComponent("causal.csv"))
var wrapperFits = BartOptions()
(wrapperFits.numChains, wrapperFits.seed) = (4, 1)
let causal = try WrapperModel.fitCausal(try causalData.without("z", "y").table(), treatment: causalData.numbers("z"), y: causalData.numbers("y"),
                                        options: wrapperFits, run: run)
let causalSummary = try causal.summary()
let causalEstimates = try causalSummary.matrix("estimates") // ATE, ATT, ATC by mean, sd, lower, upper
let causalUnits = Int(try causalSummary.scalar("num_units")), causalTreated = Int(try causalSummary.scalar("num_treated"))
let unitCounts = [causalUnits, causalTreated, causalUnits - causalTreated]
let estimands = ["ATE", "ATT", "ATC"]
func pad(_ text: String, _ width: Int) -> String { String(repeating: " ", count: max(0, width - text.count)) + text }
print("causal effects of a binary treatment (continuous response)")
print("n = \(causalUnits) (\(causalTreated) treated), propensity score as covariate: estimated")
print("overlap rule \"sd\" flags \(Int(try causalSummary.scalar("num_flagged"))) units\n")
print(" estimand estimate     sd lower_95 upper_95   n")
for i in 0..<3 {
    print(pad(estimands[i], 9), pad(Report.round(causalEstimates[i, 0], 3), 8), pad(Report.signif(causalEstimates[i, 1], 4), 6),
          pad(Report.round(causalEstimates[i, 2], 3), 8), pad(Report.round(causalEstimates[i, 3], 3), 8), pad(String(unitCounts[i]), 3))
}
```

```text
causal effects of a binary treatment (continuous response)
n = 500 (263 treated), propensity score as covariate: estimated
overlap rule "sd" flags 7 units

 estimand estimate     sd lower_95 upper_95   n
      ATE    1.299 0.1027    1.092    1.498 500
      ATT    1.307 0.1097    1.089    1.517 263
      ATC     1.29 0.1082    1.081    1.509 237
```

`causal.fitResults()` holds the posterior mean, standard deviation and credible interval of every unit's effect (`cate_mean`, `cate_sd`,
`cate_lower`, `cate_upper`) and their draws (`cate_draws`); `causalEffects` gives them at new covariates. Where treated and control units do not
overlap, a unit's counterfactual prediction is an extrapolation and its posterior is much wider than that of its factual prediction. Units are
flagged by the rules of Hill and Su (2013), as in bartCause (``WrapperOptions/overlapRule``: `.sd` or `.chisq`), and are left out of the averages
with `excludeFlagged = true`. R's `tidy()` gives the estimates as a data frame; in Swift they are the rows of `estimates`:

<!-- R: 2960 -->
```swift
print("term  estimate std.error  conf.low conf.high   n")
for i in 0..<3 {
    print(estimands[i] + " ", pad(Report.signif(causalEstimates[i, 0], 7), 9), pad(Report.signif(causalEstimates[i, 1], 7), 9),
          pad(Report.signif(causalEstimates[i, 2], 7), 9), pad(Report.signif(causalEstimates[i, 3], 7), 9), pad(String(unitCounts[i]), 3))
}
```

```text
term  estimate std.error  conf.low conf.high   n
ATE   1.298856 0.1027012  1.091851  1.498197 500
ATT   1.307159 0.1096629  1.089061  1.516982 263
ATC   1.289643 0.1081605  1.080963  1.509333 237
```

### Survival times

`WrapperModel.fitSurvival` fits survival times in discrete time (Sparapani et al. 2016). The distinct times, or `numTimePoints` quantiles of them,
form a grid t_1 < ... < t_K. Every subject becomes a record for each grid time up to its own, with the response 1 at its time if it had the event
then and 0 otherwise, and the grid time as one more covariate. Probit BART of these records models the discrete hazard
h(t_j | x) = Φ(f(t_j, x)) without assuming proportional hazards, and every posterior draw of f gives one of the survival
function S(t_j | x) = ∏_{l ≤ j} (1 - h(t_l | x)). We use the lung cancer data `lung` of the R package survival,
which is under the LGPL and so is downloaded, once, like `Pima.te` below:

<!-- R: 3008 -->
```swift
let lungFile = data.appendingPathComponent("downloaded/lung.csv")
let lungUrl = URL(string: "https://vincentarelbundock.github.io/Rdatasets/csv/survival/cancer.csv")!
let lungExpected = "4045e3fee76936bb8bd9312243d7b81b36ed224a12800fcef12e8a361883cfb6"
if !FileManager.default.fileExists(atPath: lungFile.path) {
    try FileManager.default.createDirectory(at: lungFile.deletingLastPathComponent(), withIntermediateDirectories: true)
    try Data(contentsOf: lungUrl).write(to: lungFile)
}
let lungHasher = Process()
lungHasher.executableURL = URL(fileURLWithPath: "/usr/bin/env")
lungHasher.arguments = FileManager.default.fileExists(atPath: "/usr/bin/sha256sum") ? ["sha256sum", lungFile.path] : ["shasum", "-a", "256", lungFile.path]
let lungHashed = Pipe()
lungHasher.standardOutput = lungHashed
try lungHasher.run()
lungHasher.waitUntilExit()
let lungSha256 = String(decoding: lungHashed.fileHandleForReading.readDataToEndOfFile(), as: UTF8.self).prefix(64)
guard lungSha256 == lungExpected else {
    fatalError("\(lungUrl) has the SHA-256 \(lungSha256), not \(lungExpected): the numbers below are R's only for those data")
}
let lungAll = try Frame.read(lungFile)
let lungColumns = ["time", "status", "age", "sex", "ph.ecog"]
let lung = Frame(names: lungColumns, values: lungColumns.map { lungAll.texts($0) }).completeRows() // R's na.omit() of these columns
let lungX = try lung.without("time", "status").table()
var survivalOptions = WrapperOptions()
survivalOptions.numTimePoints = 20
let surv = try WrapperModel.fitSurvival(lungX, time: lung.numbers("time"), event: lung.numbers("status").map { $0 == 2 ? 1 : 0 },
                                        options: wrapperFits, wrapperOptions: survivalOptions, run: run)
var newPatients = DataTable()
try newPatients.append("age", numbers: [62, 62])
try newPatients.append("sex", numbers: [1, 2])
try newPatients.append("ph.ecog", numbers: [1, 1])
let curves = try surv.eventCurves(newPatients, horizon: 365, coverage: 0.95, threads: run.threads)
let survivalGrid = try curves.vector("times")
let survivalCurves = try curves.matrix("survival_mean") // times x rows
print("     " + (0..<6).map { pad(Report.round(survivalGrid[$0], 0), 6) }.joined())
for i in 0..<2 {
    print("[\(i + 1),] " + (0..<6).map { pad(Report.round(survivalCurves[$0, i], 3), 6) }.joined())
}
```

```text
         53    81   107   145   167   181
[1,]  0.939 0.881 0.828 0.775 0.724 0.679
[2,]   0.97 0.939 0.911  0.88 0.851 0.824
```

<!-- R: 3023 -->
```swift
print("estimate lower upper")
for i in 0..<2 {
    print(pad(Report.round(try curves.vector("median_estimate")[i], 0), 8), pad(Report.round(try curves.vector("median_lower")[i], 0), 5),
          pad(Report.round(try curves.vector("median_upper")[i], 0), 5))
}
```

```text
estimate lower upper
     284   210   363
     457   332   624
```

<!-- R: 3031 -->
```swift
print("estimate   sd lower upper")
for i in 0..<2 {
    print(pad(Report.round(try curves.vector("rmst_mean")[i], 1), 8), pad(Report.round(try curves.vector("rmst_sd")[i], 1), 4),
          pad(Report.round(try curves.vector("rmst_lower")[i], 1), 5), pad(Report.round(try curves.vector("rmst_upper")[i], 1), 5))
}
```

```text
estimate   sd lower upper
   257.5 15.6 226.9   287
   301.4 14.5 271.4 328.3
```

The rows are the posterior survival curves of a man and a woman of 62, their median survival times in days with 95% credible intervals, and their
restricted mean survival times over the first year. `hazardRatio` gives the posterior of the ratio of the average hazards of two sets of
covariates at every grid time, and of the hazards summed over the grid (the last element). With every patient's sex set to female and to male:

<!-- R: 3050 -->
```swift
var women = lung, men = lung
women.values[women.names.firstIndex(of: "sex")!] = [String?](repeating: "2", count: lung.rowCount)
men.values[men.names.firstIndex(of: "sex")!] = [String?](repeating: "1", count: lung.rowCount)
let hr = try surv.hazardRatio(try women.without("time", "status").table(), try men.without("time", "status").table(), event: 1, coverage: 0.95,
                              threads: run.threads)
print("   time estimate   median     lower     upper")
print("average", Report.signif(try hr.vector("mean").last!, 7), Report.signif(try hr.vector("median").last!, 7),
      Report.signif(try hr.vector("lower").last!, 7), Report.signif(try hr.vector("upper").last!, 7))
```

```text
   time estimate   median     lower     upper
average 0.6878696 0.6786875 0.5031516 0.9258533
```

### Competing risks and recurrent events

`WrapperModel.fitCompetingRisks` takes an event code 0 for a censored time and 1, ..., C for the type of event (Sparapani et al. 2020). Model
c fits the probability of event c at a grid time for subjects at risk that had none of the events 1, ..., c - 1 then. The likelihood is a
product over the models, so their posteriors are independent and their draws can be paired. `eventCurves` adds the cumulative incidence of each
type of event. In a simulation where the rate of event 1 grows with x_1 and that of event 2 with x_2 (drawn by R):

<!-- R: 3072 -->
```swift
let risksData = try Frame.read(data.appendingPathComponent("competing_risks.csv"))
var risksOptions = WrapperOptions()
risksOptions.numTimePoints = 15
let risks = try WrapperModel.fitCompetingRisks(try risksData.without("time", "cause").table(), time: risksData.numbers("time"),
                                               event: risksData.numbers("cause").map { Int($0) }, options: wrapperFits, wrapperOptions: risksOptions,
                                               run: run)
var riskRows = DataTable()
try riskRows.append("x1", numbers: [0.9, 0.1])
try riskRows.append("x2", numbers: [0.1, 0.9])
let riskCurves = try risks.eventCurves(riskRows, coverage: 0.95, threads: run.threads)
let riskTimes = try riskCurves.vector("times")
let incidence = try riskCurves.matrix("incidence_mean") // times x (rows, then events)
let riskAt = [4, 9, 14]
for c in 0..<2 {
    print(", , event_\(c + 1)\n")
    print("     " + riskAt.map { " " + pad(String(format: "%.7f", riskTimes[$0]), 10) }.joined())
    for i in 0..<2 {
        print("[\(i + 1),] " + riskAt.map { " " + pad(Report.round(incidence[$0, i + 2 * c], 3), 10) }.joined())
    }
    print()
}
```

```text
, , event_1

       0.6254741  1.6173695 12.7674382
[1,]       0.324       0.66      0.846
[2,]       0.132      0.235      0.303

, , event_2

       0.6254741  1.6173695 12.7674382
[1,]       0.054      0.099      0.144
[2,]       0.297      0.546      0.689

```

`WrapperModel.fitRecurrent` fits recurrent events (Sparapani et al. 2020). Each subject has a list of event times and an end of follow-up; its
records run to the end of follow-up and carry, besides the covariates and the grid time, the number of its earlier events and the time since the
last one, so the intensity can depend on the history. `recurrent` gives the intensity at every record and its running sum, the expected number of
events up to that time given the history:

<!-- R: 3109 -->
```swift
let subjects = try Frame.read(data.appendingPathComponent("recurrent.csv"))
let recurrentEvents = try Frame.read(data.appendingPathComponent("recurrent_events.csv"))
let endTime = subjects.numbers("end_time")
var eventHistory = [[Double]](repeating: [], count: subjects.rowCount)
for (subject, time) in zip(recurrentEvents.numbers("subject"), recurrentEvents.numbers("time")) {
    eventHistory[Int(subject) - 1].append(time)
}
let subjectX = try subjects.without("end_time").table()
let recurrent = try WrapperModel.fitRecurrent(subjectX, eventTimes: eventHistory, endTime: endTime, options: wrapperFits, run: run)
let expectedEvents = try recurrent.recurrent(subjectX, eventTimes: eventHistory, endTime: endTime, coverage: 0.95, threads: run.threads)
let subjectXs = subjects.numbers("x")
print("      x end_time observed estimate    sd lower upper")
for i in 0..<3 {
    print(String(i + 1), pad(Report.round(subjectXs[i], 3), 5), pad(String(Int(endTime[i])), 8), pad(String(eventHistory[i].count), 8),
          pad(Report.round(try expectedEvents.vector("expected_mean")[i], 3), 8), pad(Report.round(try expectedEvents.vector("expected_sd")[i], 3), 5),
          pad(Report.round(try expectedEvents.vector("expected_lower")[i], 3), 5), pad(Report.round(try expectedEvents.vector("expected_upper")[i], 3), 5))
}
```

```text
      x end_time observed estimate    sd lower upper
1 0.168       23        1    0.883 0.165 0.545 1.198
2 0.808       29        2    3.689 0.297 3.131 4.301
3 0.385       42        1    2.184 0.335 1.459 2.857
```

### Responses with many zeros

A response that is zero for many rows and positive otherwise, such as an amount spent or an area burnt, fits a single BART model badly: its noise
is neither normal nor of constant variance. `WrapperModel.fitHurdle` fits two models, as in the two-part models of Linero et al. (2020): probit
BART of whether y > 0, with probability p(x), and BART regression of log y on the rows with y > 0, with mean \mu(x) and
error variance σ². Each pair of posterior draws gives a draw of the mean response p(x) exp(\mu(x) + σ² / 2) and one
from the posterior predictive distribution, which is zero with probability 1 - p(x) and log-normal otherwise.

<!-- R: 3143 -->
```swift
let hurdleData = try Frame.read(data.appendingPathComponent("hurdle.csv"))
let hurdle = try WrapperModel.fitHurdle(try hurdleData.without("y").table(), y: hurdleData.numbers("y"), options: wrapperFits, run: run)
var hurdleRows = DataTable()
try hurdleRows.append("x1", numbers: [0.1, 0.9])
try hurdleRows.append("x2", numbers: [0.5, 0.5])
let hurdlePrediction = try hurdle.hurdle(hurdleRows, coverage: 0.95, threads: run.threads)
print("  y_hat ci_lower ci_upper pi_lower pi_upper prob_zero positive_mean")
for i in 0..<2 {
    print(String(i + 1) + " " + (try ["mean", "lower", "upper", "pi_lower", "pi_upper", "prob_zero", "positive_mean"].map {
        pad(Report.round(try hurdlePrediction.vector($0)[i], 3), 8)
    }).joined(separator: " "))
}
```

```text
  y_hat ci_lower ci_upper pi_lower pi_upper prob_zero positive_mean
1    1.407    0.632    2.599        0    9.076    0.741    5.417
2    3.351    2.293    4.765        0    9.533    0.183    4.102
```

`y_hat` is the posterior mean of E(y | x) with its credible interval; the prediction interval of a new response starts at zero for both
rows, which have a zero with probability 0.741 and 0.183.

### Prior weights, constraints and missing values

The settings `covPriorVec`, `interactionConstraints`, `useMissingData` and `missingIndicators` of `BartOptions` work in all five models and apply to
every model each fits: the response and the propensity model of causal effects, the model of every type of event, both parts of the hurdle model.
The models add columns after the covariates: `treatment` and `propensity_score`, `time`, or `time`, `num_previous` and `time_since`. A prior vector
with a weight per column of the covariates gives the added columns weight 1; ``WrapperOptions/addedWeights`` sets theirs too. An added column
that no group of `interactionConstraints` names joins every group, so it interacts with every covariate: by default the treatment effect can vary
with the covariates and the hazard with time. A group may also name an added column, which then belongs to the groups that name it only. With
`useMissingData = true` the covariates may have missing values, which the trees handle as in plain models (Kapelner and Bleich 2015) in the propensity
model and the person-time records too. Here a quarter of `x2` is missing (empty fields of the file), and the treatment, in a group of its own,
cannot interact with the covariates, so the response is additive in it and every unit has the same effect:

<!-- R: 3186 -->
```swift
let optionsData = try Frame.read(data.appendingPathComponent("wrapper_options.csv"))
var constrainedFits = wrapperFits
constrainedFits.useMissingData = true
constrainedFits.interactionConstraints = [["x1", "x2", "propensity_score"], ["treatment"]]
let constrainedCausal = try WrapperModel.fitCausal(try optionsData.without("z", "y").table(), treatment: optionsData.numbers("z"),
                                             y: optionsData.numbers("y"), options: constrainedFits, run: run)
let constrainedSummary = try constrainedCausal.summary()
let constrainedEstimates = try constrainedSummary.matrix("estimates")
let allUnits = Int(try constrainedSummary.scalar("num_units")), treatedUnits = Int(try constrainedSummary.scalar("num_treated"))
let constrainedCounts = [allUnits, treatedUnits, allUnits - treatedUnits]
print("  estimand estimate        sd    lower    upper   n")
for i in 0..<3 {
    print(String(i + 1), pad(estimands[i], 8), pad(Report.signif(constrainedEstimates[i, 0], 7), 8), pad(Report.signif(constrainedEstimates[i, 1], 7), 9),
          pad(Report.signif(constrainedEstimates[i, 2], 7), 8), pad(Report.signif(constrainedEstimates[i, 3], 7), 8), pad(String(constrainedCounts[i]), 3))
}
```

```text
  estimand estimate        sd    lower    upper   n
1      ATE 1.463629 0.1083797 1.245276 1.684756 500
2      ATT 1.463629 0.1083797 1.245276 1.684756 247
3      ATC 1.463629 0.1083797 1.245276 1.684756 253
```

<!-- R: 3204 -->
```swift
let constrainedCate = try constrainedCausal.fitResults().vector("cate_mean")
print(Report.signif(constrainedCate.min()!, 7), Report.signif(constrainedCate.max()!, 7))
```

```text
1.463629 1.463629
```

## Discussion

This package brings bartMachine to Swift with the engine of the R package, so a model built here is the model built in R: the same trees, the same
draws, the same intervals and tests, as every number of this document shows. It needs nothing but Swift 5.9 or later. What it leaves to the user, and R
does not, is listed where it comes up: the linear model of `linearity_test`, the diagnostics of `bart_machine_convergence_diagnostics` beyond those
of σ² (or the number of leaves), the cross-validated variable selection, the averages of `bartMachineArr`, the posterior weights of the
sparse prior and R's searches for hyperparameters. The additions to the sampler of version 2.3.0 (Section "Additions to the sampler of 2.3.0") are not in it yet. The calibration study that compares bartMachine with other BART packages is described in R's vignette.

## Appendix

The appendix on the Metropolis-Hastings steps that modify the trees (grow, prune and change) is the second part of
[theory.md](https://github.com/kapelner/bartMachine/blob/master/swift/docs/theory.md#sampling-to-modify-tree-structure).
