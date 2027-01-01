# The vignette: bartMachine in Swift
<!-- Generated from bindings/vignette/vignette.src.md by scripts/vignette/vignette_source.py: edit the source, not this file. -->

This is the counterpart in Swift of the vignette of the R package bartMachine, *bartMachine: Machine Learning with Bayesian Additive Regression Trees*
(Kapelner and Bleich 2016, Journal of Statistical Software 70(4), [doi:10.18637/jss.v070.i04](https://doi.org/10.18637/jss.v070.i04), brought up to
date with version 2.3.0). Please cite that article. It has the same sections, data, settings and seeds, with the code, outputs and figures of the
package `BartMachine`.

Every block of code below is run by `Scripts/run_vignette.py`, as one program, with the versions in
[TESTED.md](https://github.com/kapelner/bartMachine/blob/master/swift/TESTED.md). The output under a block is what it printed, and the script compares
every number of the blocks marked for it with the same number printed by R's vignette (`bindings/vignette/r_outputs.txt` in the repository), to the
digits that R prints: the engine is the same, so the numbers are the same.

Where the package has no counterpart of an R function, this page says so; where a few lines of Swift make one, they are shown. Left out, as they
concern R alone: the changes since the original publication, backwards compatibility with the Java versions of bartMachine, and the interoperability
with other R packages and with AI assistants. The calibration study of R's vignette, which compares bartMachine with other R packages, is in the
repository's `calibration-report.md` (see *Calibration and other packages*).

## Introduction

Ensemble-of-trees methods have become popular choices for forecasting in both regression and classification problems. Bayesian additive regression
trees (BART; Chipman, George and McCulloch 2010) depart from random forests (Breiman 2001) and stochastic gradient boosting (Friedman 2002) in that
they rely on an underlying Bayesian probability model rather than a pure algorithm. bartMachine was written for R; its engine is in C++, and this
package calls the same engine from Swift through its C interface. Models are built, and everything computed from them, by the same code as in R: a
model with a seed and a number of chains is the same, bit for bit, in every language. Beside the model itself bartMachine offers credible and
prediction intervals, plots for checking convergence, variable importance with permutation tests and interaction detection, variable selection (Bleich
et al. 2014), informed priors on the predictors, and missing values handled inside the trees (Kapelner and Bleich 2015).


**Installing.** Add the package to the dependencies of yours, and `BartMachine` to those of your target; the README says how the engine comes with
it. <doc:Guide> is a shorter introduction; this vignette is the long one. The code below is one program, which starts with `import BartMachine` and
`import Foundation`.

**Math.** DocC shows no formulas, so the overview of BART and the appendix, which are mostly formulas, are in
[theory.md](https://github.com/kapelner/bartMachine/blob/master/swift/docs/theory.md), and the formulas of this article are written as plain text.

## Overview of BART

The overview of BART (the model, its priors, the posterior and classification) is in
[theory.md](https://github.com/kapelner/bartMachine/blob/master/swift/docs/theory.md), its first part, with its formulas.

## How bartMachine works

### Speed improvements and parallelization

The engine is parallelized with OpenMP. A model is built by independent Gibbs chains, one per thread at a time; predictions, intervals and the
functions that build many models (cross-validation, permutation tests, variable selection, replicates) divide their work among the threads too. Two
settings decide this:

- `numChains` of `BartOptions`, the number of chains. Each runs its own burn-in of `numBurnIn` iterations and then draws `numSamples / numChains`
  (rounded up) posterior samples, which are pooled. With 0, the default, there is a chain per thread, as in R, where there is a chain per core unless
  `num_chains` is set.
- The threads, given to each call as `RunOptions(threads:)`; the default is the number of processors. (An engine compiled by the package itself, from
  `Sources/CBartEngine`, has no OpenMP and uses one.) They do not change any result: with a `seed` and `numChains`, a model is the same for every
  number of threads and on every machine.

R's `mem_cache_for_speed` is not an option of the engine, which no longer needs it. A machine that runs several programs with bartMachine at once
should give each of them a thread or two. The in-sample statistics that R's `bartMachine()` computes while it builds the model are computed here by
predicting the training data, which gives the same numbers.

### Missing data in bartMachine

R's vignette describes here how the engine incorporates missing values into the trees, by Missing Incorporated in Attributes (Twala, Jones and Hand
2008): a splitting rule also sends the missing values of its predictor to the left or to the right, or splits on whether the value is missing, and
indicators of missingness can be added as predictors. *Incorporating missing data* below shows it.

### Variable selection by permutation

R's vignette also describes here the selection of variables by permutation (Bleich et al. 2014), which compares the inclusion proportions of the
predictors with their null distribution from models of permuted responses. *Selecting variables* below shows it, with its three rules.

## Fitting and checking a regression model

We illustrate the package with real and simulated data, first for regression.

### Computing parameters

R's vignette sets four cores with `set_bart_machine_num_cores(4)`, so that its models have four chains. To get its numbers, every model here sets
`numChains = 4` where R leaves it to the number of cores, and the seeds that R gives. The models whose summary is printed, and those whose predictions
are checked with models of folds, instead have a chain per thread on four threads (`perThread`), which is the same model, as R's summary mentions the
chains only when they were set, and the models of the folds have one chain only when they were not.

Every long call checks about ten times a second whether it should stop: a `StopFlag`, a progress function that returns `false` or the cancellation of
the task of `Bart.bartMachineAsync` ends it with `BartError.interrupted`. The models live in native memory, which is freed when the last reference to
a model goes.

The first block sets the number of threads and defines two small helpers used below: `Frame`, a data frame read from the CSV files of
`bindings/vignette/data` (the data sets of R's vignette, written by R), and `Report`, which prints a model the way R's `print()` does.

```swift
let run = RunOptions(threads: Int(ProcessInfo.processInfo.environment["BARTMACHINE_THREADS"] ?? "4"))
let data = URL(fileURLWithPath: "../bindings/vignette/data")   // in the repository, from swift/
let figures = URL(fileURLWithPath: "Sources/BartMachine/BartMachine.docc/Resources")   // where DocC finds images
try FileManager.default.createDirectory(at: figures, withIntermediateDirectories: true)
```

<!-- helper -->
```swift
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

/// R's numbers, printed as R prints them.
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
    /// R's confusion matrix: rows the actual classes, columns the predicted ones, with the shares of errors. The counts come from the engine, as
    /// R's: levels[0] is the class whose probability is given, predicted where it is above probRuleClass.
    static func confusion(_ actual: [String?], _ probability: [Double], _ probRuleClass: Double, _ levels: [String]) throws {
        let errors = try Bart.classificationErrors(actual.map { $0 == levels[0] ? 1 : 0 }, probability, probRuleClass: probRuleClass)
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
```

```swift
print("bartMachine engine \(Bart.engineVersion)")
```

```text
bartMachine engine 2.4.0
```

The class labels of a model (`ClassLabels`) and the order of the levels in `Report.confusion` are explained in the section on classification.

The following sections use a dataset of n = 201 automobiles from the UCI Machine Learning Repository (Bache and Lichman 2013), first explored by
Kibler, Aha and Albert (1989), which is included in the R package: the goal is to predict each automobile's log price from 24 features (of the
original 25, 15 continuous and 10 nominal, the car company was dropped as it has too many categories, two nominal features were made numbers, and the
price was logged to reduce its right skew). We first leave out the 41 rows with missing values, as R's `na.omit()` does, and separate the predictors
from the response:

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

After leaving out rows, a factor may lose levels: R drops them as well, so that the model has 41 features, as in R.

### Model building

The default hyperparameters follow Chipman, George and McCulloch (2010): m = 50 trees, α = 0.95, β = 2, k = 2, q = 0.9, ν = 3, and GROW / PRUNE /
CHANGE proposals with probabilities 28% / 28% / 44%; 250 burn-in iterations and 1,000 posterior samples. The covariates are equally important *a
priori*. A default model:

```swift
var options = BartOptions()
options.numChains = 4
options.seed = 1
var perThread = options
perThread.numChains = 0
let bartMachine = try Bart.bartMachine(x, .numeric(y), options: perThread, run: run)
print(bartMachine)
```

```text
BartModel(regression, 50 trees, 1000 draws, 41 features)
```

The model is for regression because the response is `.numeric`. `summary()` gives R's summary of a model (what R prints for `bart_machine`), line for
line; its `description` gives the one line above:

<!-- R: 638 -->
```swift
print(try bartMachine.summary(), terminator: "")
```

```text
bartMachine v2.4.0 for regression

training data size: n = 160 and p = 41 
built in 0.1 secs on 1 core, 4 chains, 50 trees, 250 burn-in and 1000 post. samples 

sigsq est for y beforehand: 0.014 
avg sigsq estimate after burn-in: 0.00756 
split R-hat for f(x), largest of 50 training rows: 1.401 (4 chains)  > 1.01, common for BART: see bart_machine_convergence_diagnostics() and the held-out error 
sampling error of the mean prediction: 0.00075 of the variance of y (4 chains) 

in-sample statistics:
 L1 = 7.99 
 L2 = 0.64 
 rmse = 0.06 
 Pseudo-Rsq = 0.9792
p-val for shapiro-wilk test of normality of residuals: 0.03686 
p-val for zero-mean noise: 0.98717 

held-out error: summary(model, new_data = , new_y = ), or k_fold_cv()

```

Line 3 gives the dimensions of the design matrix: 41 features, as the factors become an indicator per level. Line 4 records the time it took to build
the model, the threads ("cores") and the settings. Line 6 is the mean squared error of a linear regression, on which the prior of σ² is based, line 7
the model's estimate of σ², the average of its draws, and line 8 the largest split R̂ of f(x) at 50 training rows across the four chains: values above
1.01 suggest that the chains have not converged to the same distribution (see *Multiple chains* below). Then come in-sample statistics and tests of
the normality and of the zero mean of the residuals; normality is rejected at the 5% level here. Non-normal residuals call for caution with what
relies on the normality of the noise, such as prediction intervals.

Out-of-sample statistics show how much a model overfits. `Bart.kFoldCv` gives the out-of-fold predictions of k-fold cross-validation; R's `k_fold_cv`
adds the errors, which `Bart.regressionErrors` computes as R does. The folds are drawn from the seed, as in R. For regression, the models of the folds
have one chain each, as in R:

<!-- R: 694 -->
```swift
var oneChain = options
oneChain.numChains = 1
let tenFold = try Bart.kFoldCv(x, .numeric(y), options: oneChain, grid: Grid(k: [2]), kFolds: 10, run: run)
let oos = Report.errors(y, tenFold.predictions.column(0))
print("L1_err \(Report.signif(oos[0], 7))\nL2_err \(Report.signif(oos[1], 7))\nrmse \(Report.signif(oos[2], 7))\nPseudoRsq \(Report.signif(oos[3], 7))")
```

```text
L1_err 15.78809
L2_err 2.656846
rmse 0.1288615
PseudoRsq 0.9141678
```

The pseudo-R² is lower out of sample than in sample: the model overfits slightly (and the training sets of the folds are 10% smaller). The out-of-fold
predictions are in `tenFold.predictions`. Folds can also be given, a fold number per row, to keep related rows together or to compare models on the
same folds.

How does the number of trees m change the out-of-sample error? R's vignette answers with `rmse_by_num_trees` over 12 numbers of trees from 5 to 5,000
and 200 random splits of the data, which takes about an hour on ten cores. The package has the same function, `Bart.rmseByNumTrees`; this page runs it
with the defaults of R's `rmse_by_num_trees()` instead (up to 200 trees, 4 replicates, 30% held out), so its figure is not that of R's vignette:

```swift
let numTrees = [5, 10, 20, 30, 40, 50, 100, 150, 200]
let rmses = try Bart.rmseByNumTrees(x, .numeric(y), options: options, numTrees: numTrees, numReplicates: 4, holdoutShare: 0.3, run: run)
try Report.save(try Plots.rmseByNumTrees(numTrees: numTrees, rmses: rmses), "rmse_by_num_trees.png", 700, 500)
```

![Out-of-sample RMSE by the number of trees](rmse_by_num_trees.png)

In R's figure the error falls quickly up to about m = 50 and only slowly after that: with 5,000 trees the RMSE is about 3% lower than with 50, at
roughly a hundred times the computing time. That is why 50 is the default.

Other hyperparameters may help too. R's `bartMachineCV` builds the model with the lowest out-of-sample RMSE of a grid, by 5-fold cross-validation: by
default m ∈ {50, 200}, k ∈ {2, 3, 5} and (ν, q) ∈ {(3, 0.90), (3, 0.99), (10, 0.75)}. `Bart.kFoldCv` takes the points of a `Grid`, which holds every
combination of the values it is given, so the pairs of (ν, q) are three grids made one by `Grid.concat`. The models of the folds have one chain, the
final model four. Points that differ only in (ν, q) share the models of their folds, whose draws are reweighted by the ratio of the priors of σ², as
in R:

<!-- R: 780 -->
```swift
let regressionGrid = Grid.concat([
    Grid(k: [2, 3, 5], q: [0.9], nu: [3], numTrees: [50, 200]),
    Grid(k: [2, 3, 5], q: [0.99], nu: [3], numTrees: [50, 200]),
    Grid(k: [2, 3, 5], q: [0.75], nu: [10], numTrees: [50, 200]),
])
let cv = try Bart.kFoldCv(x, .numeric(y), options: oneChain, grid: regressionGrid, kFolds: 5, run: run)
var cvOptions = cv.points[cv.best]
cvOptions.numChains = 4
var cvPerThread = cvOptions
cvPerThread.numChains = 0
let bartMachineCv = try Bart.bartMachine(x, .numeric(y), options: cvPerThread, run: run)
print("  bartMachine CV win: k: \(Report.round(cvOptions.k!, 2)) nu, q: \(Report.round(cvOptions.nu, 2)), \(Report.round(cvOptions.q, 2)) m: \(cvOptions.numTrees)")
```

```text
  bartMachine CV win: k: 2 nu, q: 3, 0.99 m: 200
```

`cv.errors` holds the out-of-fold RMSE of every point of the grid.

The winning model has more trees. Its in-sample statistics are better than those of the default model (L1 = 7.30, L2 = 0.56 and pseudo-R² = 0.982,
against 7.99, 0.64 and 0.979), and so is its out-of-sample error, assessed with the same folds (which favors it slightly, as its hyperparameters were
chosen on the same data). In sample:

```swift
let inSample = Report.errors(y, try bartMachineCv.predict(x))
print("in sample: L1 \(Report.round(inSample[0], 2)), L2 \(Report.round(inSample[1], 2)), pseudo-R^2 \(Report.round(inSample[3], 3))")
```

```text
in sample: L1 7.3, L2 0.56, pseudo-R^2 0.982
```

Out of sample, by 10-fold cross-validation with its settings:

<!-- R: 804 -->
```swift
var cvOneChain = cvOptions
cvOneChain.numChains = 1
let tenFoldCv = try Bart.kFoldCv(x, .numeric(y), options: cvOneChain, grid: Grid(k: [2]), kFolds: 10, run: run)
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

The hyperparameter α of the tree prior, which sets how likely nodes are to split a priori, can be cross-validated too. Adding the value 0.5, which
favors smaller trees, doubles the grid to 36 points; the lowest out-of-sample RMSE at each value of α shows that the default wins:

<!-- R: 819 -->
```swift
let alphaGrid = Grid.concat([
    Grid(k: [2, 3, 5], q: [0.9], nu: [3], alpha: [0.5, 0.95], numTrees: [50, 200]),
    Grid(k: [2, 3, 5], q: [0.99], nu: [3], alpha: [0.5, 0.95], numTrees: [50, 200]),
    Grid(k: [2, 3, 5], q: [0.75], nu: [10], alpha: [0.5, 0.95], numTrees: [50, 200]),
])
let alphaCv = try Bart.kFoldCv(x, .numeric(y), options: oneChain, grid: alphaGrid, kFolds: 5, run: run)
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

R's `bartMachineCV` can also search the ranges of the values instead of trying every point (`search = "random"`, `"halving"` or `"bayesopt"`), and
`sample_k = TRUE` draws k along with the trees, so that one model averages over it. The package has the option `sampleK`, and `Bart.bartMachineCV` has
the searches.

The same function can compare the points with shorter chains (R's `cv_chain_share`). `sampleK = true` gives the variance of the leaf values an inverse
gamma prior. On real classification data this lowered the Brier score about as much as cross-validating k, in a few percent of the time; for
regression it made little difference. Predictions are made with `predict`. For the first seven automobiles:


<!-- R: 890 -->
```swift
let firstSeven = try bartMachineCv.predict(try xFrame.rows(Array(0..<7)).table())
print(firstSeven.map { Report.round($0, 6) }.joined(separator: " "))
```

```text
9.487417 9.773217 9.801512 10.050428 9.673369 9.693852 9.90826
```

New data are matched to the training columns by name, and their factors by the names of the levels.

### Assumption checking

BART assumes that the noise has mean zero, is normal, has the same variance everywhere and is independent from row to row, and its results need a
Gibbs sampler that has converged. The package has a check for each assumption about the noise, with R's names: `checkAssumptionErrorNormality`,
`checkAssumptionHomoskedasticity` and `checkAssumptionIndependence`. For the sampler see *Convergence of the sampler* below. This section takes the
three in turn on the model of the automobile data. (Whether a linear model would have been enough is a question about the linear model, not an
assumption of BART: see *Is a linear model enough?*, in *Tests*.)

#### Mean-zero and normal noise

`checkAssumptionErrorNormality` tests the residuals in two ways: the Shapiro-Wilk test of normality, and the t-test of a mean of zero, which is the
one in the model's summary. Its result has the tests and, as `figure`, the normal QQ-plot of the residuals, which the engine draws. Here it is saved
as a PNG file in the catalog's `Resources`. The helper before the check prints the tests, with the digits that R prints; `NA` is a test without
degrees of freedom.

<!-- helper -->
```swift
/// The tests of a check, their numbers printed as R prints them.
func printTests(_ checks: AssumptionChecks) {
    /// The same decimals for all, as many as one of them needs for 7 significant digits, or powers of ten if that takes more than 10 decimals
    func column(_ values: [Double]) -> [String] {
        var decimals = 0
        for v in values where v != 0 && !v.isNaN {
            let digits = max(0, 6 - Int(log10(abs(v)).rounded(.down)))
            let zeros = String(format: "%.\(digits)f", v).reversed().prefix { $0 == "0" }.count
            decimals = max(decimals, digits - min(digits, zeros))
        }
        return values.map { $0.isNaN ? "NA" : String(format: decimals > 10 ? "%.6e" : "%.\(decimals)f", $0) }
    }
    let widths = [16, 13, 3, 12, 4]
    let columns: [[String]] = [
        ["test"] + checks.tests.map { $0.test }, ["statistic"] + column(checks.tests.map { $0.statistic }),
        ["df"] + column(checks.tests.map { $0.df ?? .nan }), ["p_value"] + column(checks.tests.map { $0.pValue }),
        ["n"] + checks.tests.map { String($0.n) },
    ]
    for i in 0...checks.tests.count {
        let cells = zip(columns, widths).map { column, width in String(repeating: " ", count: max(0, width - column[i].count)) + column[i] }
        print(cells.joined(separator: " "))
    }
}
```

<!-- R: 921 -->
```swift
let normality = try bartMachineCv.checkAssumptionErrorNormality()
printTests(normality)
try Report.save(normality.figure!, "residuals_qq.png", 600, 450)
```

```text
            test     statistic  df      p_value    n
    shapiro_wilk    0.98316047  NA   0.04885482  160
t_test_mean_zero   -0.02000836  NA   0.98406179  160
```

![Normal QQ-plot of the residuals](residuals_qq.png)

The mean of the residuals is not significantly different from zero, and the Shapiro-Wilk test just rejects normality at the 5% level; the QQ-plot
shows a mild departure, mostly in the lower tail. Its dashed line passes through the quartiles, as that of R's `qqline` does.

#### Constant variance

`checkAssumptionHomoskedasticity` takes the training data, which a model does not keep, and tests in three ways whether the noise has the same
variance everywhere. Its figure shows the residuals against the fitted values:

<!-- R: 981 -->
```swift
let variance = try bartMachineCv.checkAssumptionHomoskedasticity(training: x, seed: 1, run: run)
printTests(variance)
try Report.save(variance.figure!, "residuals_vs_fitted.png", 600, 450)
```

```text
            test     statistic  df      p_value    n
   breusch_pagan    45.5803200  33   0.07127775  160
           white     1.1537656   2   0.56164641  160
            bart     0.2003305  NA   0.49019608  160
```

![Residuals against the fitted values](residuals_vs_fitted.png)

`df` is the number of linearly independent predictors after the factors are made dummies for the first test, and 2 for the second. The spread of the
residuals should not change with the fitted values, and here it does not visibly. A plot shows a fan plainly, but not every kind of non-constant
variance. The three tests each look for a different kind:

- `breusch_pagan`, Koenker's (1981) studentized form of the Breusch-Pagan test: nR² of the least-squares regression of the squared residuals on the
  predictors, which has a χ² distribution with as many degrees of freedom as linearly independent predictors under constant variance. It sees variance
  that changes linearly with the predictors, and is robust to non-normal noise.
- `white`, the special form of White's (1980) test: the same with the fitted values and their squares in place of the predictors. It sees variance
  that follows the mean, as a fan does.
- `bart`, a permutation test: a BART model of the squared residuals on the predictors is compared, by its pseudo-R², with the same model fitted to
  permuted squared residuals, as the test of all covariates does (see *Does a variable matter?*). It sees variance that depends on the predictors in
  any way, also on a predictor that is not in the mean, at the cost of `numPermutations` short fits.

On the automobile data none of them finds evidence against constant variance at the 5% level, in agreement with the plot.

The tests use the model's in-sample residuals. Residuals of models of the other folds, `residuals: "out_of_fold"`, seem the better choice, as those in
the sample are shrunk toward zero, but a study of the error rates (`calibration/heteroskedasticity/` in the repository) showed the opposite: under
constant variance the in-sample residuals keep the tests at their level, while the out-of-fold ones reject too often with few records. The models of
the folds predict worse at the edges of the data, so that the variance of their residuals changes with the predictors even when the noise's does not.
The same study, run in R on the same engine, measured how often each test finds four kinds of non-constant variance: Breusch-Pagan and White find
variance that changes linearly or with the mean, and only the BART test finds a variance that depends on a predictor that is not in the mean.

| Standard deviation of the noise | Rows | Breusch-Pagan | White | BART |
|---|---|---|---|---|
| constant (should be about 5%), in-sample residuals | 200 | 5.5% | 5.0% | 4.0% |
| | 500 | 3.0% | 4.0% | 2.5% |
| constant, out-of-fold residuals | 200 | 9.5% | 8.0% | 12.5% |
| | 500 | 5.0% | 6.0% | 5.5% |
| a fan, `0.05 + 2.5 * x1^2` | 200 | 100% | 99% | 90% |
| | 500 | 100% | 100% | 100% |
| linear in `x1`, `0.5 + x1` | 200 | 97% | 87% | 47% |
| | 500 | 100% | 100% | 61% |
| U-shaped in `x1`, `0.2 + 2 * abs(x1 - 0.5)` | 200 | 10% | 74% | 59% |
| | 500 | 8% | 98% | 89% |
| U-shaped in `x3`, which is not in the mean, `0.2 + 2 * abs(x3 - 0.5)` | 200 | 10% | 4% | 69% |
| | 500 | 7% | 4% | 89% |

These are the shares of rejections at the 5% level. The mean of these data is 5x₁ + 3x₂ with x₁, x₂, x₃ uniform, the models have the default settings
and one chain, and the BART test has 39 permutations. There were 200 data sets for each n under constant variance, and 100 for each design and n
otherwise; the other designs have in-sample residuals.

Choosing `heteroskedastic = true` because a test rejects uses the data twice, once to choose and once to fit, and a test can miss a moderate
heteroskedasticity when n is small. Since the heteroskedastic model contains the model with one σ², fitting it whenever prediction intervals matter is
a simpler rule, at the cost of its longer run time; the tests and the residual plot then serve to see why the two models' intervals differ.

#### Independence of the rows

BART assumes that the noise of different rows is independent. That cannot be tested in general: it needs the structure along which rows could depend
on each other, which only the user knows. `checkAssumptionIndependence` takes three kinds, each with a value per training row:

- `order`, a time or a sequence number: the Ljung-Box test of the autocorrelation of the residuals in that order (Ljung and Box 1978) and the
  Durbin-Watson statistic (Durbin and Watson 1950);
- `groups`, rows that share something unmeasured: repeated measures of a person, the students of a school, a batch, a site, a family. The statistic is
  the intraclass correlation of the residuals, whether residuals of one group are more alike than residuals of different groups. The groups are given
  as text and sorted as text, so pad numbers with zeros ("01", "02", ..., "10"): R sorts numeric labels as numbers, and in another order the test with
  a BART model can give other numbers;
- `coordinates`, rows near each other in space: Moran's I on the nearest neighbours of each row (Moran 1950).

For each structure it also fits a BART model of the residuals on it (the time, the group, the coordinates) and compares it with the same model fitted
to permuted residuals, which finds dependence of any shape: a drift in time, groups that differ, a smooth surface in space. The tests other than
Ljung-Box are permutation tests, exact under independence, since the residuals are then exchangeable along any structure. In a study
(`calibration/independence/` in the repository) all seven kept their level on independent noise, and found strong dependence of each kind in 94 to
100% of the data sets. Weaker dependence is often missed, that within groups even with 500 records, so a test that does not reject does not rule it
out.

R's function also draws a plot for each structure: the autocorrelations by lag, the mean residual of each group with a 95% interval, or each residual
against those of its neighbours. The package draws nothing here: `checkAssumptionIndependence` gives the tests and the residuals.

The automobile data have no order, but cars of the same body style could share something that the predictors miss:

<!-- R: 1119 -->
```swift
printTests(try bartMachineCv.checkAssumptionIndependence(groups: automobile.texts("body_style").map { $0! }, seed: 1, run: run))
```

```text
            test     statistic  df      p_value    n
          groups  -0.000748279  NA        0.390  160
     bart_groups   0.019265876  NA        0.575  160
```

There is no evidence of it. A group need not be a predictor: the next data are the scores of 300 students of 30 schools, simulated with a deviation
for each school (drawn by R and read from the file that R wrote, as the other simulated data of this section). The schools are given only to the test:

<!-- R: 1133 -->
```swift
let schools = try Frame.read(data.appendingPathComponent("independence_groups.csv"))
var studentOptions = options
(studentOptions.numChains, studentOptions.seed) = (1, 7)
let xStudents = try schools.without("school", "score").table()
let students = try Bart.bartMachine(xStudents, .numeric(schools.numbers("score")), options: studentOptions, run: run)
printTests(try students.checkAssumptionIndependence(groups: schools.texts("school").map { $0! }, seed: 7, run: run))
```

```text
            test     statistic  df      p_value    n
          groups     0.7593042  NA        0.005  300
     bart_groups     0.7672892  NA        0.025  300
```

Both tests reject, each with the smallest p value its permutations allow. The remedy is a random intercept for each school (`randomIntercepts`), which
needs the school as a column of the training data. On every fifth student, held out, it predicts much better:

<!-- R: 1155 -->
```swift
let training = schools.rows((0..<schools.rowCount).filter { $0 % 5 != 4 }), newStudents = schools.rows((0..<schools.rowCount).filter { $0 % 5 == 4 })
let trainingScores = training.numbers("score"), newScores = newStudents.numbers("score")
let plainS = try Bart.bartMachine(try training.without("school", "score").table(), .numeric(trainingScores), options: studentOptions, run: run)
var perSchool = ExtendedOptions()
perSchool.randomIntercepts = "school"
let interceptS = try Bart.bartMachineExtended(try training.without("score").table(), .numeric(trainingScores), options: studentOptions,
                                              extendedOptions: perSchool, run: run)
let plainMean = try plainS.predict(try newStudents.without("school", "score").table())
let interceptMean = try interceptS.predict(try newStudents.without("score").table()).vector("mean")
print("out-of-sample RMSE: plain \(Report.round(try Bart.regressionErrors(newScores, plainMean).rmse, 3)), "
      + "random intercepts \(Report.round(try Bart.regressionErrors(newScores, interceptMean).rmse, 3))")
```

```text
out-of-sample RMSE: plain 2.616, random intercepts 1.232
```

The other two structures are given in the same way. Here the noise of 200 daily readings of ozone is autocorrelated:

<!-- R: 1176 -->
```swift
let readings = try Frame.read(data.appendingPathComponent("independence_order.csv"))
var seedEight = options
(seedEight.numChains, seedEight.seed) = (1, 8)
let dayModel = try Bart.bartMachine(try readings.without("ozone").table(), .numeric(readings.numbers("ozone")), options: seedEight, run: run)
printTests(try dayModel.checkAssumptionIndependence(order: (1...readings.rowCount).map { Double($0) }, seed: 8, run: run))
```

```text
            test     statistic  df      p_value    n
       ljung_box   101.7917255  10 2.385169e-17  200
   durbin_watson     1.0913357  NA 5.000000e-03  200
      bart_order     0.4101098  NA 2.500000e-02  200
```

And the yields of 200 plots of land share a smooth surface over their places, east and north, that the predictors do not know:

<!-- R: 1191 -->
```swift
let landPlots = try Frame.read(data.appendingPathComponent("independence_coordinates.csv"))
let xLand = try landPlots.without("east", "north", "yield").table()
let land = try Bart.bartMachine(xLand, .numeric(landPlots.numbers("yield")), options: seedEight, run: run)
let place = Matrix(rows: zip(landPlots.numbers("east"), landPlots.numbers("north")).map { [$0, $1] })
printTests(try land.checkAssumptionIndependence(coordinates: place, seed: 8, run: run))
```

```text
            test     statistic  df      p_value    n
        morans_i     0.3904200  NA        0.005  200
bart_coordinates     0.5680455  NA        0.025  200
```

Every test rejects. In R's plots the autocorrelations leave their 95% band at the first lags and fade, the intervals of most schools miss zero, and
the residuals rise with those of their neighbours. For an order or coordinates, adding the time or the coordinates as predictors lets the model follow
a drift or a surface; bartMachine has no model of autocorrelated noise.


### Convergence of the sampler

BART also needs its Gibbs sampler to converge. R's `plot_convergence_diagnostics` draws four plots; the package has each of them: the draws of σ² by
iteration (the burn-in of the first chain, then the kept draws of each chain, with their average and a 95% band), the share of accepted
Metropolis-Hastings proposals in each iteration (a color per chain), and the average number of nodes and the average depth of the trees in each kept
draw:

```swift
let sampler = try Plots.plotConvergenceDiagnostics(bartMachineCv)
try Report.save(sampler.sigsqs!, "convergence_sigsqs.png", 600, 420)
try Report.save(sampler.mhAcceptance!, "convergence_acceptance.png", 600, 420)
try Report.save(sampler.numNodes!, "convergence_num_nodes.png", 600, 420)
try Report.save(sampler.treeDepths!, "convergence_depths.png", 600, 420)
```

![sigma^2 by iteration](convergence_sigsqs.png) ![Acceptance](convergence_acceptance.png) ![Number of nodes](convergence_num_nodes.png) ![Tree
depth](convergence_depths.png)

Each plot seems to show a stationary process, so the model seems to be burned in. Numerical diagnostics that compare several chains follow.

#### Multiple chains

`numChains` sets the number of chains. Each has its own burn-in of `numBurnIn` iterations and draws `numSamples / numChains` (rounded up) samples,
which are pooled. With `dispersedStarts`, each chain starts from trees drawn from the tree prior instead of from stumps, so that the chains start in
different places. When the training set is large, several chains with fewer draws each are better than one long chain: Tan et al. (2024) show that the
number of iterations the BART sampler needs to reach the region of high posterior probability grows with n, and that splitting a fixed budget of draws
among several chains lowers the RMSE and improves the coverage of credible intervals.

We illustrate with the Friedman function (equation (8) below) with n = 500 and p = 10 predictors, five of which are noise. `convergence()` gives the
rank-normalized split R̂ and the bulk and tail effective sample sizes (Vehtari et al. 2021) of the draws of σ²:

<!-- R: 1321 -->
```swift
let friedman = try Frame.read(data.appendingPathComponent("friedman_chains.csv"))
let xFr = try friedman.without("y").table()
let yFr = friedman.numbers("y")
var dispersed = options
dispersed.dispersedStarts = true
let bartMachineFr = try Bart.bartMachine(xFr, .numeric(yFr), options: dispersed, run: run)
let fr = try bartMachineFr.convergence()
print("\(bartMachineFr.numChains) chains of \(bartMachineFr.numDraws / bartMachineFr.numChains) post burn-in draws each, started from trees drawn from the prior")
print("  sigsq       R-hat \(String(format: "%.3f", fr.rhat))  ESS bulk \(Int(fr.essBulk.rounded()))  ESS tail \(Int(fr.essTail.rounded()))")
```

```text
4 chains of 250 post burn-in draws each, started from trees drawn from the prior
  sigsq       R-hat 1.177  ESS bulk 16  ESS tail 42
```

`bartMachineConvergenceDiagnostics(training:)`, R's `bart_machine_convergence_diagnostics`, computes the same for the number of leaves of the sum of
trees in each iteration and for the posterior draws of f(x) at 50 evenly spaced training rows (from the training data, which a model does not keep),
and for each quantity the largest Geweke |z| over the chains, a within-chain test that compares the mean of the first 10% of a chain's draws with the
mean of its last 50%, and so works even with a single chain. Its text is R's `print()` of them:

<!-- R: 1321 -->
```swift
print(try bartMachineFr.bartMachineConvergenceDiagnostics(training: xFr, threads: run.threads), terminator: "")
```

```text
bartMachine convergence diagnostics (rank-normalised split R-hat, bulk / tail ESS; Vehtari et al. 2021)
4 chains of 250 post burn-in draws each, started from trees drawn from the prior
  sigsq        R-hat   1.177  ESS bulk      16  ESS tail      42  Geweke max|z| 10.60  <-- R-hat > 1.01  <-- Geweke |z| > 1.96
  num_leaves   R-hat   1.288  ESS bulk      11  ESS tail      50  Geweke max|z|  5.59  <-- R-hat > 1.01  <-- Geweke |z| > 1.96
  f(x) at 50 training rows (response scale; 4 chains of 250 draws):
    R-hat: median 1.314, max 1.790;  ESS bulk: min 6;  ESS tail: min 14
    50 of 50 rows with R-hat > 1.01: 480 (1.790), 21 (1.766), 235 (1.723), 327 (1.720), 32 (1.574), 469 (1.544), 276 (1.521), 72 (1.511), 11 (1.497), 82 (1.480), ...
    Geweke max|z|: median 5.51, max 17.84;  48 of 50 rows with |z| > 1.96
Geweke z (within each chain, mean of the first 10% vs the last 50% of the draws): 50 of 52 quantities with max|z| > 1.96 (with many chains and quantities some flags occur by chance).
WARNING: R-hat > 1.01: the chains do not agree. BART chains mix slowly, and a longer burn-in can predict better or worse:
  compare settings by their held-out error (k_fold_cv() or test data), not by R-hat.
```

Here the chains clearly disagree: 250 burn-in iterations are not enough for chains that start far apart. BART chains mix slowly, so R̂ is often above
1.01 at the default chain lengths. A longer burn-in and longer chains lower it, but need not lower the error, so compare settings by their error on
held-out data. The plot of the draws of σ² shows their slow descent in the first chain:

```swift
try Report.save(try Plots.plotConvergenceDiagnostics(bartMachineFr).sigsqs!, "convergence_chains_sigsqs.png", 800, 450)
```

![sigma^2 of the four chains](convergence_chains_sigsqs.png)

Successive draws of a chain are strongly autocorrelated. With `thin = 20`, a chain runs 20 iterations after its burn-in for every draw it keeps, so
that the same number of draws covers a longer stretch of the chain. The sampling after burn-in takes about 20 times as long, but the memory for the
trees and the prediction time do not change:

<!-- R: 1436 -->
```swift
var thinned = dispersed
thinned.thin = 20
let bartMachineThin = try Bart.bartMachine(xFr, .numeric(yFr), options: thinned, run: run)
let thin = try bartMachineThin.convergence()
print("sigsq: rhat \(Report.round(thin.rhat, 2)) ess_bulk \(Report.round(thin.essBulk, 2)) ess_tail \(Report.round(thin.essTail, 2))")
```

```text
sigsq: rhat 1.17 ess_bulk 16.2 ess_tail 68.51
```

The first two rows of its `bartMachineConvergenceDiagnostics(training:)`, as R's vignette shows them:

<!-- R: 1436 -->
```swift
let diagnostics = try bartMachineThin.bartMachineConvergenceDiagnostics(training: xFr, threads: run.threads).values
let rhat = try diagnostics.vector("rhat"), essBulk = try diagnostics.vector("ess_bulk"), essTail = try diagnostics.vector("ess_tail")
print("  rhat ess_bulk ess_tail")
for i in 0..<2 {
    print("\(i + 1) \(Report.round(rhat[i], 2)) \(Report.round(essBulk[i], 2)) \(Report.round(essTail[i], 2))")
}
```

```text
  rhat ess_bulk ess_tail
1 1.17 16.2 68.51
2 1.05 63.85 596.95
```

The rows are σ² and the number of leaves. The R̂ of the number of leaves fell from 1.29 to 1.05 and that of σ² stayed at about 1.17 (1.18 without
thinning), and the effective sample sizes rose (from 16 and 11), with the same 1,000 draws. The chains still do not agree fully, so thinning does not
replace a longer burn-in. With `numWarmStart = 5`, the first 5 burn-in iterations instead draw every tree from the root down, scoring the split values
of all predictors (He and Hahn 2023), which can be a much faster way to a good start.

### Building in the background

Long chains on a large data set can take minutes or hours. The engine can run them on threads of its own, so Swift need not wait for the model: you
can see how far it is, end it early once there are enough draws, or do something else in the meantime. These are the functions for it, in the order in
which you may need them:

- `Bart.bartMachineNoWait` starts the chains and returns at once.
- `bartMachineProgress` tells how many draws there are, how long the rest will take and how well the chains agree so far.
- `bartMachineWatch` plots the draws and renews the plot until the build has ended.
- `bartMachineStop` ends the chains early and keeps their draws.
- `bartMachineWait` waits for the end and returns the model.

We build the same model of the automobile data twice: once we let it end by itself, and once we stop it by hand. With `thin = 100` each chain runs for
100,250 iterations, which gives us some seconds to watch.

#### A natural end

The call returns after a moment, long before the draws are made:

```swift
var longChains = options   // four chains, seed 1
(longChains.numSamples, longChains.thin) = (4000, 100)
let naturalBuild = try Bart.bartMachineNoWait(x, .numeric(y), options: longChains, run: run)
```

`bartMachineProgress` can be called at any time. Here we look every two seconds until the chains are done:

```swift
while true {
    Thread.sleep(forTimeInterval: 2)   // ... do something else ...
    let now = try naturalBuild.bartMachineProgress()   // now.progress, now.numSamplesCompleted, now.convergence, ...; verbose: true prints R's message
    if now.done { break }
}
```

The build also has a text for each look, the one that R prints. These were R's first and last:

```
833 / 4000 draws after the burn-in, 21.1% of the iterations in 2 seconds.
Estimated time until completion: 8 seconds.
Split R-hat (ESS): f(x) 1.036 (177), sigma^2 1.025 (269); 4 chains of 201 draws.
Sampling error of the mean prediction: 0.000047 of the variance of y (4 chains).
...
4000 / 4000 draws after the burn-in, 100% of the iterations in 10 seconds (done).
Split R-hat (ESS): f(x) 1.009 (867), sigma^2 1.005 (1188); 4 chains of 1000 draws.
Sampling error of the mean prediction: 0.0000076 of the variance of y (4 chains).
```

What a start in the background returns is not yet a model: the fitted values and errors are calculated from all the draws, so there is nothing to
predict with before `bartMachineWait` has given the model. Instead of looking again and again, we could have called it at once. If you interrupt it,
only the waiting ends: the model is still being built.

```swift
let natural = try naturalBuild.bartMachineWait()
```

#### Convergence in the meantime

The last two lines of each message are about the draws made after the burn-in so far. The first gives the split R̂ and the effective sample size (ESS)
of *Multiple chains*, with the same number of draws from every chain: for f(x) at 50 training rows, of which it shows the largest R̂ and the smallest
ESS, and for σ². The second is the sampling error of the mean prediction. When the build is done, as in the last message above, the R̂ of f(x) and the
sampling error are those of the summary of the model. (While a long build runs, R̂ is of at most 20,000 of its draws.)

<!-- R: 1553 -->
```swift
let naturalValues = try natural.summaryValues().values
print(String(format: "rhat %.6e, sampling_error %.6e", try naturalValues.scalar("rhat"), try naturalValues.scalar("sampling_error")))
```

`bartMachineProgress` also returns these numbers. `bartMachineWatch` plots the draws of σ² so far and renews the plot every five seconds until the
build has ended; your function gets each plot, here to save it:

```swift
var unthinned = options
unthinned.numSamples = 4000
let build = try Bart.bartMachineNoWait(x, .numeric(y), options: unthinned, run: run)
_ = try build.bartMachineWatch(timeDelayInSeconds: 5) { now in
    if let figure = now.figure { try Report.save(figure, "background_watch.png", 1000, 570) }
    return true
}
```

![Draws of a build in the background](background_watch.png)

The figure is its last plot: σ² by iteration, one line per chain. The gray line marks the end of the burn-in, and the subtitle gives the R̂ and the
effective sample size of the draws after it. While the chains run, the lines grow to the right. These chains are not thinned, so their 1,000 draws
each agree less well (R̂ of f(x) 1.31) than those of the model above, which are 100 iterations apart. Interrupting the watching does not end the
build.

These numbers only inform; nothing stops by itself. The sampling error does not see what is left of the burn-in. A small R̂ does not prove
convergence, and a large one, which is common for BART, does not mean that the model predicts badly. In our study, rules that ended the burn-in by the
convergence of the chains hardly ever ended it except where the chains were already good after 250 iterations, and where they did not, the longer
burn-in made the predictions worse for one function and better for another (the [vignette on the
burn-in](https://kapelner.github.io/bartMachine/articles/burn-in.html), whose studies were run in R on the same engine, has the details). If you stop
when R̂ looks good, that is optional stopping: the R̂ of the stopped model is then too optimistic.

#### A manual stop

The same model again, but now we do not have the patience:

```swift
let manualBuild = try Bart.bartMachineNoWait(x, .numeric(y), options: longChains, run: run)
Thread.sleep(forTimeInterval: 2)
_ = try manualBuild.bartMachineStop()
let manual = try manualBuild.bartMachineWait()
precondition((1..<4000).contains(manual.numDraws))
```

The draws made after the burn-in stay, the same number from every chain: those that are a little behind first catch up with the furthest one. Chains
that are less than half as far, such as those still waiting for a free core, are left out. A model that is stopped during the burn-in has no draws, so
`bartMachineWait` then gives an error.

#### The two models

The model that ended by itself has all 4,000 draws. Here are their number, the R̂ and the effective sample size of σ², and the error in the training
data:

<!-- R: 1622 -->
```swift
let sigsq = try natural.convergence()
print("draws rhat ess_bulk rmse_train")
print(String(format: " %d %.2f  %.2f      %.3f", natural.numDraws, sigsq.rhat, sigsq.essBulk, try naturalValues.scalar("rmse_train")))
```

When R's vignette was made, the model that was stopped had 880 draws, about a fifth, an R̂ of 1.02 and an effective sample size of 314, and the same
error in the training data. So its intervals are a little less precise. How many draws there are at a manual stop depends on how fast the computer is
and on when you stop, so this page does not print them. But a stopped model is not lost to reproducibility: it is exactly the one that a run with that
many draws gives.

<!-- R: 1646 -->
```swift
var shorter = longChains
(shorter.numSamples, shorter.numChains) = (manual.numDraws, manual.numChains)
let again = try Bart.bartMachine(x, .numeric(y), options: shorter, run: run)
print(try again.predict(x) == manual.predict(x))
```

Four more things are good to know:

- A model can be saved when `bartMachineWait` has returned it, not while it is built. The chains end with the program.
- The threads of the chains are those of the call that started them. Leave one or two cores free if you want to go on working in the meantime.
- Building in the background works for the other kinds of models too: responses with more than two classes, the cross-validation of hyperparameters
  and the models of *Models built on the fits*. If a model has several forests, a stop leaves all of them with the same draws. Where one step needs
  the result of another, a stop before the last step is an error, because there is nothing to use yet: the folds of a cross-validation come before the
  final model, and the propensity scores before the effects.
- Only `Bart.kFoldCv` cannot run in the background: it returns errors, not a model, and some of the folds alone would give none.


### Credible intervals and prediction intervals

If we believe the priors and the model, the posterior draws give the approximate posterior distribution of f(x), and their quantiles are *credible
intervals* for the conditional expectation of y. *Prediction intervals* for a new response add the noise: given a posterior sample, a new response is
normal around its prediction with that sample's σ², so the posterior predictive distribution is a mixture of as many normal distributions as there are
samples, and the interval has its quantiles as ends. For the 100th automobile:

<!-- R: 1690 -->
```swift
let row100 = try xFrame.rows([99]).table()
let credible = try bartMachineCv.calcCredibleIntervals(row100, confLevel: 0.95)
print("ci_lower ci_upper\n\(Report.round(credible.lower[0], 2)) \(Report.round(credible.upper[0], 2))")
```

```text
ci_lower ci_upper
8.75 8.99
```

<!-- R: 1698 -->
```swift
let prediction = try bartMachineCv.calcPredictionIntervals(row100, confLevel: 0.95)
print("pi_lower pi_upper\n\(Report.round(prediction.lower[0], 2)) \(Report.round(prediction.upper[0], 2))")
```

```text
pi_lower pi_upper
8.66 9.07
```

The prediction interval is wider, as it has the noise too. `bartMachineGetPosterior()` returns the draws themselves, a row per row of the data and a
column per draw, from which any posterior summary can be computed.

How often do the intervals contain their target? When f is known this can be checked: a credible interval should be compared with the true f(x), a
prediction interval with responses that were not used to build the model. We use the model of the Friedman function from above and 10,000 new
observations (drawn by R with `set.seed(13)`):

<!-- R: 1736 -->
```swift
let test = try Frame.read(data.appendingPathComponent("friedman_intervals_test.csv"))
let xTest = try test.without("y", "f").table()
let fTest = test.numbers("f"), yTest = test.numbers("y")
let ci = try bartMachineFr.calcCredibleIntervals(xTest, confLevel: 0.95)
print(Double(fTest.indices.filter { ci.lower[$0] <= fTest[$0] && fTest[$0] <= ci.upper[$0] }.count) / Double(fTest.count))
```

```text
0.9733
```

<!-- R: 1743 -->
```swift
let pred = try bartMachineFr.calcPredictionIntervals(xTest, confLevel: 0.95)
print(Double(yTest.indices.filter { pred.lower[$0] <= yTest[$0] && yTest[$0] <= pred.upper[$0] }.count) / Double(yTest.count))
```

```text
0.9705
```

The 95% credible intervals contain the true f(x) for 97.33% of the new observations, and the 95% prediction intervals contain the new response for
97.05%. The plots show the first 500 of them, against the true f(x) and against y; a blue dot is a value inside its interval, a red cross one outside:

```swift
let xShown = try test.without("y", "f").rows(Array(0..<500)).table()
let yHatShown = try bartMachineFr.predict(xShown)
try Report.save(try Plots.plotYVsYhat(y: Array(fTest[..<500]), yHat: yHatShown, ends: try bartMachineFr.calcCredibleIntervals(xShown, confLevel: 0.95),
                                  intervals: .credible, confLevel: 0.95, inSample: false), "y_vs_yhat_credible.png", 600, 500)
try Report.save(try Plots.plotYVsYhat(y: Array(yTest[..<500]), yHat: yHatShown, ends: try bartMachineFr.calcPredictionIntervals(xShown, confLevel: 0.95),
                                  intervals: .prediction, confLevel: 0.95, inSample: false), "y_vs_yhat_prediction.png", 600, 500)
```

![Credible intervals against the true f(x)](y_vs_yhat_credible.png) ![Prediction intervals against y](y_vs_yhat_prediction.png)

**Use several chains for intervals.** With a single chain and the default of 50 trees, credible intervals are too narrow: over 40 simulated data sets
of the Friedman function, 95% credible intervals from one chain contained the true f(x) only 89% of the time for n = 250 and 85% for n = 1,000; with
four chains and the same number of draws, 97% for both. In R a model has one chain per core unless `num_chains` is set; in this package one per
thread. Set `numChains = 4` or more whenever intervals matter; the chains do not need several threads, although they run faster on them.

### Checking the predictions

The checks of *Assumption checking* ask whether the noise is as the model assumes. The functions of this section ask whether the predictions can be
trusted: whether the intervals of every level contain what they should, whether data simulated from the model look like the real data, where the model
is wrong on average, and which new rows it knows nothing about. They are new in version 2.4.0. Unless new data are given, the first and the third
judge a model on rows it was not fitted to: the training data are divided into folds, and each fold is predicted by a model with the same settings
(and one chain, unless the number of chains was set) fitted to the others. In-sample predictions would look too good. A model does not keep its
training data, so the checks take them again. A result has R's tables, R's text, which is what it prints, and R's plot.

#### Calibration

If the predictive distribution is right, a central interval of *every* level contains the share of the responses that it states, not only the one of
95%. Then the probability integral transform (PIT) of a response, the share of its predictive distribution that lies below it, is uniform between 0
and 1 (Gneiting, Balabdaoui and Raftery 2007). `checkCalibration` computes the PIT of every row and tests its uniformity. For the cross-validated
model of the automobile data:

<!-- R: 1839 -->
```swift
print(try bartMachineCv.checkCalibration(training: x, seed: 1, run: run), terminator: "")
```

```text
      test  statistic df   p_value   n
1 location  0.6240070 NA 0.5326230 160
2   spread -0.7411229 NA 0.4586189 160
3 skewness -1.0195363 NA 0.3079484 160
4  omnibus  1.9781021  3 0.5769641 160
```

The first three tests are the components of Neyman's smooth test (Neyman 1937), standard normal if the model is right. `location` is positive if the
responses are higher than predicted, `spread` is positive if the intervals are too narrow and negative if they are too wide, and `omnibus` is the sum
of the three squares. None of them finds anything here: the 50%, 80% and 95% intervals of the held-out rows contain 53.1%, 81.2% and 91.9% of the
prices.

The check does not depend on the kind of noise, so it also serves for models with censored responses, unequal noise, quantiles or nonparametric
errors, where a test of normal residuals does not apply, and for counts. We use counts to show a model that fails. `Bart.bartMachineCount` fits
Poisson and negative binomial models with the log-linear BART of Murray (2021). The data below, 400 counts drawn by R with `set.seed(1)` (in
`data/counts.csv`), vary more than a Poisson distribution allows:

<!-- R: 1860 -->
```swift
let countData = try Frame.read(data.appendingPathComponent("counts.csv"))
let xCount = try countData.without("y").table(), yCount = countData.numbers("y")
let poisson = try Bart.bartMachineCount(xCount, y: yCount, options: perThread, run: run)
var overdispersed = WrapperOptions()
overdispersed.family = .negativeBinomial
let negativeBinomial = try Bart.bartMachineCount(xCount, y: yCount, options: perThread, wrapperOptions: overdispersed, run: run)
let poissonCalibration = try poisson.checkCalibration(training: xCount, seed: 1, run: run)
print(poissonCalibration, terminator: "")
try Report.save(poissonCalibration.figure!, "calibration_poisson.png", 800, 600)
try Report.save(try negativeBinomial.checkCalibration(training: xCount, seed: 1, run: run).figure!, "calibration_negative_binomial.png", 800, 600)
```

```text
      test  statistic df      p_value   n
1 location  -4.568419 NA 4.914175e-06 400
2   spread  18.590045 NA 3.868561e-77 400
3 skewness  -2.962469 NA 3.051826e-03 400
4  omnibus 375.236431  3 5.113164e-81 400
```

The large positive `spread` says that the intervals of the Poisson model are far too narrow. The figure shows it: the PITs pile up at both ends, and
the 95% intervals contain only 67% of the counts. For the negative binomial model the omnibus test has p = 0.90, and the 95% intervals contain 94%.

![Calibration of the Poisson model](calibration_poisson.png) ![Calibration of the negative binomial model](calibration_negative_binomial.png)

In each figure, the histogram of the PITs should be flat, within the band, and the share of the responses in the central interval of each level should
follow the dashed line. The Poisson model's intervals are too narrow at every level.

Calibration is an average over the rows. Intervals that are too wide for some rows and too narrow for others can be right on the whole, as those of a
model with one σ² are when the noise changes with a predictor; the tests of *Constant variance* look for that. In a small simulation in R (60 data
sets of 300 rows per model; `calibration/model_diagnostics/` in the repository) the tests rejected right models in 0 to 7% of the data sets at the 5%
level and found overdispersed counts always.

#### Simulated against observed responses

A posterior predictive check (Gelman, Meng and Stern 1996) simulates new responses for the rows of the data from every posterior draw, and compares a
statistic of them with that of the data. It says in which respect a model fails. For the Poisson model, `checkPosteriorPredictive` gives:

<!-- R: 1918 -->
```swift
print(try poisson.checkPosteriorPredictive(training: xCount, seed: 1, run: run), terminator: "")
```

```text
    statistic  observed      mean     lower     upper p_value num_draws
1 share_zeros  0.192500  0.048510  0.027500  0.070000   0.000      1000
2    variance 33.962249 17.657941 13.679826 22.223800   0.000      1000
3    skewness  2.358803  2.513833  1.697597  3.802644   0.878      1000
4         max 42.000000 34.873000 24.000000 50.000000   0.332      1000
```

The data have 19% zeros, where the Poisson model expects 5%, and twice the variance. The negative binomial model reproduces all four statistics
(smallest p-value 0.79). `statistics` takes other choices, also a function of yours. By default the simulated responses are in sample, since
out-of-fold ones, which need `kFolds` fits, found the same faults about equally often in the simulation.

To choose between models that differ in their noise, `logPredictiveDensity` adds up the logarithms of the densities that the models of the other folds
give to each held-out response; higher is better. The Poisson model comes first, the negative binomial model second:

<!-- helper -->
```swift
/// Columns of a data frame as R prints them: texts, or numbers with the decimals that 7 significant digits of all of them need.
func printColumns(_ columns: [(name: String, cells: [String])]) {
    let padded = columns.map { column -> [String] in
        let cells = [column.name] + column.cells, width = cells.map { $0.count }.max()!
        return cells.map { String(repeating: " ", count: width - $0.count) + $0 }
    }
    for i in padded[0].indices { print(padded.map { $0[i] }.joined(separator: " ")) }
}
func sevenDigits(_ values: [Double]) -> [String] {
    let decimals = values.map { Report.signif($0, 7).split(separator: ".").dropFirst().first?.count ?? 0 }.max() ?? 0
    return values.map { String(format: "%.\(decimals)f", $0) }
}
```

<!-- R: 1938 -->
```swift
let densities = try [poisson, negativeBinomial].map { try $0.logPredictiveDensity(training: xCount, seed: 1, run: run).table! }
let densityColumns = try ["log_density", "se", "mean"].map { name in (name: name, cells: sevenDigits(try densities.map { try $0.numbers(name)[0] })) }
printColumns([(name: "", cells: ["poisson", "negative_binomial"])] + densityColumns
             + [(name: "n", cells: try densities.map { String(Int(try $0.numbers("n")[0])) })])
```

```text
                  log_density       se      mean   n
          poisson   -1447.268 60.90164 -3.618170 400
negative_binomial   -1058.751 21.03030 -2.646878 400
```

The same seed gives both models the same folds, so the two can be compared row by row: `pointwise` of a result has the log density of every one. The
negative binomial model is better by 389, with a standard error of 49. This is cross-validation, not its approximation by importance sampling
(Vehtari, Gelman and Gabry 2017), whose weights can be unstable for models as flexible as BART.

#### Where the model is wrong

A model can be calibrated on the whole and still predict too low in one part of the data. `checkSystematicErrorRegions` fits a small tree to the
held-out errors, which divides the rows into a few regions, and tests whether the mean error of each is more than such a search finds by chance: the
same tree is fitted to the errors with random signs. For the automobile data no region stands out (all p ≥ 0.865). In the next example, the model is
given only one of three predictors. The response, in `data/error_regions.csv` (500 rows drawn by R with `set.seed(1)`), is 2 x₁ plus 3 where x₂ > 0.8
and x₃ > 0.7, plus standard normal noise:

<!-- R: 1960 -->
```swift
let regionData = try Frame.read(data.appendingPathComponent("error_regions.csv"))
let xRegion = try regionData.without("x2", "x3", "y").table()
let withoutX2X3 = try Bart.bartMachine(xRegion, .numeric(regionData.numbers("y")), options: perThread, run: run)
let regions = try withoutX2X3.checkSystematicErrorRegions(training: xRegion, searchIn: try regionData.without("y").table(), seed: 1, run: run).table!
printColumns([("region", try regions.texts("region")), ("n", try regions.numbers("n").map { String(Int($0)) }),
              ("mean_error", sevenDigits(try regions.numbers("mean_error"))), ("p_value", sevenDigits(try regions.numbers("p_value")))])
```

```text
                     region   n mean_error p_value
  x2 > 0.7776 & x3 > 0.6982  29  2.7422578   0.005
x2 <= 0.7776 & x3 <= 0.8824 345 -0.2106883   0.145
 x2 <= 0.7776 & x3 > 0.8824  43  0.2661251   0.970
 x2 > 0.7776 & x3 <= 0.6982  83 -0.1460732   1.000
```

The first region is, nearly, where the missing term is 3, and the predictions there are too low by 2.7. `checkCalibration` finds nothing wrong with
this model (omnibus p = 0.33): its σ² takes in what the mean leaves out. `searchIn` is what finds the region, as the errors do not depend on the
model's own predictor. Give it the variables that were left out, such as a time or a site. The test is exact for errors that are symmetric about 0.
For others it is approximate: with a right model, the smallest p-value was below 0.05 in 13% of the simulated data sets for a binary response and in
10% for negative binomial counts, so for these take the regions as a hint.

#### New rows far from the training data

Beyond the training data the predictions of trees stay constant, and their intervals do not widen as they should, so neither shows that a prediction
is an extrapolation. `checkExtrapolation` computes for each new row the dissimilarity index of Meyer and Pebesma (2021), its distance to the nearest
training row relative to the average distance between training rows, in which each predictor counts by its share of the splits. It flags rows whose
index is higher than those of the training rows among themselves (outliers aside), and names the predictors that are outside of their range. Three new
cars are the first three of the training data, but with 100, 200 and 600 horsepower and a width of 66, 66 and 90 inches:

<!-- R: 1991 -->
```swift
var newCars = xFrame.rows([0, 1, 2])
newCars.values[newCars.names.firstIndex(of: "horsepower")!] = ["100", "200", "600"]
newCars.values[newCars.names.firstIndex(of: "width")!] = ["66", "66", "90"]
print(try bartMachineCv.checkExtrapolation(training: x, newData: try newCars.table(), run: run), terminator: "")
```

```text
  dissimilarity flagged nearest           outside
1    0.02560638   FALSE       1                  
2    0.67449839   FALSE       2                  
3    3.98780650    TRUE      77 width, horsepower
```

The third car has 600 horsepower and a width of 90 inches, where the training data end at 200 and 71.7. Its prediction should not be used, however
narrow its interval. The text counts the training rows from 1, as R does; the table of the result counts them from 0.

## Understanding a model

This section explores the model of the automobile data built above: which predictors it uses, tests of hypotheses about them, and how its predictions
depend on them.

### Variable importance

Which variables are most important? The *inclusion proportion* of a predictor is the share of the splitting rules, among all those of the posterior
draws of the trees, that split on it. It varies from model to model, so R's `investigate_var_importance` averages it over 20 models (here the model
itself and 19 new ones with its settings). `Bart.investigateVarImportance` builds those models, and `Plots.investigateVarImportance` draws the
averages with 95% confidence intervals:

```swift
let replicates = try Bart.investigateVarImportance(x, .numeric(y), options: cvOptions, numReplicates: 19, numTrees: cvOptions.numTrees, run: run)
let shares = [try bartMachineCv.getVarPropsOverChain()] + (0..<19).map { replicates.inclusion.row($0) }
let importance = VariableImportance(featureNames: replicates.featureNames, inclusion: Matrix(rows: shares))
try Report.save(try Plots.investigateVarImportance(importance), "variable_importance.png", 1000, 500)
```

![Inclusion proportions](variable_importance.png)

The predictors whose inclusion proportions are zero have a single value after the rows with missing values were dropped. Counting instead, for each
predictor, the trees that use it in at least one splitting rule (`type: .trees`), a predictor that a tree splits on many times (to fit a nonlinear
effect, say) counts once. R's vignette averages five models, the first of them the model itself; this package counts trees only in new models (a
model's own counts are by splits), so the average below is over five new models and differs from R's (horsepower 0.089, curb_weight 0.089, width
0.074, city_mpg 0.067, length 0.061):

```swift
let byTrees = try Bart.investigateVarImportance(x, .numeric(y), options: cvOptions, numReplicates: 5, numTrees: cvOptions.numTrees, type: .trees, run: run)
let meanByTrees = byTrees.mean
print(meanByTrees.indices.sorted { meanByTrees[$0] > meanByTrees[$1] }.prefix(5)
    .map { "\(byTrees.featureNames[$0]) \(Report.round(meanByTrees[$0], 3))" }.joined(separator: "  "))
```

```text
curb_weight 0.085  horsepower 0.063  width 0.062  city_mpg 0.053  highway_mpg 0.045
```

`getVarCountsOverChain()` gives the number of splits on each feature in each posterior draw, and `getVarPropsOverChain()` their shares.

### Tests

R tests hypotheses about the relationship between the predictors and the response by permutation, conditional on the BART model: whether one variable,
a set of variables or any variable matters (`cov_importance_test`), and whether a linear model would have captured the relationship
(`linearity_test`). (The checks of BART's own assumptions are in *Assumption checking*.)

#### Does a variable matter?

Does xⱼ affect the response, controlling for the other variables? We record the pseudo-R² of the model, then permute the column of xⱼ, which destroys
any relationship between xⱼ and y, build a model of the permuted data and record its "null" pseudo-R², and repeat. The p value is the share of the
models, the null ones and the model itself, whose pseudo-R² is at least as large: if b of B null samples are, p = (b + 1) / (B + 1), which is never
zero (Phipson and Smyth 2010). This test is conditional on the BART model and its priors being true. To test a set of covariates, the rows of their
columns are permuted together, which keeps the relations between them; to test all covariates, the response is permuted instead. The models of the
null samples have the settings of the model, including its number of chains.

`Bart.covImportanceTest` takes the names of the columns to permute, none for the test of all covariates, and builds the models in parallel:

<!-- R: 2163 -->
```swift
let covariateSets: [(String, [String])] = [("width", ["width"]), ("body_style", ["body_style"]), ("top_10", ["width", "curb_weight", "city_mpg", "length",
    "horsepower", "body_style", "engine_size", "highway_mpg", "peak_rpm", "wheel_base"]), ("omnibus", [])]
for (title, covariates) in covariateSets {
    let covTest = try Bart.covImportanceTest(x, .numeric(y), options: cvOptions, covariates: covariates, numPermutations: 100, run: run)
    print("\(title): p = \(Report.signif(covTest.pValue, 7))")
    try Report.save(try Plots.covImportanceTest(covTest, classification: false, rowCount: x.rowCount, title: "bartMachine test for importance of \(title)"),
                    "cov_test_\(title).png", 600, 450)
}
```

```text
width: p = 0.980198
body_style: p = 0.5247525
top_10: p = 0.02970297
omnibus: p = 0.00990099
```

`body_style` is a factor: its indicators are permuted together. Neither `width` (p = 0.98) nor `body_style` (p = 0.53) has a significant effect at the
5% level, and the ten most split-on variables together have an effect (p = 0.03), but not a strong one, although they clearly matter. Permuting
`width` leaves its information in the other predictors: this is an easy prediction problem with many collinear predictors, and the model recovers it
from `length`, `curb_weight`, `wheel_base` and the other size-related predictors. The other reason is the test statistic, the *in-sample* pseudo-R²: a
model with 200 trees fits its training data closely whatever its predictors are, and a permuted column, unrelated to the other predictors, can even
give the trees more ways to fit the training data. A large p value is therefore no proof that a variable is useless. The test of all covariates is
extremely significant (p < 0.01), as it should be. The plots show the null samples and, as a blue line, the model:

![width](cov_test_width.png) ![body_style](cov_test_body_style.png) ![The 10 most split-on variables](cov_test_top_10.png) ![All
covariates](cov_test_omnibus.png)

R's `cov_importance_test` can stop early (`stop_alpha`), as soon as the test cannot reject any more (the sequential p value of Besag and Clifford
1991); without an effect this saves most of the time. So can `Bart.covImportanceTest` with `stopAlpha:`. The tests above build all the null models, as
R's vignette does.

#### Is a linear model enough?

The package can also check an assumption of the *linear* model: that the response is a linear function of the predictors. `Bart.linearityTest`, R's
`linearity_test`, fits a linear model, builds a model of its residuals and runs the test of all covariates of *Does a variable matter?* on that model:
if the residuals can be predicted from the predictors, the relationship is not linear.

<!-- R: 2239 -->
```swift
let linearity = try Bart.linearityTest(x, y, options: options, numPermutations: 100, run: run)
print("p_val = \(Report.signif(linearity.pValue, 7))")
```

```text
p_val = 0.00990099
```

None of the 100 models built on permuted residuals predicted them as well as the model built on the actual residuals, which gives the smallest p value
possible with 100 permutations, 1/101 < 0.01. So a linear model misses part of the relationship between the automobile features and the log price.

### Partial dependence

How does xⱼ affect the response on average, after controlling for the other predictors? Friedman's (2001) partial dependence function

    f_j(x_j) = E over x_-j of f(x_j, x_-j) = ∫ f(x_j, x_-j) dP(x_-j)

is estimated by f̂_j(x_j) = (1/n) Σ_i f̂(x_j, x_-j,i), the average prediction over the training data with x_j set to a value. As BART has a posterior
distribution, each draw gives such an average, and their quantiles are credible bands. R's `pd_plot` evaluates it at the 5th, 10th, 20th, ..., 90th
and 95th percentiles of the predictor, which `Report.quantiles` computes as R's `quantile` does:

```swift
let levels = [0.05, 0.1, 0.2, 0.3, 0.4, 0.5, 0.6, 0.7, 0.8, 0.9, 0.95]
for feature in ["horsepower", "stroke"] {
    let at = Report.quantiles(xFrame.numbers(feature), levels)
    let pd = try bartMachineCv.pdPlot(x, j: feature, values: at)
    try Report.save(pd.figure!, "pd_\(feature).png", 600, 450)
    let average = pd.averages.rowMeans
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

Over most of the range of `horsepower`, the price is predicted to increase by about \$2,180 (from \$9,390 to \$11,580, the exponentials of the partial
dependence at the 5th and 95th percentiles), holding all else constant. `stroke` seemed relatively unimportant, and its partial dependence is small,
yet nonlinear.

The averages of every draw are in `pd` (a row per value and a column per draw), for plots of your own.

### Drawing the trees

The sections above summarize a model over all its trees. The trees themselves can be drawn: with `printTreeIllustrations`, a fit draws, after the
model is built, the trees of every posterior sample side by side into a PNG file in the working directory: `BART_sample_00001.png`,
`BART_sample_00002.png`, and so on, in the place of files of these names. A default model would write 1,000 pictures of 50 trees, and a picture grows
wider with every leaf (up to 30,000 pixels), so this is meant for few trees and few samples. Here is a model of the automobile data with three trees
and four posterior samples:

```swift
var drawnOptions = BartOptions()
(drawnOptions.numTrees, drawnOptions.numSamples, drawnOptions.numChains, drawnOptions.seed) = (3, 4, 1, 10)
var drawing = run
drawing.printTreeIllustrations = true
_ = try Bart.bartMachine(x, .numeric(y), options: drawnOptions, run: drawing)
let pictures = try FileManager.default.contentsOfDirectory(atPath: ".").filter { $0.hasPrefix("BART_sample_") }.sorted()
print(pictures.joined(separator: " "))
let picture = figures.appendingPathComponent("tree_illustrations.png")
try? FileManager.default.removeItem(at: picture)
try FileManager.default.moveItem(atPath: pictures[0], toPath: picture.path)
for name in pictures.dropFirst() { try FileManager.default.removeItem(atPath: name) }
```

```text
BART_sample_00001.png BART_sample_00002.png BART_sample_00003.png BART_sample_00004.png
```

![The trees of the first posterior sample](tree_illustrations.png)

A record starts at the top of each tree. At a split (black) it goes to the left if it satisfies the rule and to the right otherwise, until it reaches
a leaf (blue). A nominal predictor is split through the indicators of its levels, so `wheel_drive_fwd <= 0` sends the cars without front-wheel drive
to the left. For regression, the value of a leaf is on the scale of the response (here the logarithm of the price), as if its tree were the whole
model, rounded to three significant digits. The prediction of the sample is the sum of the three values that a record reaches less twice (m - 1 times)
the middle of the range of y, around which every tree is centered. For classification the values are those of the trees on the probit scale. For a
model that handles missing values, the picture does not show the side to which a split sends them; `extractRawNodeData` returns it, with everything
else about the nodes.

The option works for regression, for two classes, for ordinal responses and for the extensions of the model (a linear part, random intercepts,
censoring, heteroskedastic noise), whose picture has the trees of f only, and for the model that the cross-validated fit finally builds. Models of
more than two classes and those built on the fits (causal effects, survival, recurrent events, hurdles) refuse it.

## Missing data and variable selection

This section fits models to data with missing values and selects the predictors that matter (the methods are in *Missing data in bartMachine* and
*Variable selection by permutation* above).

### Incorporating missing data

bartMachine handles missing values natively ("Missing Incorporated in Attributes", Twala et al. 2008; Kapelner and Bleich 2015): a splitting rule
sends the rows with a missing value to the left or to the right, or splits on whether the value is missing. With `missingIndicators`, indicators of
the missing values are added to the predictors. A model of all 201 automobiles:

```swift
let automobileAll = try Frame.read(data.appendingPathComponent("automobile.csv"))
let yAll = automobileAll.numbers("log_price")
let xAllFrame = automobileAll.without("log_price")
let xAll = try xAllFrame.table()
var missingOptions = options
missingOptions.useMissingData = true
missingOptions.missingIndicators = true
missingOptions.numChains = 0
let bartMachineMissing = try Bart.bartMachine(xAll, .numeric(yAll), options: missingOptions, run: run)
```

<!-- R: 2419 -->
```swift
print(try bartMachineMissing.summary(), terminator: "")
```

```text
bartMachine v2.4.0 for regression

Missing data feature ON
training data size: n = 201 and p = 50 
built in 0.1 secs on 1 core, 4 chains, 50 trees, 250 burn-in and 1000 post. samples 

sigsq est for y beforehand: 0.016 
avg sigsq estimate after burn-in: 0.00879 
split R-hat for f(x), largest of 50 training rows: 1.524 (4 chains)  > 1.01, common for BART: see bart_machine_convergence_diagnostics() and the held-out error 
sampling error of the mean prediction: 0.00071 of the variance of y (4 chains) 

in-sample statistics:
 L1 = 10.9 
 L2 = 0.95 
 rmse = 0.07 
 Pseudo-Rsq = 0.9811
p-val for shapiro-wilk test of normality of residuals: 0.22953 
p-val for zero-mean noise: 0.94426 

held-out error: summary(model, new_data = , new_y = ), or k_fold_cv()

```

The model has the 41 rows with missing values, and p rose from 41 to 50. (For the least-squares estimate of σ² in the summary, a missing value is
replaced by the mean of its column.) The nine new predictors are a level of `engine_location`, a level of `engine_type` and two levels of
`fuel_system`, which only the rows with missing values have, and the indicators of the five predictors with missing values:

```swift
print(bartMachineMissing.featureNames.filter { !bartMachine.featureNames.contains($0) })
```

```text
["engine_location_rear", "engine_type_rotor", "fuel_system_4bbl", "fuel_system_spfi", "M_normalized_losses", "M_bore", "M_stroke", "M_horsepower", "M_peak_rpm"]
```

The first two are levels of `engine_location` and `engine_type` that occur only in the rows with missing values, the next two levels of `fuel_system`,
and the last five indicate missing values of the five predictors that have them.

Missing values in new data are handled the same way, and they widen the credible intervals. For the rest of this section we use a model without the
indicators, and suppose that `curb_weight` and `symboling` of the 20th automobile were unknown:

<!-- R: 2486 -->
```swift
missingOptions.missingIndicators = false
let bartMachineMissing2 = try Bart.bartMachine(xAll, .numeric(yAll), options: missingOptions, run: run)
let xStar = xAllFrame.rows([19])
let before = try bartMachineMissing2.calcCredibleIntervals(try xStar.table(), confLevel: 0.95)
print("ci_lower ci_upper\n\(Report.round(before.lower[0], 2)) \(Report.round(before.upper[0], 2))")
```

```text
ci_lower ci_upper
8.62 8.9
```

<!-- R: 2494 -->
```swift
let after = try bartMachineMissing2.calcCredibleIntervals(try xStar.withMissing("curb_weight", "symboling").table(), confLevel: 0.95)
print("ci_lower ci_upper\n\(Report.round(after.lower[0], 2)) \(Report.round(after.upper[0], 2))")
```

```text
ci_lower ci_upper
8.61 9.31
```

To impute missing values instead, do so before fitting.

### Selecting variables

Variable selection by permutation (Bleich et al. 2014) compares the inclusion proportions of the predictors, averaged over 10 models, with those of
100 models of permuted responses, all with 20 trees so that the predictors compete. Three rules select a predictor: the *local* one if its proportion
exceeds the 1 - α quantile of its own null distribution, the *global max* one if it exceeds that of the maximum over the predictors of the null
proportions, and the *global SE* one by a threshold from the mean and standard deviation of its null proportions with a multiplier shared by all
predictors. The local rule is the least strict and the global max rule the strictest. All these models have uniform split probabilities, whatever the
prior of the model: the sparse prior, on by default since bartMachine 2.3.0, piles the splits of every model, the null ones included, onto a few
predictors, which raises the cutoffs until hardly anything is selected. The models on permuted responses have one chain, as in R:

```swift
var selectionOptions = missingOptions
selectionOptions.numChains = 1
let vs = try Bart.varSelectionByPermute(xAll, .numeric(yAll), options: selectionOptions, numReplicates: 10, numPermutations: 100, numTrees: 20, run: run)
try Report.save(try Plots.varSelectionByPermute(vs), "variable_selection.png", 1000, 800)
func byInclusion(_ features: [String]) -> [String] {
    features.sorted { vs.inclusion[vs.featureNames.firstIndex(of: $0)!] > vs.inclusion[vs.featureNames.firstIndex(of: $1)!] }
}
print("local:      \(byInclusion(vs.local))")
print("global max: \(byInclusion(vs.globalMax))")
print("global SE:  \(byInclusion(vs.globalSe))")
```

```text
local:      ["horsepower", "curb_weight", "city_mpg", "wheel_base", "width", "body_style_convertible", "engine_type_ohc", "engine_type_l"]
global max: ["horsepower", "curb_weight"]
global SE:  ["horsepower", "body_style_convertible"]
```

The names are sorted by inclusion proportion, as R lists them. The figure shows the proportions and the cutoffs of the three rules:

![Variable selection](variable_selection.png)

In the top panel, a predictor is selected by the local rule (a solid dot) if its inclusion proportion exceeds the green line, a threshold from its own
permutation distribution, and not (an open dot) otherwise. In the bottom panel, the red line is the cutoff of the global max rule and the blue lines
those of the global SE rule: a solid dot passes the first, an asterisk only the second, and an open dot neither.

How much the rules find depends on the data, and not always in the expected direction. In the calibration study of R's package
(`calibration/inference/var_selection_study.R`, 50 data sets per setting), the local rule found all five useful predictors of Friedman's function with
250 and with 500 records, but the global max rule found 95% of them with 250 records and 89% with 500: with more records the weakest useful predictor
fell below the global cutoff more often. With small linear effects the global rules found 30-40% of the useful predictors and in classification
40-65%, where the local rule found 60-90%. The error rates kept to α in every setting. This is a property of the rules, not of their implementation
(the same procedure run with the models of the R package dbarts found the same): the global rules guard against any false selection, which costs power
for weak effects, so the local rule is the one to use when weak effects matter.

Which rule is best depends on how sparse the problem is, which is usually unknown. R's `var_selection_by_permute_cv` chooses the rule by
cross-validation, and here it chooses the local rule. The package has it as `Bart.varSelectionByPermuteCv`, with R's results; it repeats the selection
in every fold, so this page does not run it.

## Priors and interactions

This section shapes the prior of the model: weights on the predictors, which of them interact and which may interact, and a grid of split values.

### Informed prior information on covariates

Prior information about the predictors can be given as weights, which the engine normalizes into probabilities: covariates believed to matter are then
proposed more often for splitting rules. We demonstrate with the Friedman (1991) function,

    y = 10 sin(π x1 x2) + 20 (x3 - 0.5)² + 10 x4 + 5 x5 + ε,   ε ~ N(0, σ²)   (7)

with 5 predictors that matter and 95 that do not, and σ = 1: 500 observations for training and 500 for testing (drawn by R with `set.seed(11)`). We
give the five true covariates ten times the weight of the others and compare the RMSE on the test data:

<!-- R: 2680 -->
```swift
let informedTrain = try Frame.read(data.appendingPathComponent("friedman_informed_train.csv"))
let informedTest = try Frame.read(data.appendingPathComponent("friedman_informed_test.csv"))
let xInf = try informedTrain.without("y").table(), xInfTest = try informedTest.without("y").table()
let yInf = informedTrain.numbers("y"), yInfTest = informedTest.numbers("y")
var fixedWeights = options
fixedWeights.sparse = false
var informed = fixedWeights
informed.covPriorVec = (0..<100).map { $0 < 5 ? 10 : 1 }
let bartMachineDefault = try Bart.bartMachine(xInf, .numeric(yInf), options: fixedWeights, run: run)
let bartMachineInformed = try Bart.bartMachine(xInf, .numeric(yInf), options: informed, run: run)
print(Report.signif(Report.errors(yInfTest, try bartMachineDefault.predict(xInfTest))[2], 7))
```

```text
1.570589
```

<!-- R: 2689 -->
```swift
print(Report.signif(Report.errors(yInfTest, try bartMachineInformed.predict(xInfTest))[2], 7))
```

```text
1.247462
```

Both models turn off the sparse prior, which is on by default since bartMachine 2.3.0, so that the weights are the only prior information. A correctly
informed prior improves the predictions substantially. Which predictors matter is often unknown; with `sparse` the weights are parameters with the
sparse Dirichlet prior of Linero (2018), drawn in every Gibbs iteration from the second half of the burn-in on; weights given as above are then their
prior means:

<!-- R: 2707 -->
```swift
var sparse = options
sparse.sparse = true
let bartMachineSparse = try Bart.bartMachine(xInf, .numeric(yInf), options: sparse, run: run)
print(Report.signif(Report.errors(yInfTest, try bartMachineSparse.predict(xInfTest))[2], 7))
```

```text
1.230399
```

In R the posterior means of the weights (`bart_machine_sparse$fit$split_probs`) single out the five predictors that matter: 0.284, 0.253, 0.158, 0.142
and 0.089 for x₁, x₂, x₄, x₃ and x₅, and at most 0.007 for the others; the package does not return them. By default the weights of the indicators of a
factor's levels are divided by the number of levels, so that a factor has the weight of a numeric column. With `factorOrders = 30`, every factor with
more than two levels is represented by 30 numeric predictors instead, each with the levels in a random order, so that a split separates two random
sets of levels, as in flexBART (Deshpande 2025).


### Interaction effect detection

Two variables interact in a tree if they appear together on a path from the root to a leaf: for each splitting rule on xⱼ we count the rules on xₖ
below it, adding the counts of (j, k) and (k, j). Summed over the trees and the posterior draws, and averaged over 25 models, they show which
interactions the model uses. On the Friedman function with 10 covariates (500 observations, drawn by R with `set.seed(12)`):

As in R, the 25 models are the model itself and 24 new ones, whose averages and standard deviations are combined with the model's own counts:

```swift
let interTrain = try Frame.read(data.appendingPathComponent("friedman_interactions_train.csv"))
let xIt = try interTrain.without("y").table()
let yIt = interTrain.numbers("y")
let bartMachineIt = try Bart.bartMachine(xIt, .numeric(yIt), options: options, run: run)
let others = try Bart.interactionInvestigator(xIt, .numeric(yIt), options: options, numReplicates: 24, numTrees: options.numTrees, run: run)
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
let interactions = Interactions(featureNames: others.featureNames, mean: Matrix(rows: mean), sd: Matrix(rows: sd), numReplicates: 25)
try Report.save(try Plots.interactionInvestigator(interactions, numVarPlot: 10), "interactions.png", 1000, 500)
```

![The ten most important interactions](interactions.png)

The interaction between x₁ and x₂ is by far the most important one: the model finds the single true interaction, sin(π x₁ x₂). Which of these
interactions are *significant* is not addressed here.

### Interaction constraints

`interactionConstraints` restricts which predictors may interact: a list of groups of columns (by name; a factor stands for all its indicators). Below
splits on predictors of the groups, a node may only split on a predictor that shares one group with all of them; predictors in no group are
unconstrained. A group of one predictor makes its effect additive. In the Friedman function only x₁ and x₂ interact, so we allow that interaction
alone, and compare with the default model on 1,000 test observations:

<!-- R: 2829 -->
```swift
let interTest = try Frame.read(data.appendingPathComponent("friedman_interactions_test.csv"))
let xItTest = try interTest.without("y").table()
let yItTest = interTest.numbers("y")
var constrained = options
constrained.interactionConstraints = [["X1", "X2"], ["X3"], ["X4"], ["X5"]]
let bartMachineConstrained = try Bart.bartMachine(xIt, .numeric(yIt), options: constrained, run: run)
print(Report.signif(Report.errors(yItTest, try bartMachineIt.predict(xItTest))[2], 7))
```

```text
1.218388
```

<!-- R: 2840 -->
```swift
print(Report.signif(Report.errors(yItTest, try bartMachineConstrained.predict(xItTest))[2], 7))
```

```text
1.181743
```

The noise predictors x₆, …, x₁₀ belong to no group and remain unconstrained. Correct constraints improve the predictions, as an informed prior does.

### Split values from a grid

By default the value of a splitting rule is drawn from the distinct values of the predictor in the node. With `numCuts` it is drawn from a grid of
that many evenly spaced cuts over the range of the predictor, which can help when predictors are heavy-tailed. Three log-normal predictors, two with a
linear effect (drawn by R with `set.seed(2)`):

<!-- R: 2866 -->
```swift
let heavyTrain = try Frame.read(data.appendingPathComponent("heavy_tailed_train.csv"))
let heavyTest = try Frame.read(data.appendingPathComponent("heavy_tailed_test.csv"))
let xHeavy = try heavyTrain.without("y").table(), xHeavyTest = try heavyTest.without("y").table()
let yHeavy = heavyTrain.numbers("y"), yHeavyTest = heavyTest.numbers("y")
var seed2 = options
seed2.seed = 2
var cuts = seed2
cuts.numCuts = 100
let bartMachineHeavy = try Bart.bartMachine(xHeavy, .numeric(yHeavy), options: seed2, run: run)
let bartMachineGrid = try Bart.bartMachine(xHeavy, .numeric(yHeavy), options: cuts, run: run)
print(Report.signif(Report.errors(yHeavyTest, try bartMachineHeavy.predict(xHeavyTest))[2], 7))
```

```text
42.26121
```

<!-- R: 2882 -->
```swift
print(Report.signif(Report.errors(yHeavyTest, try bartMachineGrid.predict(xHeavyTest))[2], 7))
```

```text
36.35189
```

Over 20 such data sets the grid had the lower RMSE in all 20, but the RMSE is dominated by a few extreme observations: the median absolute error was
3% *higher* with the grid. For predictors without heavy tails it was neutral or slightly worse, so it is not the default.

## Extensions of the model

This section extends the regression model in ways that keep its trees: a linear part and random intercepts, censored responses, noise whose variance
depends on the predictors, a transformed response, quantiles, errors of any shape and counts; and several models can be averaged.

### A linear part and random intercepts

The model can have a linear part and random intercepts beside the sum of trees, as stan4bart (Dorie et al. 2022) does with Stan: Y = Xₗᵢₙβ + b_g +
f(x) + ε, with β ~ N(0, I) on standardized covariates, b_g ~ N(0, τ²) and a half-Cauchy prior on τ. This prior is new in version 2.4.0. The inverse
gamma prior of τ² that version 2.3.0 had kept τ² too large: in simulations with 20 groups its 95% interval held the true value in about 78% of the
data sets, now in 92 to 97%. With many small groups that differ little τ² mixes slowly, so look at its effective sample size
(`bartMachineConvergenceDiagnostics(training:)` reports it) before you use its interval.

Each iteration adds conjugate Gibbs steps after the trees, so no Stan is needed. The columns named in `linearCovariates` and `randomIntercepts` are
then not predictors of the trees, which keeps β identified. Predictions, credible and prediction intervals include both parts; a group that is not in
the training data gets the intercept 0, and its prediction interval the extra variance τ². Here `x1` is linear and `g` has eight groups (300 rows
drawn by R with `set.seed(1)`; `getLinearPart` gives the draws of both parts):

<!-- helper -->
```swift
/// Numbers printed as R prints round(data.frame(...), digits)
func printRounded(_ digits: Int, _ names: [String], _ columns: [[Double]]) {
    func right(_ text: String) -> String { String(repeating: " ", count: max(0, 10 - text.count)) + text }
    print(names.map(right).joined(separator: " "))
    for i in columns[0].indices {
        print(columns.map { right(Report.round($0[i], digits)) }.joined(separator: " "))
    }
}
func rounded(_ digits: Int, _ values: [Double]) -> String { values.map { Report.round($0, digits) }.joined(separator: " ") }
func mean(_ values: [Double]) -> Double { values.reduce(0, +) / Double(values.count) }
func correlation(_ a: [Double], _ b: [Double]) -> Double {
    let (da, db) = (a.map { $0 - mean(a) }, b.map { $0 - mean(b) })
    func sum(_ u: [Double], _ v: [Double]) -> Double { zip(u, v).map { $0 * $1 }.reduce(0, +) }
    return sum(da, db) / (sum(da, da) * sum(db, db)).squareRoot()
}
/// The share of the rows for which a condition holds
func share(_ rows: [Int], _ holds: (Int) -> Bool) -> Double { Double(rows.filter(holds).count) / Double(rows.count) }
```

<!-- R: 2919 -->
```swift
func chainOf(_ seed: Int32) -> BartOptions {   // the options of a model of one chain
    var of = BartOptions()
    (of.numChains, of.seed) = (1, seed)
    return of
}
let clinics = try Frame.read(data.appendingPathComponent("random_intercepts.csv"))
var linearAndIntercepts = ExtendedOptions()
(linearAndIntercepts.linearCovariates, linearAndIntercepts.randomIntercepts) = (["x1"], "g")
let mixed = try Bart.bartMachineExtended(try clinics.without("y").table(), .numeric(clinics.numbers("y")), options: chainOf(1),
                                         extendedOptions: linearAndIntercepts, run: run)
let linearPart = try mixed.getLinearPart()
print(rounded(6, Report.quantiles(try linearPart.vector("beta"), [0.025, 0.5, 0.975])))
```

<!-- R: 2936 -->
```swift
let trueIntercepts = try Frame.read(data.appendingPathComponent("random_intercepts_groups.csv")).numbers("intercept")
print(Report.round(correlation(trueIntercepts, try linearPart.matrix("random_intercepts").columnMeans()), 3))
```

The true slope is 3, and the second number is the correlation of the estimated with the true intercepts. The same works for classification, where the
linear part is on the probit scale and the latent variables of the probit model carry it.

### Censored responses

For an accelerated failure time model, give the logarithms of the survival or censoring times as the response and the right-censored rows in
`censored`; `yUpper` instead gives interval censoring. In every iteration the sampler draws each censored response from its normal distribution
truncated to the interval in which it is known to lie, before the trees are updated, as classification draws its latent variables. Predictions are of
the uncensored response. Ignoring the censoring biases the fit downward (35% of the 400 rows here are censored; the true values are 1.2, 2.0 and 2.8):

<!-- R: 2959 -->
```swift
let timesData = try Frame.read(data.appendingPathComponent("censored.csv"))
let xTimes = try timesData.without("y", "censored").table()
let logTimes = Response.numeric(timesData.numbers("y"))
var lost = ExtendedOptions()
lost.censored = timesData.numbers("censored").map { $0 == 1 }
let aft = try Bart.bartMachineExtended(xTimes, logTimes, options: chainOf(2), extendedOptions: lost, run: run)
let naive = try Bart.bartMachine(xTimes, logTimes, options: chainOf(2), run: run)
let threeRows = try DataTable(rows: [[0.1, 0.5], [0.5, 0.5], [0.9, 0.5]], names: ["x1", "x2"])
print("aft  ", rounded(2, try aft.predict(threeRows).vector("mean")))
print("naive", rounded(2, try naive.predict(threeRows)))
```

`bartMachineAftSurvival` gives the survival curves of such a model with the summaries of *Survival times*. In every posterior draw the log-time is
normal with the draw's mean f(x) and standard deviation σ, so S(t | x) is the mean over the draws of 1 - Φ((log t - f(x))/σ), the median survival time
of a draw is exp(f(x)), and the restricted mean survival time is the area under S (computed by the trapezoid rule on the given times). The
probabilities of surviving 5, 10, 20 and 40 units of time, a row per new row:

<!-- R: 2991 -->
```swift
let aftCurves = try aft.bartMachineAftSurvival(threeRows, times: [5, 10, 20, 40])
let survivalAt = try aftCurves.matrix("survival_mean")   // a row per time, a column per new row
for i in 0..<3 {
    print(rounded(3, survivalAt.column(i)))
}
```

and the median survival times with their intervals:

<!-- R: 3001 -->
```swift
printRounded(6, ["estimate", "lower", "upper"], try ["median_estimate", "median_lower", "median_upper"].map { try aftCurves.vector($0) })
```

The true median survival times are exp(1.2) = 3.3, exp(2) = 7.4 and exp(2.8) = 16.4.

For survival times, *Survival times* below models the hazard in discrete time instead.

### Heteroskedastic BART

With `heteroskedastic = true` the noise variance depends on x: s²(x) is the prior estimate of σ² times the product of the leaf values of a second
forest of `numVarianceTrees` trees (50) with inverse gamma leaves (Pratola et al. 2020), whose prior is that of the variance forest of stochtree. The
mean forest's leaf updates and Metropolis-Hastings ratios then weight each row by 1/s²(x), and the variance forest is updated in the same iteration
from the squared residuals, on the logarithmic scale. `variancePriorSd` sets how much the noise may vary a priori. Prediction intervals use the s²(x)
of each row, and `bartMachineGetSdPosterior` gives the posterior of s(x). The mean of its draws at three new rows:

<!-- R: 3031 -->
```swift
let noisy = try Frame.read(data.appendingPathComponent("heteroskedastic.csv"))
var growingNoise = ExtendedOptions()
growingNoise.heteroskedastic = true
let noisyModel = try Bart.bartMachineExtended(try noisy.without("y").table(), .numeric(noisy.numbers("y")), options: chainOf(4),
                                              extendedOptions: growingNoise, run: run)
let noisyRows = try DataTable(rows: [[0.5, 0.1], [0.5, 0.5], [0.5, 0.9]], names: ["x1", "x2"])
print(rounded(2, try noisyModel.bartMachineGetSdPosterior(noisyRows).rowMeans))
```

and the prediction intervals there:

<!-- R: 3044 -->
```swift
let ofNoisy = try noisyModel.predict(noisyRows)
printRounded(2, ["pi_lower", "pi_upper"], [try ofNoisy.vector("prediction_lower"), try ofNoisy.vector("prediction_upper")])
```

The true standard deviations are 0.2, 0.6 and 1.0.

When the noise grows with a predictor, a model with one σ² is wrong in two ways. Its prediction intervals have one width everywhere, too wide where
the noise is small and too narrow where it is large; and the noisiest rows pull its estimate of the mean as hard as the quietest ones. Here the mean
is linear, 5x₁ + 3x₂, and the standard deviation is 0.05 + 2.5x₁², growing with x₁; x₃ is noise:

```swift
let growing = try Frame.read(data.appendingPathComponent("growing_noise_train.csv"))
let growingTest = try Frame.read(data.appendingPathComponent("growing_noise_test.csv"))
let xGrowing = try growing.without("y", "y_flat", "y_mult").table(), xGrowingTest = try growingTest.without("y").table()
let plain = try Bart.bartMachine(xGrowing, .numeric(growing.numbers("y")), options: chainOf(6), run: run)
let het = try Bart.bartMachineExtended(xGrowing, .numeric(growing.numbers("y")), options: chainOf(6), extendedOptions: growingNoise, run: run)
```

The residual plot of the model with one σ² shows the problem at once: the residuals fan out as the fitted values grow, which they would not if the
noise had one variance.

```swift
try Report.save(try plain.checkAssumptionHomoskedasticity(training: xGrowing, tests: ["white"], run: run).figure!, "heteroskedastic_residuals.png", 600, 450)
```

![Residuals against fitted values of the model with one variance](heteroskedastic_residuals.png)

The spread of the residuals grows with the fitted values, the sign that `heteroskedastic = true` is needed. On new data, the heteroskedastic model
estimates the mean better, since it weights each row by 1/s²(x) (the error is that of the posterior mean against the true mean, which a simulation
knows):

<!-- R: 3106 -->
```swift
let trueMean = zip(growingTest.numbers("x1"), growingTest.numbers("x2")).map { 5 * $0 + 3 * $1 }
let hetTest = try het.predict(xGrowingTest)
let plainError = try Bart.regressionErrors(trueMean, try plain.predict(xGrowingTest)).rmse
let hetError = try Bart.regressionErrors(trueMean, try hetTest.vector("mean")).rmse
print("plain \(Report.round(plainError, 3)), heteroskedastic \(Report.round(hetError, 3))")
```

and its 95% prediction intervals hold near 95% of new responses wherever they are, while those of the model with one σ² hold all of them where the
noise is low and 0.711 where it is high (the three groups of new rows have the lowest, the middle and the highest third of the standard deviations):

<!-- R: 3121 -->
```swift
let noise = growingTest.numbers("x1").map { 0.05 + 2.5 * $0 * $0 }, yGrowingTest = growingTest.numbers("y")
let cuts = Report.quantiles(noise, [1.0 / 3, 2.0 / 3])
let thirds = (0..<3).map { third in noise.indices.filter { i in cuts.filter { noise[i] > $0 }.count == third } }   // low, middle and high noise
func coverage(_ ends: Intervals) -> String {
    rounded(3, thirds.map { third in share(third) { ends.lower[$0] <= yGrowingTest[$0] && yGrowingTest[$0] <= ends.upper[$0] } })
}
print("                low   middle high")
print("plain          ", coverage(try plain.calcPredictionIntervals(xGrowingTest)))
print("heteroskedastic", coverage(Intervals(lower: try hetTest.vector("prediction_lower"), upper: try hetTest.vector("prediction_upper"))))
```

**The tests on these data.** The three tests of `checkAssumptionHomoskedasticity` are described, with their error rates, in *Constant variance*. On
the data of the example, all three reject constant variance, the BART test with the smallest p-value that 50 permutations allow:

<!-- R: 3144 -->
```swift
printTests(try plain.checkAssumptionHomoskedasticity(training: xGrowing, seed: 6, run: run))
```

and with the same predictors and constant noise none does:

<!-- R: 3158 -->
```swift
let plainFlat = try Bart.bartMachine(xGrowing, .numeric(growing.numbers("y_flat")), options: chainOf(6), run: run)
printTests(try plainFlat.checkAssumptionHomoskedasticity(training: xGrowing, seed: 6, run: run))
```

### Transforming the response

For a positive, right-skewed response whose spread grows with its mean there is a second remedy besides the variance forest: a model of log y. If the
effects and the noise are multiplicative, y = exp(f(x) + ε) with ε ~ N(0, σ²), the logarithm makes the noise constant and often the mean simpler,
which the variance forest cannot do. With `responseTransform = .log` the model is fitted to log y and predicts on the scale of y:

```swift
var ofLog = chainOf(8)
ofLog.responseTransform = .log
let logFit = try Bart.bartMachineExtended(xGrowing, .numeric(growing.numbers("y_mult")), options: ofLog, run: run)
let ofLogFit = try logFit.predict(xGrowingTest)   // mean, and the ends prediction_lower and prediction_upper
```

`predict` gives the conditional mean of y, which is exp(f(x) + σ² / 2), averaged over the posterior draws; the exponential of a prediction of log y
would only estimate the conditional median. `Bart.kFoldCv` takes the same option, and its errors are on the scale of y too.

The table compares the three models on two simulations in which the spread of y grows with its mean. Where the effects are multiplicative, the model
of log y had the smallest error in all 20 data sets. Where the mean is additive on the scale of y, it had a larger error than the heteroskedastic
model in all 20.

| Data | Model | RMSE of the mean | Coverage of y | Width |
|---|---|---|---|---|
| multiplicative, `y = exp(0.7 * u(x) + e)` | one variance | 0.561 (0.020) | 89.2% | 2.81 |
| | heteroskedastic | 0.538 (0.010) | 89.4% | 2.59 |
| | model of log(y) | 0.308 (0.009) | 89.3% | 2.45 |
| additive, `y = g(x) + e` | one variance | 1.248 (0.023) | 89.6% | 12.89 |
| | heteroskedastic | 1.156 (0.016) | 89.3% | 12.54 |
| | model of log(y) | 1.582 (0.025) | 90.2% | 13.84 |

The RMSE is that of the estimated mean of y against the true one (standard error in parentheses); the coverage and the mean width are those of the 90%
prediction intervals, on the scale of y. The noise `e` has the standard deviation 0.5 in the first simulation and 0.25g(x) in the second; g is the
Friedman function of 10 uniform predictors and u = (g - 14.4) / 4.9. These are means over 20 data sets with 1,000 rows and 1,000 test rows, default
settings and one chain, run in R on the same engine.

The tests of constant variance cannot tell the two cases apart: Breusch-Pagan and White rejected for the model with one σ² in all 40 data sets.
Therefore try `heteroskedastic = true` first, since it keeps the scale of y; for a positive, right-skewed response fit the model of log y too, and
keep the one that predicts better out of sample, with both errors on the scale of y. For a response with zeros, *Responses with many zeros* has a
model of its own. With a model of log y, variable importance, interactions and covariate tests are about log y.

### Quantiles, errors of any shape and counts

The models so far describe the mean of a continuous response with normal noise. Three options, in Swift since version 2.4.0, replace this part of the
model and keep the trees.

#### Quantiles

With `quantile = p` the trees model the p quantile of the response instead of its mean (Kindo et al. 2016). The errors then have an asymmetric Laplace
distribution whose p quantile is 0, which makes the fit minimize the check loss of quantile regression, and which is a mixture of normals (Kozumi and
Kobayashi 2011), so that the trees are updated as usual. Here the noise is skewed and its spread grows with `x1`: y = 4x₁ + (0.5 + x₁)E with E
exponential (500 rows drawn by R with `set.seed(11)`). The 0.05 and the 0.95 quantile at three new rows, each beside the true one:

<!-- R: 3236 -->
```swift
let skewed = try Frame.read(data.appendingPathComponent("skewed_train.csv")), fresh = try Frame.read(data.appendingPathComponent("skewed_test.csv"))
let xSkew = try skewed.without("y_skew", "y_exp").table(), xFresh = try fresh.without("y_skew", "y_exp").table()
func quantileFit(_ p: Double) throws -> ExtendedModel {
    var ofP = chainOf(11)
    ofP.quantile = p
    return try Bart.bartMachineExtended(xSkew, .numeric(skewed.numbers("y_skew")), options: ofP, run: run)
}
let q05 = try quantileFit(0.05), q95 = try quantileFit(0.95)
func truth(_ p: Double) -> [Double] { [0.1, 0.5, 0.9].map { 4 * $0 - (0.5 + $0) * log(1 - p) } }
printRounded(2, ["q05", "true_q05", "q95", "true_q95"], [try q05.predict(threeRows).vector("mean"), truth(0.05), try q95.predict(threeRows).vector("mean"), truth(0.95)])
```

The two predictions are the ends of a 90% interval for a new response. We check it on 5,000 new rows, by the shares of the responses below the lower
and above the upper one:

<!-- R: 3260 -->
```swift
let ySkewFresh = fresh.numbers("y_skew"), freshRows = Array(0..<fresh.rowCount)
let lowEnd = try q05.predict(xFresh).vector("mean"), highEnd = try q95.predict(xFresh).vector("mean")
print("below", Report.round(share(freshRows) { ySkewFresh[$0] < lowEnd[$0] }, 3), "above", Report.round(share(freshRows) { ySkewFresh[$0] > highEnd[$0] }, 3))
```

About 7.5% of the responses are beyond each end instead of 5%, so the interval contains 85% of them, not 90%. With 500 rows, two quantiles this far
out leave the trees only about 25 responses each beyond them. The estimate of a quantile with few responses beyond it, here the upper one, is
uncertain. Its credible intervals are not automatically calibrated either, because the asymmetric Laplace distribution is a device and not a model of
the noise (Yang, Wang and He 2016): in our simulation with right-skewed noise (`calibration/quantile_bart/` in the repository) the 95% intervals of
the 0.95 quantile covered it only 72 to 76% of the time. Models of different quantiles are fitted separately, so their predictions can cross.
`Bart.kFoldCv` reports the check loss, by which settings can be compared; the default of k is 5 for these models.

#### Errors of any shape

If the shape of the noise is unknown but the same for all rows, `nonparametricErrors = true` estimates it along with the trees, as a Dirichlet-process
mixture of normals (George et al. 2019). The noise may then be skewed, heavy-tailed or have several modes. `getErrorDensity` gives the estimated
density, for errors whose mean is 0. In this example the errors are exponential; the table has the true density at five errors, its estimate and a 95%
credible interval:

<!-- R: 3286 -->
```swift
let yExp = Response.numeric(skewed.numbers("y_exp"))
var anyErrors = chainOf(12)
anyErrors.nonparametricErrors = true
let anyShape = try Bart.bartMachineExtended(xSkew, yExp, options: anyErrors, run: run)
let errorsAt = [-1.5, -0.75, 0, 1, 3]
let density = try anyShape.getErrorDensity(grid: errorsAt)
let trueDensity = errorsAt.map { $0 >= -1 ? exp(-($0 + 1)) : 0 }
let band = try density.matrix("intervals")
printRounded(3, ["error", "truth", "estimate", "ci_lower", "ci_upper"], [errorsAt, trueDensity, try density.vector("density"), band.column(0), band.column(1)])
```

We compare the prediction intervals with those of a model with normal errors, on 5,000 new rows: the shares of the responses below and above the
intervals:

<!-- R: 3304 -->
```swift
let normalErrors = try Bart.bartMachine(xSkew, yExp, options: chainOf(12), run: run)
let ofShape = try anyShape.predict(xFresh), yExpFresh = fresh.numbers("y_exp")
func misses(_ ends: Intervals) -> String {
    rounded(3, [share(freshRows) { yExpFresh[$0] < ends.lower[$0] }, share(freshRows) { yExpFresh[$0] > ends.upper[$0] }])
}
print("          below above")
print("any shape", misses(Intervals(lower: try ofShape.vector("prediction_lower"), upper: try ofShape.vector("prediction_upper"))))
print("normal   ", misses(try normalErrors.calcPredictionIntervals(xFresh)))
```

The estimate follows the skewed density, smoothed where the true one jumps from 0 to its peak at -1. The 95% prediction intervals of both models
contain about 95 to 97% of new responses, but those of the model with normal errors miss on one side only: they reach down to values that never occur
and are too short above. Prediction intervals are the quantiles of the mixture. If the noise also changes with the predictors, use `quantile = p` or
`heteroskedastic = true` instead: the options cannot be combined.

#### Counts

`Bart.bartMachineCount` fits counts with log-linear trees (Murray 2021): the logarithm of the rate is a sum of trees. The counts are Poisson, or with
`family = .negativeBinomial` vary more, with variance μ + μ² / κ for the mean μ and a κ drawn with the trees. If the counts were made over different
times or populations, give these as `exposure`. Here 500 counts of visits over 1 to 5 hours have the rate exp(1 + x₁) per hour and κ = 2; the
predictions are for 1, 1 and 4 hours:

<!-- R: 3333 -->
```swift
let visits = try Frame.read(data.appendingPathComponent("visits.csv"))
var perHour = WrapperOptions()
(perHour.family, perHour.exposure) = (.negativeBinomial, visits.numbers("hours"))
let visitModel = try Bart.bartMachineCount(try visits.without("hours", "visits").table(), y: visits.numbers("visits"), options: chainOf(13),
                                           wrapperOptions: perHour, run: run)
let expected = try visitModel.predictCount(threeRows, exposure: [1, 1, 4])
let expectedColumns = try ["mean", "lower", "upper", "pi_lower", "pi_upper", "prob_zero"].map { try expected.vector($0) }
printRounded(2, ["truth", "y_hat", "ci_lower", "ci_upper", "pi_lower", "pi_upper", "prob_zero"], [[exp(1.1), exp(1.5), 4 * exp(1.9)]] + expectedColumns)
```

<!-- R: 3349 -->
```swift
print(rounded(2, Report.quantiles(try visitModel.summaryValues().vector("dispersion"), [0.025, 0.5, 0.975])))
```

`y_hat` is the expected count at the given exposure, with its credible interval; `pi_lower` and `pi_upper` are the ends of the prediction interval of
a new count, and `prob_zero` is the probability of a zero. The last line has the 0.025, 0.5 and 0.975 quantiles of the draws of κ. *Calibration* above
shows how to find out whether a Poisson model is enough. The same log-linear trees are a method for more than two classes too (`logit`, in *More than
two classes*).

### Averaging several models

The Gibbs sampler can spend a long time near one mode of the posterior, so models of the same data differ somewhat; averaging the predictions of
several models averages over such modes. R's `bartMachineArr` builds 9 more models with the settings of a model, whose seeds it derives from the
model's seed, and `predict_bartMachineArr` averages the predictions of the 10. `Bart.replicates` builds R's 9 models with the options of the model,
and `Bart.predictBartMachineArr` averages the predictions as R does:

<!-- R: 3376 -->
```swift
let bartMachineArr = [bartMachineIt] + (try Bart.replicates(xIt, .numeric(yIt), options: options, numModels: 9, run: run))
let yHatArr = try Bart.predictBartMachineArr(bartMachineArr, xItTest, threads: run.threads)
print(Report.signif(Report.errors(yItTest, yHatArr)[2], 7))
```

```text
1.187795
```

The RMSE is lower than the 1.218 of the single model, at ten times the cost.

## Saving and reproducing

This section saves a model and reads it back, also in another language, and gets the same results again.

### Model persistence across sessions and languages

A model is written to a file (`bartMachineSave(to:)`) in the engine's own format, which the packages for every language read alike: R reads it with
`bart_machine_load()`, and a model built here predicts the same in R, Python or Julia. The training data are not in the file, nor the names of the two
classes of a classification model (give them to `BartModel(contentsOf:classLabels:)`).

As in R's example, the model of the interaction data above (R's `bartMachine(X, y, seed = 1)`) is saved, loaded again and asked for the first four
rows:

<!-- R: 3414 -->
```swift
let saved = FileManager.default.temporaryDirectory.appendingPathComponent("bart_demo.bart")
try bartMachineIt.bartMachineSave(to: saved)
let loaded = try BartModel(contentsOf: saved)
let firstFour = try loaded.predict(try interTrain.without("y").rows(Array(0..<4)).table())
print(firstFour.map { Report.round($0, 6) }.joined(separator: " "))
try FileManager.default.removeItem(at: saved)
```

```text
11.793451 22.800002 17.371068 4.943553
```

The file is the engine's model file, which R's `bart_machine_save` writes too, with the same bytes for the same model. Its size in megabytes, and
whether the loaded model predicts the same:

<!-- R: 3491 -->
```swift
let demo = FileManager.default.temporaryDirectory.appendingPathComponent("bart_demo_size.bart")
try bartMachineIt.bartMachineSave(to: demo)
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

The functions that need the training data, such as `Bart.kFoldCv` and `Bart.covImportanceTest`, take it as an argument, so they work with a model that
was loaded, given the data. A loaded model predicts and gives intervals, and has its draws of σ² and its trees; what it does not have is the record of
its sampler (the burn-in and the acceptance of the proposals).

### Reproducibility

The `seed` makes a model reproducible. Each chain has its own stream of the xoshiro256++ random number generator (Blackman and Vigna 2021), started
from the seed, so that with `numChains` a seeded model is the same for any number of threads, and on every platform:

```swift
let bm4 = try Bart.bartMachine(xIt, .numeric(yIt), options: options, run: RunOptions(threads: 4))
let bm1 = try Bart.bartMachine(xIt, .numeric(yIt), options: options, run: RunOptions(threads: 1))
print(try bm4.predict(xIt) == bm1.predict(xIt))
```

```text
true
```

The seed also decides every random step of the functions that use it: the folds of `Bart.kFoldCv`, the permutations of `Bart.covImportanceTest` and
`Bart.varSelectionByPermute`, and the models of `Bart.investigateVarImportance` and `Bart.interactionInvestigator`. Calling one of them twice gives
the same result; to see how much a result varies, use another seed. Without a seed, models differ from run to run.

## Features for classification

The data are 332 Pima women, of whom 109 were diagnosed with diabetes, the response; there are seven continuous predictors, body metrics such as blood
pressure and glucose concentration, and no missing values. They are `Pima.te` of the R package MASS, which is under the GPL, so they are not in the
repository: they are downloaded from the Rdatasets collection the first time (with curl, which macOS and Linux have: Foundation's `Data(contentsOf:)`
cannot read a https URL on Linux), and checked to be the data of R's vignette:

<!-- helper -->
```swift
let pimaFile = data.appendingPathComponent("downloaded/Pima.te.csv")
let url = URL(string: "https://vincentarelbundock.github.io/Rdatasets/csv/MASS/Pima.te.csv")!
let expected = "b00bf6540cce6b6bc44ea65a149da3142b2039b37980dbcdf18d3750fc9db032"
if !FileManager.default.fileExists(atPath: pimaFile.path) {
    try FileManager.default.createDirectory(at: pimaFile.deletingLastPathComponent(), withIntermediateDirectories: true)
    let download = Process()
    download.executableURL = URL(fileURLWithPath: "/usr/bin/env")
    download.arguments = ["curl", "--fail", "--silent", "--show-error", "--location", "--output", pimaFile.path, url.absoluteString]
    try download.run()
    download.waitUntilExit()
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
```

```swift
let xPima = try pima.without("type").table()
let diabetes = pima.texts("type")
print("\(xPima.rowCount) rows, columns \(xPima.names), \(diabetes.filter { $0 == "Yes" }.count) with diabetes")
```

```text
332 rows, columns ["npreg", "glu", "bp", "skin", "bmi", "ped", "age"], 109 with diabetes
```

The response is a `Response.classes`: two labels, of which one is the class whose probability the model predicts. This package takes the second label
in sorted order unless it is told otherwise, so we tell it "No".

A model for classification has the same settings except q and ν, as there is no σ². A response of two classes makes a classification model; it
predicts the probability of the target class, which is "No" here, as in R, where it is the first level of the factor. For classification, R's
`bartMachineCV` chooses the hyperparameters by the out-of-fold Brier score (the mean squared difference between the predicted probability and the 0/1
outcome), over m ∈ {50, 200}. Since bartMachine 2.3.0 a model for classification draws k (`sampleK`); its draws are more autocorrelated, so such a
model keeps 1,500 posterior samples by default instead of 1,000, about as many effective draws as 1,000 with a fixed k. As k is sampled, R tries only
k = 2, the start of every chain; the models of the folds have four chains here:

<!-- R: 3627 -->
```swift
let diabetesResponse = try Response.classes(diabetes.map { $0! }, positive: "No")
let pimaCv = try Bart.kFoldCv(xPima, diabetesResponse, options: options, grid: Grid(k: [2], numTrees: [50, 200]), kFolds: 5, run: run)
let isNo = diabetes.map { $0 == "No" ? 1.0 : 0.0 }
let brier = try pimaCv.points.indices.map { try Bart.classificationErrors(isNo, pimaCv.predictions.column($0)).brier }
let pimaOptions = pimaCv.points[brier.firstIndex(of: brier.min()!)!]
var pimaPerThread = pimaOptions
pimaPerThread.numChains = 0
let bartMachinePima = try Bart.bartMachine(xPima, diabetesResponse, options: pimaPerThread, run: run)
print("  bartMachine CV win: k: \(Report.round(pimaOptions.k!, 2)) m: \(pimaOptions.numTrees)")
```

```text
  bartMachine CV win: k: 2 m: 200
```

(`CrossValidation.errors` is the error that chooses the best point: for classification the Brier score by default, as in R, or what R's
`loss_function` names. Here the Brier score and the log loss are computed from the out-of-fold probabilities.)

R's summary of a classification model gives the largest split R̂ of f(x) at 50 training rows and the confusion matrix of the training data, with the
error rates of the rows and of the columns. `Report.confusion` makes the same table of other predictions (the out-of-fold ones below):

<!-- R: 3638 -->
```swift
print(try bartMachinePima.summary(), terminator: "")
```

```text
bartMachine v2.4.0 for classification

k sampled: posterior mean 2.17, 95% interval 1.47 to 3.02
training data size: n = 332 and p = 7 
built in 0.9 secs on 1 core, 4 chains, 200 trees, 250 burn-in and 1500 post. samples 

split R-hat for f(x), largest of 50 training rows: 1.026 (4 chains)  > 1.01, common for BART: see bart_machine_convergence_diagnostics() and the held-out error
sampling error of the mean prediction: 0.00018 of the variance of y (4 chains)

confusion matrix:

           predicted No predicted Yes model errors
actual No       209.000        14.000        0.063
actual Yes       38.000        71.000        0.349
use errors        0.154         0.165        0.157

held-out error: summary(model, new_data = , new_y = ), or k_fold_cv()

```

The out-of-fold Brier score of each grid point, from the lowest:

<!-- R: 3667 -->
```swift
print("  k num_trees oos_error")
for g in brier.indices.sorted(by: { brier[$0] < brier[$1] }) {
    print("\(Report.round(pimaCv.points[g].k!, 1)) \(pimaCv.points[g].numTrees) \(Report.round(brier[g], 4))")
}
```

```text
  k num_trees oos_error
2 200 0.1577
2 50 0.158
```

With k drawn in every model, the grid compares only the numbers of trees: 200 trees win on these data, by a little.

The model predicts "No" when the probability of "No" is above 0.5. With many "Yes" predicted as "No", we can raise that threshold to 0.7, which
predicts more "Yes". As R's vignette, we do so with a model of the default settings (`bartMachine(X, y, prob_rule_class = 0.7, seed = 1)`); the
threshold does not change the model, only its labels. The threshold (R's `prob_rule_class`) is the argument `probRuleClass` of `predictClass` and of
`summary`:
<!-- R: 3707 -->
```swift
let bartMachinePimaDefault = try Bart.bartMachine(xPima, diabetesResponse, options: perThread, run: run)
print(try bartMachinePimaDefault.summary(probRuleClass: 0.7), terminator: "")
```

```text
bartMachine v2.4.0 for classification

k sampled: posterior mean 2.06, 95% interval 1.35 to 3.01
training data size: n = 332 and p = 7 
built in 0.3 secs on 1 core, 4 chains, 50 trees, 250 burn-in and 1500 post. samples 

split R-hat for f(x), largest of 50 training rows: 1.087 (4 chains)  > 1.01, common for BART: see bart_machine_convergence_diagnostics() and the held-out error
sampling error of the mean prediction: 0.00044 of the variance of y (4 chains)

confusion matrix:

           predicted No predicted Yes model errors
actual No       176.000        47.000        0.211
actual Yes       12.000        97.000        0.110
use errors        0.064         0.326        0.178

held-out error: summary(model, new_data = , new_y = ), or k_fold_cv()

```

This lowers the error for "Yes" to 11.0%, at the expense of more errors for "No". The threshold can itself be cross-validated, on a loss that suits
the problem. Out-of-sample statistics, from 10-fold cross-validation:

<!-- R: 3739 -->
```swift
let pimaTenFold = try Bart.kFoldCv(xPima, diabetesResponse, options: options, grid: Grid(k: [2]), kFolds: 10, run: run)
let oosProbabilities = pimaTenFold.predictions.column(0)
try Report.confusion(diabetes, oosProbabilities, 0.5, ["No", "Yes"])
```

```text
           predicted No predicted Yes model errors
actual No       197.000        26.000        0.117
actual Yes       49.000        60.000        0.450
use errors        0.199         0.302        0.226
```

<!-- R: 3749 -->
```swift
let oosErrors = try Bart.classificationErrors(isNo, oosProbabilities)
print("brier_score \(Report.signif(oosErrors.brier, 7))\nlog_loss \(Report.signif(oosErrors.logLoss, 7))")
```

```text
brier_score 0.148596
log_loss 0.4595751
```

Probabilities of "No" and class labels:

<!-- R: 3770 -->
```swift
let firstTwo = try pima.without("type").rows([0, 1]).table()
print(try bartMachinePima.predict(firstTwo).map { Report.round($0, 3) }.joined(separator: " "))
```

```text
0.363 0.902
```

```swift
print(try bartMachinePima.predictClass(firstTwo, probRuleClass: 0.5).joined(separator: " "))
```

```text
Yes No
```

In the permutation tests of *Does a variable matter?*, the share of misclassified rows takes the place of the pseudo-R², and the p value is the share
of samples, again counting the model itself, with a *lower or equal* error. For `age`:

<!-- R: 3799 -->
```swift
let ageTest = try Bart.covImportanceTest(xPima, diabetesResponse, options: pimaOptions, covariates: ["age"], numPermutations: 100, run: run)
print("p = \(Report.signif(ageTest.pValue, 7))")
try Report.save(try Plots.covImportanceTest(ageTest, classification: true, rowCount: xPima.rowCount, title: "bartMachine test for importance of age"),
                "cov_test_age.png", 600, 450)
```

```text
p = 0.07920792
```

![Test of age](cov_test_age.png)

Its effect, controlling for the other predictors, is not significant at the 5% level (p = 8/101 ≈ 0.079): 7 of the 100 null samples, built without the
information in `age`, classify at least as well as the model. Partial dependence is on the probit scale of the probability of "No", which falls with
glucose roughly linearly:

```swift
let gluAt = Report.quantiles(pima.numbers("glu"), levels)
try Report.save(try bartMachinePima.pdPlot(xPima, j: "glu", values: gluAt).figure!, "pd_glu.png", 600, 450)
```

![Partial dependence on glucose](pd_glu.png)

Credible intervals are on the probability scale; prediction intervals do not exist for classification, as the probit model has no noise:

<!-- R: 3847 -->
```swift
let pimaIntervals = try bartMachinePima.calcCredibleIntervals(firstTwo, confLevel: 0.95)
print("ci_lower ci_upper")
for i in 0..<2 {
    print("\(Report.round(pimaIntervals.lower[i], 3)) \(Report.round(pimaIntervals.upper[i], 3))")
}
```

```text
ci_lower ci_upper
0.106 0.697
0.698 0.99
```

`bartMachineGetPosterior()` returns the draws of the probabilities.

Whether the probabilities mean what they say is checked by `checkCalibration` (see *Calibration* above). For classification it compares the predicted
probability of the target level with its observed share:

<!-- R: 3866 -->
```swift
let pimaCalibration = try bartMachinePima.checkCalibration(training: xPima, seed: 1, run: run)
print(pimaCalibration, terminator: "")
try Report.save(pimaCalibration.figure!, "calibration_pima.png", 800, 600)
```

```text
  level     test statistic df   p_value   n
1    No location 0.1536027 NA 0.8779230 332
2    No   spread 0.8364503 NA 0.4029016 332
```

`location` compares the number of subjects with "No" with the sum of their probabilities, and `spread` is the test of Spiegelhalter (1986), which is
positive if the probabilities are too close to 0 and 1. Neither rejects, and in the figure the observed shares follow the dashed line. For multiclass
and ordinal models there is a panel, and a pair of tests, for each level.

![Calibration of the classification model](calibration_pima.png)

The figure has the observed share of "No" in ten groups of subjects with similar out-of-fold probabilities, with 95% intervals. A calibrated model
follows the dashed line.

### More than two classes

A response with K > 2 classes gives a multiclass model, chosen by `multiclassMethod`. `sequential` fits K-1 probit models: in the order of
`classOrder` (by default that of the classes), model k is fit to the records of classes k, …, K and gives qₖ(x) = P(Y = k | Y ≥ k, x), so that P(Y =
k | x) = qₖ(x) ∏_(j<k) (1 - qⱼ(x)). The models have independent posteriors, so every combination of their draws is a posterior draw of the class
probabilities. `probit_independent` (the default) is the multinomial probit of Kindo, Wang and Peña (2016) with independent latent utilities Wₖ ~
N(Gₖ(x), 1), one sum of trees per class and no reference class, and `probit` the multinomial probit with K-1 correlated utilities relative to
`referenceClass` and their covariance matrix (whose first diagonal element is 1), drawn from its full conditional in the parameterisation of
McCulloch, Polson and Rossi (2000), which keeps every step an exact Gibbs step. In every method each forest is updated by an ordinary BART step, so
the Gibbs sampler draws from the exact posterior. Predictions are a probability per row and class, the posterior draws also have one per draw, and
credible intervals two ends per row and class.

The example is the `iris` data (Fisher 1936), split by R into 100 training and 50 test rows. The probabilities of the classes setosa, versicolor and
virginica at three test rows:

<!-- R: 3915 -->
```swift
let irisTrain = try Frame.read(data.appendingPathComponent("iris_train.csv")), irisTest = try Frame.read(data.appendingPathComponent("iris_test.csv"))
let xIris = try irisTrain.without("Species").table(), xIrisTest = try irisTest.without("Species").table()
let species = Response.classes(irisTrain.texts("Species").map { $0! })
var sequential = MulticlassOptions()
sequential.multiclassMethod = .sequential
let mcSequential = try Bart.bartMachineMulticlass(xIris, species, options: chainOf(1), multiclassOptions: sequential, run: run)
let ofThree = try mcSequential.predict(try irisTest.rows([0, 19, 39]).without("Species").table())
printRounded(3, mcSequential.classLabels, (0..<3).map { ofThree.column($0) })
```

and the share of misclassified test rows, the multiclass Brier score and the log loss:

<!-- R: 3929 -->
```swift
func printTestErrors(_ model: MulticlassModel) throws {
    let e = try model.bartPredictForTestData(xIrisTest, irisTest.texts("Species").map { $0! }).errors
    printRounded(3, ["error", "brier", "log_loss"], [try e.vector("misclassified"), try e.vector("brier"), try e.vector("log_loss")])
}
try printTestErrors(mcSequential)
```

With `probit_independent` the same split gives misclassification 0.040, Brier score 0.068 and log loss 0.166, and with `probit` 0.040, 0.058 and
0.131. The calibration study compares the methods in five simulations and on seven real data sets with 3 to 26 classes. In the simulations they are
practically equally accurate. On most of the real data one of the two probit methods is the best of the three; `sequential` is on `iris` and
`wine_red`, by little. The fit of `sequential` also depends on the order of the classes: in the study, reversing the order changed the probabilities
on average about as much as moving the reference class of `probit` did, by 0.05 at most. `sequential` is the fastest and `probit_independent` the
slowest, as it has to integrate for the class probabilities; the difference matters most with many classes. The default is nevertheless
`probit_independent`, which treats all classes alike; `sequential` suits classes with a natural order (such as ordered categories) and large problems
where time matters, and `probit` a few classes whose alternatives may be correlated.

A fourth method, `logit`, is multinomial logistic regression with log-linear trees (Murray 2021): P(Y = k | x) = fₖ(x) / ∑ₗ fₗ(x), with a sum of trees
for the logarithm of each fₖ. It treats all classes alike and needs no integration. On the same split:

<!-- R: 3964 -->
```swift
var logLinear = MulticlassOptions()
logLinear.multiclassMethod = .logit
try printTestErrors(try Bart.bartMachineMulticlass(xIris, species, options: chainOf(1), multiclassOptions: logLinear, run: run))
```

In the calibration study it had a lower log loss than the default on five of the seven real data sets, but was slightly worse in six of seven
simulations, took longer, and with 26 classes its 95% credible intervals held the true probability only 90% of the time. So consider it when good
class probabilities matter most, and compare it with the default on your own data.

The functions that tune, test and explain a model work for multiclass models too, all computed in the engine. The cross-validation of hyperparameters
tries a grid of numbers of trees, k and α by the out-of-fold class probabilities (by default their multiclass Brier score); the covariate test
compares the in-sample multiclass Brier score of the model with those of models fit with the covariates permuted (one test for all classes); the
partial dependence is that of every class probability, one panel per class; and the convergence diagnostics report R̂ and the effective sample size of
the number of leaves of every forest and of every class probability at the rows they check.

The grid, with k, the number of trees, the Brier score and the log loss, the best setting first:

<!-- R: 3995 -->
```swift
var irisGrid = CvOptions()
(irisGrid.numTreesCvs, irisGrid.kCvs, irisGrid.kFolds) = ([20, 50], [1, 2], 3)
let irisStats = try Bart.bartMachineMulticlassCV(xIris, species, options: chainOf(1), cvOptions: irisGrid, run: run).cvStats
printRounded(3, ["k", "num_trees", "brier", "log_loss"], try ["k", "num_trees", "brier_score", "log_loss"].map { try irisStats.vector($0) })
```

The average probability of each class over the training rows if the petal length were at its 0.1, 0.5 and 0.9 quantile:

<!-- R: 4008 -->
```swift
let mcDefault = try Bart.bartMachineMulticlass(xIris, species, options: chainOf(1), run: run)
let petalLengths = Report.quantiles(irisTrain.numbers("Petal.Length"), [0.1, 0.5, 0.9])
let averages = try mcDefault.pdPlot(xIris, j: "Petal.Length", values: petalLengths, plot: false).averages   // by class: values x draws
printRounded(3, mcDefault.classLabels, mcDefault.classLabels.map { averages[$0]!.rowMeans })
```

And the p-value of the test of the petal width:

<!-- R: 4021 -->
```swift
let widthTest = try MulticlassModel.covImportanceTest(xIris, species, options: chainOf(1), covariates: ["Petal.Width"], numPermutations: 20, run: run)
print(Report.round(widthTest.pValue, 8))
```

All 20 models with the petal width permuted fit the training data worse than the model (the smallest possible p-value with 20 permutations, 1/21).

### Ordinal responses

An ordered response with three or more levels gives a cumulative probit model: level k is observed when cₖ₋₁ < f(x) + ε ≤ cₖ, ε ~ N(0, 1), with c₁ = 0
(the trees carry the location). The latent variables are drawn between their cutpoints, and the cutpoints by a random-walk Metropolis step on the
logarithms of their gaps with the latent variables integrated out (Cowles 1996). The probit link is the default. `ordinalLink = .cloglog` gives
instead the cumulative complementary log-log model, P(y ≤ k) = 1 - exp(-exp(cₖ - f(x))), as in Alam and Linero (2025): the sampler draws for each row
a latent exponential time with rate λ(x) = e^(-f(x)) between e^(cₖ₋₁) and e^(cₖ), and the trees' leaves are the logarithms of gamma-distributed
factors of λ, so every step is a conjugate Gibbs or Metropolis step. The link matters mostly for the intervals: on data simulated with one link, the
95% intervals of the class probabilities of the model with the other link cover too little, most of all in the outermost levels, and the more so the
more data there are, while they are conservative with the right link. The log loss barely differs, so it is a poor guide to the link; the error of the
probabilities differs more, and increasingly with n.

`Bart.bartMachineOrdinal` fits these models. Here a grade from poor to excellent rises with `x1` (500 rows drawn by R with `set.seed(3)`). The
probabilities of the four levels at a low and a high `x1`:

<!-- R: 4060 -->
```swift
let grades = try Frame.read(data.appendingPathComponent("ordinal.csv"))
let gradeLevels = ["poor", "fair", "good", "excellent"]
let ordinal = try Bart.bartMachineOrdinal(try grades.without("y").table(), grades.texts("y").map { $0! }, labels: gradeLevels, options: chainOf(3), run: run)
let levelProbs = try ordinal.predict(try DataTable(rows: [[0.1, 0.5], [0.9, 0.5]], names: ["x1", "x2"])).matrix("class_probs")
printRounded(3, gradeLevels, (0..<4).map { levelProbs.column($0) })
```

The posterior means of the cutpoints, which `getCutpoints` gives:

<!-- R: 4075 -->
```swift
print(rounded(2, try ordinal.getCutpoints().columnMeans()))
```


## Models built on the fits
bartMachine 2.3.0 builds several models from the same forests: causal effects of a binary treatment, survival times, competing risks, recurrent events
and responses with many zeros. Each takes the covariates as a `DataTable`, its responses, the `BartOptions` of every forest it builds and
`WrapperOptions` of its own, and gives a ``WrapperModel``, whose results are ``Results``: arrays of numbers by R's names, with their dimensions.

The models are built by `Bart.bartMachineCausal`, `Bart.bartMachineSurvival`, `Bart.bartMachineCompetingRisks`, `Bart.bartMachineRecurrent` and
`Bart.bartMachineHurdle`. As above, `numChains = 4` makes the numbers R's, whose vignette runs on four cores.

### Causal effects

The effects are estimated as Hill (2011) proposed: the response surface f(x, z) is a BART model with the treatment as one more covariate, every unit
is predicted under treatment and under control, and the differences f(xᵢ, 1) - f(xᵢ, 0) of the posterior draws are draws of the individual effects.
Their averages over all units, the treated and the controls are draws of the average effect (ATE), the average effect on the treated (ATT) and on the
controls (ATC); they are averages over the units in the data, the conditional average effects of R's bartCause. The estimated propensity score as a
covariate protects against the confounding that the regularization of the trees can cause (Hahn, Murray and Carvalho 2020). A binary response is fit
by classification (``WrapperOptions/binary``), and the effects are then differences of probabilities.

A binary treatment z whose effect grows with x₂, and a confounder x₁ that drives both the treatment and the response (500 rows drawn by R with
`set.seed(1)`, in `data/causal.csv`). The model builds a forest for the outcome, with the treatment and an estimated propensity score as covariates,
and one for the propensity score; the effects are differences of the outcome's posterior draws with the treatment set to 1 and to 0. Rows whose
propensity score is far from those of the other group are flagged (the rule "sd"):

<!-- R: 4120 -->
```swift
let causalData = try Frame.read(data.appendingPathComponent("causal.csv"))
var wrapperFits = BartOptions()
(wrapperFits.numChains, wrapperFits.seed) = (4, 1)
let causal = try Bart.bartMachineCausal(try causalData.without("z", "y").table(), treatment: causalData.numbers("z"), y: causalData.numbers("y"),
                                        options: wrapperFits, run: run)
let causalSummary = try causal.summaryValues()
let causalEstimates = try causalSummary.matrix("estimates") // ATE, ATT, ATC by mean, sd, lower, upper
let causalUnits = Int(try causalSummary.scalar("num_units")), causalTreated = Int(try causalSummary.scalar("num_treated"))
let unitCounts = [causalUnits, causalTreated, causalUnits - causalTreated]
let estimands = ["ATE", "ATT", "ATC"]
func pad(_ text: String, _ width: Int) -> String { String(repeating: " ", count: max(0, width - text.count)) + text }
print("causal effects of a binary treatment (continuous response)")
print("n = \(causalUnits) (\(causalTreated) treated), propensity score as covariate: estimated")
print("overlap rule \"sd\" flags \(Int(try causalSummary.scalar("num_flagged"))) units\n")
print(" estimand estimate      sd lower_95 upper_95   n")
for i in 0..<3 {
    print(pad(estimands[i], 9), pad(Report.round(causalEstimates[i, 0], 3), 8), pad(Report.round(causalEstimates[i, 1], 5), 7),
          pad(Report.round(causalEstimates[i, 2], 3), 8), pad(Report.round(causalEstimates[i, 3], 3), 8), pad(String(unitCounts[i]), 3))
}
```

```text
causal effects of a binary treatment (continuous response)
n = 500 (263 treated), propensity score as covariate: estimated
overlap rule "sd" flags 14 units

 estimand estimate      sd lower_95 upper_95   n
      ATE    1.278 0.09898    1.091     1.48 500
      ATT    1.299 0.10657     1.08    1.517 263
      ATC    1.253 0.10702    1.048    1.464 237
```

The effect of the treatment is 1 + x₂, whose mean is 1.5. R's `generics::tidy()` gives the estimates as a data frame with more digits; here the same
table:

<!-- R: 4153 -->
```swift
print("term  estimate  std.error  conf.low conf.high   n")
for i in 0..<3 {
    print(estimands[i] + " ", pad(Report.signif(causalEstimates[i, 0], 7), 9), pad(Report.round(causalEstimates[i, 1], 8), 10),
          pad(Report.signif(causalEstimates[i, 2], 7), 9), pad(Report.signif(causalEstimates[i, 3], 7), 9), pad(String(unitCounts[i]), 3))
}
```

```text
term  estimate  std.error  conf.low conf.high   n
ATE   1.277571 0.09897919  1.090626  1.479518 500
ATT   1.299431  0.1065732  1.080369   1.51691 263
ATC   1.253312 0.10701538  1.048388   1.46429 237
```

`predictCausal` gives the individual effects at new rows, and `fitResults()` those at the training rows (`cate_mean`, `cate_lower`, ...).

Where treated and control units do not overlap, a unit's counterfactual prediction is an extrapolation and its posterior is much wider than that of
its factual prediction. Units are flagged by the rules of Hill and Su (2013), as in bartCause (``WrapperOptions/overlapRule``: `.sd` or `.chisq`), and
are left out of the averages with `excludeFlagged = true`.

The sparse prior (see *Informed prior information on covariates*), the default of the other models, is off here (`sparse = false`), in the model of
the response and in that of the treatment. It learns which predictors to split on, the treatment is one of them, and when its effect is small the
prior can give it too little weight. The table shows the trade-off: without the sparse prior a small effect is hardly shrunk, its intervals cover at
their stated rate and it is found more often; with it the estimates are more accurate when there is no effect, and slightly so when the effect is
large, so set `sparse = true` if you expect one of the two. When treatment was more likely for units with a higher expected response, the default
overestimated absent and small effects somewhat, mostly with 20 covariates. Binary responses were not studied.

| Average effect | Sparse prior | Bias | RMSE | Coverage | Found |
|---|---|---|---|---|---|
| 0 | off (default) | 0.025 (0.005) | 0.176 | 96.4% | 3.6% |
| | on | 0.016 (0.003) | 0.112 | 99.2% | 0.8% |
| 0.5 | off (default) | -0.010 (0.005) | 0.185 | 95.1% | 72.7% |
| | on | -0.060 (0.006) | 0.211 | 92.4% | 51.6% |
| 1.5 | off (default) | -0.019 (0.006) | 0.190 | 95.3% | 100.0% |
| | on | -0.014 (0.005) | 0.177 | 95.9% | 99.8% |

Bias (its standard error in parentheses) and RMSE are those of the average effect, the coverage is that of its 95% interval, and an effect is found if
that interval excludes 0 (for no effect, that is an error). Each row is an average over 12 settings of 100 simulated data sets, run in R on the same
engine: a randomized, a confounded and a targeted treatment, 200 or 500 records, 5 or 20 covariates (`calibration/causal/small_effects/` in the
repository).

**Checking the assumptions.** An effect estimated from data that were not randomized rests on three things: units of both kinds that can be compared,
covariates that the adjustment balances, and no unmeasured confounder. `checkCausalAssumptions` looks at the first two, and says for the third, which
no data can show, how strong such a confounder would have to be. Of its results, the balance of the covariates, the sensitivity of the average effect
(ATE), and the observed covariates as benchmarks:

<!-- R: 4199 -->
```swift
let assumptions = try causal.checkCausalAssumptions(training: try causalData.without("z", "y").table(), seed: 1, run: run)
let balance = assumptions.balance!
printColumns([("covariate", try balance.texts("covariate")), ("difference", sevenDigits(try balance.numbers("difference"))),
              ("weighted_difference", sevenDigits(try balance.numbers("weighted_difference")))])
```

```text
covariate  difference weighted_difference
       x1 0.635299786         0.067878309
       x2 0.007213029        -0.002564045
```

<!-- R: 4208 -->
```swift
// the first row: the average effect of all units (ATE)
printColumns(try ["estimate", "lower", "strength_estimate", "strength_interval"].map { ($0, sevenDigits([try assumptions.sensitivity!.numbers($0)[0]])) })
```

```text
estimate    lower strength_estimate strength_interval
1.277571 1.090626         0.8171452          0.754996
```

<!-- R: 4216 -->
```swift
let benchmarks = assumptions.benchmarks!
printColumns([("covariate", try benchmarks.texts("covariate"))]
             + (try ["difference", "effect", "bias"].map { ($0, sevenDigits(try benchmarks.numbers($0))) }))
try Report.save(assumptions.figures["sensitivity"]!, "causal_sensitivity.png", 800, 600)
```

```text
covariate  difference    effect        bias
       x1  0.60590574 0.5267472  0.61065203
       x2 -0.03204808 0.4425192 -0.02713443
```

The propensity scores are estimated out of fold here, since scores that a model gives to the units it was fitted to make the balance look better than
it is. Before weighting, the means of x₁ differ by 0.64 standard deviations between the arms; weighting by the inverse propensity scores leaves 0.07,
below the 0.1 that is commonly taken as balanced (Austin 2009). (The estimates of the model do not use these weights: the balance shows how much its
response model has to adjust for, and whether the propensity scores capture it.) The sensitivity analysis uses the bias formula of VanderWeele and
Arah (2011). To bring the interval of the average effect to 0, a confounder would have to differ between the arms by 0.75 standard deviations *and*
change the response by 0.75 standard deviations for each of its own. The observed x₁ has 0.61 and 0.53, so a confounder stronger than the strongest
observed covariate would be needed. The formula assumes that the confounder acts alike on all units, treated or not.

![Sensitivity of the average effect to an unmeasured confounder](causal_sensitivity.png)

In the figure, a confounder on the solid curve would explain the estimate away, and one on the dashed curve would bring its 95% interval to 0. The
points are the observed covariates.

### Bayesian causal forests

`Bart.bartMachineBcf` fits the Bayesian causal forest of Hahn, Murray and Carvalho (2020), Y = μ(x, π̂) + b(x)Z + ε for a binary treatment Z, in one
Gibbs sampler with two forests. The forest of the effect b(x) has 50 shallow trees (α = 0.25, β = 3), and its leaf updates weight each row by Z², so
only treated rows inform it. The propensity score π̂, estimated by a probit bartMachine unless it is given, is a predictor of μ. In R the function for
causal effects offers it too, as `method = "bcf"`; here it is this function that gives the same results.

On the data of *Causal effects*, f(x, 0) = μ(x) and f(x, 1) = μ(x) + b(x), whose second forest shrinks the effect toward homogeneity. The averages and
the overlap flags are as there:

<!-- R: 4252 -->
```swift
let causalAgain = try Frame.read(data.appendingPathComponent("causal.csv"))
var forestOptions = BcfModel.defaultOptions   // R's: more trees and a longer burn-in
(forestOptions.numChains, forestOptions.seed) = (4, 1)
let bcf = try Bart.bartMachineBcf(try causalAgain.without("z", "y").table(), treatment: causalAgain.numbers("z"), y: causalAgain.numbers("y"),
                                  options: forestOptions, run: run)
print(try bcf.summary())
```

The second example has the true propensity scores (500 rows drawn by R with `set.seed(5)`). The 0.025, 0.5 and 0.975 quantiles of the draws of the
average effect:

<!-- R: 4284 -->
```swift
let bcfData = try Frame.read(data.appendingPathComponent("bcf.csv"))
var known = BcfOptions()
known.propensity = bcfData.numbers("propensity")
(forestOptions.numChains, forestOptions.seed) = (1, 5)
let forest = try Bart.bartMachineBcf(try bcfData.without("propensity", "z", "y").table(), treatment: bcfData.numbers("z"), y: bcfData.numbers("y"),
                                     options: forestOptions, bcfOptions: known, run: run)
print(rounded(2, Report.quantiles(try forest.summaryValues().vector("ate_draws"), [0.025, 0.5, 0.975])))
```

`bcfEffects` gives the effects at new rows:

<!-- R: 4299 -->
```swift
let twoRows = try DataTable(rows: [[0.5, 0.1], [0.5, 0.9]], names: ["x1", "x2"])
print(rounded(2, try forest.bcfEffects(twoRows, propensity: [0.5, 0.5]).vector("cate_mean")))
```

The true average effect over the rows is about 2, and the true effects at the two new rows are 1.2 and 2.8.

### Survival times
Survival times are fit in discrete time (Sparapani et al. 2016). The distinct times, or a given number of quantiles of them, form a grid t₁ < … < t_K.
Every subject becomes a record for each grid time up to its own, with the response 1 at its time if it had the event then and 0 otherwise, and the
grid time as one more covariate. Probit BART of these records models the discrete hazard h(tⱼ | x) = Φ(f(tⱼ, x)) without assuming proportional
hazards, and every posterior draw of f gives one of the survival function S(tⱼ | x) = ∏_(l ≤ j) (1 - h(tₗ | x)).

The survival times of 227 patients with advanced lung cancer, `lung` of the R package survival, which is under the LGPL, so it is downloaded like
`Pima.te`; as in R, the rows with a missing value in the five columns used are left out, and the event is `status == 2`. The model is a discrete-time
probit model on a grid of 20 times, with the time as a covariate:

<!-- helper -->
```swift
let lungFile = data.appendingPathComponent("downloaded/lung.csv")
let lungUrl = URL(string: "https://vincentarelbundock.github.io/Rdatasets/csv/survival/cancer.csv")!
let lungExpected = "4045e3fee76936bb8bd9312243d7b81b36ed224a12800fcef12e8a361883cfb6"
if !FileManager.default.fileExists(atPath: lungFile.path) {
    try FileManager.default.createDirectory(at: lungFile.deletingLastPathComponent(), withIntermediateDirectories: true)
    let lungDownload = Process()
    lungDownload.executableURL = URL(fileURLWithPath: "/usr/bin/env")
    lungDownload.arguments = ["curl", "--fail", "--silent", "--show-error", "--location", "--output", lungFile.path, lungUrl.absoluteString]
    try lungDownload.run()
    lungDownload.waitUntilExit()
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
```

<!-- R: 4325 -->
```swift
let lungX = try lung.without("time", "status").table()
var survivalOptions = WrapperOptions()
survivalOptions.numTimePoints = 20
let surv = try Bart.bartMachineSurvival(lungX, time: lung.numbers("time"), event: lung.numbers("status").map { $0 == 2 ? 1 : 0 },
                                        options: perThread, wrapperOptions: survivalOptions, run: run)
var newPatients = DataTable()
try newPatients.append("age", numbers: [62, 62])
try newPatients.append("sex", numbers: [1, 2])
try newPatients.append("ph.ecog", numbers: [1, 1])
let curves = try surv.predictSurvival(newPatients, rmstHorizon: 365, confLevel: 0.95, threads: run.threads)
let survivalGrid = try curves.vector("times")
let survivalCurves = try curves.matrix("survival_mean") // times x rows
print("     " + (0..<6).map { pad(Report.round(survivalGrid[$0], 0), 6) }.joined())
for i in 0..<2 {
    print("[\(i + 1),] " + (0..<6).map { pad(Report.round(survivalCurves[$0, i], 3), 6) }.joined())
}
```

```text
         53    81   107   145   167   181
[1,]  0.937  0.88 0.824 0.771 0.722 0.677
[2,]  0.969 0.938 0.907 0.877 0.849 0.822
```

The first row is a man, the second a woman, both 62 years old with ECOG score 1. The median survival time and its interval, which are times of the
grid:

<!-- R: 4340 -->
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
     457   301   624
```

The restricted mean survival time up to 365 days, the expected days alive in the first year:

<!-- R: 4348 -->
```swift
print("estimate   sd lower upper")
for i in 0..<2 {
    print(pad(Report.round(try curves.vector("rmst_mean")[i], 1), 8), pad(Report.round(try curves.vector("rmst_sd")[i], 1), 4),
          pad(Report.round(try curves.vector("rmst_lower")[i], 1), 5), pad(Report.round(try curves.vector("rmst_upper")[i], 1), 5))
}
```

```text
estimate   sd lower upper
     256 15.2 224.5 286.2
   300.7 15.4 267.9 327.9
```

The hazard ratio of women to men compares the average hazard over all patients as women with that over all patients as men, at every time of the grid
and over the whole grid (the last element, printed here):

<!-- R: 4367 -->
```swift
var women = lung, men = lung
women.values[women.names.firstIndex(of: "sex")!] = [String?](repeating: "2", count: lung.rowCount)
men.values[men.names.firstIndex(of: "sex")!] = [String?](repeating: "1", count: lung.rowCount)
let hr = try surv.bartMachineHazardRatio(try women.without("time", "status").table(), try men.without("time", "status").table(), event: 1, confLevel: 0.95,
                              threads: run.threads)
print("   time estimate   median     lower     upper")
print("average", Report.signif(try hr.vector("mean").last!, 7), Report.signif(try hr.vector("median").last!, 7),
      Report.signif(try hr.vector("lower").last!, 7), Report.signif(try hr.vector("upper").last!, 7))
```

```text
   time estimate   median     lower     upper
average 0.6695904 0.6610069 0.5015585 0.8777568
```

Women die at about two thirds of the rate of men.

**Checking the predictions.** `checkSurvivalPredictions` predicts every patient out of fold and compares with what happened:

<!-- R: 4380 -->
```swift
print(try surv.checkSurvivalPredictions(training: lungX, seed: 1, run: run), terminator: "")
```

```text
Survival predictions of 227 subjects (164 events), out of fold (5 folds)

summary:
             measure estimate lower upper
         concordance   0.6180 0.567 0.669
    integrated_brier   0.1751    NA    NA
 integrated_brier_km   0.1841    NA    NA
        scaled_brier   0.0491    NA    NA

risk groups:
            group   n observed expected statistic p_value
 1 (highest risk)  75       59     73.1   -1.7784  0.0753
                2  76       62     48.4    2.0491  0.0405
  3 (lowest risk)  76       43     42.9    0.0239  0.9809
              all 227      164    164.4   -0.0331  0.9736
```

The concordance index (Harrell, Lee and Mark 1996) is the share of the pairs of patients whose order the model predicts, where 0.5 is chance. The
Brier score, averaged over time and weighted for censoring (Graf et al. 1999), is 5% lower than that of the Kaplan-Meier curve as everyone's
prediction. So three covariates say something about survival in these data, but not much. The number of deaths is right on the whole, but the model
may separate the risk groups somewhat too much: fewer deaths than expected at the highest risk and more in the middle, neither significant at 5%. A
plot shows the predicted curves of the groups with their Kaplan-Meier curves. The function also takes regression models with right-censored times, but
not competing risks or recurrent events.

### Competing risks and recurrent events

Two models for events beyond a single survival time: events of several types, the first of which ends the time at risk, and events that can happen
again.

#### Competing risks

The model of competing risks is that of Sparapani et al. (2020). Its likelihood is a product over the forests of the causes, so their posteriors are
independent and their draws can be paired.

With causes 1, ..., C of the event (and 0 for censoring), a forest per cause c gives the probability of an event of cause c at each time for the
subjects at risk who had none of the events of causes 1, …, c - 1 there (as R's `bart_machine_competing_risks`); the cumulative incidence of each
cause follows. 400 subjects with two causes whose hazards grow with x₁ and x₂ (drawn by R with `set.seed(2)`):

<!-- R: 4419 -->
```swift
let risksData = try Frame.read(data.appendingPathComponent("competing_risks.csv"))
var risksOptions = WrapperOptions()
risksOptions.numTimePoints = 15
let risks = try Bart.bartMachineCompetingRisks(try risksData.without("time", "cause").table(), time: risksData.numbers("time"),
                                               event: risksData.numbers("cause").map { Int($0) }, options: wrapperFits, wrapperOptions: risksOptions,
                                               run: run)
var riskRows = DataTable()
try riskRows.append("x1", numbers: [0.9, 0.1])
try riskRows.append("x2", numbers: [0.1, 0.9])
let riskCurves = try risks.predictSurvival(riskRows, confLevel: 0.95, threads: run.threads)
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
[1,]       0.332      0.633      0.814
[2,]        0.12      0.223      0.291

, , event_2

       0.6254741  1.6173695 12.7674382
[1,]       0.062      0.112      0.169
[2,]       0.267      0.531        0.7

```

#### Recurrent events

Recurrent events are modeled as by Sparapani et al. (2020). Each subject has a list of event times and an end of follow-up; its records run to the end
of follow-up and carry, besides the covariates and the grid time, the number of its earlier events and the time since the last one, so the intensity
can depend on the history. Its running sum over the records of a subject is the expected number of events up to that time given the history.

200 subjects followed for 20 to 60 days, with events whose daily probability grows with x (drawn by R with `set.seed(3)`; the days of the events are
in `data/recurrent_events.csv`). The model is a probit model of the intensity on the person-days, with the time, the number of earlier events and the
time since the last as covariates; the expected numbers of events per subject follow:

<!-- R: 4456 -->
```swift
let subjects = try Frame.read(data.appendingPathComponent("recurrent.csv"))
let recurrentEvents = try Frame.read(data.appendingPathComponent("recurrent_events.csv"))
let endTime = subjects.numbers("end_time")
var eventHistory = [[Double]](repeating: [], count: subjects.rowCount)
for (subject, time) in zip(recurrentEvents.numbers("subject"), recurrentEvents.numbers("time")) {
    eventHistory[Int(subject) - 1].append(time)
}
let subjectX = try subjects.without("end_time").table()
let recurrent = try Bart.bartMachineRecurrent(subjectX, eventTimes: eventHistory, endTime: endTime, options: wrapperFits, run: run)
let expectedEvents = try recurrent.predictRecurrent(subjectX, eventTimes: eventHistory, endTime: endTime, confLevel: 0.95, threads: run.threads)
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
1 0.168       23        1    0.828 0.161 0.499 1.133
2 0.808       29        2    3.651 0.377 2.955 4.391
3 0.385       42        1    2.121 0.393 1.281 2.857
```

### Responses with many zeros

A response that is zero for many rows and positive otherwise, such as an amount spent or an area burnt, fits a single BART model badly: its noise is
neither normal nor of constant variance. A hurdle model fits two forests, as in the two-part models of Linero et al. (2020): probit BART of whether
y > 0, with probability p(x), and BART regression of log y (the log scale is the default) on the rows with y > 0, with mean μ(x) and error variance σ².
Each pair of posterior draws gives a draw of the mean response p(x) exp(μ(x) + σ² / 2) and one from the posterior predictive distribution, which is
zero with probability 1 - p(x) and log-normal otherwise.

500 rows whose response is 0 with a probability that falls with x₁ (drawn by R with `set.seed(4)`):

<!-- R: 4490 -->
```swift
let hurdleData = try Frame.read(data.appendingPathComponent("hurdle.csv"))
let hurdle = try Bart.bartMachineHurdle(try hurdleData.without("y").table(), y: hurdleData.numbers("y"), options: wrapperFits, run: run)
var hurdleRows = DataTable()
try hurdleRows.append("x1", numbers: [0.1, 0.9])
try hurdleRows.append("x2", numbers: [0.5, 0.5])
let hurdlePrediction = try hurdle.predictHurdle(hurdleRows, confLevel: 0.95, threads: run.threads)
print("  y_hat ci_lower ci_upper pi_lower pi_upper prob_zero positive_mean")
for i in 0..<2 {
    print(String(i + 1) + " " + (try ["mean", "lower", "upper", "pi_lower", "pi_upper", "prob_zero", "positive_mean"].map {
        pad(Report.round(try hurdlePrediction.vector($0)[i], 3), 8)
    }).joined(separator: " "))
}
```

```text
  y_hat ci_lower ci_upper pi_lower pi_upper prob_zero positive_mean
1    1.379    0.589    2.453        0    9.013    0.745    5.417
2    3.309    2.354     4.55        0    9.544    0.192    4.102
```

`y_hat` is the posterior mean of E(y | x) with its credible interval; the prediction interval of a new response starts at zero for both rows. The
probability of a zero falls from 0.745 to 0.192 between the two rows.

### Prior weights, constraints and missing values

The models add columns after the covariates: `treatment` and `propensity_score`, `time`, or `time`, `num_previous` and `time_since`. A prior vector
with a weight per column of the covariates gives the added columns weight 1; ``WrapperOptions/addedWeights`` sets theirs too. An added column that no
group of `interactionConstraints` names joins every group, so it interacts with every covariate: by default the treatment effect can vary with the
covariates and the hazard with time. A group may also name an added column, which then belongs to the groups that name it only. Missing values in the
covariates are handled by the trees as in plain models (Kapelner and Bleich 2015), in the propensity model and the person-time records too.

The options of the forests apply to every forest of a model: missing values in the covariates, prior weights and interaction constraints, which may
name the columns that the model adds (here `propensity_score` and `treatment`, numbered after the covariates). 500 rows with a constant effect of 1.5,
of which a quarter miss x₂ (drawn by R with `set.seed(5)`); with the treatment in a group of its own, the effect cannot depend on the covariates:

<!-- R: 4533 -->
```swift
let optionsData = try Frame.read(data.appendingPathComponent("wrapper_options.csv"))
var constrainedFits = wrapperFits
constrainedFits.useMissingData = true
constrainedFits.interactionConstraints = [["x1", "x2", "propensity_score"], ["treatment"]]
let constrainedCausal = try Bart.bartMachineCausal(try optionsData.without("z", "y").table(), treatment: optionsData.numbers("z"),
                                             y: optionsData.numbers("y"), options: constrainedFits, run: run)
let constrainedSummary = try constrainedCausal.summaryValues()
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
1      ATE 1.454538 0.1076921 1.247077 1.678727 500
2      ATT 1.454538 0.1076921 1.247077 1.678727 247
3      ATC 1.454538 0.1076921 1.247077 1.678727 253
```

The individual effects are all the same:

<!-- R: 4551 -->
```swift
let constrainedCate = try constrainedCausal.fitResults().vector("cate_mean")
print(Report.signif(constrainedCate.min()!, 7), Report.signif(constrainedCate.max()!, 7))
```

```text
1.454538 1.454538
```

## Calibration and other packages

R's vignette introduces here the other BART packages of R and summarizes a study that checks the accuracy and the calibration of the intervals of
bartMachine and of those packages. The study, which needs R and those packages, is in the repository's `calibration-report.md`.

## Interoperability

### Other languages

R's vignette moves the model of *Model persistence across sessions and languages* between languages, through a file of four rows that R writes; that
example is not repeated here. Its other subsections, on other R packages and on AI assistants, concern R alone.

## Discussion

The package brings the engine of the R package to Swift, with the same models, the same numbers and the same files. What R adds on top of the engine
is mostly a few lines of Swift, as this page shows. Every function of R's package has a counterpart in the package, under R's name in the style of
Swift; `bindings/LANGUAGES.md` in the repository lists them, and the few things that only R has, such as drawing every tree to a file and the plots of
`check_assumption_independence`.

It needs nothing but Swift 5.9 or later.

### Future work

R's vignette ends with what is planned for bartMachine; the versions and their order are a plan and may change, and `ROADMAP.md` in the repository has
the details and the current state. New models will be optional: unless they are turned on, the engine keeps fitting the model described here. R's
package and those of the other languages already have quantile BART, errors from a Dirichlet-process mixture, and log-linear trees for counts and for
many classes. Soft splits are a research project. Predictions can already use a GPU, with a library that is built separately (`gpu/README.md` in the
repository); it is off by default, and models are always fitted on the CPU. Prebuilt libraries and tests on AMD and Apple GPUs are planned for version
2.5.0.


## Sampling to Modify Tree Structure

The appendix on the Metropolis-Hastings steps that modify the trees (grow, prune and change) is the second part of
[theory.md](https://github.com/kapelner/bartMachine/blob/master/swift/docs/theory.md#sampling-to-modify-tree-structure).
