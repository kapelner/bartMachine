import CBart
import Foundation

/// One test of an assumption about the noise, a row of what R's `check_assumption_*()` functions return.
public struct AssumptionTest: Sendable {
    /// R's name: `breusch_pagan`, `white`, `bart` (constant variance); `ljung_box`, `durbin_watson`, `bart_order`, `groups`, `bart_groups`, `morans_i`,
    /// `bart_coordinates` (independence); `shapiro_wilk`, `t_test_mean_zero` (normality).
    public let test: String
    /// What a test of independence is along: `order`, `groups` or `coordinates`; empty for the others.
    public let structure: String
    /// The test's statistic.
    public let statistic: Double
    /// Its degrees of freedom, if it has any.
    public let df: Double?
    /// The p-value: a small one is evidence against the assumption.
    public let pValue: Double
    /// The number of rows used.
    public let n: Int
}

/// What ``BartModel/checkAssumptionHomoskedasticity(training:tests:residuals:kFolds:numPermutations:numTrees:seed:heteroPlot:plot:run:)``,
/// ``BartModel/checkAssumptionIndependence(order:groups:coordinates:tests:maxLag:kNeighbors:numPermutations:bartPermutations:numTrees:seed:run:)`` and
/// ``BartModel/checkAssumptionErrorNormality(plot:)`` find.
public struct AssumptionChecks: Sendable {
    /// A test per row of R's data frame, in R's order.
    public let tests: [AssumptionTest]
    /// The residuals tested, one per training row.
    public let residuals: [Double]
    /// Of the check of homoskedasticity: the fitted values of these residuals.
    public let fitted: [Double]?
    /// R's plot: the normal QQ plot of the residuals of the check of normality, the residuals against the fitted values (or the response) of that of
    /// homoskedasticity; `nil` with `plot: false`, and of the check of independence.
    public internal(set) var figure: Figure?

    /// The test of R's name, such as `white`, or `nil` if it was not run.
    public subscript(name: String) -> AssumptionTest? { tests.first { $0.test == name } }

    init(_ r: Results) throws {
        let codes = try r.integers("test"), statistic = try r.vector("statistic"), p = try r.vector("p_value"), n = try r.integers("n"), df = r["df"]?.values
        tests = codes.indices.map { i in
            AssumptionTest(test: String(cString: bart_assumption_test_name(Int32(codes[i]))),
                           structure: String(cString: bart_assumption_test_structure(Int32(codes[i]))), statistic: statistic[i],
                           df: df.flatMap { $0[i].isNaN ? nil : $0[i] }, pValue: p[i], n: n[i])
        }
        residuals = try r.vector("residuals")
        fitted = r["fitted"]?.values
    }

    /// The engine's codes of the tests.
    static func codes(_ tests: [String]) throws -> [Int32] {
        var names: [String] = []
        while let name = bart_assumption_test_name(Int32(names.count)) { names.append(String(cString: name)) }
        return try tests.map { test in
            guard let at = names.firstIndex(of: test) else {
                throw BartError.invalidArgument("there is no test \"\(test)\"; the tests are \(names.joined(separator: ", "))")
            }
            return Int32(at)
        }
    }
}

/// Values as C wants them, for the time of a call: a null pointer for `nil`.
private func withOptional<T, R>(_ values: [T]?, _ body: (UnsafePointer<T>?) throws -> R) rethrows -> R {
    guard let values else { return try body(nil) }
    return try values.withUnsafeBufferPointer { try body($0.baseAddress) }
}

extension BartModel {
    /// R's `check_assumption_homoskedasticity()`: tests whether the noise has the same variance everywhere. `breusch_pagan` sees a variance that changes
    /// linearly with the predictors, `white` one that changes with the mean, and `bart`, a permutation test of a BART model of the squared residuals, one that
    /// depends on the predictors in any way. The result has R's plot, the tested residuals against their fitted values. If a test rejects,
    /// ``ExtendedOptions/heteroskedastic`` may give better intervals. Only for a regression that was fitted in this program.
    /// - Parameters:
    ///   - training: the data the model was fitted to
    ///   - tests: R's names of the tests to run; empty: all three
    ///   - residuals: the residuals to test: `in_sample`, or `out_of_fold` for those of models of `kFolds` folds, with which the tests reject too often
    ///   - kFolds: the number of folds of the out-of-fold residuals
    ///   - numPermutations: of the test `bart`: the number of permuted fits
    ///   - numTrees: of the test `bart`: the number of trees of its models
    ///   - seed: the seed of the folds and of the test `bart`; `nil` for a fresh one
    ///   - heteroPlot: what the residuals are drawn against: `yhats`, the fitted values, or `ys`, the response
    ///   - plot: whether the result has the figure
    ///   - run: the number of threads, the progress function and the flag that stops the call
    public func checkAssumptionHomoskedasticity(training: DataTable, tests: [String] = [], residuals: String = "in_sample", kFolds: Int = 5,
                                                numPermutations: Int = 50, numTrees: Int = 20, seed: Int32? = nil, heteroPlot: String = "yhats", plot: Bool = true,
                                                run: RunOptions = RunOptions()) throws -> AssumptionChecks {
        guard ["yhats", "ys"].contains(heteroPlot) else { throw BartError.invalidArgument("heteroPlot must be \"yhats\" or \"ys\", not \"\(heteroPlot)\"") }
        guard ["in_sample", "out_of_fold"].contains(residuals) else {
            throw BartError.invalidArgument("residuals must be \"in_sample\" or \"out_of_fold\", not \"\(residuals)\"")
        }
        let outOfFold = residuals == "out_of_fold"
        guard !outOfFold || kFolds >= 2 else { throw BartError.invalidArgument("kFolds must be at least 2") }
        let codes = try AssumptionChecks.codes(tests), threads = try run.threadCount(), numFolds = outOfFold ? kFolds : 0
        var results: OpaquePointer?
        try training.withTable { table in
            try run.run { progress, user in
                try withOptional(seed.map { [$0] }) { seed in
                    try check(bart_check_homoskedasticity(model, table, codes, Int32(codes.count), Int32(clamping: numFolds), Int32(clamping: numPermutations),
                                                          Int32(clamping: numTrees), seed, threads, progress, user, &results))
                }
            }
        }
        var checks = try AssumptionChecks(Results(taking: results!))
        if plot, let fitted = checks.fitted {
            let isFitted = heteroPlot == "yhats" // the response is the sum of the fitted values and the residuals
            let x = isFitted ? fitted : zip(fitted, checks.residuals).map { $0 + $1 }
            checks.figure = try Plots.checkAssumptionHomoskedasticity(x, residuals: checks.residuals, xIsFitted: isFitted)
        }
        return checks
    }

    /// R's `check_assumption_independence()`: tests whether the noise of different rows is independent, along an order of the rows, groups of them or their
    /// places; give at least one. If a test rejects: for groups, fit with ``ExtendedOptions/randomIntercepts``; for an order or places, add them to the
    /// predictors. Only for a regression that was fitted in this program.
    /// - Parameters:
    ///   - order: a number per training row, such as a time, for the tests `ljung_box`, `durbin_watson` and `bart_order`; ties keep the order of the rows
    ///   - groups: the group of every training row, for the tests `groups` and `bart_groups`; the groups are sorted by the bytes of their names
    ///   - coordinates: a row per training row and a column per dimension, for the tests `morans_i` and `bart_coordinates`; scale them first if their units
    ///     differ
    ///   - tests: R's names of the tests to run; empty: every one that the structures given allow
    ///   - maxLag: the largest lag of `ljung_box`; `nil`: the smaller of 10 and a fifth of the rows
    ///   - kNeighbors: the number of nearest neighbours of a row in `morans_i`
    ///   - numPermutations: of `durbin_watson`, `groups` and `morans_i`, which are cheap
    ///   - bartPermutations: the permuted fits of each BART test
    ///   - numTrees: the trees of the BART models of the residuals
    ///   - seed: the seed of the permutations and of the BART tests; `nil` for a fresh one
    ///   - run: the number of threads, the progress function and the flag that stops the call
    public func checkAssumptionIndependence(order: [Double]? = nil, groups: [String]? = nil, coordinates: Matrix? = nil, tests: [String] = [], maxLag: Int? = nil,
                                  kNeighbors: Int = 8, numPermutations: Int = 199, bartPermutations: Int = 39, numTrees: Int = 20, seed: Int32? = nil,
                                  run: RunOptions = RunOptions()) throws -> AssumptionChecks {
        for (what, count) in [("order", order?.count), ("groups", groups?.count), ("coordinates", coordinates?.rowCount)] {
            if let count, numRows > 0, count != numRows { // numRows is 0 for a loaded model, which the engine refuses with its reason
                throw BartError.invalidArgument("\(what) must have a value per training row, \(numRows), not \(count)")
            }
        }
        let group = groups.map { names -> [Int32] in
            let sorted = Set(names).sorted { $0.utf8.lexicographicallyPrecedes($1.utf8) }
            let code = Dictionary(uniqueKeysWithValues: sorted.enumerated().map { ($1, Int32($0)) })
            return names.map { code[$0]! }
        }
        let codes = try AssumptionChecks.codes(tests), threads = try run.threadCount()
        var results: OpaquePointer?
        try run.run { progress, user in
            try withOptional(order) { order in
                try withOptional(group) { group in
                    try withOptional(coordinates?.values) { at in
                        try withOptional(seed.map { [$0] }) { seed in
                            try check(bart_check_independence(model, order, group, at, Int32(coordinates?.columnCount ?? 0), codes, Int32(codes.count),
                                                              Int32(clamping: maxLag ?? 0), Int32(clamping: kNeighbors), Int32(clamping: numPermutations),
                                                              Int32(clamping: bartPermutations), Int32(clamping: numTrees), seed, threads, progress, user, &results))
                        }
                    }
                }
            }
        }
        return try AssumptionChecks(Results(taking: results!))
    }

    /// R's `check_assumption_error_normality()`: the Shapiro-Wilk test of the residuals and the t-test of their mean being zero. The result
    /// has R's plot, the normal QQ plot of the residuals. Only for a regression that was fitted in this program.
    /// - Parameter plot: whether the result has the figure
    public func checkAssumptionErrorNormality(plot: Bool = true) throws -> AssumptionChecks {
        var results: OpaquePointer?
        try check(bart_check_error_normality(model, &results))
        var checks = try AssumptionChecks(Results(taking: results!))
        if plot { checks.figure = try Plots.checkAssumptionErrorNormality(checks.residuals) }
        return checks
    }
}

extension ExtendedModel {
    /// R's `check_assumption_error_normality()`, as ``BartModel/checkAssumptionErrorNormality(plot:)``. Only for a regression that was fitted in this program.
    /// - Parameter plot: whether the result has the figure
    public func checkAssumptionErrorNormality(plot: Bool = true) throws -> AssumptionChecks { try trees().checkAssumptionErrorNormality(plot: plot) }
}
