import CBart
import Foundation

/// The errors of predictions of a numeric response, as R's `summary()` and `k_fold_cv()` show them (computed by the engine, the same bits as R):
/// see ``Bart/regressionErrors(_:_:)``.
public struct RegressionErrors: Sendable, Equatable {
    /// The sum of the absolute errors.
    public let l1: Double
    /// The sum of the squared errors.
    public let l2: Double
    /// The root mean squared error.
    public let rmse: Double
    /// One minus the share of the variance of the response that the predictions leave.
    public let pseudoRsq: Double
}

/// The errors of predicted probabilities of a binary response, as R's `summary()` and `k_fold_cv()` show them (computed by the engine, the same
/// bits as R): see ``Bart/classificationErrors(_:_:probRule:)``.
public struct ClassificationErrors: Sendable, Equatable {
    /// `counts[actual][predicted]`, where 0 is the class whose probability is given and 1 the other.
    public let counts: [[Int]]
    /// The share of the rows predicted wrongly.
    public let misclassified: Double
    /// The Brier score: the mean squared difference between the probability and the 0/1 outcome.
    public let brier: Double
    /// The mean negative log likelihood of the outcomes.
    public let logLoss: Double
}

/// The result of ``Bart/crossValidate(_:_:options:grid:folds:run:)``.
public struct CrossValidation: Sendable {
    /// The out-of-fold prediction for every row of the data (rows) at every point of the grid (columns).
    public let predictions: Matrix
    /// The error of these predictions at every point: the root mean squared error or, for classification, the share of rows on the wrong side of
    /// the probability 1/2.
    public let errors: [Double]
    /// The point with the smallest error, from 0.
    public let best: Int
    /// The options at every point.
    public let points: [BartOptions]
}

/// Settings to compare by cross-validation: every combination of the values given. A setting without values keeps its value in the options. In
/// the order k, q, nu, alpha, numTrees, the last setting changes fastest.
public struct Grid: Sendable {
    /// Values of ``BartOptions/k``.
    public var k: [Double]?
    /// Values of ``BartOptions/q``.
    public var q: [Double]?
    /// Values of ``BartOptions/nu``.
    public var nu: [Double]?
    /// Values of ``BartOptions/alpha``.
    public var alpha: [Double]?
    /// Values of ``BartOptions/numTrees``.
    public var numTrees: [Int]?

    /// A grid of the values given.
    public init(k: [Double]? = nil, q: [Double]? = nil, nu: [Double]? = nil, alpha: [Double]? = nil, numTrees: [Int]? = nil) {
        self.k = k
        self.q = q
        self.nu = nu
        self.alpha = alpha
        self.numTrees = numTrees
    }

    private var parts: [Grid]?

    /// The points of several grids, in their order, as one grid. Points that differ only in ``nu`` and ``q`` share their models when they are in one
    /// grid (as in R's `bartMachineCV`), so the errors of a point can depend on the other points of its grid: R's default grid for regression, with
    /// the pairs (3, 0.9), (3, 0.99) and (10, 0.75) of nu and q, is three grids made one.
    public static func concat(_ grids: [Grid]) -> Grid {
        var out = Grid()
        out.parts = grids
        return out
    }

    /// The options at every point.
    public func points(from options: BartOptions) -> [BartOptions] {
        if let parts {
            return parts.flatMap { $0.points(from: options) }
        }
        var out: [BartOptions] = []
        for k in k ?? [options.k] {
            for q in q ?? [options.q] {
                for nu in nu ?? [options.nu] {
                    for alpha in alpha ?? [options.alpha] {
                        for numTrees in numTrees ?? [options.numTrees] {
                            var point = options
                            (point.k, point.q, point.nu, point.alpha, point.numTrees) = (k, q, nu, alpha, numTrees)
                            out.append(point)
                        }
                    }
                }
            }
        }
        return out
    }
}

/// How the rows are put into folds for cross-validation.
public enum Folds: Sendable {
    /// This many folds at random. With a seed, always the same ones.
    case random(Int)
    /// The fold of every row, from 0 as Swift indexes: 0, 1, ..., k - 1.
    case given([Int])
}

/// The result of ``Bart/permutationTest(_:_:options:columns:numPermutations:run:)``.
public struct PermutationTest: Sendable {
    /// How well the model fits its training data: the pseudo R^2 or, for classification, the share of records misclassified.
    public let fit: Double
    /// The same of models of permuted data.
    public let permutedFits: [Double]
    /// (b + 1) / (number of permutations + 1), where b of the permuted fits are at least as good as `fit`.
    public let pValue: Double
}

/// The result of ``Bart/selectVariables(_:_:options:numReplicates:numPermutations:numTrees:alpha:run:)``: the features chosen by the three rules
/// of Bleich et al. (2014). A feature is chosen by a rule if its inclusion exceeds the rule's cutoff; the cutoffs are infinite if nothing can be
/// chosen.
public struct VariableSelection: Sendable {
    /// The features of a model of these data, in its order.
    public let featureNames: [String]
    /// The average share of the splits on each feature.
    public let inclusion: [Double]
    /// The features chosen by the local rule, usually the most lenient.
    public let local: [String]
    /// The features chosen by the global SE rule.
    public let globalSe: [String]
    /// The features chosen by the global max rule, usually the strictest.
    public let globalMax: [String]
    /// The cutoff of the local rule for each feature.
    public let localCutoffs: [Double]
    /// The cutoff of the global SE rule for each feature.
    public let globalSeCutoffs: [Double]
    /// The cutoff of the global max rule, the same for all features.
    public let globalMaxCutoff: Double
}

/// The result of ``Bart/variableImportance(_:_:options:numReplicates:countTrees:run:)``: how much models of the same data use each feature.
public struct VariableImportance: Sendable {
    /// The features, in the order of the model.
    public let featureNames: [String]
    /// The share of every feature (columns) in every model (rows).
    public let inclusion: Matrix

    /// Shares of models, for example to combine results before they are plotted.
    public init(featureNames: [String], inclusion: Matrix) {
        self.featureNames = featureNames
        self.inclusion = inclusion
    }

    /// The average share of every feature over the models.
    public var mean: [Double] {
        inclusion.columnMeans()
    }

    /// The standard deviation of the share of every feature over the models; NaN with one model.
    public var sd: [Double] {
        let n = Double(inclusion.rowCount)
        return zip(mean, 0..<inclusion.columnCount).map { m, j in
            n < 2 ? .nan : (inclusion.column(j).reduce(0) { $0 + ($1 - m) * ($1 - m) } / (n - 1)).squareRoot()
        }
    }
}

/// The result of ``Bart/interactions(_:_:options:numReplicates:run:)``: how often two features interact, that is, how often a tree splits on one
/// below a split on the other.
public struct Interactions: Sendable {
    /// The features, in the order of the model.
    public let featureNames: [String]
    /// The average count over the models, for features i <= j at (i, j); NaN below the diagonal.
    public let mean: Matrix
    /// Its standard deviation over the models, in the same places.
    public let sd: Matrix
    /// The number of models.
    public let numReplicates: Int

    /// Counts of models, for example to combine results before they are plotted.
    public init(featureNames: [String], mean: Matrix, sd: Matrix, numReplicates: Int) {
        self.featureNames = featureNames
        self.mean = mean
        self.sd = sd
        self.numReplicates = numReplicates
    }
}

/// What builds many models: cross-validation, the permutation test, variable selection and importance.
public enum Bart {
    /// The version of the engine, which is not that of this package.
    public static var engineVersion: String { String(cString: bart_version()) }

    /// A call of a function that builds models.
    /// More models of the same data with the same settings, with other trees: with the model that ``BartModel/fit(_:_:options:run:)`` builds from
    /// these data and settings first, they are R's `bartMachineArr(model, R = numModels + 1)`, to the last bit (their seeds follow from the
    /// settings' seed). Average their predictions with ``averagePrediction(_:_:threads:stop:)``.
    /// - Parameters:
    ///   - data: the predictors of the model
    ///   - response: its response
    ///   - options: its settings
    ///   - numModels: how many more models: 9 by default, which with the model itself are R's default of 10
    ///   - run: the number of threads, the progress function and the flag that stops the call
    public static func replicates(_ data: DataTable, _ response: Response, options: BartOptions = BartOptions(), numModels: Int = 9,
                                  run: RunOptions = RunOptions()) throws -> [BartModel] {
        guard numModels >= 1, let count = Int32(exactly: numModels) else { throw BartError.invalidArgument("numModels must be at least 1") }
        if let classes = response.allClasses {
            throw BartError.invalidArgument("replicates are of regression and classification models, not of \(classes.count) classes")
        }
        var out = [OpaquePointer?](repeating: nil, count: numModels)
        try build(data, response, options, run) { table, y, o, progress, user in
            try check(bart_replicates(table, y, o, count, try run.threadCount(), progress, user, &out))
        }
        return out.map { BartModel($0!, classLabels: response.classLabels) }
    }

    /// R's `bartMachineArr`: the model of these data and settings and `numModels - 1` more with other trees, to the last bit R's
    /// `bartMachineArr(bartMachine(...), R = numModels)`. Average their predictions with ``averagePrediction(_:_:threads:stop:)``. With a model
    /// already built, ``replicates(_:_:options:numModels:run:)`` gives the others.
    public static func modelArray(_ data: DataTable, _ response: Response, options: BartOptions = BartOptions(), numModels: Int = 10,
                                  run: RunOptions = RunOptions()) throws -> [BartModel] {
        [try BartModel.fit(data, response, options: options, run: run)] + (try replicates(data, response, options: options, numModels: numModels - 1, run: run))
    }

    /// The average of the posterior means of several models at every row, as R's `predict()` of a `bartMachineArr` computes it (by the engine): for
    /// example of models of the same data built with different seeds, which average over the modes of the posterior that each sampler visits.
    /// - Parameters:
    ///   - models: models with the same columns, all for regression or all for classification
    ///   - data: new data
    ///   - threads: the most threads the engine uses; `nil`: one per processor
    ///   - stop: stops the call from elsewhere
    public static func averagePrediction(_ models: [BartModel], _ data: DataTable, threads: Int? = nil, stop: StopFlag? = nil) throws -> [Double] {
        guard !models.isEmpty else { throw BartError.invalidArgument("there are no models to average") }
        let n = try RunOptions(threads: threads).threadCount()
        let handles: [OpaquePointer?] = models.map { $0.model }
        var out = [Double](repeating: 0, count: max(1, data.rowCount))
        try data.withTable { table in
            try RunOptions(threads: 1, stop: stop).run { _, _ in
                try check(bart_average_prediction(handles, Int32(models.count), table, n, &out))
            }
        }
        withExtendedLifetime(models) {}
        return Array(out.prefix(data.rowCount))
    }

    /// The errors of predictions of a numeric response, computed by the engine as R's `summary()` (in sample) and `k_fold_cv()` (out of fold)
    /// compute them.
    /// - Parameters:
    ///   - y: the response
    ///   - prediction: a prediction per value of the response
    public static func regressionErrors(_ y: [Double], _ prediction: [Double]) throws -> RegressionErrors {
        guard y.count == prediction.count else {
            throw BartError.invalidArgument("there are \(y.count) responses and \(prediction.count) predictions")
        }
        var out = [Double](repeating: 0, count: 4)
        try check(bart_regression_errors(y + [0], prediction + [0], Int32(y.count), &out))
        return RegressionErrors(l1: out[0], l2: out[1], rmse: out[2], pseudoRsq: out[3])
    }

    /// The errors of predicted probabilities of a binary response, computed by the engine as R's `summary()` (in sample) and `k_fold_cv()` (out of
    /// fold) compute them.
    /// - Parameters:
    ///   - y: 1 for the class whose probability is given (R's first level, the target), 0 for the other
    ///   - probability: the probability of that class per row
    ///   - probRule: the class is predicted where its probability is above this (R's `prob_rule_class`)
    public static func classificationErrors(_ y: [Double], _ probability: [Double], probRule: Double = 0.5) throws -> ClassificationErrors {
        guard y.count == probability.count else {
            throw BartError.invalidArgument("there are \(y.count) responses and \(probability.count) predictions")
        }
        var counts = [Int32](repeating: 0, count: 4)
        var out = [Double](repeating: 0, count: 3)
        try check(bart_classification_errors(y + [0], probability + [0], Int32(y.count), probRule, &counts, &out))
        return ClassificationErrors(counts: [[Int(counts[0]), Int(counts[1])], [Int(counts[2]), Int(counts[3])]], misclassified: out[0], brier: out[1],
                                    logLoss: out[2])
    }

    /// The mean of numbers as R's summaries compute it, such as the average of the draws of sigma^2 (``BartModel/sigsqs()``): a plain sum in
    /// order, divided once by the count (the engine's reduction, the same bits as R on every platform).
    public static func mean(_ values: [Double]) -> Double {
        reduce(values, values.count, 1, ofRows: false, mean: true, skipNaN: false)[0]
    }

    /// Reads a model file of any kind: a ``BartModel`` for regression and classification, a ``WrapperModel`` for the models built on the fits, a
    /// ``MulticlassModel`` for three or more classes.
    public static func load(contentsOf url: URL) throws -> SavedModel {
        try load(serialized: Data(contentsOf: url))
    }

    /// Builds a model as R's `bartMachine()` does: a ``BartModel`` for numbers or two classes, a ``MulticlassModel`` (with the default method)
    /// for three or more classes.
    public static func fit(_ data: DataTable, _ response: Response, options: BartOptions = BartOptions(), run: RunOptions = RunOptions()) throws
        -> SavedModel {
        response.allClasses != nil ? .multiclass(try MulticlassModel.fit(data, response, options: options, run: run))
            : .bart(try BartModel.fit(data, response, options: options, run: run))
    }

    /// Reads a model of any kind from the content of its file.
    public static func load(serialized data: Data) throws -> SavedModel {
        switch try kind(of: data) {
        case .regression, .classification: return .bart(try BartModel(serialized: data))
        case .multiclassSequential, .multiclassProbitIndependent, .multiclassProbit: return .multiclass(try MulticlassModel(serialized: data))
        default: return .wrapper(try WrapperModel(serialized: data))
        }
    }

    /// The kind of model that the content of a model file holds, without reading the model.
    public static func kind(of data: Data) throws -> ModelKind {
        var kind: Int32 = 0
        var none: UInt8 = 0
        try data.withUnsafeBytes { bytes in
            let first = bytes.bindMemory(to: UInt8.self).baseAddress
            try withUnsafePointer(to: &none) { try check(bart_kind_of(first ?? $0, data.count, &kind)) }
        }
        return try ModelKind.of(kind)
    }

    static func build(_ data: DataTable, _ response: Response, _ options: BartOptions, _ run: RunOptions,
                      _ body: (OpaquePointer, UnsafePointer<Double>, UnsafePointer<bart_options>, bart_progress?, UnsafeMutableRawPointer?) throws -> Void) throws {
        guard response.count == data.rowCount else {
            throw BartError.invalidArgument("the response has \(response.count) values, the data \(data.rowCount) rows")
        }
        try data.withTable { table in
            try options.withCOptions(for: data, classification: response.classLabels != nil) { o in
                try response.values.withUnsafeBufferPointer { y in
                    try run.run { progress, user in try body(table, y.baseAddress!, o, progress, user) }
                }
            }
        }
    }

    private static func int32(_ value: Int) -> Int32 { Int32(clamping: value) }

    /// Predicts every row by models that did not see it, at every point of a grid.
    /// - Parameters:
    ///   - data: the predictors
    ///   - response: what to predict
    ///   - options: the settings that the grid does not change
    ///   - grid: the settings to compare
    ///   - folds: random folds or given ones
    ///   - run: the number of threads, the progress function and the flag that stops the call
    public static func crossValidate(_ data: DataTable, _ response: Response, options: BartOptions = BartOptions(), grid: Grid, folds: Folds = .random(5),
                                     run: RunOptions = RunOptions()) throws -> CrossValidation {
        let points = grid.points(from: options)
        guard !points.isEmpty else { throw BartError.invalidArgument("the grid has no points") }
        var given: [Int32]? = nil
        var numFolds: Int32
        switch folds {
        case .random(let n): numFolds = int32(n)
        case .given(let fold):
            guard fold.count == data.rowCount else { throw BartError.invalidArgument("there must be one fold per row") }
            guard fold.allSatisfy({ $0 >= 0 && $0 < Int(Int32.max) }) else {
                throw BartError.invalidArgument("a fold must be from 0 to the number of folds - 1")
            }
            given = fold.map { int32($0 + 1) }  // C numbers the folds from 1
            numFolds = int32((fold.max() ?? -1) + 1)
        }
        let (k, q, nu, alpha) = (points.map(\.k), points.map(\.q), points.map(\.nu), points.map(\.alpha))
        let trees = points.map { int32($0.numTrees) }
        var out = [Double](repeating: 0, count: data.rowCount * points.count)
        try build(data, response, options, run) { table, y, o, progress, user in
            let threads = try run.threadCount()
            try k.withUnsafeBufferPointer { k in
                try q.withUnsafeBufferPointer { q in
                    try nu.withUnsafeBufferPointer { nu in
                        try alpha.withUnsafeBufferPointer { alpha in
                            try trees.withUnsafeBufferPointer { trees in
                                var g = bart_grid(num_points: Int32(points.count), k: k.baseAddress, q: q.baseAddress, nu: nu.baseAddress,
                                                  alpha: alpha.baseAddress, num_trees: trees.baseAddress)
                                if let given {
                                    try given.withUnsafeBufferPointer {
                                        try check(bart_cross_validate(table, y, o, &g, $0.baseAddress, numFolds, threads, progress, user, &out))
                                    }
                                } else {
                                    try check(bart_cross_validate(table, y, o, &g, nil, numFolds, threads, progress, user, &out))
                                }
                            }
                        }
                    }
                }
            }
        }
        let predictions = Matrix(rowCount: data.rowCount, columnCount: points.count, values: out)
        let errors: [Double] = try points.indices.map { g in // by the engine, as R's k_fold_cv()
            response.classLabels == nil ? try regressionErrors(response.values, predictions.column(g)).rmse
                : try classificationErrors(response.values, predictions.column(g)).misclassified
        }
        return CrossValidation(predictions: predictions, errors: errors, best: errors.firstIndex(of: errors.min()!)!, points: points)
    }

    /// Tests whether some columns help to predict the response: the model is compared with models of data whose rows of these columns are permuted
    /// together.
    /// - Parameters:
    ///   - data: the predictors
    ///   - response: what to predict
    ///   - options: the settings of the models
    ///   - columns: the names of the columns to test; none for all of them, by permuting the response
    ///   - numPermutations: the number of models of permuted data; the p-value is at least 1 / (numPermutations + 1)
    ///   - run: the number of threads, the progress function and the flag that stops the call
    public static func permutationTest(_ data: DataTable, _ response: Response, options: BartOptions = BartOptions(), columns: [String] = [],
                                       numPermutations: Int, stopAlpha: Double = .nan, run: RunOptions = RunOptions()) throws -> PermutationTest {
        let stopAfter = try permutationStopAfter(stopAlpha, numPermutations: numPermutations)
        let at = try columns.map(data.index(of:)) + [0] // never empty, so that there is an address
        var fit = 0.0, pValue = 0.0
        var done: Int32 = 0
        var permuted = [Double](repeating: 0, count: max(1, numPermutations))
        try build(data, response, options, run) { table, y, o, progress, user in
            try check(bart_permutation_test_ex(table, y, o, at, Int32(columns.count), int32(numPermutations), int32(stopAfter), try run.threadCount(),
                                               progress, user, &fit, &permuted, &done, &pValue))
        }
        return PermutationTest(fit: fit, permutedFits: Array(permuted.prefix(Int(done))), pValue: pValue)
    }

    /// The number of permuted models at least as good as the model after which a permutation test with R's `stop_alpha` stops:
    /// max(1, floor(stopAlpha * (numPermutations + 1))), or 0 (never) for NaN.
    public static func permutationStopAfter(_ stopAlpha: Double, numPermutations: Int) throws -> Int {
        var out: Int32 = 0
        try check(bart_permutation_stop_after(stopAlpha, int32(numPermutations), &out))
        return Int(out)
    }

    /// The residuals of the least-squares regression of `y` on the model matrix of the data (``modelMatrix(_:options:)`` with the default settings),
    /// as R's `linearity_test()` computes them; NaN for rows with missing values, which the regression leaves out.
    public static func olsResiduals(_ data: DataTable, _ y: [Double]) throws -> [Double] {
        guard y.count == data.rowCount else { throw BartError.invalidArgument("y has \(y.count) values, the data \(data.rowCount) rows") }
        var out = [Double](repeating: 0, count: max(1, y.count))
        try data.withTable { table in try check(bart_ols_residuals(table, y + [0], &out)) }
        return Array(out.prefix(y.count))
    }

    /// R's `linearity_test()`: whether BART finds anything in what a linear model leaves. A model of the residuals of ``olsResiduals(_:_:)`` is
    /// compared with models of null draws of them; a small p-value says that the response is not linear in the predictors.
    ///
    /// The null draws are sign flips, not permutations: each residual keeps its record and its size, divided by sqrt(1 - h_i) (h_i its
    /// leverage), and gets a random sign, and the residuals of the same regression are taken again. If the noise is independent and symmetric
    /// about 0, a random sign does not change its distribution whatever its variance, so the test keeps its level under heteroskedastic noise,
    /// which permuting did not (the wild bootstrap: Wu 1986, Liu 1988, Mammen 1993; a sign-flip test: Hemerik, Goeman & Finos 2020; leverage
    /// scaling: Davidson & Flachaire 2008; re-projection: Freedman & Lane 1983). It is exact for the noise and approximately so for the
    /// residuals, the more so the smaller the leverages; strongly skewed noise can still look like non-linearity. In simulations (100 data sets,
    /// 19 draws) linear data were rejected at 5% in 5% (n = 100) and 3% (n = 500) of data sets, heteroskedastic linear data in 7% and 8%.
    /// - Parameters:
    ///   - data: the predictors, without missing values
    ///   - y: the response
    ///   - options: the settings of the models
    ///   - numPermutations: the most models of null draws
    ///   - stopAlpha: R's `stop_alpha`: stop once the p-value is above it whatever the rest gives; NaN never to stop
    ///   - run: the number of threads, the progress function and the flag that stops the call
    public static func linearityTest(_ data: DataTable, _ y: [Double], options: BartOptions = BartOptions(), numPermutations: Int = 100,
                                     stopAlpha: Double = .nan, run: RunOptions = RunOptions()) throws -> PermutationTest {
        guard y.count == data.rowCount else { throw BartError.invalidArgument("y has \(y.count) values, the data \(data.rowCount) rows") }
        let stopAfter = try permutationStopAfter(stopAlpha, numPermutations: numPermutations)
        var fit = 0.0, pValue = 0.0
        var done: Int32 = 0
        var permuted = [Double](repeating: 0, count: max(1, numPermutations))
        try build(data, .numeric(y), options, run) { table, values, o, progress, user in
            try check(bart_linearity_test(table, values, o, int32(numPermutations), int32(stopAfter), try run.threadCount(), progress, user, &fit,
                                          &permuted, &done, &pValue))
        }
        return PermutationTest(fit: fit, permutedFits: Array(permuted.prefix(Int(done))), pValue: pValue)
    }

    /// The model matrix that the trees of a model of these data and settings split on (R's `dummify_data()` with the default settings): the numeric
    /// columns, an indicator per level of every factor and, with `useMissingData` and `missingIndicators`, the indicators of missing values; a row
    /// per row of the data, its columns ``featureNames(_:options:classification:)``, NaN where a value is missing.
    public static func modelMatrix(_ data: DataTable, options: BartOptions = BartOptions()) throws -> Matrix {
        let p = try featureNames(data, options: options).count
        var out = [Double](repeating: 0, count: max(1, data.rowCount * p))
        try data.withTable { table in
            try options.withCOptions(for: data, classification: false) { o in try check(bart_model_matrix(table, o, &out)) }
        }
        return Matrix(rowCount: data.rowCount, columnCount: p, values: Array(out.prefix(data.rowCount * p)))
    }

    /// Selects features by comparing how often the trees split on them with how often they do when the response is permuted (Bleich et al. 2014).
    ///
    /// The models always have uniform split probabilities, so `sparse` in `options` is ignored: the sparse prior piles the splits of every model,
    /// null ones included, onto a few features, which raises the cutoffs until hardly anything is selected.
    ///
    /// How much the rules find depends on the data, and not always in the expected direction. In the package's calibration study
    /// (calibration/inference/var_selection_study.R, 50 data sets per setting) the local rule found all five useful features of Friedman's function
    /// with 250 and with 500 records, but the global max rule found 95% of them with 250 records and 89% with 500: with more records the weakest
    /// useful feature fell below the global cutoff more often. With small linear effects the global rules found 30-40% of the useful features and in
    /// classification 40-65%, where the local rule found 60-90%. The error rates kept to `alpha` in every setting. This is a property of the
    /// procedures, not of their implementation (run with the models of the R package dbarts they found the same): the global rules guard against any
    /// false selection, which costs power for weak effects, so the local rule is the one to use when weak effects matter.
    ///
    /// - Parameters:
    ///   - data: the predictors
    ///   - response: what to predict
    ///   - options: the settings of the models, except for the number of trees
    ///   - numReplicates: the number of models whose shares of splits are averaged
    ///   - numPermutations: the number of models of a permuted response; nothing can be chosen if 1 / (numPermutations + 1) is larger than alpha
    ///   - numTrees: the number of trees of every model: few, so that the features compete
    ///   - alpha: the level of the rules
    ///   - run: the number of threads, the progress function and the flag that stops the call
    public static func selectVariables(_ data: DataTable, _ response: Response, options: BartOptions = BartOptions(), numReplicates: Int,
                                       numPermutations: Int, numTrees: Int, alpha: Double = 0.05, run: RunOptions = RunOptions()) throws -> VariableSelection {
        let features = try featureNames(data, options: options, classification: response.classLabels != nil)
        let p = features.count
        var inclusion = [Double](repeating: 0, count: p), local = inclusion, globalSe = inclusion
        var chosen = [Int32](repeating: 0, count: 3 * p)
        var globalMax = 0.0
        try build(data, response, options, run) { table, y, o, progress, user in
            try check(bart_select_variables_with_cutoffs(table, y, o, int32(numReplicates), int32(numPermutations), int32(numTrees), alpha,
                                                         try run.threadCount(), progress, user, &inclusion, &chosen, &local, &globalMax, &globalSe))
        }
        let rule = { (r: Int) in features.indices.filter { chosen[r * p + $0] != 0 }.map { features[$0] } }
        // the engine's order of the rules: local, global max, global SE
        return VariableSelection(featureNames: features, inclusion: inclusion, local: rule(0), globalSe: rule(2), globalMax: rule(1),
                                 localCutoffs: local, globalSeCutoffs: globalSe, globalMaxCutoff: globalMax)
    }

    /// The features that a model of these data would have, in the order of the model.
    /// - Parameters:
    ///   - data: the predictors
    ///   - options: the settings, of which those about missing values and factors matter
    ///   - classification: whether the model would be one for classification
    public static func featureNames(_ data: DataTable, options: BartOptions = BartOptions(), classification: Bool = false) throws -> [String] {
        try data.withTable { table in
            try options.withCOptions(for: data, classification: classification) { o in
                var size = 0
                try check(bart_feature_names_of(table, o, nil, &size))
                var names = [CChar](repeating: 0, count: max(1, size))
                try check(bart_feature_names_of(table, o, &names, &size))
                return names.prefix(size).split(separator: 0, omittingEmptySubsequences: false).dropLast()
                    .map { String(decoding: $0.map { UInt8(bitPattern: $0) }, as: UTF8.self) }
            }
        }
    }

    /// How much models of the same data use each feature (R's `investigate_var_importance()`).
    /// - Parameters:
    ///   - data: the predictors
    ///   - response: what to predict
    ///   - options: the settings of the models
    ///   - numReplicates: the number of models
    ///   - countTrees: whether to count the trees that use a feature instead of the splits on it
    ///   - run: the number of threads, the progress function and the flag that stops the call
    public static func variableImportance(_ data: DataTable, _ response: Response, options: BartOptions = BartOptions(), numReplicates: Int,
                                          countTrees: Bool = false, run: RunOptions = RunOptions()) throws -> VariableImportance {
        let features = try featureNames(data, options: options, classification: response.classLabels != nil)
        var out = [Double](repeating: 0, count: max(1, numReplicates) * features.count)
        try build(data, response, options, run) { table, y, o, progress, user in
            try check(bart_replicate_inclusion(table, y, o, int32(numReplicates), countTrees ? 1 : 0, try run.threadCount(), progress, user, &out))
        }
        return VariableImportance(featureNames: features, inclusion: Matrix(rowCount: numReplicates, columnCount: features.count, values: out))
    }

    /// How often pairs of features interact in models of the same data (R's `interaction_investigator()`).
    /// - Parameters:
    ///   - data: the predictors
    ///   - response: what to predict
    ///   - options: the settings of the models
    ///   - numReplicates: the number of models
    ///   - run: the number of threads, the progress function and the flag that stops the call
    public static func interactions(_ data: DataTable, _ response: Response, options: BartOptions = BartOptions(), numReplicates: Int,
                                    run: RunOptions = RunOptions()) throws -> Interactions {
        let features = try featureNames(data, options: options, classification: response.classLabels != nil)
        let p = features.count
        var mean = [Double](repeating: 0, count: p * p), sd = mean
        try build(data, response, options, run) { table, y, o, progress, user in
            try check(bart_replicate_interactions(table, y, o, int32(numReplicates), try run.threadCount(), progress, user, &mean, &sd))
        }
        return Interactions(featureNames: features, mean: Matrix(rowCount: p, columnCount: p, values: mean),
                            sd: Matrix(rowCount: p, columnCount: p, values: sd), numReplicates: numReplicates)
    }

    /// The error of models with different numbers of trees (R's `rmse_by_num_trees()`). Regression only.
    /// - Parameters:
    ///   - data: the predictors
    ///   - response: what to predict
    ///   - options: the settings of the models, except for the number of trees
    ///   - treeCounts: the numbers of trees to compare
    ///   - numReplicates: the number of models of every size
    ///   - inSample: whether the error is that on the training data; otherwise on rows held out at random
    ///   - holdoutShare: the share of the rows that is held out
    ///   - run: the number of threads, the progress function and the flag that stops the call
    /// - Returns: the root mean squared error of every replicate (rows) for every number of trees (columns)
    public static func rmseByNumTrees(_ data: DataTable, _ response: Response, options: BartOptions = BartOptions(), treeCounts: [Int], numReplicates: Int,
                                      inSample: Bool = false, holdoutShare: Double = 0.2, run: RunOptions = RunOptions()) throws -> Matrix {
        let counts = treeCounts.map(int32) + [0]
        var out = [Double](repeating: 0, count: max(1, numReplicates) * max(1, treeCounts.count))
        try build(data, response, options, run) { table, y, o, progress, user in
            try check(bart_rmse_by_num_trees(table, y, o, counts, Int32(treeCounts.count), int32(numReplicates), inSample ? 1 : 0, holdoutShare,
                                             try run.threadCount(), progress, user, &out))
        }
        return Matrix(rowCount: numReplicates, columnCount: treeCounts.count, values: Array(out.prefix(numReplicates * treeCounts.count)))
    }

    /// The Shapiro-Wilk test of normality of 3 to 5000 numbers, as R's `shapiro.test()`, for example of residuals.
    /// - Returns: the statistic, and the p-value, which is small if the numbers are not from a normal distribution
    public static func shapiroWilk(_ x: [Double]) throws -> (w: Double, pValue: Double) {
        var w = 0.0, p = 0.0
        try check(bart_shapiro_wilk(x + [0], Int32(x.count), &w, &p))
        return (w, p)
    }
}
