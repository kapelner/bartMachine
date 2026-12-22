import CBart
import Foundation

/// The ends of an interval per row of the data.
public struct Intervals: Sendable, Equatable {
    /// The lower ends.
    public let lower: [Double]
    /// The upper ends.
    public let upper: [Double]

    /// Intervals of these ends, for ``Plots``: such as those that an ``ExtendedModel`` predicts.
    public init(lower: [Double], upper: [Double]) {
        self.lower = lower
        self.upper = upper
    }
}

/// How well the Markov chains mixed, judged by the draws of sigma^2 or, for classification, of the number of leaves.
public struct Convergence: Sendable, Equatable {
    /// Split R-hat: near 1 (below 1.01, or 1.05 for a rough look) if the chains agree.
    public let rhat: Double
    /// The effective sample size for the middle of the distribution.
    public let essBulk: Double
    /// The effective sample size for its tails.
    public let essTail: Double
}

/// A column of the data that a model was built with, which new data need too.
public struct TrainingColumn: Sendable, Equatable {
    /// Its name.
    public let name: String
    /// The levels of a factor; empty for a column of numbers.
    public let levels: [String]
    /// Whether the column is a factor.
    public var isFactor: Bool { !levels.isEmpty }
}

/// A fitted model: draws from the posterior distribution of a sum of trees. Several threads and tasks can use it at once.
///
/// Its memory is the engine's and is freed with the object. Predictions are on the scale of the response or, for classification, the
/// probability of the positive class.
public final class BartModel: @unchecked Sendable {
    let model: OpaquePointer

    /// Whether the model is one for classification.
    public let isClassification: Bool
    /// The names of the classes, or `nil` for regression or a model that was loaded without them.
    public let classLabels: ClassLabels?
    /// The number of posterior draws.
    public let numDraws: Int
    /// The number of trees in each draw.
    public let numTrees: Int
    /// The features that the trees split on: the columns of numbers, an indicator for every level of a factor, such as `region_north`, and, if
    /// asked for, indicators of missing values, such as `M_age`.
    public let featureNames: [String]
    /// The columns of the data that the model was built with, which new data need too.
    public let trainingColumns: [TrainingColumn]

    /// Takes over the engine's model.
    init(_ model: OpaquePointer, classLabels: ClassLabels?) {
        self.model = model
        self.classLabels = classLabels
        isClassification = bart_is_classification(model) != 0
        numDraws = Int(bart_num_samples(model))
        numTrees = Int(bart_num_trees(model))
        featureNames = (0..<bart_num_features(model)).map { String(cString: bart_feature_name(model, $0)) }
        trainingColumns = (0..<bart_num_columns(model)).map { j in
            TrainingColumn(name: String(cString: bart_column_name(model, j)),
                           levels: (0..<bart_column_num_levels(model, j)).map { String(cString: bart_column_level(model, j, $0)) })
        }
    }

    deinit {
        bart_free(model)
    }

    /// Builds a model.
    /// - Parameters:
    ///   - data: the predictors
    ///   - response: what to predict, one value per row
    ///   - options: the settings
    ///   - run: the number of threads, the progress function and the flag that stops the call
    public static func fit(_ data: DataTable, _ response: Response, options: BartOptions = BartOptions(), run: RunOptions = RunOptions()) throws -> BartModel {
        if let classes = response.allClasses {
            throw BartError.invalidArgument("the response has \(classes.count) classes: use MulticlassModel.fit() or Bart.fit()")
        }
        var model: OpaquePointer?
        try Bart.build(data, response, options, run) { table, y, o, progress, user in
            try printFitMessages(table, o, response, run)
            try check(bart_fit(table, y, o, try run.threadCount(), progress, user, &model))
        }
        return BartModel(model!, classLabels: response.classLabels)
    }

    /// R's `bartMachineCV()`: tries settings by cross-validation and builds the model of all rows with the best one.
    /// - Parameters:
    ///   - data: the predictors
    ///   - response: numbers or two classes, one value per row
    ///   - options: the settings that the cross-validation does not choose
    ///   - cvOptions: the settings to try, the folds, the loss and the search
    ///   - run: the number of threads, the progress function and the flag that stops the call
    public static func fitCv(_ data: DataTable, _ response: Response, options: BartOptions = BartOptions(), cvOptions: CvOptions = CvOptions(),
                             run: RunOptions = RunOptions()) throws -> CvFit<BartModel> {
        if let classes = response.allClasses {
            throw BartError.invalidArgument("the response has \(classes.count) classes: use MulticlassModel.fitCv() or Bart.fitCv()")
        }
        return try cvOptions.withCOptions(rows: data.rowCount) { cv in
            var fit: CvFit<BartModel>?
            try Bart.build(data, response, options, run) { table, y, o, progress, user in
                try printMessages(run.verbose) { bart_cv_messages(o, cv, nil, $0, $1) }
                var handle: OpaquePointer?, stats: OpaquePointer?
                try check(bart_fit_cv(table, y, o, cv, try run.threadCount(), progress, user, &handle, &stats))
                let model = BartModel(handle!, classLabels: response.classLabels), found = stats!
                let printed = Result { try printMessages(run.verbose) { bart_cv_messages(o, cv, found, $0, $1) } }
                let results = Results(taking: found)  // frees them, also when the message failed
                try printed.get()
                let made = try CvFit(model, results)
                if run.verbose { // R's order: the settings, the chosen one, the messages of its model
                    try options.withBest(made.cvStats, regression: response.classLabels == nil)
                        .withCOptions(for: data, classification: response.classLabels != nil) { try printFitMessages(table, $0, response, run) }
                }
                fit = made
            }
            return fit!
        }
    }

    private static func printFitMessages(_ table: OpaquePointer, _ options: UnsafePointer<bart_options>, _ response: Response, _ run: RunOptions) throws {
        try printMessages(run.verbose) { bart_fit_messages(table, options, response.classLabels?.positive, 0, $0, $1) }
    }

    /// Builds a model on a thread of its own. Cancelling the task stops it within about 0.1 seconds, with a `CancellationError`.
    /// - Parameters:
    ///   - data: the predictors
    ///   - response: what to predict, one value per row
    ///   - options: the settings
    ///   - threads: the most threads the engine uses; `nil`: one per processor
    ///   - progress: is told the share of the work that is done, on the thread of the fit
    ///   - verbose: whether to print what R prints with `verbose = TRUE`, as ``RunOptions/verbose``
    public static func fitAsync(_ data: DataTable, _ response: Response, options: BartOptions = BartOptions(), threads: Int? = nil,
                                progress: (@Sendable (Double) -> Void)? = nil, verbose: Bool = false) async throws -> BartModel {
        let stop = StopFlag()
        return try await withTaskCancellationHandler {
            try await withCheckedThrowingContinuation { (continuation: CheckedContinuation<BartModel, Error>) in
                let thread = Thread {
                    do {
                        let run = RunOptions(threads: threads, progress: progress.map { report in { report($0); return true } }, stop: stop,
                                             verbose: verbose)
                        continuation.resume(returning: try fit(data, response, options: options, run: run))
                    } catch BartError.interrupted where stop.isRequested {
                        continuation.resume(throwing: CancellationError())
                    } catch {
                        continuation.resume(throwing: error)
                    }
                }
                thread.stackSize = 8 << 20
                thread.start()
            }
        } onCancel: {
            stop.request()
        }
    }

    /// Reads a model that this or any other package of bartMachine's engine saved.
    /// - Parameters:
    ///   - url: the file
    ///   - classLabels: the names of the classes of a classification model, which the file does not hold
    public convenience init(contentsOf url: URL, classLabels: ClassLabels? = nil) throws {
        try self.init(serialized: Data(contentsOf: url), classLabels: classLabels)
    }

    /// Reads a model from the bytes that ``serialized(version:)`` gives.
    /// - Parameters:
    ///   - data: the content of a file of a model
    ///   - classLabels: the names of the classes of a classification model, which the bytes do not hold
    public convenience init(serialized data: Data, classLabels: ClassLabels? = nil) throws {
        var model: OpaquePointer?
        var none: UInt8 = 0
        try data.withUnsafeBytes { bytes in
            let first = bytes.bindMemory(to: UInt8.self).baseAddress
            try withUnsafePointer(to: &none) { try check(bart_deserialize(first ?? $0, data.count, &model)) }
        }
        if classLabels != nil && bart_is_classification(model) == 0 {
            bart_free(model)
            throw BartError.invalidArgument("a regression model has no classes")
        }
        self.init(model!, classLabels: classLabels)
    }

    /// Saves the model in a file that the packages for all languages read. It does not hold the training data, nor the names of the classes of a
    /// classification model: keep ``classLabels`` yourself and give them when loading.
    /// - Parameters:
    ///   - url: the file
    ///   - version: of the model file: `nil` for the engine's (2, compact trees), or 1 (the layout of bartMachine 2.2, for programs that read
    ///     only that). Every version of the engine reads both.
    public func write(to url: URL, version: Int? = nil) throws {
        try serialized(version: version).write(to: url)
    }

    /// The content of the file that ``write(to:version:)`` writes.
    public func serialized(version: Int? = nil) throws -> Data {
        var size = 0
        let serialize: (UnsafeMutablePointer<UInt8>?, inout Int) -> bart_status
        if let version {
            let v = Int32(clamping: version)
            serialize = { bart_serialize_version(self.model, v, $0, &$1) }
        } else {
            serialize = { bart_serialize(self.model, $0, &$1) }
        }
        try check(serialize(nil, &size))
        var bytes = [UInt8](repeating: 0, count: max(1, size))
        try bytes.withUnsafeMutableBufferPointer { b in try check(serialize(b.baseAddress, &size)) }
        return Data(bytes.prefix(size))
    }

    /// Which kind of model it is: ``ModelKind/regression`` or ``ModelKind/classification``.
    public var kind: ModelKind { isClassification ? .classification : .regression }

    private func results(_ data: DataTable, count: Int, stop: StopFlag?, _ call: (OpaquePointer, UnsafeMutablePointer<Double>) -> bart_status) throws -> [Double] {
        var out = [Double](repeating: 0, count: max(1, count))
        try data.withTable { table in
            try RunOptions(threads: 1, stop: stop).run { _, _ in
                try out.withUnsafeMutableBufferPointer { try check(call(table, $0.baseAddress!)) }
            }
        }
        return Array(out.prefix(count))
    }

    private func warnOfNewData(_ data: DataTable, _ verbose: Bool) throws {
        guard verbose else { return }
        try data.withTable { table in try printWarning(true) { bart_new_data_warning(model, table, $0, $1) } }
    }

    private static func threadCount(_ threads: Int?) throws -> Int32 {
        try RunOptions(threads: threads).threadCount()
    }

    /// The posterior mean at every row.
    /// - Parameters:
    ///   - data: new data
    ///   - threads: the most threads the engine uses; `nil`: one per processor
    ///   - stop: stops the call from elsewhere
    ///   - verbose: whether to print to the standard error R's warning about columns and levels that the training data did not have
    public func predict(_ data: DataTable, threads: Int? = nil, stop: StopFlag? = nil, verbose: Bool = false) throws -> [Double] {
        try warnOfNewData(data, verbose)
        let n = try Self.threadCount(threads)
        return try results(data, count: data.rowCount, stop: stop) { bart_predict(self.model, $0, n, $1) }
    }

    /// The class of every row: the positive one if its probability is above `probRule` (R's `prob_rule_class`). `verbose` is as for ``predict(_:threads:stop:verbose:)``.
    public func classify(_ data: DataTable, probRule: Double = 0.5, threads: Int? = nil, verbose: Bool = false) throws -> [String] {
        guard isClassification else { throw BartError.invalidArgument("a regression model has no classes") }
        guard let labels = classLabels else {
            throw BartError.invalidArgument("the file of a model does not hold the names of its classes: give them when loading it")
        }
        return try predict(data, threads: threads, verbose: verbose).map { $0 > probRule ? labels.positive : labels.negative }
    }

    /// Every posterior draw at every row: a row per row of the data and a column per draw. `verbose` is as for ``predict(_:threads:stop:verbose:)``.
    public func posterior(_ data: DataTable, threads: Int? = nil, stop: StopFlag? = nil, verbose: Bool = false) throws -> Matrix {
        try warnOfNewData(data, verbose)
        let n = try Self.threadCount(threads)
        let values = try results(data, count: data.rowCount * numDraws, stop: stop) { bart_posterior(self.model, $0, n, $1) }
        return Matrix(rowCount: data.rowCount, columnCount: numDraws, values: values)
    }

    /// Central intervals for the expected response (or the probability), which say how well the model knows it. `verbose` is as
    /// for ``predict(_:threads:stop:verbose:)``.
    public func credibleIntervals(_ data: DataTable, confLevel: Double = 0.95, threads: Int? = nil, stop: StopFlag? = nil,
                                  verbose: Bool = false) throws -> Intervals {
        try warnOfNewData(data, verbose)
        let n = try Self.threadCount(threads)
        let ends = try results(data, count: 2 * data.rowCount, stop: stop) { bart_credible_intervals(self.model, $0, confLevel, n, $1) }
        return Intervals(lower: Array(ends.prefix(data.rowCount)), upper: Array(ends.suffix(data.rowCount)))
    }

    /// Central intervals for a new response, with its noise. Regression only.
    /// - Parameters:
    ///   - data: new data
    ///   - confLevel: the probability of each interval
    ///   - numDrawsPerRow: 0 for the exact quantiles of the posterior predictive distribution, else the number of simulated responses per row whose
    ///     quantiles are taken
    ///   - threads: the most threads the engine uses; `nil`: one per processor
    ///   - stop: stops the call from elsewhere
    ///   - verbose: whether to print to the standard error R's warning about columns and levels that the training data did not have
    public func predictionIntervals(_ data: DataTable, confLevel: Double = 0.95, numDrawsPerRow: Int = 0, threads: Int? = nil,
                                    stop: StopFlag? = nil, verbose: Bool = false) throws -> Intervals {
        try warnOfNewData(data, verbose)
        let n = try Self.threadCount(threads)
        let ends = try results(data, count: 2 * data.rowCount, stop: stop) {
            bart_prediction_intervals(self.model, $0, confLevel, Int32(clamping: numDrawsPerRow), n, $1)
        }
        return Intervals(lower: Array(ends.prefix(data.rowCount)), upper: Array(ends.suffix(data.rowCount)))
    }

    /// Partial dependence: the average prediction over the rows of the data when a feature has each of the values in all rows. For classification
    /// it is on the probit scale.
    /// - Parameters:
    ///   - data: the data to average over, such as the training data
    ///   - feature: one of ``featureNames``
    ///   - values: the values
    ///   - threads: the most threads the engine uses; `nil`: one per processor
    ///   - stop: stops the call from elsewhere
    /// - Returns: a row per value and a column per posterior draw; `rowMeans` is the usual curve
    public func partialDependence(_ data: DataTable, feature: String, values: [Double], threads: Int? = nil, stop: StopFlag? = nil) throws -> Matrix {
        guard let at = featureNames.firstIndex(of: feature) else {
            throw BartError.invalidArgument("the model has no feature \"\(feature)\"; it has \(featureNames.joined(separator: ", "))")
        }
        let n = try Self.threadCount(threads)
        let averages = try values.withUnsafeBufferPointer { v in
            try results(data, count: values.count * numDraws, stop: stop) {
                bart_partial_dependence(self.model, $0, Int32(at), v.baseAddress, Int32(values.count), n, $1)
            }
        }
        return Matrix(rowCount: values.count, columnCount: numDraws, values: averages)
    }

    /// The draws of the error variance. Regression only.
    public func sigsqs() throws -> [Double] {
        var out = [Double](repeating: 0, count: numDraws)
        try check(bart_sigsqs(model, &out))
        return out
    }

    /// The rows of a matrix of whole numbers that C gives column by column.
    private func counts(_ rows: Int, _ columns: Int, _ call: (UnsafeMutablePointer<Int32>) -> bart_status) throws -> [[Int]] {
        var out = [Int32](repeating: 0, count: max(1, rows * columns))
        try check(call(&out))
        return (0..<rows).map { i in (0..<columns).map { j in Int(out[i + rows * j]) } }
    }

    /// The number of splits on every feature in every draw, or with `countTrees` the number of trees that split on it (R's
    /// `get_var_counts_over_chain(type = "trees")`): `counts[draw][feature]`.
    public func splitCounts(countTrees: Bool = false) throws -> [[Int]] {
        try counts(numDraws, featureNames.count) { bart_inclusion_counts(self.model, countTrees ? 1 : 0, $0) }
    }

    private func numbers(_ count: Int, _ call: (UnsafeMutablePointer<Double>) -> bart_status) throws -> [Double] {
        var out = [Double](repeating: 0, count: max(1, count))
        try check(call(&out))
        return Array(out.prefix(count))
    }

    /// The share of every feature among all splits, or with `countTrees` in the sum of the numbers of trees that split on it: a measure of how much
    /// the model uses it (R's `get_var_props_over_chain()`).
    public func inclusionProportions(countTrees: Bool = false) throws -> [Double] {
        try numbers(featureNames.count) { bart_inclusion_shares(self.model, countTrees ? 1 : 0, $0) }
    }

    /// The posterior means of the split probabilities of the sparse prior (R's `split_probs`), one per feature. A model without the sparse prior has
    /// none and throws, and so does one that was loaded from a file, which does not keep them.
    public func splitProbabilities() throws -> [Double] {
        try numbers(featureNames.count) { bart_split_probabilities(self.model, $0) }
    }

    /// The concentration of the Dirichlet distribution of the split probabilities after every iteration of every chain, the burn-in included (R's
    /// `split_concentrations`): a row per iteration, from the start (row 0), and a column per chain. Throws as ``splitProbabilities()``.
    public func splitConcentrations() throws -> Matrix {
        try record { bart_split_concentrations(self.model, $0) }
    }

    /// How many trees split on one feature below a split on another, over all draws: `counts[i][j]` for features i <= j; 0 below the diagonal.
    public func interactionCounts() throws -> [[Int]] {
        try counts(featureNames.count, featureNames.count) { bart_interaction_counts(self.model, $0) }
    }

    /// How well the chains mixed: the diagnostics of sigma^2 or, for classification, of the number of leaves.
    public func convergence() throws -> Convergence {
        var out = [Double](repeating: 0, count: 3)
        try check(bart_convergence(model, &out))
        return Convergence(rhat: out[0], essBulk: out[1], essTail: out[2])
    }

    /// The text R's `summary()` and `print()` show for the model, line for line: the settings, the size of the training data, how long the build
    /// took, sigma^2 or the convergence of the chains and, for a model of ``fit(_:_:options:run:)``, how well it fits its training data (for
    /// classification the confusion matrix). A model that was loaded does not keep its training data, so its text says so, as in R.
    /// ``description`` stays one line.
    ///
    /// - Parameters:
    ///   - classLabels: the names of the classes; nil: ``classLabels``, else "1" and "0". Ignored for regression.
    ///   - probRule: the probability above which the confusion matrix predicts the positive class (R's `prob_rule_class`)
    /// - Returns: the text, ending in a newline
    public func summary(classLabels: ClassLabels? = nil, probRule: Double = 0.5) throws -> String {
        let names = isClassification ? classLabels ?? self.classLabels : nil
        func call(_ one: UnsafePointer<CChar>?, _ zero: UnsafePointer<CChar>?) throws -> String {
            var size = 0
            try check(bart_summary(model, one, zero, probRule, nil, &size))
            var text = [CChar](repeating: 0, count: max(1, size))
            try check(bart_summary(model, one, zero, probRule, &text, &size))
            return String(cString: text)
        }
        guard let names else { return try call(nil, nil) }
        return try names.positive.withCString { one in try names.negative.withCString { zero in try call(one, zero) } }
    }

    /// The number of rows of the training data of a model of ``fit(_:_:options:run:)``; 0 for a model that was loaded.
    public var numRows: Int { Int(bart_num_rows(model)) }

    /// R's `bart_machine_convergence_diagnostics()` and its `print()`. Without the training data f(x) is not checked; a model that was loaded has
    /// the kept draws only, as in R.
    /// - Parameters:
    ///   - training: the data the model was fitted to (a model does not keep them), to check f(x) at training rows; `nil` not to
    ///   - numRows: the number of evenly spaced training rows checked (R's `num_rows`)
    ///   - rows: the training rows to check instead, counted from 0 as Swift indexes (R's `rows` count from 1)
    ///   - rhatThreshold: R-hat above which a quantity is flagged
    ///   - gewekeFrac1: the share of the first draws of a chain in Geweke's test
    ///   - gewekeFrac2: the share of the last draws
    ///   - gewekeZThreshold: |z| above which a quantity is flagged
    ///   - maxRowsShown: the most flagged rows that the text lists
    ///   - threads: the most threads the engine uses; `nil`: one per processor
    public func convergenceDiagnostics(training: DataTable? = nil, numRows: Int = 50, rows: [Int]? = nil, rhatThreshold: Double = 1.01,
                                       gewekeFrac1: Double = 0.1, gewekeFrac2: Double = 0.5, gewekeZThreshold: Double = 1.96, maxRowsShown: Int = 10,
                                       threads: Int? = nil) throws -> ConvergenceDiagnostics {
        let n = try Self.threadCount(threads)
        return try ConvergenceDiagnostics.of(training, numRows, rows, {
            bart_convergence_diagnostics(model, $0, $1, $2, rhatThreshold, gewekeFrac1, gewekeFrac2, gewekeZThreshold, n, &$3)
        }, { bart_convergence_text($0, Int32(clamping: maxRowsShown), $1, $2) })
    }

    /// The leaf that every row reaches in every tree of every posterior draw, by its position in the tree from 0 (0 is the root; the `node` column of
    /// ``nodeTable(training:draw:)``): `rows x numDraws x numTrees` numbers, that of row i, draw g and tree m at `i + rows * (g + numDraws * m)`.
    public func leaves(_ data: DataTable) throws -> [Int] {
        var out = [Int32](repeating: 0, count: max(1, data.rowCount * numDraws * numTrees))
        try data.withTable { table in try check(bart_leaves(model, table, &out)) }
        return out.prefix(data.rowCount * numDraws * numTrees).map(Int.init)
    }

    /// R's `node_prediction_training_data_indices()`: whether a row of new data and a training row reach the same leaf of each tree of each draw,
    /// `nStar x numDraws x numTrees x n` flags, that of row s of the new data, draw g, tree m and training row i at
    /// `s + nStar * (g + numDraws * (m + numTrees * i))`. ``leaves(_:)`` gives the same in far less memory.
    /// - Parameters:
    ///   - training: the data the model was fitted to
    ///   - newData: other rows with the model's columns, or `nil` for the training rows
    public func sameLeaf(training: DataTable, newData: DataTable? = nil) throws -> [Bool] {
        let count = (newData ?? training).rowCount * numDraws * numTrees * training.rowCount
        var out = [UInt8](repeating: 0, count: max(1, count))
        try training.withTable { table in
            if let newData {
                try newData.withTable { other in try check(bart_same_leaf(model, table, other, &out)) }
            } else {
                try check(bart_same_leaf(model, table, nil, &out))
            }
        }
        return out.prefix(count).map { $0 != 0 }
    }

    /// R's `get_projection_weights()`: for each row of new data (rows), the weight of each training row (columns) in its prediction, averaged over
    /// the draws (the sum over the trees of 1 / (numTrees x the training rows in the leaf) for the training rows in the leaf).
    /// - Parameters:
    ///   - training: the data the model was fitted to
    ///   - newData: other rows with the model's columns, or `nil` for the training rows
    ///   - threads: the most threads the engine uses; `nil`: one per processor
    public func projectionWeights(training: DataTable, newData: DataTable? = nil, threads: Int? = nil) throws -> Matrix {
        let n = try Self.threadCount(threads)
        return try weights(training, newData) { bart_projection_weights(self.model, $0, $1, n, $2) }
    }

    /// R's `get_projection_weights(regression_kludge = TRUE)`: ``projectionWeights(training:newData:threads:)`` times the slope of the least-squares
    /// line of the predictions at the new data on the averages of the response with these weights. Regression only.
    /// - Parameters:
    ///   - training: the data the model was fitted to
    ///   - y: their response
    ///   - newData: other rows with the model's columns, or `nil` for the training rows
    ///   - threads: the most threads the engine uses; `nil`: one per processor
    public func scaledProjectionWeights(training: DataTable, y: [Double], newData: DataTable? = nil, threads: Int? = nil) throws -> Matrix {
        guard y.count == training.rowCount else {
            throw BartError.invalidArgument("y has \(y.count) values, the training data \(training.rowCount) rows")
        }
        let n = try Self.threadCount(threads)
        return try weights(training, newData) { bart_scaled_projection_weights(self.model, $0, y, $1, n, $2) }
    }

    private func weights(_ training: DataTable, _ newData: DataTable?,
                         _ call: (OpaquePointer, OpaquePointer?, UnsafeMutablePointer<Double>) -> bart_status) throws -> Matrix {
        let nStar = (newData ?? training).rowCount
        var out = [Double](repeating: 0, count: max(1, nStar * training.rowCount))
        try training.withTable { table in
            if let newData {
                try newData.withTable { other in try check(call(table, other, &out)) }
            } else {
                try check(call(table, nil, &out))
            }
        }
        return Matrix(rowCount: nStar, columnCount: training.rowCount, values: Array(out.prefix(nStar * training.rowCount)))
    }

    /// R's `extract_raw_node_data()` of one posterior draw as a table: a row per node of every tree, the trees in their order and the nodes of a tree
    /// root first. Every index counts from 0, as Swift does. The columns, one number per node (NaN for none): `tree` (from 0), `node` (the position
    /// in the tree, 0 for the root), `depth` (0 at the root: a count, not an index), `is_leaf`, `left` (the position of the left daughter; the right
    /// one is next; NaN for a leaf), `split_feature` (from 0, as ``featureNames``), `split_value`, `missing_right`,
    /// `leaf_value` (on the scale of the trees), `num_records`, `y_avg` (with ``BartOptions/keepLeafYAvg``), `posterior_mean` and
    /// `posterior_variance` of a leaf value (they need the training data, the mean also `y_avg`; NaN for a loaded model).
    /// - Parameters:
    ///   - training: the data the model was fitted to, or `nil` (no numbers of records, no posterior moments)
    ///   - draw: the posterior draw, from 0
    public func nodeTable(training: DataTable?, draw: Int) throws -> Results {
        var out: OpaquePointer?
        if let training {
            try training.withTable { table in try check(bart_node_table(model, table, Int32(clamping: draw), &out)) }
        } else {
            try check(bart_node_table(model, nil, Int32(clamping: draw), &out))
        }
        return Results(taking: out!)
    }

    /// The depth of the deepest leaf of every tree: `depths[draw][tree]`.
    public func treeDepths() throws -> [[Int]] {
        try counts(numDraws, numTrees) { bart_tree_shapes(self.model, $0, nil) }
    }

    /// The number of nodes of every tree: `nodes[draw][tree]`.
    public func treeNumNodes() throws -> [[Int]] {
        try counts(numDraws, numTrees) { bart_tree_shapes(self.model, nil, $0) }
    }

    /// The number of iterations of each chain, the burn-in included, or 0 if the model does not have the record of its sampler: it has it only in
    /// the program that built it, not after loading.
    public var numIterations: Int { Int(bart_num_iterations(model)) }

    /// The number of chains.
    public var numChains: Int { Int(bart_num_chains(model)) }

    /// The number of iterations of each chain that were thrown away.
    public var numBurnIn: Int { Int(bart_num_burn_in(model)) }

    private func record(_ call: (UnsafeMutablePointer<Double>) -> bart_status) throws -> Matrix {
        let rows = numIterations + 1
        return Matrix(rowCount: rows, columnCount: numChains, values: try numbers(rows * numChains, call))
    }

    /// sigma^2 after every iteration of every chain, the burn-in included: a row per iteration, from the start (row 0), and a column per chain.
    /// Regression only, and only with the record of the sampler.
    public func sigsqRecord() throws -> Matrix {
        try record { bart_sigsq_record(self.model, $0) }
    }

    /// The share of the trees whose proposal was accepted in every iteration of every chain, in the same shape. Only with the record of the
    /// sampler.
    public func acceptanceRecord() throws -> Matrix {
        try record { bart_acceptance_record(self.model, $0) }
    }
}

extension BartModel: CustomStringConvertible {
    /// The kind and size of the model.
    public var description: String {
        "BartModel(\(isClassification ? "classification" : "regression"), \(numTrees) trees, \(numDraws) draws, \(featureNames.count) features)"
    }
}
