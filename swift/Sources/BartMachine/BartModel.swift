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

/// What a use of a feature by the trees is: R's argument `type` of `get_var_counts_over_chain()`, `get_var_props_over_chain()`,
/// `investigate_var_importance()` and `tidy()`.
public enum CountType: Int32, Sendable {
    /// Every split on the feature.
    case splits = 0
    /// Every tree that splits on the feature, however often.
    case trees = 1
}

/// The result of ``BartModel/pdPlot(_:j:values:confLevel:plot:threads:stop:)``.
public struct PartialDependence: Sendable {
    /// The values of the feature.
    public let values: [Double]
    /// A row per value and a column per posterior draw; `rowMeans` is the usual curve. For classification on the probit scale.
    public let averages: Matrix
    /// R's plot: the curve with its credible band; `nil` with `plot: false`.
    public let figure: Figure?
}

/// The result of `bartPredictForTestData` of a ``BartModel``: the predictions of rows with a known response and R's errors of them. What does not apply is
/// `nil`.
public struct TestPredictions: Sendable {
    /// Regression: the predictions (R's `y_hat`).
    public let yHat: [Double]?
    /// Classification: the predicted classes (R's `y_hat`).
    public let yHatLabels: [String]?
    /// Classification: the probabilities of the positive class (R's `p_hat`).
    public let pHat: [Double]?
    /// Regression: the response less its prediction.
    public let e: [Double]?
    /// Regression: the errors.
    public let regressionErrors: RegressionErrors?
    /// Classification: the errors.
    public let classificationErrors: ClassificationErrors?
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
    /// The names of the classes, or `nil` for regression or a model from a file without them.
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

    /// The names of the classes: those given, which the engine then writes into the file, or its own, of a file. An error, after which the model is freed, if they
    /// contradict each other.
    private static func labels(of model: OpaquePointer, given: ClassLabels?) throws -> ClassLabels? {
        if let given {
            do {
                try withCStrings([given.positive, given.negative]) { try check(bart_set_labels(model, $0)) }
            } catch {
                bart_free(model)
                throw error
            }
            return given
        }
        guard bart_num_labels(model) == 2 else { return nil }
        return ClassLabels(negative: String(cString: bart_label(model, 1)), positive: String(cString: bart_label(model, 0)))
    }

    /// Takes over the engine's model.
    init(_ model: OpaquePointer, classLabels: ClassLabels?) throws {
        self.classLabels = try BartModel.labels(of: model, given: classLabels)
        self.model = model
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

    /// Reads a model that this or any other package of bartMachine's engine saved.
    /// - Parameters:
    ///   - url: the file
    ///   - classLabels: the names of the classes, for the file of a classification model without them (of bartMachine 2.2, or of version 1 or 2). If the file has names,
    ///     these must be the same in the same order
    public convenience init(contentsOf url: URL, classLabels: ClassLabels? = nil) throws {
        try self.init(serialized: Data(contentsOf: url), classLabels: classLabels)
    }

    /// Reads a model from the bytes that ``serialized(version:)`` gives.
    /// - Parameters:
    ///   - data: the content of a file of a model
    ///   - classLabels: the names of the classes, as for ``init(contentsOf:classLabels:)``
    public convenience init(serialized data: Data, classLabels: ClassLabels? = nil) throws {
        var model: OpaquePointer?
        var none: UInt8 = 0
        try data.withUnsafeBytes { bytes in
            let first = bytes.bindMemory(to: UInt8.self).baseAddress
            try withUnsafePointer(to: &none) { try check(bart_deserialize(first ?? $0, data.count, &model)) }
        }
        try self.init(model!, classLabels: classLabels)
    }

    /// Saves the model in a file that the packages for all languages read. It has the names of the classes of a classification model, but not the
    /// training data.
    /// - Parameters:
    ///   - url: the file
    ///   - version: of the model file: `nil` for that which holds all of the model (3 for a classification with names, else 2), 2 (compact trees) or 1 (the
    ///     layout of bartMachine 2.2, for programs that read only that), which hold no names of classes, or 3. The engine reads all of them.
    public func bartMachineSave(to url: URL, version: Int? = nil) throws {
        try serialized(version: version).write(to: url)
    }

    /// The content of the file that ``bartMachineSave(to:version:)`` writes.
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

    /// The posterior mean at every row or, of a regression, the median or the mode of its posterior draws.
    /// - Parameters:
    ///   - data: new data
    ///   - summarizePosteriorVia: what is given of the draws; classification takes only the mean
    ///   - threads: the most threads the engine uses; `nil`: one per processor
    ///   - stop: stops the call from elsewhere
    ///   - verbose: whether to print to the standard error R's warning about columns and levels that the training data did not have
    public func predict(_ data: DataTable, summarizePosteriorVia: SummarizePosteriorVia = .mean, threads: Int? = nil, stop: StopFlag? = nil,
                        verbose: Bool = false) throws -> [Double] {
        try warnOfNewData(data, verbose)
        let n = try Self.threadCount(threads)
        return try results(data, count: data.rowCount, stop: stop) { bart_predict_via(self.model, $0, summarizePosteriorVia.rawValue, n, $1) }
    }

    /// The class of every row: the positive one if its probability is above `probRuleClass` (R's `prob_rule_class`). `verbose` is as for ``predict(_:summarizePosteriorVia:threads:stop:verbose:)``.
    public func predictClass(_ data: DataTable, probRuleClass: Double = 0.5, threads: Int? = nil, verbose: Bool = false) throws -> [String] {
        let labels = try labelsOfClassification()
        return try predict(data, threads: threads, verbose: verbose).map { $0 > probRuleClass ? labels.positive : labels.negative }
    }

    /// Every posterior draw at every row: a row per row of the data and a column per draw. `verbose` is as for ``predict(_:summarizePosteriorVia:threads:stop:verbose:)``.
    public func bartMachineGetPosterior(_ data: DataTable, threads: Int? = nil, stop: StopFlag? = nil, verbose: Bool = false) throws -> Matrix {
        try warnOfNewData(data, verbose)
        let n = try Self.threadCount(threads)
        let values = try results(data, count: data.rowCount * numDraws, stop: stop) { bart_posterior(self.model, $0, n, $1) }
        return Matrix(rowCount: data.rowCount, columnCount: numDraws, values: values)
    }

    /// Central intervals for the expected response (or the probability), which say how well the model knows it. `verbose` is as
    /// for ``predict(_:summarizePosteriorVia:threads:stop:verbose:)``.
    public func calcCredibleIntervals(_ data: DataTable, confLevel: Double = 0.95, threads: Int? = nil, stop: StopFlag? = nil,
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
    public func calcPredictionIntervals(_ data: DataTable, confLevel: Double = 0.95, numDrawsPerRow: Int = 0, threads: Int? = nil,
                                    stop: StopFlag? = nil, verbose: Bool = false) throws -> Intervals {
        try warnOfNewData(data, verbose)
        let n = try Self.threadCount(threads)
        let ends = try results(data, count: 2 * data.rowCount, stop: stop) {
            bart_prediction_intervals(self.model, $0, confLevel, Int32(clamping: numDrawsPerRow), n, $1)
        }
        return Intervals(lower: Array(ends.prefix(data.rowCount)), upper: Array(ends.suffix(data.rowCount)))
    }

    /// R's `pd_plot()`, partial dependence: the average prediction over the rows of the data when a feature has each of the values in all rows, with the
    /// figure. For classification it is on the probit scale.
    /// - Parameters:
    ///   - data: the data to average over, such as the training data
    ///   - j: the feature, one of ``featureNames``
    ///   - values: the values of the feature (R's `levs` are quantiles of it)
    ///   - confLevel: the probability of the credible band of the figure
    ///   - plot: whether the result has the figure
    ///   - threads: the most threads the engine uses; `nil`: one per processor
    ///   - stop: stops the call from elsewhere
    public func pdPlot(_ data: DataTable, j: String, values: [Double], confLevel: Double = 0.95, plot: Bool = true, threads: Int? = nil,
                       stop: StopFlag? = nil) throws -> PartialDependence {
        guard let at = featureNames.firstIndex(of: j) else {
            throw BartError.invalidArgument("the model has no feature \"\(j)\"; it has \(featureNames.joined(separator: ", "))")
        }
        let n = try Self.threadCount(threads)
        let all = try values.withUnsafeBufferPointer { v in
            try results(data, count: values.count * numDraws, stop: stop) {
                bart_partial_dependence(self.model, $0, Int32(at), v.baseAddress, Int32(values.count), n, $1)
            }
        }
        let averages = Matrix(rowCount: values.count, columnCount: numDraws, values: all)
        let figure = plot ? try Plots.partialDependence(values: values, averages: averages, feature: j, classification: isClassification, confLevel: confLevel) : nil
        return PartialDependence(values: values, averages: averages, figure: figure)
    }

    /// R's `bart_predict_for_test_data()` of a regression: the predictions of rows whose response is known, and their errors, those of
    /// ``Bart/regressionErrors(_:_:)``.
    /// - Parameters:
    ///   - newData: new data
    ///   - newY: the response of every row
    ///   - summarizePosteriorVia: what the predictions are of the posterior draws; the errors are those of these predictions
    ///   - threads: the most threads the engine uses; `nil`: one per processor
    ///   - stop: stops the call from elsewhere
    ///   - verbose: whether to print to the standard error R's warning about columns and levels that the training data did not have
    public func bartPredictForTestData(_ newData: DataTable, _ newY: [Double], summarizePosteriorVia: SummarizePosteriorVia = .mean, threads: Int? = nil,
                                       stop: StopFlag? = nil,
                                       verbose: Bool = false) throws -> TestPredictions {
        guard !isClassification else { throw BartError.invalidArgument("the model is one of classification: give the classes of the rows") }
        guard newY.count == newData.rowCount else { throw BartError.invalidArgument("newY has \(newY.count) values, the data \(newData.rowCount) rows") }
        let yHat = try predict(newData, summarizePosteriorVia: summarizePosteriorVia, threads: threads, stop: stop, verbose: verbose)
        return TestPredictions(yHat: yHat, yHatLabels: nil, pHat: nil, e: zip(newY, yHat).map { $0 - $1 },
                               regressionErrors: try Bart.regressionErrors(newY, yHat), classificationErrors: nil)
    }

    /// R's `bart_predict_for_test_data()` of a classification: the predictions of rows whose class is known, and their errors, those of
    /// ``Bart/classificationErrors(_:_:probRuleClass:)``.
    /// - Parameters:
    ///   - newData: new data
    ///   - newY: the class of every row
    ///   - probRuleClass: the positive class is predicted where its probability is above this
    ///   - threads: the most threads the engine uses; `nil`: one per processor
    ///   - stop: stops the call from elsewhere
    ///   - verbose: whether to print to the standard error R's warning about columns and levels that the training data did not have
    public func bartPredictForTestData(_ newData: DataTable, _ newY: [String], probRuleClass: Double = 0.5, threads: Int? = nil, stop: StopFlag? = nil,
                                       verbose: Bool = false) throws -> TestPredictions {
        let labels = try labelsOfClassification()
        guard newY.count == newData.rowCount else { throw BartError.invalidArgument("newY has \(newY.count) values, the data \(newData.rowCount) rows") }
        try checkLevels(newY, known: [labels.positive, labels.negative])
        let ones = newY.map { $0 == labels.positive ? 1.0 : 0 }
        let pHat = try predict(newData, threads: threads, stop: stop, verbose: verbose)
        return TestPredictions(yHat: nil, yHatLabels: pHat.map { $0 > probRuleClass ? labels.positive : labels.negative }, pHat: pHat, e: nil, regressionErrors: nil,
                               classificationErrors: try Bart.classificationErrors(ones, pHat, probRuleClass: probRuleClass))
    }

    private func labelsOfClassification() throws -> ClassLabels {
        guard isClassification else { throw BartError.invalidArgument("a regression model has no classes") }
        guard let labels = classLabels else {
            throw BartError.invalidArgument("the file of the model has no names of its classes: give them when loading it")
        }
        return labels
    }

    /// The draws of the error variance. Regression only.
    public func getSigsqs() throws -> [Double] {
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

    /// The number of splits on every feature in every draw, or with `.trees` the number of trees that split on it (R's
    /// `get_var_counts_over_chain(type = "trees")`): `counts[draw][feature]`.
    public func getVarCountsOverChain(type: CountType = .splits) throws -> [[Int]] {
        try counts(numDraws, featureNames.count) { bart_inclusion_counts(self.model, type.rawValue, $0) }
    }

    private func numbers(_ count: Int, _ call: (UnsafeMutablePointer<Double>) -> bart_status) throws -> [Double] {
        var out = [Double](repeating: 0, count: max(1, count))
        try check(call(&out))
        return Array(out.prefix(count))
    }

    /// The share of every feature among all splits, or with `.trees` in the sum of the numbers of trees that split on it: a measure of how much
    /// the model uses it (R's `get_var_props_over_chain()`).
    public func getVarPropsOverChain(type: CountType = .splits) throws -> [Double] {
        try numbers(featureNames.count) { bart_inclusion_shares(self.model, type.rawValue, $0) }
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
    /// took, sigma^2, the largest split R-hat of f(x) at 50 training rows and, for a model of ``Bart/bartMachine(_:_:options:run:)``, how well it fits its training data (for
    /// classification the confusion matrix). A model that was loaded does not keep its training data, so its text says so, as in R.
    /// ``description`` stays one line.
    ///
    /// - Parameters:
    ///   - classLabels: the names of the classes; nil: ``classLabels``, else "1" and "0". Ignored for regression.
    ///   - probRuleClass: the probability above which the confusion matrix predicts the positive class (R's `prob_rule_class`)
    ///   - test: rows that the model was not fitted to and their responses, for the held-out errors, as R's `summary(new_data = , new_y = )`; `nil`: none
    ///   - threads: the most threads of the predictions of these rows; `nil`: one per processor
    /// - Returns: the text, ending in a newline
    public func summary(classLabels: ClassLabels? = nil, probRuleClass: Double = 0.5, test: HeldOutData? = nil, threads: Int? = nil) throws -> String {
        let names = isClassification ? classLabels ?? self.classLabels : nil
        func call(_ one: UnsafePointer<CChar>?, _ zero: UnsafePointer<CChar>?) throws -> String {
            var size = 0
            try check(bart_summary(model, one, zero, probRuleClass, nil, &size))
            var text = [CChar](repeating: 0, count: max(1, size))
            try check(bart_summary(model, one, zero, probRuleClass, &text, &size))
            return String(cString: text)
        }
        let text = try names.map { names in
            try names.positive.withCString { one in try names.negative.withCString { zero in try call(one, zero) } }
        } ?? call(nil, nil)
        return try test.map { try heldOut($0, text, names, probRuleClass, threads).text } ?? text
    }

    /// The number of rows of the training data of a model of ``Bart/bartMachine(_:_:options:run:)``; 0 for a model that was loaded.
    public var numRows: Int { Int(bart_num_rows(model)) }

    /// R's `bart_machine_convergence_diagnostics()` and its `print()`. Without the training data f(x) is not checked; a model that was loaded has
    /// the kept draws only, as in R.
    /// R-hat above 1.01 is usual for BART: with 4 chains of the default length, the largest one was typically 1.3 to
    /// 1.8 in regressions on real data and 1.15 in binary classification. No value separates good fits from bad ones.
    /// Worry if the predictions, or their error out of sample, change from seed to seed; then use more chains or
    /// draws.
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
    public func bartMachineConvergenceDiagnostics(training: DataTable? = nil, numRows: Int = 50, rows: [Int]? = nil, rhatThreshold: Double = 1.01,
                                       gewekeFrac1: Double = 0.1, gewekeFrac2: Double = 0.5, gewekeZThreshold: Double = 1.96, maxRowsShown: Int = 10,
                                       threads: Int? = nil) throws -> ConvergenceDiagnostics {
        let n = try Self.threadCount(threads)
        return try ConvergenceDiagnostics.of(training, numRows, rows, {
            bart_convergence_diagnostics(model, $0, $1, $2, rhatThreshold, gewekeFrac1, gewekeFrac2, gewekeZThreshold, n, &$3)
        }, { bart_convergence_text($0, Int32(clamping: maxRowsShown), $1, $2) })
    }

    /// The leaf that every row reaches in every tree of every posterior draw, by its position in the tree from 0 (0 is the root; the `node` column of
    /// ``extractRawNodeData(training:g:)``): `rows x numDraws x numTrees` numbers, that of row i, draw g and tree m at `i + rows * (g + numDraws * m)`.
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
    public func nodePredictionTrainingDataIndices(training: DataTable, newData: DataTable? = nil) throws -> [Bool] {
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
    /// the draws (the sum over the trees of 1 / (numTrees x the training rows in the leaf) for the training rows in the leaf). With `y` they are R's with
    /// `regression_kludge = TRUE`: times the slope of the least-squares line of the predictions at the new data on the averages of the response with these
    /// weights.
    /// - Parameters:
    ///   - training: the data the model was fitted to
    ///   - y: their response, to scale the weights (regression only), or `nil`
    ///   - newData: other rows with the model's columns, or `nil` for the training rows
    ///   - threads: the most threads the engine uses; `nil`: one per processor
    public func getProjectionWeights(training: DataTable, y: [Double]? = nil, newData: DataTable? = nil, threads: Int? = nil) throws -> Matrix {
        let n = try Self.threadCount(threads)
        guard let y else { return try weights(training, newData) { bart_projection_weights(self.model, $0, $1, n, $2) } }
        guard y.count == training.rowCount else {
            throw BartError.invalidArgument("y has \(y.count) values, the training data \(training.rowCount) rows")
        }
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
    ///   - g: the posterior draw, from 0 (R's `g` counts from 1)
    public func extractRawNodeData(training: DataTable?, g: Int) throws -> Results {
        var out: OpaquePointer?
        if let training {
            try training.withTable { table in try check(bart_node_table(model, table, Int32(clamping: g), &out)) }
        } else {
            try check(bart_node_table(model, nil, Int32(clamping: g), &out))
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

extension BartModel {
    /// Draws the trees of a model that was just built to files in the working directory, if `run` asks for it.
    func illustrated(_ run: RunOptions) throws -> BartModel {
        guard run.printTreeIllustrations else { return self }
        try printMessages(run.verbose) { bart_tree_illustrations_message(model, $0, $1) }
        try RunOptions(threads: 1, stop: run.stop).run { _, _ in try check(bart_print_tree_illustrations(model, nil, nil, nil)) }
        return self
    }
}

extension BartModel: CustomStringConvertible {
    /// The kind and size of the model.
    public var description: String {
        "BartModel(\(isClassification ? "classification" : "regression"), \(numTrees) trees, \(numDraws) draws, \(featureNames.count) features)"
    }
}

extension Bart {
    /// R's `bartMachine()` for numbers (regression) and two classes (classification): builds a model. ``bartMachineClasses(_:_:options:run:)`` takes
    /// three or more classes too and chooses the type of the model.
    /// - Parameters:
    ///   - data: the predictors
    ///   - response: what to predict, one value per row
    ///   - options: the settings
    ///   - run: the number of threads, the progress function and the flag that stops the call
    public static func bartMachine(_ data: DataTable, _ response: Response, options: BartOptions = BartOptions(), run: RunOptions = RunOptions()) throws -> BartModel {
        if let classes = response.allClasses {
            throw BartError.invalidArgument("the response has \(classes.count) classes: use Bart.bartMachineMulticlass() or Bart.bartMachineClasses()")
        }
        var model: OpaquePointer?
        try build(data, response, options, run) { table, y, o, progress, user in
            try printFitMessages(table, o, response, run)
            try check(bart_fit(table, y, o, try run.threadCount(), progress, user, &model))
        }
        return try BartModel(model!, classLabels: response.classLabels).illustrated(run)
    }

    /// R's `bartMachineCV()`: tries settings by cross-validation and builds the model of all rows with the best one. Where heteroskedastic models are tried
    /// (``CvOptions/heteroskedasticCvs``), ``bartMachineClassesCV(_:_:options:extendedOptions:cvOptions:run:)`` does it, as the model can then be an ``ExtendedModel``.
    /// - Parameters:
    ///   - data: the predictors
    ///   - response: numbers or two classes, one value per row
    ///   - options: the settings that the cross-validation does not choose
    ///   - cvOptions: the settings to try, the folds, the loss and the search
    ///   - run: the number of threads, the progress function and the flag that stops the call
    public static func bartMachineCV(_ data: DataTable, _ response: Response, options: BartOptions = BartOptions(), cvOptions: CvOptions = CvOptions(),
                             run: RunOptions = RunOptions()) throws -> CvFit<BartModel> {
        try checkPlainCV(response, cvOptions)
        let fit = try crossValidated(data, response, options, cvOptions, run, fit: { bart_fit_cv($0, $1, $2, $3, $4, $5, $6, &$7, &$8) },
                                     model: { try BartModel($0, classLabels: response.classLabels) })
        _ = try fit.model.illustrated(run)
        return fit
    }

    /// Refuses what does not give a `BartModel`
    static func checkPlainCV(_ response: Response, _ cvOptions: CvOptions) throws {
        if let classes = response.allClasses {
            throw BartError.invalidArgument("the response has \(classes.count) classes: use Bart.bartMachineMulticlassCV() or Bart.bartMachineClassesCV()")
        }
        if response.classLabels == nil, cvOptions.triesHeteroskedastic {
            throw BartError.invalidArgument("the chosen model can be heteroskedastic, which a BartModel is not: use Bart.bartMachineClassesCV()")
        }
    }

    /// `fit`: the function of C for this kind of model, `bart_fit_cv()` or its like; `model`: the model that takes what it gives.
    static func crossValidated<Model>(
        _ data: DataTable, _ response: Response, _ options: BartOptions, _ cvOptions: CvOptions, _ run: RunOptions,
        fit call: (OpaquePointer, UnsafePointer<Double>, UnsafePointer<bart_options>, UnsafePointer<bart_cv_options>, Int32, bart_progress?,
                   UnsafeMutableRawPointer?, inout OpaquePointer?, inout OpaquePointer?) -> bart_status,
        model make: (OpaquePointer) throws -> Model
    ) throws -> CvFit<Model> {
        try cvOptions.withCOptions(rows: data.rowCount) { cv in
            var fit: CvFit<Model>?
            try build(data, response, options, run) { table, y, o, progress, user in
                try printMessages(run.verbose) { bart_cv_messages(o, cv, nil, $0, $1) }
                var handle: OpaquePointer?, stats: OpaquePointer?
                try check(call(table, y, o, cv, try run.threadCount(), progress, user, &handle, &stats))
                let model = Result { try make(handle!) }, found = stats!
                let printed = Result { try printMessages(run.verbose) { bart_cv_messages(o, cv, found, $0, $1) } }
                let results = Results(taking: found)  // frees them, also when the message failed
                try printed.get()
                let made = try CvFit(model.get(), results)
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
    ///   - printTreeIllustrations: whether to draw the trees to files, as ``RunOptions/printTreeIllustrations``
    public static func bartMachineAsync(_ data: DataTable, _ response: Response, options: BartOptions = BartOptions(), threads: Int? = nil,
                                progress: (@Sendable (Double) -> Void)? = nil, verbose: Bool = false,
                                printTreeIllustrations: Bool = false) async throws -> BartModel {
        let stop = StopFlag()
        return try await withTaskCancellationHandler {
            try await withCheckedThrowingContinuation { (continuation: CheckedContinuation<BartModel, Error>) in
                let thread = Thread {
                    do {
                        let run = RunOptions(threads: threads, progress: progress.map { report in { report($0); return true } }, stop: stop,
                                             verbose: verbose, printTreeIllustrations: printTreeIllustrations)
                        continuation.resume(returning: try bartMachine(data, response, options: options, run: run))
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
}

/// Refuses classes of new rows that the model does not know, with R's text.
func checkLevels(_ newY: [String], known: [String]) throws {
    let others = Set(newY).subtracting(known).sorted()
    guard others.isEmpty else {
        throw BartError.invalidArgument("new_y has levels the model was not trained on: \(others.joined(separator: ", ")). Drop those rows.")
    }
}
