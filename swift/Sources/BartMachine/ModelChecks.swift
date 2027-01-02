import CBart
import Foundation

/// A fitted model of any kind, which has R's checks of fitted models: ``BartModel``, ``ExtendedModel``, ``MulticlassModel``, ``WrapperModel`` and ``BcfModel``. The engine
/// refuses the kinds that a check is not for, with R's reasons. Only the package's own classes can be checked.
public protocol FittedModel: AnyObject, Sendable {}

extension BartModel: FittedModel {}
extension ExtendedModel: FittedModel {}
extension MulticlassModel: FittedModel {}
extension WrapperModel: FittedModel {}
extension BcfModel: FittedModel {}

/// A statistic of the responses, for `checkPosteriorPredictive`: one of R's (`mean`, `variance`, `skewness`, `min`, `max`, `share_zeros`), which a text literal makes, or a
/// function of your own.
///
/// ```swift
/// let statistics: [Statistic] = ["mean", Statistic(name: "range") { $0.max()! - $0.min()! }]
/// ```
public struct Statistic: ExpressibleByStringLiteral {
    let name: String?
    let builtIn: String?
    let function: (([Double]) throws -> Double)?

    /// One of R's statistics.
    /// - Parameters:
    ///   - builtIn: R's name of it
    ///   - name: the name in the results; `nil`: that of the statistic
    public init(_ builtIn: String, name: String? = nil) { (self.name, self.builtIn, function) = (name, builtIn, nil) }

    /// One of R's statistics.
    public init(stringLiteral value: String) { self.init(value) }

    /// A statistic of your own.
    /// - Parameters:
    ///   - name: the name in the results; `nil`: R's
    ///   - function: a function of the responses, in the order of the training rows. It is called on the thread of the check, once with those of the data and once with each
    ///     simulated set of them; what it throws the check throws.
    public init(name: String?, _ function: @escaping ([Double]) throws -> Double) { (self.name, builtIn, self.function) = (name, nil, function) }
}

/// The propensity scores for `checkCausalAssumptions`.
public enum CheckPropensity: Sendable {
    /// Those of the model itself, R's `propensity = "model"`.
    case model
    /// Given: a probability of treatment per training row.
    case scores([Double])
}

/// A table of a ``ModelCheck``, a data frame in R: columns of numbers or texts under R's names, in R's order.
public struct CheckTable: Sendable, CustomStringConvertible {
    enum Column: Sendable {
        case numbers([Double])
        case texts([String])
    }

    /// The names of the columns, in R's order.
    public private(set) var names: [String] = []
    /// The number of rows.
    public private(set) var rowCount = 0
    private var columns: [String: Column] = [:]

    mutating func add(_ name: String, _ column: Column) {
        names.append(name)
        columns[name] = column
        switch column {
        case .numbers(let values): rowCount = values.count
        case .texts(let values): rowCount = values.count
        }
    }

    private func column(_ name: String) throws -> Column {
        guard let found = columns[name] else {
            throw BartError.invalidArgument("the table has no column \"\(name)\"; it has \(names.joined(separator: ", "))")
        }
        return found
    }

    /// A column of numbers. A missing one (R's `NA`) is NaN.
    public func numbers(_ name: String) throws -> [Double] {
        guard case .numbers(let values) = try column(name) else { throw BartError.invalidArgument("the column \"\(name)\" has texts") }
        return values
    }

    /// A column of texts.
    public func texts(_ name: String) throws -> [String] {
        guard case .texts(let values) = try column(name) else { throw BartError.invalidArgument("the column \"\(name)\" has numbers") }
        return values
    }

    /// A column of truth values, such as `flagged` of `checkExtrapolation`, whose ``numbers(_:)`` are 1, 0 and NaN; `nil` where it is missing.
    public func truths(_ name: String) throws -> [Bool?] { try numbers(name).map { $0.isNaN ? nil : $0 != 0 } }

    /// The number of rows and the names of the columns.
    public var description: String { "CheckTable(\(rowCount) rows, columns \(names.joined(separator: ", ")))" }
}

/// What a check of a fitted model finds (see ``FittedModel``). It has R's tables and arrays; which of them a check has is said at each, and those that it does not have are
/// `nil`. ``description``, what `print` shows, is what R prints; ``figure`` or, of the checks with several, ``figures`` are R's plots.
public final class ModelCheck: CustomStringConvertible, @unchecked Sendable {
    private let results: OpaquePointer
    private let numbers: Results
    private let texts: [String: [String]]
    private let tables: [String: CheckTable]
    /// The names of the tables that this check has, R's, such as `table` and `coverage`.
    public let tableNames: [String]
    /// R's plot of a check that has one; `nil` with `plot: false`, of `logPredictiveDensity`, which has none, and of the checks that have several (``figures``).
    public private(set) var figure: Figure?
    /// R's plots of a check that has several, by name: `brier` and `risk_groups` of `checkSurvivalPredictions`; `overlap`, `balance` and `sensitivity` of
    /// `checkCausalAssumptions`. Empty for the others and with `plot: false`.
    public private(set) var figures: [String: Figure] = [:]

    /// Takes over the engine's results.
    init(taking results: OpaquePointer, plot: Bool) throws {
        self.results = results
        numbers = Results(copying: results).shifting(["table.nearest"], by: -1) // the engine counts rows from 1, as R does, and this package from 0
        var texts: [String: [String]] = [:], tables: [String: CheckTable] = [:], tableNames: [String] = []
        for (i, array) in numbers.enumerated() {
            let count = bart_results_num_texts(results, Int32(i))
            if count > 0 { texts[array.name] = (0..<count).map { String(cString: bart_results_text(results, Int32(i), $0)) } }
            guard let point = array.name.firstIndex(of: ".") else { continue }
            let table = String(array.name[..<point]), column = String(array.name[array.name.index(after: point)...])
            if tables[table] == nil { tableNames.append(table) }
            tables[table, default: CheckTable()].add(column, texts[array.name].map { .texts($0) } ?? .numbers(array.values))
        }
        (self.texts, self.tables, self.tableNames) = (texts, tables, tableNames)
        let drawn = plot ? try self.plot() : []
        if drawn.count == 1 {
            figure = drawn[0]
        } else {
            let names = check == "check_survival_predictions" ? ["brier", "risk_groups"] : ["overlap", "balance", "sensitivity"]
            figures = Dictionary(uniqueKeysWithValues: zip(names, drawn))
        }
    }

    deinit {
        bart_results_free(results)
    }

    /// R's name of the check, such as `check_calibration`.
    public var check: String { texts["check"]?.first ?? "" }

    /// The data frame that R's function returns, of all but the checks of survival and of causal effects. Its columns are, of `checkCalibration`, `level` (of
    /// classes), `test`, `statistic`, `df`, `p_value`, `n`; of `logPredictiveDensity`, in one row, `log_density`, `se`, `mean`, `n`; of
    /// `checkPosteriorPredictive` `statistic`, `observed`, `mean`, `lower`, `upper`, `p_value`, `num_draws`; of `checkSystematicErrorRegions` `region`, `n`,
    /// `mean_error`, `lower`, `upper`, `statistic`, `p_value`, `share_of_mse`; of `checkExtrapolation`, a row per new row, `dissimilarity`, `flagged` (see
    /// ``CheckTable/truths(_:)``), `nearest` (the index of the nearest training row, from 0; R counts from 1) and `outside` (the columns outside of the range
    /// of the training data).
    public var table: CheckTable? { tables["table"] }
    /// `checkCalibration` of classes: the bins of the predicted probabilities, with `level`, `predicted`, `observed`, `lower`, `upper`, `n`.
    public var bins: CheckTable? { tables["bins"] }
    /// `checkCalibration` of numbers: the histogram of ``pit``, with `from`, `to`, `density`, `lower`, `upper`.
    public var histogram: CheckTable? { tables["histogram"] }
    /// `checkCalibration` of numbers: the shares of the responses within their prediction intervals, with `level`, `coverage`, `lower`, `upper`.
    public var coverage: CheckTable? { tables["coverage"] }
    /// `checkCalibration` of numbers: the shares of the responses within the prediction intervals of `coverageLevel` by the size of the held-out prediction,
    /// with `from`, `to`, `n`, `coverage`, `lower`, `upper`.
    public var coverageByPrediction: CheckTable? { tables["coverage_by_prediction"] }
    /// `checkSurvivalPredictions`: `measure`, `estimate`, `lower`, `upper`.
    public var summary: CheckTable? { tables["summary"] }
    /// `checkSurvivalPredictions`: `group`, `n`, `observed`, `expected`, `statistic`, `p_value`.
    public var riskGroups: CheckTable? { tables["risk_groups"] }
    /// `checkSurvivalPredictions`: the Brier scores, with `time`, `brier`, `brier_km`, `scaled_brier`.
    public var brier: CheckTable? { tables["brier"] }
    /// `checkSurvivalPredictions`: the survival curves of the groups, with `group`, `time`, `predicted`, `observed`, `lower`, `upper`, `at_risk`.
    public var curves: CheckTable? { tables["curves"] }
    /// `checkCausalAssumptions`: the propensity scores of both arms, with `arm`, `n`, `effective_n`, `min`, `median`, `max`, `outside`, `flagged`.
    public var overlap: CheckTable? { tables["overlap"] }
    /// `checkCausalAssumptions`: `covariate`, `mean_treated`, `mean_control`, `difference`, `weighted_difference`, `variance_ratio`,
    /// `weighted_variance_ratio`.
    public var balance: CheckTable? { tables["balance"] }
    /// `checkCausalAssumptions`: `estimand`, `estimate`, `lower`, `upper`, `bias_estimate`, `bias_interval`, `strength_estimate`, `strength_interval`.
    public var sensitivity: CheckTable? { tables["sensitivity"] }
    /// `checkCausalAssumptions`: `covariate`, `difference`, `effect`, `bias`.
    public var benchmarks: CheckTable? { tables["benchmarks"] }
    /// The fold of each training row, from 1, where folds were used.
    public var folds: [Int]? { numbers["folds"]?.values.map { Int($0) } }
    /// `checkCalibration` of numbers: the probability integral transform of each record.
    public var pit: [Double]? { numbers["pit"]?.values }
    /// `checkCalibration` of classes: the predicted probabilities, a row per record and a column per class of ``levels``.
    public var pHat: Matrix? { numbers["p_hat"]?.matrix }
    /// `checkCalibration` of classes: the classes of the columns of ``pHat``.
    public var levels: [String]? { texts["levels"] }
    /// `checkCalibration` of classes: the expected calibration error of each class in ``table``, in the same order.
    public var calibrationError: [Double]? { numbers["calibration_error"]?.values }
    /// `logPredictiveDensity`: the log predictive density of each record.
    public var pointwise: [Double]? { numbers["pointwise"]?.values }
    /// `checkPosteriorPredictive`: the statistics of the simulated responses, a row per set of them and a column per statistic.
    public var replicated: Matrix? { numbers["replicated"]?.matrix }
    /// `checkSurvivalPredictions`: the predicted survival, a row per subject and a column per time of ``brier``.
    public var survival: Matrix? { numbers["survival"]?.matrix }
    /// `checkSurvivalPredictions` and `checkCausalAssumptions`: the title of the text.
    public var title: String? { texts["title"]?.first }
    /// `checkCausalAssumptions`: the propensity score of each training row.
    public var propensity: [Double]? { numbers["propensity"]?.values }
    /// `checkCausalAssumptions`: the weight of each training row; `checkExtrapolation`: that of each of ``features``.
    public var weights: [Double]? { numbers["weights"]?.values }
    /// `checkSystematicErrorRegions`: the error of each record.
    public var errors: [Double]? { numbers["errors"]?.values }
    /// `checkSystematicErrorRegions`: the region of each record, a row of ``table`` from 1.
    public var regionOfRecord: [Int]? { numbers["region_of_record"]?.values.map { Int($0) } }
    /// `checkExtrapolation`: the dissimilarity above which a row is flagged.
    public var threshold: Double? { numbers["threshold"]?.values.first }
    /// `checkExtrapolation`: the dissimilarity of the training rows, which the threshold comes from.
    public var training: [Double]? { numbers["training"]?.values }
    /// `checkExtrapolation`: the names of the features that ``weights`` belong to.
    public var features: [String]? { texts["features"] }

    /// Makes R's plots anew, for a check made with `plot: false`, in the order of ``figures``.
    public func plot() throws -> [Figure] {
        try (0..<max(0, bart_num_check_figures(results))).map { which in
            var figure: OpaquePointer?
            try BartMachine.check(bart_plot_check(results, which, &figure))
            return Figure(figure!)
        }
    }

    /// What R prints, with the ends of its lines.
    /// - Parameter digits: the number of significant digits; 0 for R's default
    public func text(digits: Int = 0) throws -> String { try textOf { bart_check_text(results, Int32(clamping: digits), $0, $1) } }

    /// What R prints: the tables of the checks of survival and causal effects, else the data frame.
    public var description: String { (try? text()) ?? "ModelCheck(\(check))" }
}

private func place(_ given: String, of names: [String], _ what: String) throws -> Int32 {
    guard let at = names.firstIndex(of: given) else {
        throw BartError.invalidArgument("\(what) must be \"\(names.joined(separator: "\" or \""))\", not \"\(given)\"")
    }
    return Int32(at)
}

/// Copies of arrays for C, which live as long as the object.
private final class CheckMemory {
    private var release: [() -> Void] = []

    /// A null pointer for no values.
    func copy<T>(_ values: [T]) -> UnsafePointer<T>? {
        guard !values.isEmpty else { return nil }
        let copy = UnsafeMutablePointer<T>.allocate(capacity: values.count)
        copy.initialize(from: values, count: values.count)
        release.append { copy.deinitialize(count: values.count); copy.deallocate() }
        return UnsafePointer(copy)
    }

    /// A null pointer for a text that is nil.
    func copyTexts(_ texts: [String?]) -> UnsafePointer<UnsafePointer<CChar>?>? {
        copy(texts.map { text in text.flatMap { copy(Array($0.utf8CString)) } })
    }

    deinit { release.forEach { $0() } }
}

/// The arguments of a check, and its call.
private struct CheckCall {
    enum NewResponse {
        case numbers([Double])
        case labels([String])
    }

    typealias Function = (Int32, UnsafeRawPointer?, OpaquePointer?, UnsafePointer<bart_check_options>?, Int32, bart_progress?, UnsafeMutableRawPointer?,
                          UnsafeMutablePointer<OpaquePointer?>?) -> bart_status

    var options = bart_check_options()
    var newData: DataTable?, searchIn: DataTable?
    var newY: NewResponse?
    var newExposure: [Double]?, newYUpper: [Double]?, newTime: [Double]?, times: [Double]?
    var newEvent: [Int]?, foldsVec: [Int]?
    var propensity: CheckPropensity?
    var statistics: [Statistic] = []
    var seed: Int32?

    init() { bart_check_options_default(&options, MemoryLayout<bart_check_options>.size) }

    /// What the engine takes. classes: the place of each is its code; nil: the response is of numbers.
    private func codes(_ classes: [String]?) throws -> [Double] {
        switch (newY, classes) {
        case (nil, _): return []
        case (.numbers(let values)?, nil): return values
        case (.labels(let labels)?, let classes?):
            try checkLevels(labels, known: classes)
            return labels.map { Double(classes.firstIndex(of: $0)!) }
        case (.numbers?, _): throw BartError.invalidArgument("the response of this model is an array of labels")
        case (.labels?, _): throw BartError.invalidArgument("the response of this model is an array of numbers")
        }
    }

    private static func withTable<R>(_ data: DataTable?, _ body: (OpaquePointer?) throws -> R) throws -> R {
        guard let data else { return try body(nil) }
        return try data.withTable { try body($0) }
    }

    func run(_ function: Function, _ model: any FittedModel, _ training: DataTable?, plot: Bool, _ run: RunOptions) throws -> ModelCheck {
        let type: Int32, pointer: OpaquePointer, classes: [String]? // BART_OF_MODEL and the values after it; the classes in the order of their codes
        switch model {
        case let m as BartModel: (type, pointer, classes) = (0, m.model, m.classLabels.map { [$0.negative, $0.positive] })
        case let m as ExtendedModel: (type, pointer, classes) = (1, m.model, m.codedClasses)
        case let m as MulticlassModel: (type, pointer, classes) = (2, m.model, m.classLabels)
        case let m as WrapperModel: (type, pointer, classes) = (3, m.model, nil)
        case let m as BcfModel: (type, pointer, classes) = (4, m.model, nil)
        default: throw BartError.invalidArgument("not a model of this package")
        }
        let memory = CheckMemory(), y = try codes(classes), threads = try run.threadCount()
        var o = options
        (o.new_y, o.num_new_y) = (memory.copy(y), Int32(y.count))
        (o.new_exposure, o.num_new_exposure) = (memory.copy(newExposure ?? []), Int32(newExposure?.count ?? 0))
        (o.new_y_upper, o.num_new_y_upper) = (memory.copy(newYUpper ?? []), Int32(newYUpper?.count ?? 0))
        (o.new_time, o.num_new_time) = (memory.copy(newTime ?? []), Int32(newTime?.count ?? 0))
        (o.new_event, o.num_new_event) = (memory.copy((newEvent ?? []).map { Int32(clamping: $0) }), Int32(newEvent?.count ?? 0))
        (o.folds_vec, o.num_folds_vec) = (memory.copy((foldsVec ?? []).map { Int32(clamping: $0) }), Int32(foldsVec?.count ?? 0))
        (o.times, o.num_times) = (memory.copy(times ?? []), Int32(times?.count ?? 0))
        switch propensity {
        case .model?: o.model_propensity = 1
        case .scores(let scores)?: (o.propensity, o.num_propensity) = (memory.copy(scores), Int32(scores.count))
        case nil: break
        }
        (o.has_seed, o.seed) = (seed == nil ? 0 : 1, seed ?? 0)
        o.num_statistics = Int32(statistics.count)
        (o.statistics, o.statistic_names) = (memory.copyTexts(statistics.map(\.builtIn)), memory.copyTexts(statistics.map(\.name)))
        var results: OpaquePointer?
        try withExtendedLifetime((model, memory)) {
            try Self.withTable(training) { training in
                try Self.withTable(newData) { newData in
                    try Self.withTable(searchIn) { searchIn in
                        (o.new_data, o.search_in) = (newData, searchIn)
                        try run.run { progress, user in try check(function(type, UnsafeRawPointer(pointer), training, &o, threads, progress, user, &results)) }
                    }
                }
            }
        }
        let functions = statistics.compactMap(\.function)
        return try ModelCheck(taking: functions.isEmpty ? results! : Self.finish(results!, functions), plot: plot)
    }

    /// Applies the user's statistics to the responses and to every simulated set of them, and frees the unfinished results.
    private static func finish(_ unfinished: OpaquePointer, _ functions: [([Double]) throws -> Double]) throws -> OpaquePointer {
        defer { bart_results_free(unfinished) }
        let r = Results(copying: unfinished), y = try r.vector("y"), simulated = try r.vector("replicates"), n = y.count
        let observed = try functions.map { try $0(y) }
        let replicated = try functions.flatMap { f in try stride(from: 0, to: simulated.count, by: n).map { try f(Array(simulated[$0..<($0 + n)])) } }
        var finished: OpaquePointer?
        try check(bart_finish_posterior_predictive(unfinished, observed, replicated, Int32(functions.count), &finished))
        return finished!
    }
}

extension FittedModel {
    /// R's `check_calibration()`: whether the predictive distributions fit the responses of rows that the model did not see: the folds of the training data,
    /// or new data. For numbers it tests the probability integral transform and gives the coverage of the prediction intervals, for classes it compares the
    /// predicted probabilities with the shares observed. Of regressions, classifications, ordinal, multiclass, count and hurdle models, not of quantiles.
    /// The tests but `coverage` are averages over the records: prediction intervals that are too wide for small
    /// predictions and too narrow for large ones can pass them. `coverage` and the table `coverageByPrediction` look
    /// at groups of records by the size of the held-out prediction (4, `numGroups`): whether the 90% intervals
    /// (`coverageLevel`) contain 90% of the responses in each. If they do not, fit a heteroskedastic model, whose
    /// intervals follow the noise.
    /// - Parameters:
    ///   - training: the data the model was fitted to, as for the fit; `nil` is possible with new data, as for a loaded model
    ///   - newData: data that the model was not fitted to (this is not checked); without them each fold of the training data is predicted by a model of the others
    ///   - newY: the responses of the rows of `newData`
    ///   - newExposure: counts: the exposures of the rows of `newData`, or one for all
    ///   - newYUpper: models with censored responses: the upper ends of the responses, whose lower ends are `newY`, infinite for a right-censored one; `nil`: all are observed
    ///   - kFolds: the number of random folds of the training data, at least 2; infinite: leave-one-out
    ///   - foldsVec: the fold of each training row, any numbers, in the place of random folds
    ///   - numBins: the number of bins of the histogram or of the predicted probabilities, at least 2
    ///   - numGroups: the number of groups by the size of the prediction, for the coverage in each; not of classes
    ///   - coverageLevel: the level of the prediction intervals whose coverage is given by group
    ///   - confLevel: the probability of the intervals
    ///   - seed: the seed of the folds, of their models and of the simulated numbers; `nil` for a fresh one
    ///   - plot: whether the result has the figures
    ///   - run: the number of threads, the progress function and the flag that stops the call
    public func checkCalibration(training: DataTable? = nil, newData: DataTable? = nil, newY: [Double]? = nil, newExposure: [Double]? = nil,
                                 newYUpper: [Double]? = nil, kFolds: Double = 5, foldsVec: [Int]? = nil, numBins: Int = 10, numGroups: Int = 4,
                                 coverageLevel: Double = 0.9, confLevel: Double = 0.95, seed: Int32? = nil, plot: Bool = true, run: RunOptions = RunOptions()) throws -> ModelCheck {
        var c = CheckCall()
        c.newData = newData
        c.newY = newY.map { .numbers($0) }
        c.newExposure = newExposure
        c.newYUpper = newYUpper
        c.options.k_folds = kFolds
        c.foldsVec = foldsVec
        c.options.num_bins = Int32(clamping: numBins)
        c.options.num_groups = Int32(clamping: numGroups)
        c.options.coverage_level = coverageLevel
        c.options.conf_level = confLevel
        c.seed = seed
        return try c.run(bart_check_calibration, self, training, plot: plot, run)
    }

    /// ``checkCalibration(training:newData:newY:newExposure:newYUpper:kFolds:foldsVec:numBins:numGroups:coverageLevel:confLevel:seed:plot:run:)`` for new data and a model of classes
    /// or of an ordinal response.
    /// - Parameters:
    ///   - newData: data that the model was not fitted to (this is not checked)
    ///   - newY: the classes or levels of the rows of `newData`, by the names that the model has
    ///   - numBins: the number of bins of the histogram or of the predicted probabilities, at least 2
    ///   - confLevel: the probability of the intervals
    ///   - seed: the seed of the folds, of their models and of the simulated numbers; `nil` for a fresh one
    ///   - plot: whether the result has the figures
    ///   - run: the number of threads, the progress function and the flag that stops the call
    public func checkCalibration(newData: DataTable, newY: [String], numBins: Int = 10, confLevel: Double = 0.95, seed: Int32? = nil, plot: Bool = true,
                                 run: RunOptions = RunOptions()) throws -> ModelCheck {
        var c = CheckCall()
        c.newData = newData
        c.newY = .labels(newY)
        c.options.num_bins = Int32(clamping: numBins)
        c.options.conf_level = confLevel
        c.seed = seed
        return try c.run(bart_check_calibration, self, nil, plot: plot, run)
    }

    /// R's `log_predictive_density()`: the log density of the responses of rows that the model did not see, a measure to compare models with; larger is
    /// better. Of the same models as `checkCalibration`.
    /// - Parameters:
    ///   - training: the data the model was fitted to, as for the fit; `nil` is possible with new data, as for a loaded model
    ///   - newData: data that the model was not fitted to (this is not checked); without them each fold of the training data is predicted by a model of the others
    ///   - newY: the responses of the rows of `newData`
    ///   - newExposure: counts: the exposures of the rows of `newData`, or one for all
    ///   - newYUpper: models with censored responses: the upper ends of the responses, whose lower ends are `newY`, infinite for a right-censored one; `nil`: all are observed
    ///   - kFolds: the number of random folds of the training data, at least 2; infinite: leave-one-out
    ///   - foldsVec: the fold of each training row, any numbers, in the place of random folds
    ///   - seed: the seed of the folds, of their models and of the simulated numbers; `nil` for a fresh one
    ///   - run: the number of threads, the progress function and the flag that stops the call
    public func logPredictiveDensity(training: DataTable? = nil, newData: DataTable? = nil, newY: [Double]? = nil, newExposure: [Double]? = nil,
                                     newYUpper: [Double]? = nil, kFolds: Double = 5, foldsVec: [Int]? = nil, seed: Int32? = nil,
                                     run: RunOptions = RunOptions()) throws -> ModelCheck {
        var c = CheckCall()
        c.newData = newData
        c.newY = newY.map { .numbers($0) }
        c.newExposure = newExposure
        c.newYUpper = newYUpper
        c.options.k_folds = kFolds
        c.foldsVec = foldsVec
        c.seed = seed
        return try c.run(bart_log_predictive_density, self, training, plot: false, run)
    }

    /// ``logPredictiveDensity(training:newData:newY:newExposure:newYUpper:kFolds:foldsVec:seed:run:)`` for new data and a model of classes or of an ordinal
    /// response.
    /// - Parameters:
    ///   - newData: data that the model was not fitted to (this is not checked)
    ///   - newY: the classes or levels of the rows of `newData`, by the names that the model has
    ///   - seed: the seed of the folds, of their models and of the simulated numbers; `nil` for a fresh one
    ///   - run: the number of threads, the progress function and the flag that stops the call
    public func logPredictiveDensity(newData: DataTable, newY: [String], seed: Int32? = nil, run: RunOptions = RunOptions()) throws -> ModelCheck {
        var c = CheckCall()
        c.newData = newData
        c.newY = .labels(newY)
        c.seed = seed
        return try c.run(bart_log_predictive_density, self, nil, plot: false, run)
    }

    /// R's `check_posterior_predictive()`: whether statistics of the responses, also your own (``Statistic``), are like those of responses that the model
    /// simulates. Of regressions, counts and hurdle models without censored responses.
    /// - Parameters:
    ///   - training: the data the model was fitted to, as for the fit; a loaded model is refused
    ///   - statistics: the statistics of the responses, by R's names or as functions of your own; `nil`: R's choice for the model
    ///   - predictions: `in_sample`: the model itself simulates the responses; `out_of_fold`: for each fold a model of the others
    ///   - kFolds: the number of random folds of the training data, at least 2; infinite: leave-one-out
    ///   - foldsVec: the fold of each training row, any numbers, in the place of random folds
    ///   - numDraws: the number of simulated sets of responses
    ///   - confLevel: the probability of the intervals
    ///   - seed: the seed of the folds, of their models and of the simulated numbers; `nil` for a fresh one
    ///   - plot: whether the result has the figures
    ///   - run: the number of threads, the progress function and the flag that stops the call
    public func checkPosteriorPredictive(training: DataTable?, statistics: [Statistic]? = nil, predictions: String = "in_sample", kFolds: Double = 5,
                                         foldsVec: [Int]? = nil, numDraws: Int = 1000, confLevel: Double = 0.95, seed: Int32? = nil, plot: Bool = true,
                                         run: RunOptions = RunOptions()) throws -> ModelCheck {
        var c = CheckCall()
        c.statistics = statistics ?? []
        c.options.out_of_fold = try place(predictions, of: ["in_sample", "out_of_fold"], "predictions")
        c.options.k_folds = kFolds
        c.foldsVec = foldsVec
        c.options.num_draws = Int32(clamping: numDraws)
        c.options.conf_level = confLevel
        c.seed = seed
        return try c.run(bart_check_posterior_predictive, self, training, plot: plot, run)
    }

    /// R's `check_survival_predictions()`: discrimination, calibration by groups of risk and Brier scores of predicted survival. Of survival models with one
    /// type of event and of regressions of times with right-censored ones.
    /// - Parameters:
    ///   - training: the data the model was fitted to, as for the fit; `nil` is possible with new data, as for a loaded model
    ///   - newData: data that the model was not fitted to (this is not checked); without them each fold of the training data is predicted by a model of the others
    ///   - newTime: the times of the rows of `newData`, of an event or of the end of the observation
    ///   - newEvent: per row of `newData` 1 for an event, 0 for a censored time
    ///   - times: the times at which the predictions are compared, increasing; `nil`: chosen from the data
    ///   - numGroups: the number of groups of predicted risk
    ///   - logScale: for a regression with censored responses: whether it is one of the logarithm of the time
    ///   - kFolds: the number of random folds of the training data, at least 2; infinite: leave-one-out
    ///   - foldsVec: the fold of each training row, any numbers, in the place of random folds
    ///   - confLevel: the probability of the intervals
    ///   - seed: the seed of the folds, of their models and of the simulated numbers; `nil` for a fresh one
    ///   - plot: whether the result has the figures
    ///   - run: the number of threads, the progress function and the flag that stops the call
    public func checkSurvivalPredictions(training: DataTable? = nil, newData: DataTable? = nil, newTime: [Double]? = nil, newEvent: [Int]? = nil,
                                         times: [Double]? = nil, numGroups: Int = 3, logScale: Bool = true, kFolds: Double = 5, foldsVec: [Int]? = nil,
                                         confLevel: Double = 0.95, seed: Int32? = nil, plot: Bool = true, run: RunOptions = RunOptions()) throws -> ModelCheck {
        var c = CheckCall()
        c.newData = newData
        c.newTime = newTime
        c.newEvent = newEvent
        c.times = times
        c.options.num_groups = Int32(clamping: numGroups)
        c.options.log_scale = logScale ? 1 : 0
        c.options.k_folds = kFolds
        c.foldsVec = foldsVec
        c.options.conf_level = confLevel
        c.seed = seed
        return try c.run(bart_check_survival_predictions, self, training, plot: plot, run)
    }

    /// R's `check_causal_assumptions()`: the overlap of the propensity scores, the balance of the covariates before and after weighting, and how strong an
    /// unmeasured confounder would have to be to explain the effect. Of causal models and Bayesian causal forests.
    /// - Parameters:
    ///   - training: the covariates the model was fitted to, as for the fit; a loaded model is refused
    ///   - estimand: the average effect that the weights are for: `ATE`, `ATT` or `ATC`
    ///   - propensity: the propensity scores; `nil`: those given to the model, or estimated out of fold
    ///   - kFolds: the number of random folds of the training data, at least 2; infinite: leave-one-out
    ///   - foldsVec: the fold of each training row, any numbers, in the place of random folds
    ///   - confLevel: the probability of the intervals; `nil`: that of the model
    ///   - seed: the seed of the folds, of their models and of the simulated numbers; `nil` for a fresh one
    ///   - plot: whether the result has the figures
    ///   - run: the number of threads, the progress function and the flag that stops the call
    public func checkCausalAssumptions(training: DataTable?, estimand: String = "ATE", propensity: CheckPropensity? = nil, kFolds: Double = 5,
                                       foldsVec: [Int]? = nil, confLevel: Double? = nil, seed: Int32? = nil, plot: Bool = true,
                                       run: RunOptions = RunOptions()) throws -> ModelCheck {
        var c = CheckCall()
        c.options.estimand = try place(estimand, of: ["ATE", "ATT", "ATC"], "estimand")
        c.propensity = propensity
        c.options.k_folds = kFolds
        c.foldsVec = foldsVec
        if let confLevel { c.options.conf_level = confLevel }
        c.seed = seed
        return try c.run(bart_check_causal_assumptions, self, training, plot: plot, run)
    }

    /// R's `check_systematic_error_regions()`: searches for regions of the predictors in which the errors of prediction do not average to zero. Of
    /// regressions, classifications of two classes, counts and hurdle models; with censored responses only at new data.
    /// - Parameters:
    ///   - training: the data the model was fitted to, as for the fit; `nil` is possible with new data, as for a loaded model
    ///   - newData: data that the model was not fitted to (this is not checked); without them each fold of the training data is predicted by a model of the others
    ///   - newY: the responses of the rows of `newData`
    ///   - newExposure: counts: the exposures of the rows of `newData`, or one for all
    ///   - searchIn: other columns to search for regions in than those of the model, with a row per record
    ///   - maxDepth: the most conditions of a region
    ///   - minSize: the fewest records of a region; `nil`: the larger of 10 and 5% of the records
    ///   - numSignFlips: the number of random changes of the errors' signs behind the p-values
    ///   - kFolds: the number of random folds of the training data, at least 2; infinite: leave-one-out
    ///   - foldsVec: the fold of each training row, any numbers, in the place of random folds
    ///   - confLevel: the probability of the intervals
    ///   - seed: the seed of the folds, of their models and of the simulated numbers; `nil` for a fresh one
    ///   - plot: whether the result has the figures
    ///   - run: the number of threads, the progress function and the flag that stops the call
    public func checkSystematicErrorRegions(training: DataTable? = nil, newData: DataTable? = nil, newY: [Double]? = nil, newExposure: [Double]? = nil,
                                            searchIn: DataTable? = nil, maxDepth: Int = 2, minSize: Int? = nil, numSignFlips: Int = 199, kFolds: Double = 5,
                                            foldsVec: [Int]? = nil, confLevel: Double = 0.95, seed: Int32? = nil, plot: Bool = true,
                                            run: RunOptions = RunOptions()) throws -> ModelCheck {
        var c = CheckCall()
        c.newData = newData
        c.newY = newY.map { .numbers($0) }
        c.newExposure = newExposure
        c.searchIn = searchIn
        c.options.max_depth = Int32(clamping: maxDepth)
        if let minSize { c.options.min_size = Int32(clamping: minSize) }
        c.options.num_sign_flips = Int32(clamping: numSignFlips)
        c.options.k_folds = kFolds
        c.foldsVec = foldsVec
        c.options.conf_level = confLevel
        c.seed = seed
        return try c.run(bart_check_systematic_error_regions, self, training, plot: plot, run)
    }

    /// ``checkSystematicErrorRegions(training:newData:newY:newExposure:searchIn:maxDepth:minSize:numSignFlips:kFolds:foldsVec:confLevel:seed:plot:run:)`` for
    /// new data and a model of classes or of an ordinal response.
    /// - Parameters:
    ///   - newData: data that the model was not fitted to (this is not checked)
    ///   - newY: the classes or levels of the rows of `newData`, by the names that the model has
    ///   - searchIn: other columns to search for regions in than those of the model, with a row per record
    ///   - maxDepth: the most conditions of a region
    ///   - minSize: the fewest records of a region; `nil`: the larger of 10 and 5% of the records
    ///   - numSignFlips: the number of random changes of the errors' signs behind the p-values
    ///   - confLevel: the probability of the intervals
    ///   - seed: the seed of the folds, of their models and of the simulated numbers; `nil` for a fresh one
    ///   - plot: whether the result has the figures
    ///   - run: the number of threads, the progress function and the flag that stops the call
    public func checkSystematicErrorRegions(newData: DataTable, newY: [String], searchIn: DataTable? = nil, maxDepth: Int = 2, minSize: Int? = nil,
                                            numSignFlips: Int = 199, confLevel: Double = 0.95, seed: Int32? = nil, plot: Bool = true,
                                            run: RunOptions = RunOptions()) throws -> ModelCheck {
        var c = CheckCall()
        c.newData = newData
        c.newY = .labels(newY)
        c.searchIn = searchIn
        c.options.max_depth = Int32(clamping: maxDepth)
        if let minSize { c.options.min_size = Int32(clamping: minSize) }
        c.options.num_sign_flips = Int32(clamping: numSignFlips)
        c.options.conf_level = confLevel
        c.seed = seed
        return try c.run(bart_check_systematic_error_regions, self, nil, plot: plot, run)
    }

    /// R's `check_extrapolation()`: which rows of new data are so unlike the training data that their predictions are extrapolations. Of regressions, classifications,
    /// ordinal and multiclass models.
    /// - Parameters:
    ///   - training: the data the model was fitted to, as for the fit; a loaded model is refused
    ///   - newData: the rows to check
    ///   - plot: whether the result has the figure
    ///   - run: the number of threads and the flag that stops the call; this check has no progress to tell
    public func checkExtrapolation(training: DataTable?, newData: DataTable?, plot: Bool = true, run: RunOptions = RunOptions()) throws -> ModelCheck {
        var c = CheckCall()
        c.newData = newData
        return try c.run({ type, model, training, options, threads, _, _, results in
            bart_check_extrapolation(type, model, training, options, threads, results)
        }, self, training, plot: plot, run)
    }
}
