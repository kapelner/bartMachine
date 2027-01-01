import CBart
import Foundation

/// The kinds of model that a model file can hold, with the engine's codes.
public enum ModelKind: Int32, Sendable, CaseIterable {
    /// ``BartModel``, for a numeric response.
    case regression = 1
    /// ``BartModel``, for two classes.
    case classification = 2
    /// ``WrapperModel``: causal effects of a binary treatment (R's `bart_machine_causal()`).
    case causal = 10
    /// ``WrapperModel``: survival (R's `bart_machine_survival()`).
    case survival = 11
    /// ``WrapperModel``: competing risks (R's `bart_machine_competing_risks()`).
    case competingRisks = 12
    /// ``WrapperModel``: recurrent events (R's `bart_machine_recurrent()`).
    case recurrent = 13
    /// ``WrapperModel``: a hurdle model of a response with many zeros (R's `bart_machine_hurdle()`).
    case hurdle = 14
    /// ``WrapperModel``: Poisson or negative binomial regression of counts (R's `bart_machine_count()`).
    case count = 15
    /// ``MulticlassModel``: K - 1 sequential binary probit models.
    case multiclassSequential = 20
    /// ``MulticlassModel``: the multinomial probit with independent utilities (R's default).
    case multiclassProbitIndependent = 21
    /// ``MulticlassModel``: the multinomial probit with correlated utilities.
    case multiclassProbit = 22
    /// ``MulticlassModel``: multinomial logistic regression (Murray 2021).
    case multiclassLogit = 23
    /// ``ExtendedModel`` with covariates that enter linearly.
    case linearPart = 30
    /// ``ExtendedModel`` with random intercepts of groups.
    case randomIntercepts = 31
    /// ``ExtendedModel`` of an ordinal response.
    case ordinal = 32
    /// ``ExtendedModel`` whose noise depends on the predictors.
    case heteroskedastic = 33
    /// ``BcfModel``: a Bayesian causal forest (R's `bart_machine_bcf()`).
    case bcf = 34
    /// ``ExtendedModel`` of censored responses.
    case censored = 35
    /// ``ExtendedModel`` of the logarithm of the response (``BartOptions/responseTransform``), with any of the other parts but censoring.
    case logResponse = 36
    /// ``ExtendedModel`` of a quantile of the response (``BartOptions/quantile``), with a linear part, random intercepts, both or none.
    case quantile = 37
    /// ``ExtendedModel`` with nonparametric errors (``BartOptions/nonparametricErrors``), with covariates that enter linearly or without.
    case nonparametricErrors = 38

    /// The engine's name of the kind, which is R's, such as `competing_risks`.
    public var label: String { String(cString: bart_kind_name(rawValue)) }

    static func of(_ code: Int32) throws -> ModelKind {
        guard let kind = ModelKind(rawValue: code) else {
            throw BartError.invalidArgument("the model is of kind \(code) (\(String(cString: bart_kind_name(code)))), which this version of the package does not know")
        }
        return kind
    }
}

/// The settings of a ``WrapperModel`` besides those of its fits (``BartOptions``). The defaults are the engine's; the engine checks the settings
/// when a model is built. Each setting is for some kinds only and is ignored by the others.
public struct WrapperOptions: Sendable {
    /// How the propensity score of a causal model is used.
    public enum Propensity: Int32, Sendable {
        /// Not at all.
        case none = 0
        /// Estimated by a BART model of the treatment, and added to the covariates of the outcome model (the default).
        case estimated = 1
        /// Given (``WrapperOptions/propensityScores``), and added to the covariates of the outcome model.
        case given = 2
    }

    /// The rule that flags units without overlap (R's `overlap_rule`).
    public enum OverlapRule: Int32, Sendable {
        /// By the posterior standard deviations (`"sd"`).
        case sd = 0
        /// By a chi-squared test (`"chisq"`).
        case chisq = 1
    }

    /// The distribution of the counts of `Bart.bartMachineCount` (R's `family`).
    public enum CountFamily: Int32, Sendable {
        /// Poisson (`"poisson"`, the default).
        case poisson = 0
        /// Negative binomial, for counts that vary more: the variance is mean + mean^2 / kappa (`"negative_binomial"`).
        case negativeBinomial = 1
    }

    /// The probability of the intervals computed when the model is built (R's `conf_level`); predictions take their own.
    public var confLevel: Double
    /// Prior weights of the columns that the model adds to the covariates, with ``BartOptions/covPriorVec`` for those of the data: causal
    /// `treatment` and, with a propensity score, `propensity_score`; survival and competing risks `time`; recurrent events `time`, `num_previous`,
    /// `time_since`; hurdle none. Interaction groups may name these columns too.
    public var addedWeights: [Double]?
    /// Causal effects: whether the response is 0/1 and the effects are differences of probabilities.
    public var binary: Bool
    /// Causal effects: how the propensity score is used. Setting ``propensityScores`` sets ``Propensity/given``.
    public var propensity: Propensity
    /// Causal effects: the propensity score of every row.
    public var propensityScores: [Double]? {
        didSet {
            if propensityScores != nil {
                propensity = .given
            }
        }
    }
    /// Causal effects: the rule that flags units without overlap.
    public var overlapRule: OverlapRule
    /// Causal effects: the cutoff of the rule; `nil` for that of the rule.
    public var overlapCut: Double?
    /// Causal effects: whether the flagged units are left out of the average effects.
    public var excludeFlagged: Bool
    /// Causal effects: for display, the level of a binary response that is coded 1.
    public var eventLevel: String?
    /// Survival, competing risks and recurrent events: the number of points of the grid of times; 0 for every distinct time.
    public var numTimePoints: Int
    /// Hurdle: whether the positive part is modelled on the log scale.
    public var logTransform: Bool
    /// Counts: their distribution.
    public var family: CountFamily
    /// Counts: a positive number per row, the time or the population that its count is of, which multiplies its mean; `nil`: 1 each.
    public var exposure: [Double]?
    /// Counts: the prior standard deviation of the logarithm of the rate; `nil`: from the counts and `k`.
    public var priorSd: Double?
    /// Negative binomial counts: the prior of the dispersion, kappa / (1 + kappa) ~ Beta(a, b).
    public var dispersionPrior: (Double, Double)
    /// Causal effects: the sparse prior for the covariates, in both models, but not for the treatment and the propensity score, which have the fixed share 1 / (number of covariates + 2) of the splits each.
    /// For observational studies with a numeric response and many covariates of which few are expected to matter; it cannot be combined with `sparse = false` or ``addedWeights``.
    public var sparseCovariatesOnly: Bool

    /// The engine's defaults.
    public init() {
        var w = bart_wrapper_options()
        bart_wrapper_options_default(&w, MemoryLayout<bart_wrapper_options>.size)
        confLevel = w.conf_level
        addedWeights = nil
        binary = w.binary != 0
        propensity = Propensity(rawValue: w.propensity) ?? .estimated
        propensityScores = nil
        overlapRule = OverlapRule(rawValue: w.overlap_chisq) ?? .sd
        overlapCut = w.overlap_cut.isNaN ? nil : w.overlap_cut
        excludeFlagged = w.exclude_flagged != 0
        eventLevel = nil
        numTimePoints = Int(w.num_time_points)
        logTransform = w.log_transform != 0
        family = CountFamily(rawValue: w.negative_binomial) ?? .poisson
        exposure = nil
        priorSd = w.prior_sd.isNaN ? nil : w.prior_sd
        dispersionPrior = (w.dispersion_prior.0, w.dispersion_prior.1)
        sparseCovariatesOnly = w.sparse_covariates_only != 0
    }

    /// Makes the struct for a call. `propensity` may be given as a raw code, to test the engine's check.
    func withCOptions<R>(propensityCode: Int32? = nil, _ body: (UnsafePointer<bart_wrapper_options>) throws -> R) throws -> R {
        var w = bart_wrapper_options()
        bart_wrapper_options_default(&w, MemoryLayout<bart_wrapper_options>.size)
        w.conf_level = confLevel
        w.binary = binary ? 1 : 0
        w.propensity = propensityCode ?? propensity.rawValue
        w.overlap_chisq = overlapRule.rawValue
        w.overlap_cut = overlapCut ?? .nan
        w.exclude_flagged = excludeFlagged ? 1 : 0
        guard let points = Int32(exactly: numTimePoints) else { throw BartError.invalidArgument("numTimePoints is too large") }
        w.num_time_points = points
        w.log_transform = logTransform ? 1 : 0
        w.negative_binomial = family.rawValue
        w.prior_sd = priorSd ?? .nan
        w.dispersion_prior = dispersionPrior
        w.sparse_covariates_only = sparseCovariatesOnly ? 1 : 0
        let weights = (addedWeights ?? []) + [0], scores = (propensityScores ?? []) + [0], exposures = (exposure ?? []) + [0]
        let hasWeights = addedWeights != nil, hasScores = propensityScores != nil, hasExposure = exposure != nil
        let numWeights = Int32(addedWeights?.count ?? 0)
        let level = eventLevel.map { strdup($0) }
        defer { level.map { free($0) } }
        return try weights.withUnsafeBufferPointer { a in
            try scores.withUnsafeBufferPointer { p in
                w.added_weights = hasWeights ? a.baseAddress : nil
                w.num_added_weights = numWeights
                w.propensity_scores = hasScores ? p.baseAddress : nil
                w.event_level = level.map { UnsafePointer($0!) }
                return try exposures.withUnsafeBufferPointer { e in
                    w.exposure = hasExposure ? e.baseAddress : nil
                    return try withUnsafePointer(to: &w, body)
                }
            }
        }
    }
}

/// One array of results of a ``WrapperModel``.
public struct NamedArray: Sendable, Equatable {
    /// Its name, R's where R has one.
    public let name: String
    /// Its dimensions: one for a vector, rows and columns for a matrix.
    public let dims: [Int]
    /// Its numbers, column by column for a matrix.
    public let values: [Double]

    /// The array as a matrix, if it has two dimensions.
    public var matrix: Matrix? {
        dims.count == 2 ? Matrix(rowCount: dims[0], columnCount: dims[1], values: values) : nil
    }
}

/// Named arrays of numbers, the results of a ``WrapperModel``, of ``BartModel/extractRawNodeData(training:g:)``, of convergence diagnostics and of a
/// ``CvFit``, copied from the engine once, in its order. The names are R's where R has them; every name and its meaning is listed in `bindings/c/bart.h` at
/// `bart_wrapper_summary()` and the functions after it.
public struct Results: Sendable, RandomAccessCollection {
    /// The arrays, in the engine's order.
    public let arrays: [NamedArray]

    /// Copies the engine's results and frees them.
    init(taking results: OpaquePointer) {
        defer { bart_results_free(results) }
        self.init(copying: results)
    }

    /// Copies the engine's results, and leaves them.
    init(copying results: OpaquePointer) {
        arrays = (0..<bart_results_count(results)).map { i in
            let length = Int(bart_results_length(results, i))
            let values = length == 0 ? [] : Array(UnsafeBufferPointer(start: bart_results_values(results, i), count: length))
            return NamedArray(name: String(cString: bart_results_name(results, i)),
                              dims: (0..<bart_results_num_dims(results, i)).map { Int(bart_results_dim(results, i, $0)) }, values: values)
        }
    }

    init(arrays: [NamedArray]) { self.arrays = arrays }

    /// The same results with `by` added to every number of the arrays of these names (NaN stays NaN): converts the engine's numbers from 1.
    func shifting(_ names: Set<String>, by: Double) -> Results {
        Results(arrays: arrays.map { names.contains($0.name) ? NamedArray(name: $0.name, dims: $0.dims, values: $0.values.map { $0 + by }) : $0 })
    }

    public var startIndex: Int { arrays.startIndex }
    public var endIndex: Int { arrays.endIndex }
    public subscript(position: Int) -> NamedArray { arrays[position] }

    /// The names, in the engine's order.
    public var names: [String] { arrays.map(\.name) }

    /// The array of a name, or `nil`.
    public subscript(name: String) -> NamedArray? { arrays.first { $0.name == name } }

    private func array(_ name: String) throws -> NamedArray {
        guard let found = self[name] else {
            throw BartError.invalidArgument("the results have no \"\(name)\"; they have \(names.joined(separator: ", "))")
        }
        return found
    }

    /// The numbers of an array, column by column for a matrix.
    public func vector(_ name: String) throws -> [Double] { try array(name).values }

    /// The numbers of an array of whole numbers.
    func integers(_ name: String) throws -> [Int] { try vector(name).map { Int($0) } }

    /// An array of two dimensions as a matrix.
    public func matrix(_ name: String) throws -> Matrix {
        guard let m = try array(name).matrix else { throw BartError.invalidArgument("\"\(name)\" is not a matrix") }
        return m
    }

    /// The one number of an array of length 1.
    public func scalar(_ name: String) throws -> Double {
        let values = try array(name).values
        guard values.count == 1 else { throw BartError.invalidArgument("\"\(name)\" has \(values.count) numbers, not one") }
        return values[0]
    }
}

/// A model of any kind that a model file holds: what ``Bart/bartMachineLoad(contentsOf:)`` returns.
public enum SavedModel {
    /// Regression or classification.
    case bart(BartModel)
    /// One of the models built on the fits.
    case wrapper(WrapperModel)
    /// Three or more classes.
    case multiclass(MulticlassModel)
    /// More than trees: a linear part, random intercepts, censored or ordinal responses, heteroskedastic noise, nonparametric errors.
    case extended(ExtendedModel)
    /// A Bayesian causal forest.
    case bcf(BcfModel)

    /// Which kind of model it is.
    public var kind: ModelKind {
        switch self {
        case .bart(let model): return model.kind
        case .wrapper(let model): return model.kind
        case .multiclass(let model): return model.kind
        case .extended(let model): return model.kind
        case .bcf(let model): return model.kind
        }
    }
}

/// A model built on BART fits, as R's `bart_machine_causal()`, `bart_machine_survival()`, `bart_machine_competing_risks()`,
/// `bart_machine_recurrent()`, `bart_machine_hurdle()` and `bart_machine_count()`: one class for the six kinds (``kind``), whose methods for another kind throw
/// ``BartError/invalidArgument(_:)`` with the engine's message. Several threads and tasks can use it at once.
///
/// Results are ``Results``: named arrays, with R's names. ``summaryValues()`` is what R's `print()` and `$estimates` show, ``fitResults()`` what only
/// fitting gives (none after loading). The model is saved as version 3 of the model file, which R's `bart_machine_load()` reads;
/// ``Bart/bartMachineLoad(contentsOf:)`` reads any file. Its memory is the engine's and is freed with the object. A `confLevel` of `nil` is that of the model
/// (``confLevel``).
public final class WrapperModel: @unchecked Sendable {
    let model: OpaquePointer

    /// Which kind of model it is: one of the kinds from ``ModelKind/causal`` on.
    public let kind: ModelKind
    /// Whether the fits allow missing values (``BartOptions/useMissingData``).
    public let useMissingData: Bool
    /// The number of posterior draws of every fit.
    public let numDraws: Int
    /// The roles of the forests: `outcome`, `propensity`; `event_1`, ...; `intensity`; `zero`, `positive`.
    public let roles: [String]
    /// The number of trees of the forest of every role, in the order of ``roles``.
    public let numTrees: [Int]
    /// The features of the covariates' model matrix, as ``BartModel/featureNames``.
    public let featureNames: [String]
    /// The columns of the covariates that the model was built with, which new data need too.
    public let trainingColumns: [TrainingColumn]
    /// The level of a binary response coded 1, if it was given (``WrapperOptions/eventLevel``).
    public let eventLevel: String?
    /// The probability of the intervals computed when the model was built, and the default of its predictions (R's `conf_level`).
    public private(set) var confLevel: Double = 0

    /// Takes over the engine's model.
    init(_ model: OpaquePointer) throws {
        self.model = model
        guard let kind = ModelKind(rawValue: bart_wrapper_kind(model)) else {
            bart_wrapper_free(model)
            throw BartError.invalidArgument("the model is of a kind that this version of the package does not know")
        }
        self.kind = kind
        useMissingData = bart_wrapper_use_missing_data(model) != 0
        numDraws = Int(bart_wrapper_num_samples(model))
        roles = (0..<bart_wrapper_num_roles(model)).map { String(cString: bart_wrapper_role(model, $0)) }
        numTrees = (0..<bart_wrapper_num_roles(model)).map { Int(bart_wrapper_num_trees(model, $0)) }
        featureNames = (0..<bart_wrapper_num_features(model)).map { String(cString: bart_wrapper_feature_name(model, $0)) }
        trainingColumns = (0..<bart_wrapper_num_columns(model)).map { j in
            TrainingColumn(name: String(cString: bart_wrapper_column_name(model, j)),
                           levels: (0..<bart_wrapper_column_num_levels(model, j)).map { String(cString: bart_wrapper_column_level(model, j, $0)) })
        }
        eventLevel = bart_wrapper_event_level(model).map { String(cString: $0) }
        confLevel = try summaryValues().scalar("conf_level")
    }

    deinit {
        bart_wrapper_free(model)
    }

    /// A model that was fitted here, not loaded: warns of a covariate that has another name in the trees.
    static func fitted(_ model: OpaquePointer) throws -> WrapperModel {
        let fitted = try WrapperModel(model)
        try printWarning(true) { bart_wrapper_fit_warning(model, $0, $1) }
        return fitted
    }

    /// What `body` makes of the arguments: the engine's model, or its build in the background.
    fileprivate static func call(_ covariates: DataTable, count: Int, _ options: BartOptions, _ wrapperOptions: WrapperOptions, _ run: RunOptions,
                                 added: [String], propensityCode: Int32? = nil,
                                 _ body: (OpaquePointer, UnsafePointer<bart_options>, UnsafePointer<bart_wrapper_options>, bart_progress?,
                                          UnsafeMutableRawPointer?, inout OpaquePointer?) -> bart_status) throws -> OpaquePointer {
        try run.refuseTreeIllustrations("the models built on the fits")
        guard count == covariates.rowCount else {
            throw BartError.invalidArgument("the response has \(count) values, the covariates \(covariates.rowCount) rows")
        }
        var out: OpaquePointer?
        try covariates.withTable { table in
            try options.withCOptions(for: covariates, classification: false, added: added) { o in
                try wrapperOptions.withCOptions(propensityCode: propensityCode) { w in
                    try run.run { progress, user in try check(body(table, o, w, progress, user, &out)) }
                }
            }
        }
        return out!
    }

    /// The offsets from 0 and all times, as the engine wants them; never empty, so that there is an address.
    fileprivate static func histories(_ eventTimes: [[Double]]) throws -> ([Int32], [Double]) {
        var offsets: [Int32] = [0]
        for history in eventTimes {
            guard let next = Int32(exactly: Int(offsets.last!) + history.count) else { throw BartError.invalidArgument("too many events") }
            offsets.append(next)
        }
        return (offsets, eventTimes.flatMap { $0 } + [0])
    }

    /// Reads a model built on the fits that this or any other package of bartMachine's engine, or R's `bart_machine_save()`, saved.
    /// ``Bart/bartMachineLoad(contentsOf:)`` reads any kind.
    public convenience init(contentsOf url: URL) throws {
        try self.init(serialized: Data(contentsOf: url))
    }

    /// Reads a model from the bytes that ``serialized()`` gives.
    public convenience init(serialized data: Data) throws {
        var model: OpaquePointer?
        var none: UInt8 = 0
        try data.withUnsafeBytes { bytes in
            let first = bytes.bindMemory(to: UInt8.self).baseAddress
            try withUnsafePointer(to: &none) { try check(bart_wrapper_deserialize(first ?? $0, data.count, &model)) }
        }
        try self.init(model!)
    }

    /// Saves the model (version 3 of the model file), which the packages of every language and R read. The training data are not kept.
    public func bartMachineSave(to url: URL) throws {
        try serialized().write(to: url)
    }

    /// The content of the file that ``bartMachineSave(to:)`` writes.
    public func serialized() throws -> Data {
        var size = 0
        try check(bart_wrapper_serialize(model, nil, &size))
        var bytes = [UInt8](repeating: 0, count: max(1, size))
        try check(bart_wrapper_serialize(model, &bytes, &size))
        return Data(bytes.prefix(size))
    }

    /// The number of trees of the forest of a role, one of ``roles``.
    public func numTrees(role: String) throws -> Int {
        guard let at = roles.firstIndex(of: role) else {
            throw BartError.invalidArgument("the model has no forest \"\(role)\"; it has \(roles.joined(separator: ", "))")
        }
        return numTrees[at]
    }

    private func take(_ call: (inout OpaquePointer?) -> bart_status) throws -> Results {
        var results: OpaquePointer?
        try check(call(&results))
        // record_time: the C interface gives the position in the grid from 1; Swift indexes from 0
        return Results(taking: results!).shifting(["record_time"], by: -1)
    }

    private func take(_ covariates: DataTable, stop: StopFlag?, _ call: (OpaquePointer, inout OpaquePointer?) -> bart_status) throws -> Results {
        var results: OpaquePointer?
        try covariates.withTable { table in
            try RunOptions(threads: 1, stop: stop).run { _, _ in try check(call(table, &results)) }
        }
        return Results(taking: results!).shifting(["record_time"], by: -1)
    }

    private func warnOfNewData(_ covariates: DataTable, _ verbose: Bool) throws {
        guard verbose else { return }
        try covariates.withTable { table in try printWarning(true) { bart_wrapper_new_data_warning(model, table, $0, $1) } }
    }

    private static func threadCount(_ threads: Int?) throws -> Int32 {
        try RunOptions(threads: threads).threadCount()
    }

    /// What the model holds besides its forests: what R's `print()` and `$estimates` show. Causal effects: `estimates` (3 x 4: ATE, ATT, ATC by
    /// mean, sd, lower, upper), `ate_draws`, `att_draws`, `atc_draws`, the counts and the settings; survival, competing risks and recurrent
    /// events: `times`, the counts; hurdle: the counts and the settings; counts: `base_rate` (the overall rate), `prior_sd` (as used), `negative_binomial` (0 or 1),
    /// `dispersion` (the draws of kappa, none for Poisson) and, negative binomial, `dispersion_mean`, `dispersion_lower`, `dispersion_upper`. Every kind has `conf_level`.
    public func summaryValues() throws -> Results {
        try take { bart_wrapper_summary(model, &$0) }
    }

    /// The text R's `print()` shows for the model (and `summary()` for a causal one), line for line, ending in a newline. ``summaryValues()`` gives the
    /// numbers and ``description`` one line.
    public func summary() throws -> String {
        try textOf { bart_wrapper_summary_text(model, $0, $1) }
    }

    /// What only fitting gives, at the training rows: causal `cate_draws`, `cate_mean`, ... and `flagged`; survival and the others the
    /// person-time records (`record_subject`, from 0, `record_time`, the position in the grid `times` of ``summaryValues()``, from 0,
    /// `record_y`, ...). None after loading, and none for a hurdle model. Negative binomial counts: `dispersion_trace`, kappa in every iteration of
    /// every chain.
    public func fitResults() throws -> Results {
        try take { bart_wrapper_fit_results(model, &$0) }
    }

    /// Causal effects at new rows: `cate_draws` (rows x draws), `cate_mean`, `cate_sd`, `cate_lower`, `cate_upper`, `mu_0`, `mu_1`, `sd_0`,
    /// `sd_1`.
    /// - Parameters:
    ///   - covariates: new rows
    ///   - newPropensity: their propensity scores if the model was given scores, else `nil`
    ///   - confLevel: the probability of the intervals; `nil` for the model's ``confLevel``
    ///   - threads: the most threads the engine uses; `nil`: one per processor
    ///   - stop: stops the call from elsewhere
    ///   - verbose: whether to print to the standard error R's warning about columns and levels that the training data did not have
    public func predictCausal(_ covariates: DataTable, newPropensity: [Double]? = nil, confLevel: Double? = nil, threads: Int? = nil,
                              stop: StopFlag? = nil, verbose: Bool = false) throws -> Results {
        try warnOfNewData(covariates, verbose)
        let n = try Self.threadCount(threads), level = confLevel ?? self.confLevel
        let scores = (newPropensity ?? []) + [0], given = newPropensity != nil
        return try scores.withUnsafeBufferPointer { s in
            try take(covariates, stop: stop) { bart_wrapper_causal_effects(model, $0, given ? s.baseAddress : nil, level, n, &$1) }
        }
    }

    /// Survival and competing risks: the curves at new rows on the grid of times, the restricted mean survival time (RMST) and the median
    /// survival time (infinite where the curve does not reach 1/2), and their averages over the rows, as R's `predict()`: `times`,
    /// `survival_mean` (times x rows), ..., `rmst_mean`, ... (names in `bart.h`).
    /// - Parameters:
    ///   - covariates: new rows
    ///   - rmstHorizon: the end of the RMST; `nil` for the last time of the grid
    ///   - confLevel: the probability of the intervals; `nil` for the model's ``confLevel``
    ///   - threads: the most threads the engine uses; `nil`: one per processor
    ///   - stop: stops the call from elsewhere
    ///   - verbose: whether to print to the standard error R's warning about columns and levels that the training data did not have
    public func predictSurvival(_ covariates: DataTable, rmstHorizon: Double? = nil, confLevel: Double? = nil, threads: Int? = nil,
                            stop: StopFlag? = nil, verbose: Bool = false) throws -> Results {
        try warnOfNewData(covariates, verbose)
        let n = try Self.threadCount(threads), level = confLevel ?? self.confLevel
        return try take(covariates, stop: stop) { bart_wrapper_event_curves(model, $0, rmstHorizon ?? .nan, level, n, &$1) }
    }

    /// Survival and competing risks: the ratio of the average hazards of an event over two sets of rows at every time of the grid, and of their
    /// sums (last): `mean`, `median`, `lower`, `upper` (R's `bart_machine_hazard_ratio()`).
    /// - Parameters:
    ///   - newData1: the rows of the numerator
    ///   - newData0: the rows of the denominator
    ///   - event: the type of event, from 1
    ///   - confLevel: the probability of the intervals; `nil` for the model's ``confLevel``
    ///   - threads: the most threads the engine uses; `nil`: one per processor
    ///   - stop: stops the call from elsewhere
    ///   - verbose: whether to print to the standard error R's warning about columns and levels that the training data did not have
    public func bartMachineHazardRatio(_ newData1: DataTable, _ newData0: DataTable, event: Int = 1, confLevel: Double? = nil, threads: Int? = nil,
                            stop: StopFlag? = nil, verbose: Bool = false) throws -> Results {
        try warnOfNewData(newData1, verbose)
        try warnOfNewData(newData0, verbose)
        let n = try Self.threadCount(threads), level = confLevel ?? self.confLevel, code = Int32(clamping: event)
        return try newData0.withTable { second in
            try take(newData1, stop: stop) { bart_wrapper_hazard_ratio(model, $0, second, code, level, n, &$1) }
        }
    }

    /// Recurrent events: the intensity and the expected number of events of new subjects with their histories: the records (`record_*`;
    /// `record_subject` and `record_time`, the position in the grid `times` of ``summaryValues()``, from 0),
    /// `intensity_mean`, ..., `cumulative_mean`, ... per record, `expected_draws` (subjects x draws), `expected_mean`, ... per subject.
    /// - Parameters:
    ///   - covariates: a row per subject
    ///   - eventTimes: the times of the events of every subject, as for fitting
    ///   - endTime: the end of the observation of every subject
    ///   - confLevel: the probability of the intervals; `nil` for the model's ``confLevel``
    ///   - threads: the most threads the engine uses; `nil`: one per processor
    ///   - stop: stops the call from elsewhere
    ///   - verbose: whether to print to the standard error R's warning about columns and levels that the training data did not have
    public func predictRecurrent(_ covariates: DataTable, eventTimes: [[Double]], endTime: [Double], confLevel: Double? = nil, threads: Int? = nil,
                          stop: StopFlag? = nil, verbose: Bool = false) throws -> Results {
        try warnOfNewData(covariates, verbose)
        guard eventTimes.count == covariates.rowCount, endTime.count == covariates.rowCount else {
            throw BartError.invalidArgument("there must be a history and an end time per row of the covariates")
        }
        let n = try Self.threadCount(threads), level = confLevel ?? self.confLevel
        let (offsets, flat) = try Self.histories(eventTimes)
        return try take(covariates, stop: stop) { bart_wrapper_recurrent(model, $0, offsets, flat, endTime, level, n, &$1) }
    }

    /// Hurdle: the expected response at new rows (`mean`, `sd`, `lower`, `upper`), the predictive interval (`pi_lower`, `pi_upper`), `prob_zero`,
    /// `positive_mean`, and with `keepDraws` `mean_draws` and `predictive_draws` (rows x draws).
    /// - Parameters:
    ///   - covariates: new rows
    ///   - confLevel: the probability of the intervals; `nil` for the model's ``confLevel``
    ///   - seed: the seed of the predictive draws; `nil` for the model's (a fresh one if it has none)
    ///   - keepDraws: whether to return the draws
    ///   - threads: the most threads the engine uses; `nil`: one per processor
    ///   - stop: stops the call from elsewhere
    ///   - verbose: whether to print to the standard error R's warning about columns and levels that the training data did not have
    public func predictHurdle(_ covariates: DataTable, confLevel: Double? = nil, seed: Int32? = nil, keepDraws: Bool = false, threads: Int? = nil,
                       stop: StopFlag? = nil, verbose: Bool = false) throws -> Results {
        try warnOfNewData(covariates, verbose)
        let n = try Self.threadCount(threads), level = confLevel ?? self.confLevel
        var given = seed ?? 0
        let hasSeed = seed != nil
        return try withUnsafePointer(to: &given) { s in
            try take(covariates, stop: stop) { bart_wrapper_hurdle(model, $0, level, hasSeed ? s : nil, keepDraws ? 1 : 0, n, &$1) }
        }
    }

    /// Counts: the expected count at new rows (`mean`, `sd`, `lower`, `upper`), the prediction interval of a new count (`pi_lower`, `pi_upper`: whole numbers, from its
    /// exact predictive distribution, so it covers at least `confLevel`), the probability that it is 0 (`prob_zero`), and with `keepDraws` `mean_draws` (rows x draws).
    /// - Parameters:
    ///   - covariates: new rows
    ///   - exposure: a positive number per row, or one for all; `nil` for 1 each: the expected count is then the rate
    ///   - confLevel: the probability of the intervals; `nil` for the model's ``confLevel``
    ///   - keepDraws: whether to return the draws
    ///   - threads: the most threads the engine uses; `nil`: one per processor
    ///   - stop: stops the call from elsewhere
    ///   - verbose: whether to print to the standard error R's warning about columns and levels that the training data did not have
    public func predictCount(_ covariates: DataTable, exposure: [Double]? = nil, confLevel: Double? = nil, keepDraws: Bool = false, threads: Int? = nil,
                             stop: StopFlag? = nil, verbose: Bool = false) throws -> Results {
        let each = exposure.map { $0.count == 1 ? [Double](repeating: $0[0], count: covariates.rowCount) : $0 }
        guard each == nil || each!.count == covariates.rowCount else {
            throw BartError.invalidArgument("the exposure has \(each!.count) values, the covariates \(covariates.rowCount) rows")
        }
        try warnOfNewData(covariates, verbose)
        let n = try Self.threadCount(threads), level = confLevel ?? self.confLevel
        return try (each ?? [0]).withUnsafeBufferPointer { e in
            try take(covariates, stop: stop) { bart_wrapper_count(model, $0, each == nil ? nil : e.baseAddress, level, keepDraws ? 1 : 0, n, &$1) }
        }
    }
}

/// The text that `call` writes into a buffer after giving its size, with the null at its end
func textOf(_ call: (UnsafeMutablePointer<CChar>?, UnsafeMutablePointer<Int>) -> bart_status) throws -> String {
    var size = 0
    try check(call(nil, &size))
    var text = [CChar](repeating: 0, count: max(1, size))
    try check(call(&text, &size))
    return String(cString: text)
}

extension WrapperModel: CustomStringConvertible {
    /// The kind, the forests and the size.
    public var description: String {
        "WrapperModel(\(kind.label), forests \(roles.joined(separator: ", ")), \(numDraws) draws, \(featureNames.count) features)"
    }
}

extension Bart {
    /// Causal effects of a binary treatment on a response (R's `bart_machine_causal()`): BART models of the outcome and, by default, of the
    /// propensity score; the conditional effect of every row (CATE) and the average effects ATE, ATT and ATC.
    /// - Parameters:
    ///   - covariates: the covariates
    ///   - treatment: 0 or 1 per row
    ///   - y: the response
    ///   - options: the settings of the fits; classification is not one of them, and ``BartOptions/sparse`` is `false` here unless it is given
    ///   - wrapperOptions: the settings of the model
    ///   - run: the number of threads, the progress function and the flag that stops the call
    public static func bartMachineCausal(_ covariates: DataTable, treatment: [Double], y: [Double], options: BartOptions = BartOptions(),
                                 wrapperOptions: WrapperOptions = WrapperOptions(), run: RunOptions = RunOptions()) throws -> WrapperModel {
        try bartMachineCausal(covariates, treatment: treatment, y: y, options: options, wrapperOptions: wrapperOptions, run: run, propensityCode: nil)
    }

    /// The same with the propensity mode as a raw code, to test the engine's check.
    static func bartMachineCausal(_ covariates: DataTable, treatment: [Double], y: [Double], options: BartOptions, wrapperOptions: WrapperOptions,
                          run: RunOptions, propensityCode: Int32?) throws -> WrapperModel {
        try WrapperModel.fitted(causal(covariates, treatment, y, options, wrapperOptions, run, propensityCode: propensityCode, inBackground: false))
    }

    /// The engine's model or, in the background, its build; so also the functions like this one for the other kinds.
    static func causal(_ covariates: DataTable, _ treatment: [Double], _ y: [Double], _ options: BartOptions, _ wrapperOptions: WrapperOptions, _ run: RunOptions,
                       propensityCode: Int32? = nil, inBackground: Bool) throws -> OpaquePointer {
        guard treatment.count == y.count else {
            throw BartError.invalidArgument("the treatment has \(treatment.count) values, the response \(y.count)")
        }
        let added = wrapperOptions.propensity == .none ? ["treatment"] : ["treatment", "propensity_score"]
        let threads = try run.threadCount()
        return try WrapperModel.call(covariates, count: y.count, options, wrapperOptions, run, added: added, propensityCode: propensityCode) { table, o, w, progress, user, out in
            inBackground ? bart_fit_causal_start(table, treatment, y, o, w, threads, &out) : bart_fit_causal(table, treatment, y, o, w, threads, progress, user, &out)
        }
    }

    /// Survival (R's `bart_machine_survival()`): a discrete-time BART model of the hazard on a grid of times.
    /// - Parameters:
    ///   - covariates: the covariates
    ///   - time: the positive time of every row
    ///   - event: 1 for an event, 0 for censoring, per row
    ///   - options: the settings of the fit
    ///   - wrapperOptions: the settings of the model, such as ``WrapperOptions/numTimePoints``
    ///   - run: the number of threads, the progress function and the flag that stops the call
    public static func bartMachineSurvival(_ covariates: DataTable, time: [Double], event: [Int], options: BartOptions = BartOptions(),
                                   wrapperOptions: WrapperOptions = WrapperOptions(), run: RunOptions = RunOptions()) throws -> WrapperModel {
        try WrapperModel.fitted(survival(covariates, time, event, options, wrapperOptions, run, inBackground: false))
    }

    static func survival(_ covariates: DataTable, _ time: [Double], _ event: [Int], _ options: BartOptions, _ wrapperOptions: WrapperOptions, _ run: RunOptions,
                         inBackground: Bool) throws -> OpaquePointer {
        guard event.allSatisfy({ $0 == 0 || $0 == 1 }) else {
            throw BartError.invalidArgument("the events of survival are 0 (censored) or 1; use bartMachineCompetingRisks() for more types")
        }
        return try events(covariates, time, event, options, wrapperOptions, run, inBackground: inBackground)
    }

    /// Competing risks (R's `bart_machine_competing_risks()`): a discrete-time BART model of the cause-specific hazards on a grid of times.
    /// - Parameters:
    ///   - covariates: the covariates
    ///   - time: the positive time of every row
    ///   - event: the type of event, 1, 2, ..., or 0 for censoring, per row; at least two types
    ///   - options: the settings of the fits
    ///   - wrapperOptions: the settings of the model, such as ``WrapperOptions/numTimePoints``
    ///   - run: the number of threads, the progress function and the flag that stops the call
    public static func bartMachineCompetingRisks(_ covariates: DataTable, time: [Double], event: [Int], options: BartOptions = BartOptions(),
                                         wrapperOptions: WrapperOptions = WrapperOptions(), run: RunOptions = RunOptions()) throws -> WrapperModel {
        try WrapperModel.fitted(competingRisks(covariates, time, event, options, wrapperOptions, run, inBackground: false))
    }

    static func competingRisks(_ covariates: DataTable, _ time: [Double], _ event: [Int], _ options: BartOptions, _ wrapperOptions: WrapperOptions, _ run: RunOptions,
                               inBackground: Bool) throws -> OpaquePointer {
        guard (event.max() ?? 0) >= 2 else {
            throw BartError.invalidArgument("competing risks need at least two types of event (codes 1, 2, ...); use bartMachineSurvival() for one")
        }
        return try events(covariates, time, event, options, wrapperOptions, run, inBackground: inBackground)
    }

    /// Recurrent events (R's `bart_machine_recurrent()`): a BART model of the intensity of events given the history of each subject.
    /// - Parameters:
    ///   - covariates: the covariates, a row per subject
    ///   - eventTimes: the times of the events of every subject, increasing and not after its end time; empty for none
    ///   - endTime: the end of the observation of every subject
    ///   - options: the settings of the fit
    ///   - wrapperOptions: the settings of the model, such as ``WrapperOptions/numTimePoints``
    ///   - run: the number of threads, the progress function and the flag that stops the call
    public static func bartMachineRecurrent(_ covariates: DataTable, eventTimes: [[Double]], endTime: [Double], options: BartOptions = BartOptions(),
                                    wrapperOptions: WrapperOptions = WrapperOptions(), run: RunOptions = RunOptions()) throws -> WrapperModel {
        try WrapperModel.fitted(recurrent(covariates, eventTimes, endTime, options, wrapperOptions, run, inBackground: false))
    }

    static func recurrent(_ covariates: DataTable, _ eventTimes: [[Double]], _ endTime: [Double], _ options: BartOptions, _ wrapperOptions: WrapperOptions, _ run: RunOptions,
                          inBackground: Bool) throws -> OpaquePointer {
        guard eventTimes.count == endTime.count else {
            throw BartError.invalidArgument("there are \(eventTimes.count) histories and \(endTime.count) end times")
        }
        let (offsets, flat) = try WrapperModel.histories(eventTimes)
        let threads = try run.threadCount()
        return try WrapperModel.call(covariates, count: endTime.count, options, wrapperOptions, run, added: ["time", "num_previous", "time_since"]) {
            table, o, w, progress, user, out in
            inBackground ? bart_fit_recurrent_start(table, offsets, flat, endTime, o, w, threads, &out)
                : bart_fit_recurrent(table, offsets, flat, endTime, o, w, threads, progress, user, &out)
        }
    }

    /// A hurdle model (R's `bart_machine_hurdle()`) of a response that is zero or positive: a BART model of whether it is zero and one of its
    /// positive values.
    /// - Parameters:
    ///   - covariates: the covariates
    ///   - y: the response, not negative, with zeros and at least 5 positive values
    ///   - options: the settings of the fits
    ///   - wrapperOptions: the settings of the model
    ///   - run: the number of threads, the progress function and the flag that stops the call
    public static func bartMachineHurdle(_ covariates: DataTable, y: [Double], options: BartOptions = BartOptions(),
                                 wrapperOptions: WrapperOptions = WrapperOptions(), run: RunOptions = RunOptions()) throws -> WrapperModel {
        try WrapperModel.fitted(hurdle(covariates, y, options, wrapperOptions, run, inBackground: false))
    }

    static func hurdle(_ covariates: DataTable, _ y: [Double], _ options: BartOptions, _ wrapperOptions: WrapperOptions, _ run: RunOptions,
                       inBackground: Bool) throws -> OpaquePointer {
        let threads = try run.threadCount()
        return try WrapperModel.call(covariates, count: y.count, options, wrapperOptions, run, added: []) { table, o, w, progress, user, out in
            inBackground ? bart_fit_hurdle_start(table, y, o, w, threads, &out) : bart_fit_hurdle(table, y, o, w, threads, progress, user, &out)
        }
    }

    /// Poisson or negative binomial regression of counts with log-linear BART (Murray 2021; R's `bart_machine_count()`): the logarithm of the rate is a sum of trees, and
    /// the mean of a row is its exposure times its rate. ``WrapperModel/predictCount(_:exposure:confLevel:keepDraws:threads:stop:verbose:)`` predicts.
    /// - Parameters:
    ///   - covariates: the covariates
    ///   - y: the counts: whole numbers, not negative and not all 0
    ///   - options: the settings of the fit, but a drawn `k` (`sampleK`), `numWarmStart`, `dispersedStarts` and those of the error variance, which a count model does not have
    ///   - wrapperOptions: `family`, `exposure`, `priorSd`, `dispersionPrior` and `confLevel`
    ///   - run: the number of threads, the progress function and the flag that stops the call
    public static func bartMachineCount(_ covariates: DataTable, y: [Double], options: BartOptions = BartOptions(),
                                wrapperOptions: WrapperOptions = WrapperOptions(), run: RunOptions = RunOptions()) throws -> WrapperModel {
        try WrapperModel.fitted(count(covariates, y, options, wrapperOptions, run, inBackground: false))
    }

    static func count(_ covariates: DataTable, _ y: [Double], _ options: BartOptions, _ wrapperOptions: WrapperOptions, _ run: RunOptions,
                      inBackground: Bool) throws -> OpaquePointer {
        if let exposure = wrapperOptions.exposure, exposure.count != covariates.rowCount {
            throw BartError.invalidArgument("the exposure has \(exposure.count) values, the covariates \(covariates.rowCount) rows")
        }
        let threads = try run.threadCount()
        return try WrapperModel.call(covariates, count: y.count, options, wrapperOptions, run, added: []) { table, o, w, progress, user, out in
            inBackground ? bart_fit_count_start(table, y, o, w, threads, &out) : bart_fit_count(table, y, o, w, threads, progress, user, &out)
        }
    }

    private static func events(_ covariates: DataTable, _ time: [Double], _ event: [Int], _ options: BartOptions, _ wrapperOptions: WrapperOptions, _ run: RunOptions,
                               inBackground: Bool) throws -> OpaquePointer {
        guard time.count == event.count else {
            throw BartError.invalidArgument("the times have \(time.count) values, the events \(event.count)")
        }
        let codes = try event.map { e -> Int32 in
            guard let code = Int32(exactly: e) else { throw BartError.invalidArgument("an event code is too large") }
            return code
        }
        let threads = try run.threadCount()
        return try WrapperModel.call(covariates, count: time.count, options, wrapperOptions, run, added: ["time"]) { table, o, w, progress, user, out in
            inBackground ? bart_fit_events_start(table, time, codes, o, w, threads, &out) : bart_fit_events(table, time, codes, o, w, threads, progress, user, &out)
        }
    }
}
