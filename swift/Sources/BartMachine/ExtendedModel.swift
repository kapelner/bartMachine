import CBart
import Foundation

/// What an ``ExtendedModel`` has besides its trees, R's arguments `linear_covariates`, `random_intercepts`, `censored`, `y_upper`, `heteroskedastic` and
/// `ordinal_link` of `bartMachine()`. The parts can be combined, but censoring and heteroskedastic noise need a regression, and the cloglog link takes
/// neither a linear part nor random intercepts. The engine checks them.
public struct ExtendedOptions: Sendable {
    /// The link of an ordinal model.
    public enum OrdinalLink: Int32, Sendable {
        /// The cumulative probit (the default).
        case probit = 0
        /// The cumulative complementary log-log.
        case cloglog = 1
    }

    /// The names of columns of numbers that enter linearly; the trees do not split on them.
    public var linearCovariates: [String] = []
    /// The name of a factor whose levels are groups with random intercepts; the trees do not split on it.
    public var randomIntercepts: String?
    /// A flag per row: whether the response is right censored, only known to be at least the value given. Regression only.
    public var censored: [Bool]?
    /// The upper ends of responses known to lie in an interval, whose lower ends are the response: equal to it where it was observed exactly, infinite where
    /// it is right censored. Regression only.
    public var yUpper: [Double]?
    /// Whether the standard deviation of the noise depends on the predictors, by a forest of its own. Regression only.
    public var heteroskedastic: Bool
    /// The number of trees of the forest of the variance.
    public var numVarianceTrees: Int
    /// How much the standard deviation s(x) of the noise may vary a priori: the prior standard deviation of log s^2(x), from 0.01 to 10 (1.5). With a probability of about
    /// 95% s(x) is a priori within a factor of exp(variancePriorSd) of the prior estimate of sigma: 4.5 for 1.5, 2.1 for 0.75. Heteroskedastic models only.
    public var variancePriorSd: Double
    /// The link of an ordinal model.
    public var ordinalLink: OrdinalLink
    /// The probability above which the confusion matrix of ``ExtendedModel/summary()`` predicts the positive class. Classification only.
    public var probRuleClass: Double

    private static func defaults() -> bart_extended_options {
        var e = bart_extended_options()
        bart_extended_options_default(&e, MemoryLayout<bart_extended_options>.size)
        return e
    }

    /// None of the parts, with the engine's other defaults: enough for an ordinal response.
    public init() {
        let e = Self.defaults()
        heteroskedastic = e.heteroskedastic != 0
        numVarianceTrees = Int(e.num_variance_trees)
        variancePriorSd = e.variance_prior_sd
        ordinalLink = OrdinalLink(rawValue: e.ordinal_link) ?? .probit
        probRuleClass = e.prob_rule
    }

    /// Makes the struct for a call with this response, `nil` if it is not one of a regression.
    func withCOptions<R>(y: [Double]?, rows: Int, _ body: (UnsafePointer<bart_extended_options>) throws -> R) throws -> R {
        var upper = yUpper
        if let censored {
            guard yUpper == nil else { throw BartError.invalidArgument("give censored or yUpper, not both") }
            guard let y else { throw BartError.invalidArgument("censoring needs a regression") }
            guard censored.count == rows, y.count == rows else {
                throw BartError.invalidArgument("censored has \(censored.count) values, the data \(rows) rows")
            }
            upper = zip(y, censored).map { $1 ? .infinity : $0 }
        }
        if let upper, upper.count != rows { throw BartError.invalidArgument("yUpper has \(upper.count) values, the data \(rows) rows") }
        var e = Self.defaults()
        e.heteroskedastic = heteroskedastic ? 1 : 0
        e.num_variance_trees = Int32(clamping: numVarianceTrees)
        e.ordinal_link = ordinalLink.rawValue
        e.prob_rule = probRuleClass
        e.variance_prior_sd = variancePriorSd
        let count = linearCovariates.count, hasGroups = randomIntercepts != nil, hasUpper = upper != nil
        return try withCStrings(linearCovariates + (randomIntercepts.map { [$0] } ?? [])) { names in
            try ((upper ?? []) + [0]).withUnsafeBufferPointer { ends in
                e.linear_covariates = count > 0 ? names : nil
                e.num_linear_covariates = Int32(count)
                e.random_intercepts = hasGroups ? names[count] : nil
                e.y_upper = hasUpper ? ends.baseAddress : nil
                return try withUnsafePointer(to: &e, body)
            }
        }
    }
}

/// A model whose sampler does more than the trees, as R's `bartMachine()` with `linear_covariates`, `random_intercepts`, `censored` or `y_upper`,
/// `heteroskedastic`, `nonparametric_errors`, or an ordered factor of three or more levels as the response: see ``ExtendedOptions``. Several threads and tasks can use it at
/// once; its memory is freed with the object.
///
/// Results are ``Results``, listed in `bindings/c/bart.h` at `bart_extended_predict()` and the functions after it. The model is saved as version 3 of the
/// model file, which R reads.
public final class ExtendedModel: @unchecked Sendable {
    let model: OpaquePointer

    /// Which kind of model it is, the first that applies of quantile, log response, ordinal, with nonparametric errors, heteroskedastic, with random intercepts, with a linear part, censored.
    public let kind: ModelKind
    /// Whether the model is one of two classes; `false` for regression and ordinal models.
    public let isClassification: Bool
    /// Whether responses were censored.
    public let isCensored: Bool
    /// Whether the standard deviation of the noise depends on the predictors.
    public let isHeteroskedastic: Bool
    /// Whether it is a model of the logarithm of the response (``BartOptions/responseTransform``). The predictions, their draws and the intervals are on the
    /// scale of the response; the standard deviation of the noise, the linear part, ``trees()``, the fitted values of ``fitResults()`` and the summary are
    /// on that of its logarithm.
    public let isLogResponse: Bool
    /// The probability of the quantile of the response that the model is of (``BartOptions/quantile``), or `nil`. The predictions, their draws and the credible intervals are then
    /// of that quantile, and the sigma^2 of ``trees()`` is the variance of the working (asymmetric Laplace) errors, not that of the noise.
    public let quantile: Double?
    /// Whether the errors are a Dirichlet-process mixture of normals (``BartOptions/nonparametricErrors``). `mean` of the predictions is then E(y | x), in every draw f(x)
    /// plus the mean of the errors; the prediction intervals are quantiles of the mixture; and the variance of the errors is where sigma^2 is for normal errors.
    public let hasNonparametricErrors: Bool
    /// The number of posterior draws.
    public let numDraws: Int
    /// The labels of an ordinal model from the lowest, or of two classes, that whose probability is predicted first; none for regression.
    public let labels: [String]
    /// The covariates that enter linearly, in the order of the columns of `beta` of ``getLinearPart()``.
    public let linearCovariates: [String]
    /// The column whose levels have random intercepts, or `nil`.
    public let randomIntercepts: String?
    /// The groups, in the order of the columns of `random_intercepts` of ``getLinearPart()``.
    public let groups: [String]

    init(_ model: OpaquePointer) throws {
        self.model = model
        guard let kind = ModelKind(rawValue: bart_extended_kind(model)) else {
            bart_extended_free(model)
            throw BartError.invalidArgument("the model is of a kind that this version of the package does not know")
        }
        self.kind = kind
        isClassification = bart_extended_is_classification(model) != 0
        isCensored = bart_extended_is_censored(model) != 0
        isHeteroskedastic = bart_extended_is_heteroskedastic(model) != 0
        isLogResponse = bart_extended_is_log_response(model) != 0
        let of = bart_extended_quantile(model)
        quantile = of.isNaN ? nil : of
        hasNonparametricErrors = bart_extended_has_nonparametric_errors(model) != 0
        numDraws = Int(bart_extended_num_samples(model))
        labels = (0..<bart_extended_num_labels(model)).map { String(cString: bart_extended_label(model, $0)) }
        linearCovariates = (0..<bart_extended_num_linear_covariates(model)).map { String(cString: bart_extended_linear_covariate(model, $0)) }
        randomIntercepts = bart_extended_random_intercepts(model).map { String(cString: $0) }
        groups = (0..<bart_extended_num_groups(model)).map { String(cString: bart_extended_group(model, $0)) }
    }

    deinit {
        bart_extended_free(model)
    }

    /// Reads a model that this or any other package of bartMachine's engine, or R's `bart_machine_save()`, saved. ``Bart/bartMachineLoad(contentsOf:)`` reads any
    /// kind.
    public convenience init(contentsOf url: URL) throws {
        try self.init(serialized: Data(contentsOf: url))
    }

    /// Reads a model from the bytes that ``serialized()`` gives.
    public convenience init(serialized data: Data) throws {
        try self.init(try deserialized(data) { bart_extended_deserialize($0, $1, &$2) })
    }

    /// Saves the model (version 3 of the model file), which the packages of every language and R read. The training data are not kept.
    public func bartMachineSave(to url: URL) throws {
        try serialized().write(to: url)
    }

    /// The content of the file that ``bartMachineSave(to:)`` writes.
    public func serialized() throws -> Data {
        try bytesOf { bart_extended_serialize(model, $0, $1) }
    }

    private func take(_ call: (inout OpaquePointer?) -> bart_status) throws -> Results {
        var results: OpaquePointer?
        try check(call(&results))
        return Results(taking: results!)
    }

    func take(_ data: DataTable, _ stop: StopFlag?, _ verbose: Bool, _ call: (OpaquePointer, inout OpaquePointer?) -> bart_status) throws -> Results {
        var results: OpaquePointer?
        try data.withTable { table in
            try printWarning(verbose) { bart_extended_new_data_warning(model, table, $0, $1) }
            try RunOptions(threads: 1, stop: stop).run { _, _ in try check(call(table, &results)) }
        }
        return Results(taking: results!)
    }

    /// Predictions at rows of data: `mean` (the response, the probability of the positive class, or the latent mean of an ordinal model), `lower` and `upper`
    /// (its credible interval); regression: `y_hat` (the prediction, which is the mean unless `summarizePosteriorVia` says otherwise) and, of a model of the logarithm of the response with the
    /// mean, `unreliable_means` (one number: of how many rows a few extreme draws rule the mean), `prediction_lower`, `prediction_upper` (the interval of a new response) and `sd_mean` (the standard deviation of
    /// the noise), but not of a ``quantile``: for an interval that contains a new response with probability 0.9, build two models, of the quantiles 0.05 and 0.95, and take
    /// the predictions of both; ordinal: `class_probs` (rows x labels) and `class` (the place of the most probable label in ``labels``, from 0). With `keepDraws` also
    /// `draws` (rows x draws), `sd_draws`, `class_draws` (rows x (draws * labels), label after label). A group that the training data did not have has the
    /// intercept 0 and the variance of the intercepts as further noise.
    /// - Parameters:
    ///   - data: new data with every column of the training data
    ///   - confLevel: the probability of the intervals
    ///   - keepDraws: whether to return the draws too
    ///   - summarizePosteriorVia: what `y_hat` of a regression is of the posterior draws: for a model of the logarithm of the response whose noise depends on the predictors take the median,
    ///     as a few extreme draws can make the mean far too large. Classification and ordinal models take only the mean
    ///   - threads: the most threads the engine uses; `nil`: one per processor
    ///   - stop: stops the call from elsewhere
    ///   - verbose: whether to print to the standard error R's warnings: about columns and levels that the training data did not have and, of a model of the logarithm of the response, about
    ///     means that a few extreme draws rule
    public func predict(_ data: DataTable, confLevel: Double = 0.95, keepDraws: Bool = false, summarizePosteriorVia: SummarizePosteriorVia = .mean, threads: Int? = nil,
                        stop: StopFlag? = nil, verbose: Bool = false) throws -> Results {
        let n = try RunOptions(threads: threads).threadCount()
        let results = try take(data, stop, verbose) { bart_extended_predict_via(model, $0, confLevel, keepDraws ? 1 : 0, summarizePosteriorVia.rawValue, n, &$1) }
        try warnOfUnreliableMeans(results, rows: data.rowCount, verbose)
        return results
    }

    /// R's `bart_predict_for_test_data()` of a model of a ``quantile``: the predicted quantiles of rows whose response is known, and their errors. Those of the other models are in
    /// ``summaryValues(test:threads:verbose:)``.
    /// - Parameters:
    ///   - newData: new data
    ///   - newY: the responses, one per row
    ///   - summarizePosteriorVia: what the predictions are of the posterior draws of the quantile; the errors are those of these predictions
    ///   - threads: the most threads the engine uses; `nil`: one per processor
    ///   - verbose: whether to print to the standard error R's warning about columns and levels that the training data did not have
    public func bartPredictForTestData(_ newData: DataTable, _ newY: [Double], summarizePosteriorVia: SummarizePosteriorVia = .mean, threads: Int? = nil,
                                       verbose: Bool = false) throws -> QuantileTestPredictions {
        guard let quantile else {
            throw BartError.invalidArgument("bartPredictForTestData is for quantile models here: summaryValues(test:) has the errors of the others")
        }
        guard newY.count == newData.rowCount else { throw BartError.invalidArgument("there are \(newY.count) responses and \(newData.rowCount) rows") }
        let yHat = try predict(newData, summarizePosteriorVia: summarizePosteriorVia, threads: threads, verbose: verbose).vector("y_hat")
        var out = [Double](repeating: 0, count: 3)
        try check(bart_quantile_errors(newY + [0], yHat + [0], Int32(newY.count), quantile, &out))
        return QuantileTestPredictions(yHat: yHat, e: zip(newY, yHat).map { $0 - $1 }, errors: QuantileErrors(checkLoss: out[0], pseudoR1: out[1], shareBelow: out[2]))
    }

    /// R's `bart_machine_get_sd_posterior()`: the posterior draws of the standard deviation of the noise at every row, a row per row and a column per draw;
    /// R's `sd_hat` is the mean of a row's draws. Only for a heteroskedastic model.
    /// This is the noise of such a model, whose sigsq is a constant. The summary prints the smallest,
    /// largest and median posterior mean of it over the training rows.
    /// - Parameters:
    ///   - newData: new data
    ///   - threads: the most threads the engine uses; `nil`: one per processor
    ///   - stop: stops the call from elsewhere
    ///   - verbose: whether to print to the standard error R's warning about columns and levels that the training data did not have
    public func bartMachineGetSdPosterior(_ newData: DataTable, threads: Int? = nil, stop: StopFlag? = nil, verbose: Bool = false) throws -> Matrix {
        guard isHeteroskedastic else { throw BartError.invalidArgument("This model was not built with heteroskedastic = true.") }
        return try predict(newData, keepDraws: true, threads: threads, stop: stop, verbose: verbose).matrix("sd_draws")
    }

    /// The most probable label of every row, of an ordinal model.
    /// - Parameters:
    ///   - data: new data
    ///   - threads: the most threads the engine uses; `nil`: one per processor
    ///   - verbose: whether to print to the standard error R's warning about columns and levels that the training data did not have
    public func predictClass(_ data: DataTable, threads: Int? = nil, verbose: Bool = false) throws -> [String] {
        guard kind == .ordinal else {
            throw BartError.invalidArgument("only an ordinal model gives the most probable label; for two classes compare the mean of predict() with a cutoff")
        }
        return try predict(data, threads: threads, verbose: verbose).integers("class").map { labels[$0] }
    }

    /// R's `bart_machine_convergence_diagnostics()` and its `print()`, as of a ``BartModel``, with f(x) of the whole model: the linear part and the random
    /// intercepts are in it, unlike in that of ``trees()``. It is the latent mean of an ordinal model, and on the scale of log(y) for a model of log(y), for
    /// which the value `log_response` is 1. Without the training data f(x) is not checked.
    /// The sigsq of a heteroskedastic model is a constant, so it has no R-hat (not a number), as
    /// the printed line says; look at that of f(x).
    /// - Parameters:
    ///   - training: the data the model was fitted to with all their columns, to check f(x) at training rows; `nil` not to
    ///   - numRows: the number of evenly spaced training rows checked (R's `num_rows`)
    ///   - rows: the training rows to check instead, counted from 0
    ///   - rhatThreshold: R-hat above which a quantity is flagged
    ///   - gewekeFrac1: the share of the first draws of a chain in Geweke's test
    ///   - gewekeFrac2: the share of the last draws
    ///   - gewekeZThreshold: |z| above which a quantity is flagged
    ///   - maxRowsShown: the most flagged rows that the text lists
    ///   - threads: the most threads the engine uses; `nil`: one per processor
    public func bartMachineConvergenceDiagnostics(training: DataTable? = nil, numRows: Int = 50, rows: [Int]? = nil, rhatThreshold: Double = 1.01,
                                       gewekeFrac1: Double = 0.1, gewekeFrac2: Double = 0.5, gewekeZThreshold: Double = 1.96, maxRowsShown: Int = 10,
                                       threads: Int? = nil) throws -> ConvergenceDiagnostics {
        let n = try RunOptions(threads: threads).threadCount()
        return try ConvergenceDiagnostics.of(training, numRows, rows, {
            bart_extended_convergence_diagnostics(model, $0, $1, $2, rhatThreshold, gewekeFrac1, gewekeFrac2, gewekeZThreshold, n, &$3)
        }, { bart_convergence_text($0, Int32(clamping: maxRowsShown), $1, $2) })
    }

    /// R's `get_linear_part()`: what the model has of `beta` (draws x linear covariates, per unit of each), `random_intercepts` (draws x groups) and `tau_sq`
    /// (their variance, per draw), on the scale of the response (the probit scale of classification and ordinal models).
    public func getLinearPart() throws -> Results {
        try take { bart_extended_linear_part(model, &$0) }
    }

    /// R's `get_cutpoints()` of an ordinal model: a row per draw and a column per cutpoint, one less than labels.
    public func getCutpoints() throws -> Matrix {
        try take { bart_extended_cutpoints(model, &$0) }.matrix("cutpoints")
    }

    /// R's `get_error_density()` of a model with nonparametric errors: the density of the errors y - E(y | x), on the scale of the response. The results: `grid`; `density`,
    /// its posterior mean, which is the predictive density of an error; `intervals` (points x 2), its credible intervals; `density_posterior_samples` (points x draws);
    /// and by draw `num_clusters`, the number of clusters of the training rows, and `concentration`.
    /// - Parameters:
    ///   - grid: the errors at which the density is wanted; `nil`: 201 equally spaced points between the 0.001 and the 0.999 quantile of an error
    ///   - confLevel: the probability of the credible intervals
    ///   - threads: the most threads the engine uses; `nil`: one per processor
    public func getErrorDensity(grid: [Double]? = nil, confLevel: Double = 0.95, threads: Int? = nil) throws -> Results {
        if let grid, grid.isEmpty { throw BartError.invalidArgument("the grid must have a point") }
        let n = try RunOptions(threads: threads).threadCount()
        guard let grid else { return try take { bart_extended_error_density(model, nil, 0, confLevel, n, &$0) } }
        return try take { bart_extended_error_density(model, grid, Int32(grid.count), confLevel, n, &$0) }
    }

    /// R's `bart_machine_aft_survival()`: survival curves of a censored model of a time or of its logarithm (an accelerated failure time model), with the
    /// names of the curves of a ``WrapperModel``: `survival_mean` (times x rows), `median_estimate`, `rmst_mean`, ...
    /// - Parameters:
    ///   - data: new data
    ///   - times: increasing times
    ///   - logScale: whether the response is the logarithm of the time
    ///   - rmstHorizon: the end of the restricted mean survival time; `nil` for the last of the times
    ///   - confLevel: the probability of the intervals
    ///   - keepDraws: whether to return the draws of the median and of the restricted mean too
    ///   - threads: the most threads the engine uses; `nil`: one per processor
    ///   - stop: stops the call from elsewhere
    ///   - verbose: whether to print to the standard error R's warning about columns and levels that the training data did not have
    public func bartMachineAftSurvival(_ data: DataTable, times: [Double], logScale: Bool = true, rmstHorizon: Double? = nil, confLevel: Double = 0.95,
                            keepDraws: Bool = false, threads: Int? = nil, stop: StopFlag? = nil, verbose: Bool = false) throws -> Results {
        let n = try RunOptions(threads: threads).threadCount(), at = times + [0] // never empty, so that there is an address
        return try take(data, stop, verbose) {
            bart_extended_aft_survival(model, $0, at, Int32(times.count), logScale ? 1 : 0, rmstHorizon ?? .nan, confLevel, keepDraws ? 1 : 0, n, &$1)
        }
    }

    /// What only fitting gives (none after loading): `in_sample_mean`; ordinal also `class_probs`, `class` (from 0) and `misclassification_error`; of a
    /// quantile `check_loss`, `PseudoR1` and `share_below`.
    public func fitResults() throws -> Results {
        try take { bart_extended_fit_results(model, &$0) }
    }

    /// The trees as a model of its own, for what is asked about trees: features, split counts and inclusion proportions, tree shapes, the draws of sigma^2,
    /// the record of the sampler. Its predictions leave the other parts of this model out.
    public func trees() throws -> BartModel {
        var trees: OpaquePointer?
        try check(bart_extended_trees(model, &trees))
        return try BartModel(trees!, classLabels: isClassification ? ClassLabels(negative: labels[1], positive: labels[0]) : nil)
    }

    /// The text R's `summary()` and `print()` show for the model, line for line, ending in a newline. ``description`` stays one line.
    /// - Parameters:
    ///   - test: rows that the model was not fitted to and their responses, for the held-out errors, as ``BartModel/summary(classLabels:probRuleClass:test:threads:)``
    ///   - threads: the most threads of the predictions of these rows; `nil`: one per processor
    ///   - verbose: whether to print to the standard error R's warning if a few extreme draws rule some of the means of a model of the logarithm of the response, and so the RMSE
    public func summary(test: HeldOutData? = nil, threads: Int? = nil, verbose: Bool = false) throws -> String {
        let text = try textOf { bart_extended_summary(model, $0, $1) }
        return try test.map { try heldOut($0, text, threads, verbose).text } ?? text
    }
}

extension ExtendedModel: CustomStringConvertible {
    /// The kind and the parts.
    public var description: String {
        let linear = linearCovariates.isEmpty ? "" : ", linear covariates \(linearCovariates.joined(separator: ", "))"
        let groups = randomIntercepts.map { ", random intercepts of \($0)" } ?? ""
        return "ExtendedModel(\(kind.label)\(linear)\(groups), \(numDraws) draws)"
    }
}

/// The result of ``ExtendedModel/bartPredictForTestData(_:_:summarizePosteriorVia:threads:verbose:)``: the predictions of a quantile for rows with a known response, and R's errors of them.
public struct QuantileTestPredictions: Sendable {
    /// The predicted quantiles (R's `y_hat`).
    public let yHat: [Double]
    /// The response less its prediction.
    public let e: [Double]
    /// The errors.
    public let errors: QuantileErrors
}

/// The content of a model file by a call that writes it into a buffer or, without one, its size.
func bytesOf(_ call: (UnsafeMutablePointer<UInt8>?, UnsafeMutablePointer<Int>) -> bart_status) throws -> Data {
    var size = 0
    try check(call(nil, &size))
    var bytes = [UInt8](repeating: 0, count: max(1, size))
    try check(call(&bytes, &size))
    return Data(bytes.prefix(size))
}

/// The model that `call` makes of the content of a model file.
func deserialized(_ data: Data, _ call: (UnsafePointer<UInt8>, Int, inout OpaquePointer?) -> bart_status) throws -> OpaquePointer {
    var model: OpaquePointer?
    var none: UInt8 = 0
    try data.withUnsafeBytes { bytes in
        let first = bytes.bindMemory(to: UInt8.self).baseAddress
        try withUnsafePointer(to: &none) { try check(call(first ?? $0, data.count, &model)) }
    }
    return model!
}

extension Bart {
    /// Builds a model of numbers or two classes with at least one of the parts of ``ExtendedOptions``, or with ``BartOptions/responseTransform``, which
    /// combines with all of them but censoring, or with ``BartOptions/quantile``, which combines with linear covariates and random intercepts, or with
    /// ``BartOptions/nonparametricErrors``, which combines with linear covariates only.
    /// - Parameters:
    ///   - data: the predictors, with the linear covariates and the groups among them
    ///   - response: numbers or two classes, one value per row
    ///   - options: the settings of the trees and the sampler; weights and interaction constraints are by the columns of the data
    ///   - extendedOptions: the parts
    ///   - run: the number of threads, the progress function and the flag that stops the call
    public static func bartMachineExtended(_ data: DataTable, _ response: Response, options: BartOptions = BartOptions(), extendedOptions: ExtendedOptions = ExtendedOptions(),
                           run: RunOptions = RunOptions()) throws -> ExtendedModel {
        var model: OpaquePointer?
        let labels = response.classLabels.map { [$0.positive, $0.negative] }
        try extendedOptions.withCOptions(y: labels == nil ? response.values : nil, rows: data.rowCount) { e in
            try withCStrings(labels ?? []) { names in
                try build(data, response, options, run) { table, y, o, progress, user in
                    try printMessages(run.verbose) { bart_extended_fit_messages(table, o, e, 0, response.classLabels?.positive, 0, $0, $1) }
                    try check(bart_fit_extended(table, y, labels == nil ? nil : names, o, e, try run.threadCount(), progress, user, &model))
                }
            }
        }
        let built = try ExtendedModel(model!)
        if run.printTreeIllustrations { _ = try built.trees().illustrated(run) }
        return built
    }

    /// ``bartMachineCV(_:_:options:cvOptions:run:)`` of a model of the logarithm of the response, which needs ``BartOptions/responseTransform``, or of
    /// models that are all heteroskedastic. As in R the errors in ``CvFit/cvStats`` are on the logarithmic scale of such a response, but
    /// ``CvOptions/Loss/logDensity`` is of the density of the response itself.
    /// - Parameters:
    ///   - data: the predictors
    ///   - response: numbers, above 0 for a model of their logarithm, one per row
    ///   - options: the settings that the cross-validation does not choose
    ///   - extendedOptions: as for ``bartMachineClassesCV(_:_:options:extendedOptions:cvOptions:run:)``
    ///   - cvOptions: the settings to try, the folds, the loss and the search
    ///   - run: the number of threads, the progress function and the flag that stops the call
    public static func bartMachineExtendedCV(_ data: DataTable, _ response: Response, options: BartOptions, extendedOptions: ExtendedOptions? = nil,
                                             cvOptions: CvOptions = CvOptions(), run: RunOptions = RunOptions()) throws -> CvFit<ExtendedModel> {
        if response.classLabels != nil || response.allClasses != nil {
            try refuseHeteroskedastic(extendedOptions)
        } else if extendedOptions != nil || cvOptions.triesHeteroskedastic {
            try checkExtendedCV(options, extendedOptions, cvOptions)
            let fit = try regressionCrossValidated(data, response, options, extendedOptions ?? ExtendedOptions(), cvOptions, run)
            guard case .extended(let model) = fit.model else { throw BartError.invalidArgument("the chosen model is no ExtendedModel") }
            return fit.with(model)
        }
        let fit = try crossValidated(data, response, options, cvOptions, run, fit: { bart_fit_extended_cv($0, $1, $2, $3, $4, $5, $6, &$7, &$8) }, model: ExtendedModel.init)
        if run.printTreeIllustrations { _ = try fit.model.trees().illustrated(run) }
        return fit
    }

    /// Refuses a choice between kinds of models that may not give an `ExtendedModel`
    static func checkExtendedCV(_ options: BartOptions, _ extendedOptions: ExtendedOptions?, _ cvOptions: CvOptions) throws {
        guard options.responseTransform == .log || extendedOptions?.heteroskedastic == true || cvOptions.heteroskedasticCvs == [true] else {
            throw BartError.invalidArgument("without responseTransform = .log the chosen model can be a BartModel: use Bart.bartMachineClassesCV()")
        }
    }

    /// Builds a model of an ordinal response, as R's `bartMachine()` with an ordered factor: a cumulative probit or cloglog model of the level.
    /// - Parameters:
    ///   - data: the predictors
    ///   - response: the label of every row
    ///   - labels: the labels from the lowest to the highest, at least three, each of which occurs
    ///   - options: the settings of the trees and the sampler
    ///   - extendedOptions: the link, and a linear part or random intercepts, if any
    ///   - run: the number of threads, the progress function and the flag that stops the call
    public static func bartMachineOrdinal(_ data: DataTable, _ response: [String], labels: [String], options: BartOptions = BartOptions(),
                                  extendedOptions: ExtendedOptions = ExtendedOptions(), run: RunOptions = RunOptions()) throws -> ExtendedModel {
        var model: OpaquePointer?
        try withOrdinalCall(data, response, labels, options, extendedOptions) { c in
            try printMessages(run.verbose) { bart_extended_fit_messages(c.table, c.o, c.e, 1, nil, 0, $0, $1) }
            let threads = try run.threadCount()
            try run.run { progress, user in try check(bart_fit_ordinal(c.table, c.level, c.names, c.count, c.o, c.e, threads, progress, user, &model)) }
        }
        let built = try ExtendedModel(model!)
        if run.printTreeIllustrations { _ = try built.trees().illustrated(run) }
        return built
    }
}
