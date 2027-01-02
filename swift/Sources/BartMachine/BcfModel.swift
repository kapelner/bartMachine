import CBart
import Foundation

/// The settings of a ``BcfModel`` besides those of its prognostic forest (``BcfModel/defaultOptions``). The defaults are the engine's.
public struct BcfOptions: Sendable {
    /// The number of trees of the forest of the effect.
    public var numEffectTrees: Int
    /// The probability that the root of a tree of the effect is split, in the prior.
    public var effectAlpha: Double
    /// How fast that probability falls with depth.
    public var effectBeta: Double
    /// How strongly the values of the leaves of the effect are shrunk.
    public var effectK: Double
    /// The probability of the treatment per row; `nil`: estimated by a probit BART model of the treatment.
    public var propensity: [Double]?
    /// The rule that flags units without overlap.
    public var overlapRule: WrapperOptions.OverlapRule
    /// The cutoff of the rule; `nil` for that of the rule.
    public var overlapCut: Double?
    /// Whether the flagged units are left out of the average effects.
    public var excludeFlagged: Bool
    /// The probability of the intervals of the average effects.
    public var confLevel: Double
    /// Whether missing values of a covariate are imputed (the default): each covariate that has some is predicted from the other covariates by a ``BartModel`` of 250 samples of
    /// the rows that have it, a number by its posterior mean and a factor by its most probable level, among its 10 most frequent ones. Never from the treatment or the response, which would bias
    /// the effects. These models also impute new data. The uncertainty of the imputed values is not part of that of the effects. If `false`, missing values are
    /// an error. The models are not in the file of ``BcfModel/bartMachineSave(to:)``: a model read from it needs new data without missing values.
    /// (`Bart.bartMachineCausal` can also let the trees use the missing values: ``BartOptions/useMissingData``.)
    public var impute: Bool

    static func defaults() -> (bart_options, bart_bcf_options) {
        var o = bart_options(), b = bart_bcf_options()
        bart_bcf_options_default(&o, MemoryLayout<bart_options>.size, &b, MemoryLayout<bart_bcf_options>.size)
        return (o, b)
    }

    /// The engine's defaults.
    public init() {
        let b = Self.defaults().1
        numEffectTrees = Int(b.num_effect_trees)
        effectAlpha = b.effect_alpha
        effectBeta = b.effect_beta
        effectK = b.effect_k
        overlapRule = WrapperOptions.OverlapRule(rawValue: b.overlap_chisq) ?? .sd
        overlapCut = b.overlap_cut.isNaN ? nil : b.overlap_cut
        excludeFlagged = b.exclude_flagged != 0
        confLevel = b.conf_level
        impute = b.impute != 0
    }

    static func checkScores(_ scores: [Double]?, rows: Int) throws {
        if let scores, scores.count != rows {
            throw BartError.invalidArgument("there are \(scores.count) propensity scores, the covariates have \(rows) rows")
        }
    }

    /// Makes the struct for a call with data of this many rows.
    func withCOptions<R>(rows: Int, _ body: (UnsafePointer<bart_bcf_options>) throws -> R) throws -> R {
        try Self.checkScores(propensity, rows: rows)
        var b = Self.defaults().1
        b.num_effect_trees = Int32(clamping: numEffectTrees)
        b.effect_alpha = effectAlpha
        b.effect_beta = effectBeta
        b.effect_k = effectK
        b.overlap_chisq = overlapRule.rawValue
        b.overlap_cut = overlapCut ?? .nan
        b.exclude_flagged = excludeFlagged ? 1 : 0
        b.conf_level = confLevel
        b.impute = impute ? 1 : 0
        let given = propensity != nil
        return try ((propensity ?? []) + [0]).withUnsafeBufferPointer { scores in
            b.propensity_scores = given ? scores.baseAddress : nil
            return try withUnsafePointer(to: &b, body)
        }
    }
}

/// A Bayesian causal forest (Hahn, Murray and Carvalho 2020), R's `bart_machine_bcf()` and `bart_machine_causal(method = "bcf")`: the response is
/// mu(x, propensity) + b(x) treatment + noise, with a forest for mu and one for the effect b. Several threads and tasks can use it at once; its memory is
/// freed with the object.
///
/// Results are ``Results``, named as those of a causal ``WrapperModel``. The model is saved as version 3 of the model file, which R reads.
public final class BcfModel: @unchecked Sendable {
    let model: OpaquePointer

    /// The number of posterior draws.
    public let numDraws: Int
    /// The number of trees of the forest of mu.
    public let numTrees: Int
    /// The number of trees of the forest of the effect.
    public let numEffectTrees: Int
    /// Whether the model has a model of the propensity, so that new rows need no scores; `false` if it was given the scores.
    public let estimatedPropensity: Bool
    /// The columns of the covariates that the model was built with, which new data need too.
    public let trainingColumns: [TrainingColumn]

    init(_ model: OpaquePointer) {
        self.model = model
        numDraws = Int(bart_bcf_num_samples(model))
        numTrees = Int(bart_bcf_num_trees(model))
        numEffectTrees = Int(bart_bcf_num_effect_trees(model))
        estimatedPropensity = bart_bcf_estimated_propensity(model) != 0
        trainingColumns = (0..<bart_bcf_num_columns(model)).map { j in
            TrainingColumn(name: String(cString: bart_bcf_column_name(model, j)),
                           levels: (0..<bart_bcf_column_num_levels(model, j)).map { String(cString: bart_bcf_column_level(model, j, $0)) })
        }
    }

    deinit {
        bart_bcf_free(model)
    }

    /// A model that was fitted here, not loaded: warns of a covariate that has another name in the trees.
    static func fitted(_ model: OpaquePointer) throws -> BcfModel {
        let fitted = BcfModel(model)
        try printWarning(true) { bart_bcf_fit_warning(model, $0, $1) }
        return fitted
    }

    /// ``ModelKind/bcf``.
    public var kind: ModelKind { .bcf }

    /// The settings of the forest of mu and of the sampler that the engine starts from, R's of `bart_machine_bcf()` (200 trees, 500 iterations of burn-in,
    /// 1000 samples), which are not those of a new ``BartOptions``.
    public static var defaultOptions: BartOptions { BartOptions(BcfOptions.defaults().0) }

    /// Reads a model that this or any other package of bartMachine's engine, or R's `bart_machine_save()`, saved. ``Bart/bartMachineLoad(contentsOf:)`` reads any
    /// kind.
    public convenience init(contentsOf url: URL) throws {
        try self.init(serialized: Data(contentsOf: url))
    }

    /// Reads a model from the bytes that ``serialized()`` gives.
    public convenience init(serialized data: Data) throws {
        self.init(try deserialized(data) { bart_bcf_deserialize($0, $1, &$2) })
    }

    /// Saves the model (version 3 of the model file), which the packages of every language and R read. The training data are not kept.
    public func bartMachineSave(to url: URL) throws {
        try serialized().write(to: url)
    }

    /// The content of the file that ``bartMachineSave(to:)`` writes.
    public func serialized() throws -> Data {
        try bytesOf { bart_bcf_serialize(model, $0, $1) }
    }

    private func take(_ call: (inout OpaquePointer?) -> bart_status) throws -> Results {
        var results: OpaquePointer?
        try check(call(&results))
        return Results(taking: results!)
    }

    /// The average effects over the training rows: `num_units`, `num_treated`, `ate_draws`; before loading also `att_draws`, `atc_draws`, `estimates` (3 x 4:
    /// ATE, ATT, ATC by mean, sd, lower, upper), `num_averaged` and `num_flagged`.
    public func summaryValues() throws -> Results {
        try take { bart_bcf_results(model, &$0) }
    }

    /// What only fitting gives, at the training rows (none after loading): `cate_draws`, `cate_mean`, ..., `propensity`, `flagged`.
    public func fitResults() throws -> Results {
        try take { bart_bcf_fit_results(model, &$0) }
    }

    /// R's `bcf_effects()`: the effects at new rows: `ate_draws` (the mean effect over the rows, per draw), `cate_draws` (rows x draws), `cate_mean`,
    /// `cate_sd`, `cate_lower`, `cate_upper`, `mu_0`, `mu_1`, `sd_0`, `sd_1`.
    /// - Parameters:
    ///   - covariates: new rows; missing values are imputed as those of the training data were (``BcfOptions/impute``)
    ///   - propensity: the rows' propensity scores, needed if the model was given its scores; else `nil`
    ///   - confLevel: the probability of the intervals
    ///   - threads: the most threads the engine uses; `nil`: one per processor
    ///   - stop: stops the call from elsewhere
    ///   - verbose: whether to print to the standard error R's warning about columns and levels that the training data did not have
    public func bcfEffects(_ covariates: DataTable, propensity: [Double]? = nil, confLevel: Double = 0.95, threads: Int? = nil,
                              stop: StopFlag? = nil, verbose: Bool = false) throws -> Results {
        try BcfOptions.checkScores(propensity, rows: covariates.rowCount)
        let n = try RunOptions(threads: threads).threadCount()
        return try take(covariates, propensity, confLevel, n, stop, verbose)
    }

    private func take(_ covariates: DataTable, _ scores: [Double]?, _ confLevel: Double, _ threads: Int32, _ stop: StopFlag?, _ verbose: Bool) throws -> Results {
        var results: OpaquePointer?
        try covariates.withTable { table in
            try printWarning(verbose) { bart_bcf_new_data_warning(model, table, $0, $1) }
            try RunOptions(threads: 1, stop: stop).run { _, _ in
                try check(bart_bcf_effects(model, table, scores, confLevel, threads, &results))
            }
        }
        return Results(taking: results!)
    }

    /// The text R's `print()` shows for the model, line for line, ending in a newline. ``description`` stays one line.
    public func summary() throws -> String {
        try textOf { bart_bcf_summary_text(model, $0, $1) }
    }
}

extension BcfModel: CustomStringConvertible {
    /// The size of the model.
    public var description: String { "BcfModel(\(numTrees) trees, \(numEffectTrees) effect trees, \(numDraws) draws)" }
}

extension Bart {
    /// R's `bart_machine_bcf()`: builds a Bayesian causal forest.
    /// - Parameters:
    ///   - covariates: the covariates; missing values are imputed unless ``BcfOptions/impute`` is `false`
    ///   - treatment: 0 or 1 per row, both present
    ///   - y: the response
    ///   - options: the settings of the forest of mu and of the sampler: ``BcfModel/defaultOptions``, changed as needed
    ///   - bcfOptions: the settings of the forest of the effect, the propensity scores and the average effects
    ///   - run: the number of threads, the progress function and the flag that stops the call
    public static func bartMachineBcf(_ covariates: DataTable, treatment: [Double], y: [Double], options: BartOptions = BcfModel.defaultOptions,
                           bcfOptions: BcfOptions = BcfOptions(), run: RunOptions = RunOptions()) throws -> BcfModel {
        try BcfModel.fitted(bcf(covariates, treatment, y, options, bcfOptions, run, inBackground: false))
    }

    /// The engine's model or, in the background, its build
    static func bcf(_ covariates: DataTable, _ treatment: [Double], _ y: [Double], _ options: BartOptions, _ bcfOptions: BcfOptions, _ run: RunOptions,
                    inBackground: Bool) throws -> OpaquePointer {
        try run.refuseTreeIllustrations("Bayesian causal forests")
        guard treatment.count == y.count else {
            throw BartError.invalidArgument("the treatment has \(treatment.count) values, the response \(y.count)")
        }
        var out: OpaquePointer?
        try bcfOptions.withCOptions(rows: covariates.rowCount) { b in
            try build(covariates, .numeric(y), options, run) { table, response, o, progress, user in
                try printMessages(run.verbose) { bart_bcf_fit_messages(b, $0, $1) }
                let threads = try run.threadCount()
                try check(inBackground ? bart_fit_bcf_start(table, treatment, response, o, b, threads, &out)
                    : bart_fit_bcf(table, treatment, response, o, b, threads, progress, user, &out))
            }
        }
        return out!
    }
}
