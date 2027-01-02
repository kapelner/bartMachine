import CBart
import Foundation

/// The list that R's `summary()` returns, whose text `summary()` of the model gives.
public struct SummaryValues: Sendable {
    /// The version of the engine.
    public let version: String
    /// `regression`, `classification`, `ordinal` or `multiclass`.
    public let predType: String
    /// What `rhat` is of: `f(x)`, the largest split R-hat at 50 training rows (NaN for a loaded model); `nil` for ordinal and multiclass models, which have none.
    public let rhatOf: String?
    /// The classes of a multiclass model; else empty.
    public let classes: [String]
    /// The method of a multiclass model by R's name; else `nil`.
    public let multiclassMethod: String?
    /// The numbers by R's names: `n`, `p`, `num_trees`, `num_burn_in`, `num_samples`, `num_chains`, `thin`, `time_to_build` (seconds), `use_missing_data`,
    /// `rhat`, `sampling_error` (that of the mean prediction, as a share of the variance of the response; NaN with one chain, a censored response or a loaded model), `k` (if it was sampled: mean and 95% interval); regression: `sig_sq_est`, `sigsq_mean`
    /// (of a heteroskedastic model NaN, and then `noise_sd_min`, `noise_sd_median`, `noise_sd_max`: the smallest, median and largest posterior mean of s(x), the standard deviation of the noise, over the training rows),
    /// `L1_err`, `L2_err`, `rmse`, `PseudoRsq`,
    /// `normality_p_val`, `zero_mean_p_val` (of a quantile instead of these from `L1_err` on `quantile`, `prior_k`, `check_loss`, `PseudoR1`, `share_below`); classification: `confusion_matrix`, `misclassification_error`; with ``HeldOutData`` the held-out errors. NaN is R's NA. What the model does not know, as a
    /// loaded one its fit to the training data, is not there.
    public let values: Results

    init(_ predType: String, classes: [String] = [], method: String? = nil, errors: Results? = nil,
         _ call: (inout OpaquePointer?) -> bart_status) throws {
        var results: OpaquePointer?
        try check(call(&results))
        version = Bart.engineVersion
        self.predType = predType
        rhatOf = ["regression", "classification"].contains(predType) ? "f(x)" : nil
        self.classes = classes
        multiclassMethod = method
        values = Results(arrays: Results(taking: results!).arrays + (errors?.arrays ?? []))
    }

    var glance: Glance {
        func number(_ name: String) -> Double? { values[name]?.values.first.flatMap { $0.isNaN ? nil : $0 } }
        func count(_ name: String) -> Int { number(name).map { Int($0) } ?? 0 }
        return Glance(predType: predType, nobs: number("n").map { Int($0) }, numPredictors: count("p"), numTrees: count("num_trees"),
                      numSamples: count("num_samples"), numChains: count("num_chains"), rhat: number("rhat"),
                      sigma: predType == "regression" && values["quantile"] == nil ? number("sigsq_mean").map { $0.squareRoot() } : nil, rmse: number("rmse"), rSquared: number("PseudoRsq"),
                      quantile: number("quantile"), checkLoss: number("check_loss"), pseudoR1: number("PseudoR1"),
                      noiseSdMin: number("noise_sd_min"), noiseSdMedian: number("noise_sd_median"), noiseSdMax: number("noise_sd_max"),
                      misclassificationError: number("misclassification_error"))
    }
}

/// The size, fit and convergence of a model in one row, R's `generics::glance()`. `nil` stands for what does not apply or is not known, as the fit to the
/// training data of a loaded model.
public struct Glance: Sendable, Equatable {
    /// `regression`, `classification` or `ordinal`.
    public let predType: String
    /// The number of training rows.
    public let nobs: Int?
    /// The number of features.
    public let numPredictors: Int
    /// The number of trees.
    public let numTrees: Int
    /// The number of posterior draws.
    public let numSamples: Int
    /// The number of chains.
    public let numChains: Int
    /// The largest split R-hat of f(x) at 50 training rows; `nil` for a loaded model.
    public let rhat: Double?
    /// Regression: the square root of the posterior mean of sigma^2; `nil` for a heteroskedastic model.
    public let sigma: Double?
    /// Regression: the in-sample root mean squared error.
    public let rmse: Double?
    /// Regression: the in-sample pseudo-R^2 (R's `r.squared`).
    public let rSquared: Double?
    /// The quantile that the model is of (``BartOptions/quantile``), for which the three above are `nil`.
    public let quantile: Double?
    /// Of such a model: the in-sample mean check loss.
    public let checkLoss: Double?
    /// Of such a model: the in-sample pseudo R^1 (R's `pseudo.r1`).
    public let pseudoR1: Double?
    /// Of a heteroskedastic model: the smallest posterior mean of s(x), the standard deviation of the noise, over the training rows.
    public let noiseSdMin: Double?
    /// The median of them.
    public let noiseSdMedian: Double?
    /// The largest of them.
    public let noiseSdMax: Double?
    /// Classification and ordinal: the in-sample share of errors.
    public let misclassificationError: Double?
}

/// How much the trees of a model use a feature, a row of ``BartModel/tidy(type:)``.
public struct FeatureUse: Sendable, Equatable {
    /// The feature.
    public let term: String
    /// Its share of the splits, or of the trees that split on a feature.
    public let inclusionProportion: Double
    /// The splits, or the trees, over all draws.
    public let count: Int
}

/// An average causal effect, a row of ``WrapperModel/tidy(confLevel:)``.
public struct AverageEffect: Sendable, Equatable {
    /// `ATE`, `ATT` or `ATC`.
    public let term: String
    /// The posterior mean.
    public let estimate: Double
    /// The posterior standard deviation.
    public let stdError: Double
    /// The lower end of the credible interval.
    public let confLow: Double
    /// Its upper end.
    public let confHigh: Double
    /// The number of units averaged.
    public let n: Int
}

/// What a causal model says of a training row, a row of ``WrapperModel/augment(treatment:)``: the columns that R's `augment()` adds.
public struct UnitEffect: Sendable, Equatable {
    /// The treatment of the unit.
    public let treatment: Double
    /// The mean response under this treatment.
    public let fitted: Double
    /// The mean response without the treatment.
    public let mu0: Double
    /// The mean response with it.
    public let mu1: Double
    /// The posterior mean of the unit's effect.
    public let cate: Double
    /// Its posterior standard deviation.
    public let cateSd: Double
    /// The lower end of its credible interval.
    public let cateLower: Double
    /// The upper end.
    public let cateUpper: Double
    /// Whether the overlap rule flags the unit.
    public let flagged: Bool
}

extension BartModel {
    /// The list that R's `summary()` returns, unrounded: the numbers behind ``summary(classLabels:probRuleClass:test:threads:)``.
    /// - Parameters:
    ///   - probRuleClass: classification: the probability above which the positive class is predicted
    ///   - test: as for `summary`: the list then has the held-out errors too
    ///   - threads: the most threads of the predictions of these rows; `nil`: one per processor
    public func summaryValues(probRuleClass: Double = 0.5, test: HeldOutData? = nil, threads: Int? = nil) throws -> SummaryValues {
        let errors = try test.map { try heldOut($0, try summary(probRuleClass: probRuleClass), classLabels, probRuleClass, threads).values }
        return try SummaryValues(isClassification ? "classification" : "regression", errors: errors) { bart_summary_values(model, probRuleClass, &$0) }
    }

    /// R's `generics::glance()`: the size, fit and convergence of the model in one row.
    public func glance() throws -> Glance { try summaryValues().glance }

    /// R's `generics::tidy()`: how much the trees use every feature, the most used first.
    /// - Parameter type: what to count: the splits on a feature or the trees that split on it
    public func tidy(type: CountType = .splits) throws -> [FeatureUse] {
        let shares = try getVarPropsOverChain(type: type), counts = try getVarCountsOverChain(type: type)
        let order = shares.indices.sorted { (shares[$1], $0) < (shares[$0], $1) }  // ties in the order of the features
        return order.map { j in FeatureUse(term: featureNames[j], inclusionProportion: shares[j], count: counts.reduce(0) { $0 + $1[j] }) }
    }
}

extension ExtendedModel {
    /// The list that R's `summary()` returns, unrounded: the numbers behind ``summary(test:threads:verbose:)``. An ordinal model has `misclassification_error`, but no `rhat`.
    /// With test data a model of the logarithm of the response also has `unreliable_means`, as `predict`.
    /// - Parameters:
    ///   - test: as for `summary`: the list then has the held-out errors too
    ///   - threads: the most threads of the predictions of these rows; `nil`: one per processor
    ///   - verbose: as for `summary`
    public func summaryValues(test: HeldOutData? = nil, threads: Int? = nil, verbose: Bool = false) throws -> SummaryValues {
        let errors = try test.map { try heldOut($0, try summary(), threads, verbose).values }
        return try SummaryValues(kind == .ordinal ? "ordinal" : isClassification ? "classification" : "regression", errors: errors) { bart_extended_summary_values(model, &$0) }
    }

    /// R's `generics::glance()`: the size, fit and convergence of the model in one row. (`tidy` is that of the ``trees()``.)
    public func glance() throws -> Glance { try summaryValues().glance }
}

extension MulticlassModel {
    /// The list that R's `summary()` returns, the numbers behind ``summary(test:threads:)``: `n`, `num_trees`, `num_burn_in`, `num_samples`, `time_to_build` and, unless the
    /// model was loaded, `confusion_matrix` ((K + 1) x (K + 1)).
    /// - Parameters:
    ///   - test: as for `summary`: the list then has the held-out errors too
    ///   - threads: the most threads of the predictions of these rows; `nil`: one per processor
    public func summaryValues(test: HeldOutData? = nil, threads: Int? = nil) throws -> SummaryValues {
        let errors = try test.map { try heldOut($0, try summary(), threads).values }
        let name = [MulticlassOptions.Method.sequential: "sequential", .probitIndependent: "probit_independent", .probit: "probit", .logit: "logit"][method]
        return try SummaryValues("multiclass", classes: classLabels, method: name, errors: errors) { bart_multiclass_summary_values(model, &$0) }
    }
}

extension WrapperModel {
    private func requireCausal() throws {
        guard kind == .causal else { throw BartError.invalidArgument("only a causal model has average effects; this one is of kind \(kind.label)") }
    }

    /// R's `tidy()` of a causal model: the average effects ATE, ATT and ATC with their credible intervals.
    /// - Parameter confLevel: the probability of the intervals; `nil`: the model's
    public func tidy(confLevel: Double? = nil) throws -> [AverageEffect] {
        try requireCausal()
        let s = try summaryValues()
        return try averageEffects(s, try confLevel ?? s.scalar("conf_level"))
    }

    /// R's `augment()` of a causal model: what it adds to the covariates, a row per training row. Only for a model that was fitted in this program.
    /// - Parameter treatment: the treatment that the model was fitted to, which it does not keep
    public func augment(treatment: [Double]) throws -> [UnitEffect] {
        try requireCausal()
        return try unitEffects(try fitResults(), treatment)
    }
}

/// R's `tidy()` of what a causal model says of its average effects.
private func averageEffects(_ s: Results, _ confLevel: Double) throws -> [AverageEffect] {
    guard s["att_draws"] != nil else {
        throw BartError.invalidArgument("tidy() needs a model that was fitted in this program: a file does not hold the draws of its average effects")
    }
    // the ate_draws of a causal forest are over all units; R summarizes those over the units of its averages
    let ate = s["averaged_ate_draws"] == nil ? "ate_draws" : "averaged_ate_draws"
    let n = try s.integers("num_averaged"), draws = Matrix(rows: try [ate, "att_draws", "atc_draws"].map { try s.vector($0) })
    var v = [Double](repeating: 0, count: 12)
    try check(bart_summarize_draws(draws.values, 3, Int32(draws.columnCount), confLevel, &v))
    return ["ATE", "ATT", "ATC"].enumerated().map { i, term in
        AverageEffect(term: term, estimate: v[i], stdError: v[3 + i], confLow: v[6 + i], confHigh: v[9 + i], n: n[i])
    }
}

/// R's `augment()` of what fitting a causal model gave.
private func unitEffects(_ fit: Results, _ treatment: [Double]) throws -> [UnitEffect] {
    guard fit["mu_0"] != nil else {
        throw BartError.invalidArgument("augment() needs a model that was fitted in this program: a loaded model does not know its training rows")
    }
    let mu0 = try fit.vector("mu_0"), mu1 = try fit.vector("mu_1"), cate = try fit.vector("cate_mean"), sd = try fit.vector("cate_sd")
    let lower = try fit.vector("cate_lower"), upper = try fit.vector("cate_upper"), flagged = try fit.vector("flagged")
    guard treatment.count == mu0.count else {
        throw BartError.invalidArgument("the treatment has \(treatment.count) values, the training data \(mu0.count) rows")
    }
    return mu0.indices.map { i in
        UnitEffect(treatment: treatment[i], fitted: treatment[i] == 1 ? mu1[i] : mu0[i], mu0: mu0[i], mu1: mu1[i], cate: cate[i], cateSd: sd[i],
                   cateLower: lower[i], cateUpper: upper[i], flagged: flagged[i] != 0)
    }
}

extension BcfModel {
    /// R's `tidy()` of a causal model with `method = "bcf"`: the average effects ATE, ATT and ATC with their credible intervals. Only for a model that was
    /// fitted in this program: a file holds the draws of the ATE only (``summaryValues()``).
    /// - Parameter confLevel: the probability of the intervals
    public func tidy(confLevel: Double = 0.95) throws -> [AverageEffect] { try averageEffects(try summaryValues(), confLevel) }

    /// R's `augment()` of a causal model with `method = "bcf"`: what it adds to the covariates, a row per training row. Only for a model that was fitted in
    /// this program.
    /// - Parameter treatment: the treatment that the model was fitted to, which it does not keep
    public func augment(treatment: [Double]) throws -> [UnitEffect] { try unitEffects(try fitResults(), treatment) }
}

extension Bart {
    /// How the engine's library was built (what R's `bart_machine_build_info()` gives of it): `version`, `compiler`, `openmp` (true or false), `kernels` (the
    /// vectorized version of the inner loops in use on this processor) and `fast_math` (always false).
    public static func bartMachineBuildInfo() throws -> [String: String] {
        let pairs = try textOf { bart_build_info($0, $1) }.split(separator: "\n").map { $0.split(separator: "=", maxSplits: 1, omittingEmptySubsequences: false) }
        return Dictionary(uniqueKeysWithValues: pairs.map { (String($0[0]), String($0[1])) })
    }

    /// Chooses whether predictions, posterior draws and credible intervals are computed on a GPU, for all models of the process (R's `set_bart_machine_gpu()`). It needs the
    /// GPU library, whose path is the environment variable `BARTMACHINE_GPU_LIBRARY`. The CPU does the work whenever a GPU cannot: `bartMachineGpuStatus()` says why.
    /// - Parameter gpu: `"auto"` for the best one there is, `"nvidia"`, `"amd"`, `"intel"`, `"apple"`, or `"off"`, with which a process starts
    public static func setBartMachineGpu(_ gpu: String = "auto") throws { try check(bart_set_gpu(gpu)) }

    /// The GPU that predicted last, or `CPU` and why; before the first prediction, what would be used (R's `bart_machine_gpu_status()`).
    public static func bartMachineGpuStatus() throws -> String { try textOf { bart_gpu_status($0, $1) } }

    /// The GPUs of this computer, best first (R's `bart_machine_gpu_devices()`); none without the GPU library.
    public static func bartMachineGpuDevices() throws -> [GpuDevice] {
        try textOf { bart_gpu_devices($0, $1) }.split(separator: "\n").map { line in
            let v = line.split(separator: "\t", omittingEmptySubsequences: false).map(String.init)
            return GpuDevice(name: v[0], vendor: v[1], backend: v[2], precision: v[3], integrated: v[4] == "true", memory: Int64(v[5]) ?? 0)
        }
    }
}

/// A GPU that predictions can use: `Bart.bartMachineGpuDevices()`.
public struct GpuDevice: Sendable, Equatable {
    public let name: String
    /// `nvidia`, `amd`, `intel`, `apple` or `other`
    public let vendor: String
    /// The interface that it is used through, such as `cuda`
    public let backend: String
    /// `double` or `single`
    public let precision: String
    /// Part of the processor, which `"auto"` leaves out
    public let integrated: Bool
    /// In bytes
    public let memory: Int64
}
