import CBart
import Foundation

/// The settings of a model. The defaults are the engine's. The names are those of R's `bartMachine()`, whose help says more about each. The
/// engine checks them when a model is built.
///
/// ```swift
/// var options = BartOptions()
/// options.numTrees = 100
/// options.numChains = 4
/// options.seed = 1
/// ```
public struct BartOptions: Sendable {
    /// From what the rough estimate of the error variance is computed, on which its prior is based.
    public enum VarianceEstimate: Int32, Sendable {
        /// The mean squared residual of a linear regression or, if that leaves fewer than a fifth of the rows as degrees of freedom, the variance of the response.
        case ols = 0
        /// The variance of the response.
        case variance = 1
        /// The squared residuals of a linear regression divided by its degrees of freedom.
        case olsDf = 2
    }

    /// What a regression is fitted to (R's `response_transform`).
    public enum ResponseTransform: Int32, Sendable {
        /// The response as it is.
        case none = 0
        /// The logarithm of a response above 0. The predictions and their intervals are on the scale of the response all the same: a draw of its mean is
        /// exp(f(x) + sigma^2 / 2).
        case log = 1
    }

    /// The prior of nonparametric errors (R's `error_prior`), a Dirichlet-process mixture of normals. A part that is `nil` is not given and has the value of George et al.
    /// (2019). ``BartOptions/nu`` and ``BartOptions/q`` are not used with these errors.
    public struct ErrorPrior: Sendable, Equatable {
        /// The degrees of freedom of the prior of the variance of a cluster (10); above 2.
        public var nu: Double?
        /// The probability that this variance is below the rough estimate of the error variance (0.95).
        public var q: Double?
        /// The scale of the means of the clusters is the largest residual of the linear regression divided by this (10).
        public var meanScale: Double?
        /// The prior of the concentration reaches up to the value with which about so many clusters are the most likely number (a tenth of the number of rows, rounded
        /// down, at least 2).
        public var maxClusters: Int?
        /// The power of that prior (0.5).
        public var power: Double?
        /// A fixed concentration; `nil`: it is sampled.
        public var concentration: Double?

        /// The parts that are given.
        public init(nu: Double? = nil, q: Double? = nil, meanScale: Double? = nil, maxClusters: Int? = nil, power: Double? = nil, concentration: Double? = nil) {
            self.nu = nu
            self.q = q
            self.meanScale = meanScale
            self.maxClusters = maxClusters
            self.power = power
            self.concentration = concentration
        }

        func set(_ o: inout bart_options) throws {
            func given(_ part: Double?) throws -> Double {
                guard let part else { return .nan }
                guard part.isFinite else { throw BartError.invalidArgument("the parts of the error prior must be finite numbers") }
                return part
            }
            o.error_prior_nu = try given(nu)
            o.error_prior_q = try given(q)
            o.error_prior_mean_scale = try given(meanScale)
            o.error_prior_max_clusters = try given(maxClusters.map(Double.init))
            o.error_prior_power = try given(power)
            o.error_prior_concentration = try given(concentration)
        }
    }

    /// The number of trees.
    public var numTrees: Int
    /// The number of iterations of each chain that are thrown away at its start.
    public var numBurnIn: Int
    /// The number of draws from the posterior distribution, over all chains. 0 (the default): 1500 for binary classification with a sampled k, else 1000.
    public var numSamples: Int
    /// The number of independent Markov chains; 0 for one per thread. Set it for results that do not depend on the number of threads.
    public var numChains: Int
    /// Every how many iterations after the burn-in a draw is kept.
    public var thin: Int
    /// Makes the results reproducible, together with ``numChains``. `nil`: random.
    public var seed: Int32?
    /// The probability that the root of a tree is split, in the prior.
    public var alpha: Double
    /// How fast that probability falls with depth d: alpha (1 + d)^-beta.
    public var beta: Double
    /// How strongly the values of the leaves are shrunk; larger is more. `nil` (the engine's default): 5 with a ``quantile``, else 2.
    public var k: Double?
    /// The quantile of the prior of the error variance at which its rough estimate lies. Regression only.
    public var q: Double
    /// The degrees of freedom of the prior of the error variance. Regression only.
    public var nu: Double
    /// The relative probabilities that the sampler proposes to grow, prune and change a tree.
    public var mhProbSteps: (grow: Double, prune: Double, change: Double)
    /// The number of evenly spaced split values of each predictor; 0 for the values in the data.
    public var numCuts: Int
    /// Whether the chains start from trees drawn from the prior instead of from stumps.
    public var dispersedStarts: Bool
    /// Whether the change step may pick any split, not only those above two leaves.
    public var changeAnyNode: Bool
    /// Whether the shrinkage that ``k`` sets is sampled too; `k` is then its start. `nil` (the engine's default): for classification only.
    public var sampleK: Bool?
    /// Whether the probabilities that predictors are chosen have a sparse prior (Linero 2018): for many predictors of which few matter.
    /// `nil` (the default): that of the model, which is `true`, but `false` for causal effects, whose small averages it shrinks.
    public var sparse: Bool?
    /// How many of the first burn-in iterations grow every tree anew from its root, which helps with many predictors or strong signals.
    public var numWarmStart: Int
    /// With a number such as 30, a factor with more than two levels becomes that many numeric features, each with its levels in a random order,
    /// instead of an indicator per level. Helps when there are many levels. 0: indicators.
    public var factorOrders: Int
    /// Whether the data may have missing values, which then are sent left or right by each split. Otherwise they are an error.
    public var useMissingData: Bool
    /// Whether indicators of missing values become features as well. Needs ``useMissingData``.
    public var missingIndicators: Bool
    /// Whether the kept trees also hold the average response of the training rows in every leaf, for `y_avg` and the posterior moments of
    /// ``BartModel/extractRawNodeData(training:g:)``. It changes no draw, and the model file never holds them. Off by default.
    public var keepLeafYAvg: Bool
    /// `.log`: a regression of the logarithm of the response, for ``Bart/bartMachineExtended(_:_:options:extendedOptions:run:)``, which then needs none of its parts,
    /// ``Bart/bartMachineExtendedCV(_:_:options:extendedOptions:cvOptions:run:)`` and
    /// ``Bart/kFoldCv(_:_:options:extendedOptions:grid:kFolds:foldsVec:lossFunction:probRuleClass:summarizePosteriorVia:run:)``, whose errors are on the scale of the response. All other functions
    /// refuse it: give them the logarithm as the response.
    public var responseTransform: ResponseTransform
    /// A probability strictly between 0 and 1: a regression of that quantile of the response instead of its mean, such as 0.5 for the median (quantile BART). `nil`: the mean.
    /// For ``Bart/bartMachineExtended(_:_:options:extendedOptions:run:)``, which then needs none of its parts, and
    /// ``Bart/kFoldCv(_:_:options:extendedOptions:grid:kFolds:foldsVec:lossFunction:probRuleClass:summarizePosteriorVia:run:)``, whose errors are then the check loss. All other functions refuse it. Not to be
    /// confused with ``q``.
    public var quantile: Double?
    /// R's `nonparametric_errors`: the errors of a regression are not assumed normal. Their distribution, the same at every x, is a Dirichlet-process mixture of normals,
    /// estimated with the trees. For ``Bart/bartMachineExtended(_:_:options:extendedOptions:run:)``, with linear covariates or without; all other functions refuse it.
    /// See ``ExtendedModel/getErrorDensity(grid:confLevel:threads:)``.
    public var nonparametricErrors: Bool
    /// The prior of nonparametric errors, only with ``nonparametricErrors``.
    public var errorPrior = ErrorPrior()
    /// From what the rough estimate of the error variance is computed. Regression only.
    public var varianceEstimate: VarianceEstimate
    /// The rough estimate of the error variance, on the scale of the response squared. `nil`: it is computed. Regression only.
    public var sigSqEst: Double?
    /// How often the columns of the data are tried for splits, relative to each other: a positive weight per column, in their order. The features
    /// of a factor share its weight. `nil`: equal weights.
    public var covPriorVec: [Double]?
    /// Groups of names of columns: columns interact only within groups. A column may be in several. Empty: no constraints.
    /// A column that the model adds, such as `time`, can be named too; if a covariate has that name, the name is the covariate, and the added column is given by its
    /// number from 0, after the covariates, as text (`"5"`).
    public var interactionConstraints: [[String]] = []

    /// The engine's defaults.
    public init() {
        var o = bart_options()
        bart_options_default(&o, MemoryLayout<bart_options>.size)
        self.init(o)
    }

    /// The settings of the engine's struct, without its pointers.
    init(_ o: bart_options) {
        numTrees = Int(o.num_trees)
        numBurnIn = Int(o.num_burn_in)
        numSamples = Int(o.num_samples)
        numChains = Int(o.num_chains)
        thin = Int(o.thin)
        seed = o.has_seed != 0 ? o.seed : nil
        alpha = o.alpha
        beta = o.beta
        k = o.k.isNaN ? nil : o.k
        q = o.q
        nu = o.nu
        mhProbSteps = (o.mh_prob_steps.0, o.mh_prob_steps.1, o.mh_prob_steps.2)
        numCuts = Int(o.num_cuts)
        dispersedStarts = o.dispersed_starts != 0
        changeAnyNode = o.change_any_node != 0
        sampleK = o.sample_k < 0 ? nil : o.sample_k != 0
        sparse = o.sparse < 0 ? nil : o.sparse != 0
        numWarmStart = Int(o.num_warm_start)
        factorOrders = Int(o.factor_orders)
        useMissingData = o.use_missing_data != 0
        missingIndicators = o.missing_indicators != 0
        keepLeafYAvg = o.keep_leaf_y_avg != 0
        responseTransform = ResponseTransform(rawValue: o.response_transform) ?? .none
        quantile = o.quantile.isNaN ? nil : o.quantile
        nonparametricErrors = o.nonparametric_errors != 0
        varianceEstimate = VarianceEstimate(rawValue: o.s_sq_y) ?? .ols
        sigSqEst = o.sig_sq_est.isNaN ? nil : o.sig_sq_est
        covPriorVec = nil
    }

    /// These settings with the best ones of a cross-validation (the first of its table).
    func withBest(_ stats: Results, regression: Bool) throws -> BartOptions {
        func first(_ name: String) throws -> Double { try stats.vector(name)[0] }
        var best = self
        best.numTrees = Int(try first("num_trees"))
        best.k = try first("k")
        best.alpha = try first("alpha")
        let cuts = try first("num_cuts")
        best.numCuts = cuts.isNaN ? 0 : Int(cuts)
        if regression {
            best.nu = try first("nu")
            best.q = try first("q")
        }
        return best
    }

    private static func int32(_ value: Int, _ name: String) throws -> Int32 {
        guard let converted = Int32(exactly: value) else { throw BartError.invalidArgument("\(name) is too large") }
        return converted
    }

    /// Makes the struct for a call about these data.
    /// `added`: the columns that a model built on the fits adds after those of the data, which interaction groups may name.
    func withCOptions<R>(for data: DataTable, classification: Bool, added: [String] = [], _ body: (UnsafePointer<bart_options>) throws -> R) throws -> R {
        var o = bart_options()
        bart_options_default(&o, MemoryLayout<bart_options>.size)
        o.classification = classification ? 1 : 0
        o.num_trees = try Self.int32(numTrees, "numTrees")
        o.num_burn_in = try Self.int32(numBurnIn, "numBurnIn")
        o.num_samples = try Self.int32(numSamples, "numSamples")
        o.num_chains = try Self.int32(numChains, "numChains")
        o.thin = try Self.int32(thin, "thin")
        o.has_seed = seed == nil ? 0 : 1
        o.seed = seed ?? 0
        o.alpha = alpha
        o.beta = beta
        o.k = k ?? .nan
        o.q = q
        o.nu = nu
        o.mh_prob_steps = (mhProbSteps.grow, mhProbSteps.prune, mhProbSteps.change)
        o.num_cuts = try Self.int32(numCuts, "numCuts")
        o.dispersed_starts = dispersedStarts ? 1 : 0
        o.change_any_node = changeAnyNode ? 1 : 0
        o.sample_k = sampleK.map { $0 ? 1 : 0 } ?? -1
        o.sparse = sparse.map { $0 ? 1 : 0 } ?? -1
        o.num_warm_start = try Self.int32(numWarmStart, "numWarmStart")
        o.factor_orders = try Self.int32(factorOrders, "factorOrders")
        o.use_missing_data = useMissingData ? 1 : 0
        o.missing_indicators = missingIndicators ? 1 : 0
        o.keep_leaf_y_avg = keepLeafYAvg ? 1 : 0
        o.response_transform = responseTransform.rawValue
        if let quantile, quantile.isNaN { throw BartError.invalidArgument("quantile must be strictly between 0 and 1.") } // NaN is C's "none"
        o.quantile = quantile ?? .nan
        o.nonparametric_errors = nonparametricErrors ? 1 : 0
        try errorPrior.set(&o)
        o.s_sq_y = varianceEstimate.rawValue
        o.sig_sq_est = sigSqEst ?? .nan
        if let weights = covPriorVec, weights.count != data.names.count {
            throw BartError.invalidArgument("covPriorVec has \(weights.count) weights, the data \(data.names.count) columns")
        }
        var starts: [Int32] = [0]
        var members: [Int32] = []
        for group in interactionConstraints {
            members += try group.map { name in
                if !data.names.contains(name), let at = added.firstIndex(of: name) {
                    return Int32(data.names.count + at)
                }
                if !data.names.contains(name), name.utf8.allSatisfy({ (48...57).contains($0) }), let at = Int32(name), at < data.names.count + added.count {
                    return at
                }
                return try data.index(of: name)
            }
            starts.append(Int32(members.count))
        }
        members.append(0) // never empty, so that there is an address
        let weights = covPriorVec ?? [0]
        let hasWeights = covPriorVec != nil
        let numGroups = Int32(interactionConstraints.count)
        return try weights.withUnsafeBufferPointer { w in
            try starts.withUnsafeBufferPointer { s in
                try members.withUnsafeBufferPointer { m in
                    o.cov_prior_vec = hasWeights ? w.baseAddress : nil
                    o.num_interaction_groups = numGroups
                    o.interaction_group_starts = numGroups > 0 ? s.baseAddress : nil
                    o.interaction_columns = numGroups > 0 ? m.baseAddress : nil
                    return try withUnsafePointer(to: &o, body)
                }
            }
        }
    }
}

/// A flag that stops the calls it is given to, from any thread or task: `request()` makes them throw ``BartError/interrupted(_:)`` within
/// about 0.1 seconds. It stays raised until ``reset()``.
public final class StopFlag: @unchecked Sendable {
    let pointer: OpaquePointer
    private let lock = NSLock()
    private var requested = false

    /// A flag that is not raised.
    public init() {
        guard let stop = bart_stop_new() else { fatalError("out of memory") }
        pointer = stop
    }

    deinit {
        bart_stop_free(pointer)
    }

    /// Stops the calls that have this flag.
    public func request() {
        lock.lock()
        requested = true
        lock.unlock()
        bart_stop_request(pointer)
    }

    /// Lowers the flag, for further calls.
    public func reset() {
        lock.lock()
        requested = false
        lock.unlock()
        bart_stop_reset(pointer)
    }

    /// Whether the flag is raised.
    public var isRequested: Bool {
        lock.lock()
        defer { lock.unlock() }
        return requested
    }
}

/// How a call runs. Nothing here changes a result, as long as ``BartOptions/numChains`` is set.
public struct RunOptions {
    /// The most threads the engine uses. (An engine that was compiled with the package uses one; see the README.)
    public var threads: Int
    /// Is told the share of the work that is done, on the thread of the call, and returns whether to go on.
    public var progress: ((Double) -> Bool)?
    /// Stops the call from elsewhere.
    public var stop: StopFlag?
    /// Whether what R prints with `verbose = TRUE` is printed, line for line: the messages of ``Bart/bartMachineClasses(_:_:options:run:)``,
    /// ``Bart/bartMachineClassesCV(_:_:options:extendedOptions:cvOptions:run:)`` and the functions that fit an ``ExtendedModel`` or a ``BcfModel`` to the standard output, and to the standard error the warning of
    /// ``Bart/varSelectionByPermute(_:_:options:numReplicates:numPermutations:numTrees:alpha:run:)`` and its cross-validated relative when the
    /// permutations are too few to select anything. Other calls print nothing, and neither does the building of a ``WrapperModel``.
    /// Printed always, verbose or not: the warning that a covariate with the name of a column that the model adds, such as `time`, has another name in the trees.
    public var verbose: Bool
    /// Whether the trees of the model that ``Bart/bartMachine(_:_:options:run:)``, ``Bart/bartMachineCV(_:_:options:cvOptions:run:)``,
    /// ``Bart/bartMachineExtended(_:_:options:extendedOptions:run:)``, ``Bart/bartMachineExtendedCV(_:_:options:extendedOptions:cvOptions:run:)`` or ``Bart/bartMachineOrdinal(_:_:labels:options:extendedOptions:run:)`` builds are also drawn to PNG
    /// files in the working directory, a file per posterior sample with its trees side by side: `BART_sample_00001.png`, `BART_sample_00002.png`, ... (R's
    /// `print_tree_illustrations`). At a split is its rule, which sends a row to the left, at a leaf its value. This is slow, and there are as many files as
    /// samples: use it with few trees and samples. As in R, models of three or more classes and those built on the fits (causal effects, survival, ...)
    /// refuse it; calls that build no model for the user draw nothing.
    public var printTreeIllustrations: Bool

    /// - Parameters:
    ///   - threads: the most threads the engine uses; `nil`: one per processor
    ///   - progress: is told the share of the work that is done and returns whether to go on
    ///   - stop: stops the call from elsewhere
    ///   - verbose: whether to print what R prints with `verbose = TRUE`
    ///   - printTreeIllustrations: whether to draw the trees of the model to files
    public init(threads: Int? = nil, progress: ((Double) -> Bool)? = nil, stop: StopFlag? = nil, verbose: Bool = false, printTreeIllustrations: Bool = false) {
        self.threads = threads ?? ProcessInfo.processInfo.activeProcessorCount
        self.progress = progress
        self.stop = stop
        self.verbose = verbose
        self.printTreeIllustrations = printTreeIllustrations
    }

    /// For the models that R does not draw
    func refuseTreeIllustrations(_ models: String) throws {
        if printTreeIllustrations {
            throw BartError.invalidArgument("printTreeIllustrations is not available for \(models)")
        }
    }

    private final class Box {
        let call: (Double) -> Bool
        init(_ call: @escaping (Double) -> Bool) { self.call = call }
    }

    func threadCount() throws -> Int32 {
        guard threads >= 1, let count = Int32(exactly: threads) else {
            throw BartError.invalidArgument("the number of threads must be at least 1")
        }
        return count
    }

    /// Makes a call with the flag set for this thread and the progress function as C wants it. Swift functions cannot throw into C, so nothing
    /// can leave the progress function but its answer.
    func run(_ body: (bart_progress?, UnsafeMutableRawPointer?) throws -> Void) throws {
        if let stop {
            bart_set_stop(stop.pointer)
        }
        defer {
            if stop != nil {
                bart_set_stop(nil)
            }
        }
        guard let progress else { return try body(nil, nil) }
        let box = Unmanaged.passRetained(Box(progress))
        defer { box.release() }
        try body({ share, user in
            Unmanaged<Box>.fromOpaque(user!).takeUnretainedValue().call(share) ? 0 : 1
        }, box.toOpaque())
    }
}
