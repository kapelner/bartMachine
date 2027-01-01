import CBart
import Foundation

/// The convergence of the draws after the burn-in so far, the same number from every chain: the list `convergence` of R's `bart_machine_progress()`.
public struct BuildConvergence: Sendable, Equatable {
    /// How well the chains agree on one quantity. The numbers are NaN where they are not known.
    public struct Diagnostic: Sendable, Equatable {
        /// `f(x)`, with the largest R-hat and the smallest effective sizes of ``BuildConvergence/numRows`` training rows, or `sigma^2`, if the model has a single one.
        public let quantity: String
        /// The split R-hat, about 1 when the chains agree.
        public let rhat: Double
        /// The effective sample size of the bulk of the distribution.
        public let essBulk: Double
        /// The effective sample size of its tails.
        public let essTail: Double
    }

    /// One for each quantity.
    public let diagnostics: [Diagnostic]
    /// The number of training rows whose f(x) was compared.
    public let numRows: Int
    /// The number of chains.
    public let numChains: Int
    /// The draws of each of them.
    public let numDrawsPerChain: Int
    /// If more than 1, only 1 of every so many of these draws was used.
    public let every: Int
    /// Why there are no numbers; `nil` if there are.
    public let reason: String?
}

/// How far a ``BartMachineBuild`` is: what R's `bart_machine_progress()` returns.
public struct BuildProgress: Sendable, Equatable {
    /// How many iterations each chain has done, burn-in included. With several ``models``, those of all chains for the first model, then for the second, ...
    public let iterations: [Int]
    /// How many each will do. With several ``models``, the sum of ``numIterationsByModel``.
    public let numIterations: Int
    /// How many iterations each chain will do for every one of the ``models``; a single number without them.
    public let numIterationsByModel: [Int]
    /// The draws after the burn-in so far, of all chains; with several models those that all of them have, and for causal effects those of the outcome model.
    public let numSamplesCompleted: Int
    /// The draws that were asked for.
    public let numSamples: Int
    /// The share of the iterations that is done; with several models or a cross-validation, about the share of all the work.
    public let progress: Double
    /// Whether nothing runs any more.
    public let done: Bool
    /// Whether ``BartMachineBuild/bartMachineStop(verbose:)`` ended the build.
    public let stopped: Bool
    /// Whether it ended by an error, which ``BartMachineBuild/bartMachineWait(stop:)`` throws.
    public let failed: Bool
    /// The minutes since the build began, or that it took.
    public let timeElapsedInMin: Double
    /// In minutes; `nil` before the first iteration, after a stop and when done.
    public let timeRemainingEstimate: Double?
    /// The names of the models, if several belong together (propensity scores and outcome, types of event, the parts of a hurdle model, the binary models of the
    /// sequential multiclass method); else `nil`.
    public let models: [String]?
    /// Of a cross-validation, about the share of it that is done: ``iterations`` and ``numSamplesCompleted`` are those of the model after it. Else `nil`.
    public let crossValidated: Double?
    /// The convergence so far; `nil` if it was not asked for, and for the kinds of model that do not show their draws.
    public let convergence: BuildConvergence?
    /// The sampling error of the mean prediction, as a share of the variance of the response. It falls as chains or draws are added and is no sign of convergence. `nil`
    /// where it is not known.
    public let samplingError: Double?

    /// `texts`: the entries that are texts, by name
    init(_ r: Results, texts: [String: [String]]) throws {
        func known(_ name: String) throws -> Double? {
            guard r[name] != nil else { return nil }
            let value = try r.scalar(name)
            return value.isNaN ? nil : value
        }
        iterations = try r.integers("iterations")
        numIterationsByModel = try r.integers("num_iterations")
        numIterations = numIterationsByModel.reduce(0, +)
        numSamplesCompleted = Int(try r.scalar("num_samples_completed"))
        numSamples = Int(try r.scalar("num_samples"))
        progress = try r.scalar("progress")
        done = try r.scalar("done") != 0
        stopped = try r.scalar("stopped") != 0
        failed = try r.scalar("failed") != 0
        timeElapsedInMin = try r.scalar("time_elapsed_in_min")
        timeRemainingEstimate = try known("time_remaining_estimate")
        models = texts["models"]
        crossValidated = try known("cross_validated")
        samplingError = try known("sampling_error")
        convergence = try texts["convergence_quantity"].map { quantities in
            let number = { (name: String) in Int(try r.scalar("convergence_" + name)) }
            let rhat = try r.vector("convergence_rhat"), bulk = try r.vector("convergence_ess_bulk"), tail = try r.vector("convergence_ess_tail")
            let reason = texts["convergence_reason"]?.first ?? ""
            return BuildConvergence(
                diagnostics: quantities.enumerated().map { .init(quantity: $1, rhat: rhat[$0], essBulk: bulk[$0], essTail: tail[$0]) }, numRows: try number("num_rows"),
                numChains: try number("num_chains"), numDrawsPerChain: try number("num_draws_per_chain"), every: try number("every"), reason: reason.isEmpty ? nil : reason)
        }
    }
}

/// The draws so far, with an element for every iteration of every chain, the burn-in included, chain after chain: R's data frame `draws`.
public struct BuildDraws: Sendable, Equatable {
    /// The chain of each, from 1.
    public let chain: [Int]
    /// Its iteration, from 0, the start of the chain.
    public let iteration: [Int]
    /// sigma^2; `nil` if the model has no single one.
    public let sigsq: [Double]?
    /// The number of leaves of all trees.
    public let numLeaves: [Int]
}

/// What ``BartMachineBuild/bartMachineWatch(timeDelayInSeconds:verbose:stop:onPlot:)`` shows of a build.
public struct WatchedProgress: Sendable {
    /// What ``BartMachineBuild/bartMachineProgress(verbose:convergence:)`` gives, at the time of the plot.
    public let progress: BuildProgress
    /// The draws in the plot.
    public let draws: BuildDraws
    /// The plot; `nil` before the first iteration.
    public let figure: Figure?
}

/// Owns the engine's build.
private final class BuildHandle: @unchecked Sendable {
    let pointer: OpaquePointer
    init(_ pointer: OpaquePointer) { self.pointer = pointer }
    deinit { bart_build_free(pointer) } // which does not wait for its thread
}

/// A model that the engine is building in the background, on threads of its own, made by the functions of ``Bart`` whose names end in `NoWait`, such as
/// ``Bart/bartMachineNoWait(_:_:options:run:)`` (R's `wait = FALSE`). It is no model yet: ``bartMachineWait(stop:)`` returns `Model`, what the function without `NoWait`
/// returns, a ``CvFit`` of a cross-validation. Its ``description`` is what R prints of it.
///
/// Several threads can use it at once. When nothing refers to it any more, the build is given up; a model that it returned stays.
public final class BartMachineBuild<Model>: @unchecked Sendable {
    private let handle: BuildHandle
    private let complete: (OpaquePointer) throws -> Model
    private let lock = NSLock()
    private var model: Model?

    /// Takes over the engine's build. `complete` makes the model of it when it is done.
    convenience init(_ build: OpaquePointer, _ complete: @escaping (OpaquePointer) throws -> Model) {
        self.init(BuildHandle(build), complete)
    }

    private init(_ handle: BuildHandle, _ complete: @escaping (OpaquePointer) throws -> Model) {
        self.handle = handle
        self.complete = complete
    }

    /// The same build, whose model is given in another form.
    func giving<Other>(_ other: @escaping (Model) throws -> Other) -> BartMachineBuild<Other> {
        let complete = self.complete
        return BartMachineBuild<Other>(handle) { try other(complete($0)) }
    }

    private var build: OpaquePointer { handle.pointer }

    /// Asks the engine how far the build is, and gives its answer to `body` for the time of the call.
    private func now<R>(convergence: Bool, draws: Bool = false, _ body: (OpaquePointer) throws -> R) throws -> R {
        var out: OpaquePointer?
        try check(draws ? bart_build_progress_draws(build, &out) : convergence ? bart_build_progress_convergence(build, &out) : bart_build_progress(build, &out))
        defer { bart_results_free(out) }
        return try body(out!)
    }

    /// How far the model is, and how well its chains agree so far (R's `bart_machine_progress()`).
    /// - Parameters:
    ///   - verbose: whether to also print it, as R does
    ///   - convergence: whether to calculate ``BuildProgress/convergence`` and ``BuildProgress/samplingError``, which can take a second or two when there are many draws: a
    ///     loop that asks often turns it off. Only the builds of ``BartModel`` and ``ExtendedModel`` without a cross-validation have them. They only inform: a small R-hat does
    ///     not prove convergence, and stopping when it looks good makes it too optimistic
    public func bartMachineProgress(verbose: Bool = false, convergence: Bool = true) throws -> BuildProgress {
        try now(convergence: convergence) { results in
            if verbose { print(try textOf { bart_build_text(results, 0, $0, $1) }, terminator: "") }
            return try BuildProgress(Results(copying: results), texts: Self.texts(results))
        }
    }

    private static func texts(_ results: OpaquePointer) -> [String: [String]] {
        var texts: [String: [String]] = [:]
        for i in 0..<bart_results_count(results) {
            let count = bart_results_num_texts(results, i)
            if count > 0 { texts[String(cString: bart_results_name(results, i))] = (0..<count).map { String(cString: bart_results_text(results, i, $0)) } }
        }
        return texts
    }

    private func look(verbose: Bool) throws -> WatchedProgress {
        try now(convergence: true, draws: true) { results in
            if verbose { print(try textOf { bart_build_text(results, 0, $0, $1) }, terminator: "") }
            var figure: OpaquePointer?
            try check(bart_plot_build(results, &figure))
            let drawn = figure.map { Figure($0) }
            let r = try Results(copying: results)
            let draws = BuildDraws(chain: try r.integers("draws_chain"), iteration: try r.integers("draws_iteration"),
                                   sigsq: r["draws_sigsq"] == nil ? nil : try r.vector("draws_sigsq"), numLeaves: try r.integers("draws_num_leaves"))
            return WatchedProgress(progress: try BuildProgress(r, texts: Self.texts(results)), draws: draws, figure: drawn)
        }
    }

    /// Plots the draws so far until the build has ended (R's `bart_machine_watch()`): sigma^2, or the number of leaves of a model without a single one, of every chain by iteration, with a
    /// gray line at the end of the burn-in and the convergence so far as subtitle. Watching does not change the model.
    ///
    /// ```swift
    /// try build.bartMachineWatch(timeDelayInSeconds: 1) { now in
    ///     try now.figure!.png(width: 800, height: 550).write(to: file)    // or show it in a view
    ///     return true
    /// }
    /// ```
    ///
    /// It throws ``BartError/invalidArgument(_:)`` for the kinds of model that do not show their draws while they are built, those whose progress has no ``BuildProgress/convergence``.
    /// - Parameters:
    ///   - timeDelayInSeconds: the time between two plots, at least 0.1; `nil` plots once
    ///   - verbose: whether to also print the progress every time, as R does
    ///   - stop: ends the watching with ``BartError/interrupted(_:)``, not the build
    ///   - onPlot: gets every plot, on this thread, but none before the first iteration, and returns whether to go on; `false` ends the watching, not the build
    /// - Returns: the last look, with its figure and draws
    @discardableResult
    public func bartMachineWatch(timeDelayInSeconds: Double? = 5, verbose: Bool = false, stop: StopFlag? = nil,
                                 onPlot: ((WatchedProgress) throws -> Bool)? = nil) throws -> WatchedProgress {
        if let seconds = timeDelayInSeconds, !(seconds >= 0.1 && seconds.isFinite) {
            throw BartError.invalidArgument("timeDelayInSeconds must be at least 0.1, or nil to plot once")
        }
        while true {
            let now = try look(verbose: verbose)
            var goOn = true
            if let onPlot, now.figure != nil { goOn = try onPlot(now) }
            guard let seconds = timeDelayInSeconds, goOn, !now.progress.done else { return now }
            try RunOptions(threads: 1, stop: stop).run { _, _ in try check(bart_build_wait(build, seconds, nil)) }
        }
    }

    /// Ends the build early, and returns at once (R's `bart_machine_stop()`). ``bartMachineWait(stop:)`` then gives the model with the draws that were made after the burn-in, the
    /// same number from every chain: the chains behind the furthest one first catch up with it, and the last ones that are less than half as far are left out. It is the model that a run
    /// with its seed, chains and samples gives. A build that has ended stays as it is. (A ``StopFlag``, in contrast, gives a fit up.)
    ///
    /// The forests of all classes, of all types of event and of both parts of a hurdle model have the same draws after a stop. Causal effects need the propensity scores, and the model of
    /// a cross-validation the best setting: a stop before these are complete leaves no model, and one after them only shortens the outcome model, or the last model.
    /// - Parameter verbose: whether to print what R prints
    /// - Returns: whether there was something to stop
    @discardableResult
    public func bartMachineStop(verbose: Bool = false) throws -> Bool {
        var wasRunning: Int32 = 0
        try check(bart_build_stop(build, &wasRunning))
        if verbose { print(String(cString: bart_build_stop_text(wasRunning)), terminator: "") }
        return wasRunning != 0
    }

    /// Waits until the model is built and returns it (R's `bart_machine_wait()`), the same one every time. With a seed it is the model of the function without `NoWait`. It throws
    /// ``BartError/failed(_:)`` if the build failed, or was stopped before there was a model: before the burn-in was over, while propensity scores were estimated or during a
    /// cross-validation.
    /// - Parameter stop: ends the waiting with ``BartError/interrupted(_:)``, not the build
    public func bartMachineWait(stop: StopFlag? = nil) throws -> Model {
        try RunOptions(threads: 1, stop: stop).run { _, _ in try check(bart_build_wait(build, -1, nil)) }
        lock.lock()
        defer { lock.unlock() }
        if let model { return model }
        let made = try complete(build)
        model = made
        return made
    }
}

extension BartMachineBuild: CustomStringConvertible {
    /// What R prints of the build: how far it is.
    public var description: String {
        let text = try? now(convergence: true) { results in try textOf { bart_build_text(results, 1, $0, $1) } }
        return text?.trimmingCharacters(in: .newlines) ?? "BartMachineBuild"
    }
}

extension RunOptions {
    /// Refuses what a build in the background cannot call, and gives these options for the model that is made of it.
    fileprivate func forBuild() throws -> RunOptions {
        guard progress == nil, stop == nil else {
            throw BartError.invalidArgument("progress and stop are not for a build in the background: use its bartMachineProgress() and bartMachineStop() instead")
        }
        return self
    }
}

extension Bart {
    /// ``bartMachine(_:_:options:run:)`` in the background (R's `bartMachine(wait = FALSE)`): returns at once, while threads of the engine build the model. It has a name of its own as it
    /// returns another type; so have the other functions that build a model.
    /// - Parameters:
    ///   - data: the predictors, which the engine copies
    ///   - response: what to predict, one value per row
    ///   - options: the settings
    ///   - run: the number of threads; a progress function and a flag are refused
    public static func bartMachineNoWait(_ data: DataTable, _ response: Response, options: BartOptions = BartOptions(),
                                         run: RunOptions = RunOptions()) throws -> BartMachineBuild<BartModel> {
        let run = try run.forBuild()
        var started: OpaquePointer?
        try build(data, response, options, run) { table, y, o, _, _ in
            try printMessages(run.verbose) { bart_fit_messages(table, o, response.classLabels?.positive, 0, $0, $1) }
            try check(bart_fit_start(table, y, o, try run.threadCount(), &started))
        }
        let labels = response.classLabels
        return BartMachineBuild(started!) { try builtModel($0, labels, run) }
    }

    /// ``bartMachineExtended(_:_:options:extendedOptions:run:)`` in the background, as ``bartMachineNoWait(_:_:options:run:)``.
    /// - Parameters:
    ///   - data: the predictors, with the linear covariates and the groups among them
    ///   - response: numbers or two classes, one value per row
    ///   - options: the settings of the trees and the sampler
    ///   - extendedOptions: the parts
    ///   - run: the number of threads
    public static func bartMachineExtendedNoWait(_ data: DataTable, _ response: Response, options: BartOptions = BartOptions(),
                                                 extendedOptions: ExtendedOptions = ExtendedOptions(), run: RunOptions = RunOptions()) throws -> BartMachineBuild<ExtendedModel> {
        let run = try run.forBuild()
        var started: OpaquePointer?
        let labels = response.classLabels.map { [$0.positive, $0.negative] }
        try extendedOptions.withCOptions(y: labels == nil ? response.values : nil, rows: data.rowCount) { e in
            try withCStrings(labels ?? []) { names in
                try build(data, response, options, run) { table, y, o, _, _ in
                    try printMessages(run.verbose) { bart_extended_fit_messages(table, o, e, 0, response.classLabels?.positive, 0, $0, $1) }
                    try check(bart_fit_extended_start(table, y, labels == nil ? nil : names, o, e, try run.threadCount(), &started))
                }
            }
        }
        return extendedBuild(started!, run)
    }

    /// ``bartMachineOrdinal(_:_:labels:options:extendedOptions:run:)`` in the background, as ``bartMachineNoWait(_:_:options:run:)``.
    /// - Parameters:
    ///   - data: the predictors
    ///   - response: the label of every row
    ///   - labels: the labels from the lowest to the highest, at least three, each of which occurs
    ///   - options: the settings of the trees and the sampler
    ///   - extendedOptions: the link, and a linear part or random intercepts, if any
    ///   - run: the number of threads
    public static func bartMachineOrdinalNoWait(_ data: DataTable, _ response: [String], labels: [String], options: BartOptions = BartOptions(),
                                                extendedOptions: ExtendedOptions = ExtendedOptions(), run: RunOptions = RunOptions()) throws -> BartMachineBuild<ExtendedModel> {
        let run = try run.forBuild()
        var started: OpaquePointer?
        try withOrdinalCall(data, response, labels, options, extendedOptions) { c in
            try printMessages(run.verbose) { bart_extended_fit_messages(c.table, c.o, c.e, 1, nil, 0, $0, $1) }
            try check(bart_fit_ordinal_start(c.table, c.level, c.names, c.count, c.o, c.e, try run.threadCount(), &started))
        }
        return extendedBuild(started!, run)
    }

    private static func extendedBuild(_ started: OpaquePointer, _ run: RunOptions) -> BartMachineBuild<ExtendedModel> {
        BartMachineBuild(started) { try builtExtended($0, run) }
    }

    // ---- the models of a build that is done

    private static func builtModel(_ build: OpaquePointer, _ labels: ClassLabels?, _ run: RunOptions) throws -> BartModel {
        var model: OpaquePointer?
        try check(bart_build_model(build, &model))
        return try BartModel(model!, classLabels: labels).illustrated(run)
    }

    private static func builtExtended(_ build: OpaquePointer, _ run: RunOptions) throws -> ExtendedModel {
        var model: OpaquePointer?
        try check(bart_build_extended(build, &model))
        let built = try ExtendedModel(model!)
        if run.printTreeIllustrations { _ = try built.trees().illustrated(run) }
        return built
    }

    private static func builtMulticlass(_ build: OpaquePointer) throws -> MulticlassModel {
        var model: OpaquePointer?
        try check(bart_build_multiclass(build, &model))
        return try MulticlassModel(model!)
    }

    private static func builtWrapper(_ build: OpaquePointer) throws -> WrapperModel {
        var model: OpaquePointer?
        try check(bart_build_wrapper(build, &model))
        return try WrapperModel.fitted(model!)
    }

    private static func builtBcf(_ build: OpaquePointer) throws -> BcfModel {
        var model: OpaquePointer?
        try check(bart_build_bcf(build, &model))
        return try BcfModel.fitted(model!)
    }

    // ---- three or more classes

    /// ``bartMachineMulticlass(_:_:options:multiclassOptions:run:)`` in the background, as ``bartMachineNoWait(_:_:options:run:)``.
    /// - Parameters:
    ///   - data: the predictors
    ///   - response: ``Response/classes(_:positive:)`` of three or more classes
    ///   - options: the settings of the fits
    ///   - multiclassOptions: the method and its settings
    ///   - run: the number of threads
    public static func bartMachineMulticlassNoWait(_ data: DataTable, _ response: Response, options: BartOptions = BartOptions(),
                                                   multiclassOptions: MulticlassOptions = MulticlassOptions(),
                                                   run: RunOptions = RunOptions()) throws -> BartMachineBuild<MulticlassModel> {
        let run = try run.forBuild()
        var started: OpaquePointer?
        try MulticlassModel.build(data, response, options, multiclassOptions, run) { table, y, labels, numClasses, o, m, _, _ in
            try printMessages(run.verbose) { bart_multiclass_fit_messages(numClasses, m, $0, $1) }
            try check(bart_fit_multiclass_start(table, y, labels, numClasses, o, m, try run.threadCount(), &started))
        }
        return BartMachineBuild(started!) { try builtMulticlass($0) }
    }

    /// ``bartMachineClasses(_:_:options:run:)`` in the background, as ``bartMachineNoWait(_:_:options:run:)``.
    /// - Parameters:
    ///   - data: the predictors
    ///   - response: numbers or classes, one value per row
    ///   - options: the settings
    ///   - run: the number of threads
    public static func bartMachineClassesNoWait(_ data: DataTable, _ response: Response, options: BartOptions = BartOptions(),
                                                run: RunOptions = RunOptions()) throws -> BartMachineBuild<SavedModel> {
        response.allClasses != nil ? try bartMachineMulticlassNoWait(data, response, options: options, run: run).giving { .multiclass($0) }
            : try bartMachineNoWait(data, response, options: options, run: run).giving { .bart($0) }
    }

    // ---- causal effects and the models built on the fits

    /// ``bartMachineCausal(_:treatment:y:options:wrapperOptions:run:)`` in the background, as ``bartMachineNoWait(_:_:options:run:)``. Its propensity scores are estimated first: stopped
    /// before they are complete, there is no model.
    /// - Parameters:
    ///   - covariates: the covariates
    ///   - treatment: 0 or 1 per row
    ///   - y: the response
    ///   - options: the settings of the fits
    ///   - wrapperOptions: the settings of the model
    ///   - run: the number of threads
    public static func bartMachineCausalNoWait(_ covariates: DataTable, treatment: [Double], y: [Double], options: BartOptions = BartOptions(),
                                               wrapperOptions: WrapperOptions = WrapperOptions(), run: RunOptions = RunOptions()) throws -> BartMachineBuild<WrapperModel> {
        BartMachineBuild(try causal(covariates, treatment, y, options, wrapperOptions, run.forBuild(), inBackground: true)) { try builtWrapper($0) }
    }

    /// ``bartMachineBcf(_:treatment:y:options:bcfOptions:run:)`` in the background, as ``bartMachineNoWait(_:_:options:run:)``. Its propensity scores are estimated first: stopped before
    /// they are complete, there is no model.
    /// - Parameters:
    ///   - covariates: the covariates, without missing values and without a column named `propensity`
    ///   - treatment: 0 or 1 per row, both present
    ///   - y: the response
    ///   - options: the settings of the forest of mu and of the sampler
    ///   - bcfOptions: the settings of the forest of the effect, the propensity scores and the average effects
    ///   - run: the number of threads
    public static func bartMachineBcfNoWait(_ covariates: DataTable, treatment: [Double], y: [Double], options: BartOptions = BcfModel.defaultOptions,
                                            bcfOptions: BcfOptions = BcfOptions(), run: RunOptions = RunOptions()) throws -> BartMachineBuild<BcfModel> {
        BartMachineBuild(try bcf(covariates, treatment, y, options, bcfOptions, run.forBuild(), inBackground: true)) { try builtBcf($0) }
    }

    /// ``bartMachineSurvival(_:time:event:options:wrapperOptions:run:)`` in the background, as ``bartMachineNoWait(_:_:options:run:)``.
    /// - Parameters:
    ///   - covariates: the covariates
    ///   - time: the positive time of every row
    ///   - event: 1 for an event, 0 for censoring, per row
    ///   - options: the settings of the fit
    ///   - wrapperOptions: the settings of the model
    ///   - run: the number of threads
    public static func bartMachineSurvivalNoWait(_ covariates: DataTable, time: [Double], event: [Int], options: BartOptions = BartOptions(),
                                                 wrapperOptions: WrapperOptions = WrapperOptions(), run: RunOptions = RunOptions()) throws -> BartMachineBuild<WrapperModel> {
        BartMachineBuild(try survival(covariates, time, event, options, wrapperOptions, run.forBuild(), inBackground: true)) { try builtWrapper($0) }
    }

    /// ``bartMachineCompetingRisks(_:time:event:options:wrapperOptions:run:)`` in the background, as ``bartMachineNoWait(_:_:options:run:)``.
    /// - Parameters:
    ///   - covariates: the covariates
    ///   - time: the positive time of every row
    ///   - event: the type of event, 1, 2, ..., or 0 for censoring, per row; at least two types
    ///   - options: the settings of the fits
    ///   - wrapperOptions: the settings of the model
    ///   - run: the number of threads
    public static func bartMachineCompetingRisksNoWait(_ covariates: DataTable, time: [Double], event: [Int], options: BartOptions = BartOptions(),
                                                       wrapperOptions: WrapperOptions = WrapperOptions(),
                                                       run: RunOptions = RunOptions()) throws -> BartMachineBuild<WrapperModel> {
        BartMachineBuild(try competingRisks(covariates, time, event, options, wrapperOptions, run.forBuild(), inBackground: true)) { try builtWrapper($0) }
    }

    /// ``bartMachineRecurrent(_:eventTimes:endTime:options:wrapperOptions:run:)`` in the background, as ``bartMachineNoWait(_:_:options:run:)``.
    /// - Parameters:
    ///   - covariates: the covariates, a row per subject
    ///   - eventTimes: the times of the events of every subject, increasing and not after its end time; empty for none
    ///   - endTime: the end of the observation of every subject
    ///   - options: the settings of the fit
    ///   - wrapperOptions: the settings of the model
    ///   - run: the number of threads
    public static func bartMachineRecurrentNoWait(_ covariates: DataTable, eventTimes: [[Double]], endTime: [Double], options: BartOptions = BartOptions(),
                                                  wrapperOptions: WrapperOptions = WrapperOptions(), run: RunOptions = RunOptions()) throws -> BartMachineBuild<WrapperModel> {
        BartMachineBuild(try recurrent(covariates, eventTimes, endTime, options, wrapperOptions, run.forBuild(), inBackground: true)) { try builtWrapper($0) }
    }

    /// ``bartMachineHurdle(_:y:options:wrapperOptions:run:)`` in the background, as ``bartMachineNoWait(_:_:options:run:)``.
    /// - Parameters:
    ///   - covariates: the covariates
    ///   - y: the response, not negative, with zeros and at least 5 positive values
    ///   - options: the settings of the fits
    ///   - wrapperOptions: the settings of the model
    ///   - run: the number of threads
    public static func bartMachineHurdleNoWait(_ covariates: DataTable, y: [Double], options: BartOptions = BartOptions(),
                                               wrapperOptions: WrapperOptions = WrapperOptions(), run: RunOptions = RunOptions()) throws -> BartMachineBuild<WrapperModel> {
        BartMachineBuild(try hurdle(covariates, y, options, wrapperOptions, run.forBuild(), inBackground: true)) { try builtWrapper($0) }
    }

    /// ``bartMachineCount(_:y:options:wrapperOptions:run:)`` in the background, as ``bartMachineNoWait(_:_:options:run:)``.
    /// - Parameters:
    ///   - covariates: the covariates
    ///   - y: the counts: whole numbers, not negative and not all 0
    ///   - options: the settings of the fit
    ///   - wrapperOptions: the settings of the model
    ///   - run: the number of threads
    public static func bartMachineCountNoWait(_ covariates: DataTable, y: [Double], options: BartOptions = BartOptions(),
                                              wrapperOptions: WrapperOptions = WrapperOptions(), run: RunOptions = RunOptions()) throws -> BartMachineBuild<WrapperModel> {
        BartMachineBuild(try count(covariates, y, options, wrapperOptions, run.forBuild(), inBackground: true)) { try builtWrapper($0) }
    }

    // ---- cross-validations

    /// The build of a cross-validation that `made` gives the model of.
    private static func cvBuild<Model>(_ started: OpaquePointer, _ run: RunOptions, _ made: @escaping (OpaquePointer) throws -> Model) -> BartMachineBuild<CvFit<Model>> {
        if run.verbose { print("bartMachine cross-validates in the background...") }
        return BartMachineBuild(started) { build in
            let model = try made(build) // first: it has the error of a build without a model
            var stats: OpaquePointer?
            try check(bart_build_stats(build, &stats))
            return try CvFit(model, Results(taking: stats!))
        }
    }

    private typealias CvStart = (OpaquePointer, UnsafePointer<Double>, UnsafePointer<bart_options>, UnsafePointer<bart_cv_options>, Int32, inout OpaquePointer?) -> bart_status

    /// Starts a cross-validation of numbers or two classes by `call`, `bart_fit_cv_start()` or its like.
    private static func startCV(_ data: DataTable, _ response: Response, _ options: BartOptions, _ cvOptions: CvOptions, _ run: RunOptions, _ call: CvStart) throws -> OpaquePointer {
        var started: OpaquePointer?
        try cvOptions.withCOptions(rows: data.rowCount) { cv in
            try build(data, response, options, run) { table, y, o, _, _ in try check(call(table, y, o, cv, try run.threadCount(), &started)) }
        }
        return started!
    }

    /// ``regressionCrossValidated(_:_:_:_:_:_:)`` in the background
    private static func regressionCVBuild(_ data: DataTable, _ response: Response, _ options: BartOptions, _ extendedOptions: ExtendedOptions, _ cvOptions: CvOptions,
                                          _ run: RunOptions) throws -> BartMachineBuild<CvFit<SavedModel>> {
        let (parts, tries) = try heteroskedasticAsTried(extendedOptions, cvOptions)
        let started = try parts.withCOptions(y: response.values, rows: data.rowCount) { e in
            try startCV(data, response, options, tries, run) { bart_fit_regression_cv_start($0, $1, $2, e, $3, $4, &$5) }
        }
        return cvBuild(started, run) { build in
            // no kind yet: it ended before one was chosen, and the function for a plain model has the error
            bart_build_kind(build) == Int32(BART_OF_EXTENDED) ? .extended(try builtExtended(build, run)) : .bart(try builtModel(build, nil, run))
        }
    }

    /// ``bartMachineCV(_:_:options:cvOptions:run:)`` in the background, as ``bartMachineNoWait(_:_:options:run:)``. Stopped during the cross-validation, there is no model; later, the
    /// statistics are complete and the model has fewer draws.
    /// - Parameters:
    ///   - data: the predictors
    ///   - response: numbers or two classes, one value per row
    ///   - options: the settings that the cross-validation does not choose
    ///   - cvOptions: the settings to try, the folds, the loss and the search
    ///   - run: the number of threads
    public static func bartMachineCVNoWait(_ data: DataTable, _ response: Response, options: BartOptions = BartOptions(), cvOptions: CvOptions = CvOptions(),
                                           run: RunOptions = RunOptions()) throws -> BartMachineBuild<CvFit<BartModel>> {
        let run = try run.forBuild(), labels = response.classLabels
        try checkPlainCV(response, cvOptions)
        return cvBuild(try startCV(data, response, options, cvOptions, run) { bart_fit_cv_start($0, $1, $2, $3, $4, &$5) }, run) { try builtModel($0, labels, run) }
    }

    /// ``bartMachineCV(_:_:labels:options:extendedOptions:cvOptions:run:)`` in the background, as ``bartMachineCVNoWait(_:_:options:cvOptions:run:)``.
    /// - Parameters:
    ///   - data: the predictors
    ///   - response: the label of every row
    ///   - labels: the labels from the lowest to the highest
    ///   - options: the settings that the cross-validation does not choose
    ///   - extendedOptions: the link, and a linear part or random intercepts, if any
    ///   - cvOptions: the settings to try, the folds, the search and the loss
    ///   - run: the number of threads
    public static func bartMachineCVNoWait(_ data: DataTable, _ response: [String], labels: [String], options: BartOptions = BartOptions(),
                                           extendedOptions: ExtendedOptions = ExtendedOptions(), cvOptions: CvOptions = CvOptions(),
                                           run: RunOptions = RunOptions()) throws -> BartMachineBuild<CvFit<ExtendedModel>> {
        let run = try run.forBuild()
        var started: OpaquePointer?
        try cvOptions.withCOptions(rows: data.rowCount, defaultLoss: .rankedProbability) { cv in
            try withOrdinalCall(data, response, labels, options, extendedOptions) { c in
                try check(bart_fit_ordinal_cv_start(c.table, c.level, c.names, c.count, c.o, c.e, cv, try run.threadCount(), &started))
            }
        }
        return cvBuild(started!, run) { try builtExtended($0, run) }
    }

    /// ``bartMachineMulticlassCV(_:_:options:multiclassOptions:cvOptions:run:)`` in the background, as ``bartMachineCVNoWait(_:_:options:cvOptions:run:)``.
    /// - Parameters:
    ///   - data: the predictors
    ///   - response: ``Response/classes(_:positive:)`` of three or more classes
    ///   - options: the settings that the cross-validation does not choose
    ///   - multiclassOptions: the method and its settings
    ///   - cvOptions: the settings to try, the folds and the loss
    ///   - run: the number of threads
    public static func bartMachineMulticlassCVNoWait(_ data: DataTable, _ response: Response, options: BartOptions = BartOptions(),
                                                     multiclassOptions: MulticlassOptions = MulticlassOptions(), cvOptions: CvOptions = CvOptions(),
                                                     run: RunOptions = RunOptions()) throws -> BartMachineBuild<CvFit<MulticlassModel>> {
        let run = try run.forBuild()
        var started: OpaquePointer?
        try cvOptions.withCOptions(rows: data.rowCount) { cv in
            try MulticlassModel.build(data, response, options, multiclassOptions, run) { table, y, labels, numClasses, o, m, _, _ in
                try check(bart_fit_multiclass_cv_start(table, y, labels, numClasses, o, m, cv, try run.threadCount(), &started))
            }
        }
        return cvBuild(started!, run) { try builtMulticlass($0) }
    }

    /// ``bartMachineExtendedCV(_:_:options:extendedOptions:cvOptions:run:)`` in the background, as ``bartMachineCVNoWait(_:_:options:cvOptions:run:)``.
    /// - Parameters:
    ///   - data: the predictors
    ///   - response: numbers, above 0 for a model of their logarithm, one per row
    ///   - options: the settings that the cross-validation does not choose
    ///   - extendedOptions: as for ``bartMachineClassesCV(_:_:options:extendedOptions:cvOptions:run:)``
    ///   - cvOptions: the settings to try, the folds, the loss and the search
    ///   - run: the number of threads
    public static func bartMachineExtendedCVNoWait(_ data: DataTable, _ response: Response, options: BartOptions, extendedOptions: ExtendedOptions? = nil,
                                                   cvOptions: CvOptions = CvOptions(), run: RunOptions = RunOptions()) throws -> BartMachineBuild<CvFit<ExtendedModel>> {
        let run = try run.forBuild()
        if response.classLabels != nil || response.allClasses != nil {
            try refuseHeteroskedastic(extendedOptions)
        } else if extendedOptions != nil || cvOptions.triesHeteroskedastic {
            try checkExtendedCV(options, extendedOptions, cvOptions)
            return try regressionCVBuild(data, response, options, extendedOptions ?? ExtendedOptions(), cvOptions, run).giving { fit in
                guard case .extended(let model) = fit.model else { throw BartError.invalidArgument("the chosen model is no ExtendedModel") }
                return fit.with(model)
            }
        }
        return cvBuild(try startCV(data, response, options, cvOptions, run) { bart_fit_extended_cv_start($0, $1, $2, $3, $4, &$5) }, run) { try builtExtended($0, run) }
    }

    /// ``bartMachineClassesCV(_:_:options:extendedOptions:cvOptions:run:)`` in the background, as ``bartMachineCVNoWait(_:_:options:cvOptions:run:)``.
    /// - Parameters:
    ///   - data: the predictors
    ///   - response: what to predict, one value per row
    ///   - options: the settings that the cross-validation does not choose
    ///   - extendedOptions: for regression: whether all models are heteroskedastic, and the settings of the variance
    ///   - cvOptions: the settings to try, the folds, the loss and the search
    ///   - run: the number of threads
    public static func bartMachineClassesCVNoWait(_ data: DataTable, _ response: Response, options: BartOptions = BartOptions(), extendedOptions: ExtendedOptions? = nil,
                                                  cvOptions: CvOptions = CvOptions(), run: RunOptions = RunOptions()) throws -> BartMachineBuild<CvFit<SavedModel>> {
        if response.classLabels != nil || response.allClasses != nil {
            try refuseHeteroskedastic(extendedOptions)
        } else if extendedOptions != nil || cvOptions.triesHeteroskedastic {
            return try regressionCVBuild(data, response, options, extendedOptions ?? ExtendedOptions(), cvOptions, run.forBuild())
        }
        if response.allClasses != nil {
            return try bartMachineMulticlassCVNoWait(data, response, options: options, cvOptions: cvOptions, run: run).giving { $0.with(.multiclass($0.model)) }
        }
        return try bartMachineCVNoWait(data, response, options: options, cvOptions: cvOptions, run: run).giving { $0.with(.bart($0.model)) }
    }
}
