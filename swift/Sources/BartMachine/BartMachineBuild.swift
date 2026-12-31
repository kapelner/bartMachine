import CBart
import Foundation

/// How far a ``BartMachineBuild`` is: what R's `bart_machine_progress()` returns.
public struct BuildProgress: Sendable, Equatable {
    /// How many iterations each chain has done, burn-in included.
    public let iterations: [Int]
    /// How many each will do.
    public let numIterations: Int
    /// The draws after the burn-in so far, of all chains.
    public let numSamplesCompleted: Int
    /// The draws that were asked for.
    public let numSamples: Int
    /// The share of the iterations that is done.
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

    init(_ r: Results) throws {
        iterations = try r.integers("iterations")
        numIterations = Int(try r.scalar("num_iterations"))
        numSamplesCompleted = Int(try r.scalar("num_samples_completed"))
        numSamples = Int(try r.scalar("num_samples"))
        progress = try r.scalar("progress")
        done = try r.scalar("done") != 0
        stopped = try r.scalar("stopped") != 0
        failed = try r.scalar("failed") != 0
        timeElapsedInMin = try r.scalar("time_elapsed_in_min")
        let remaining = try r.scalar("time_remaining_estimate")
        timeRemainingEstimate = remaining.isNaN ? nil : remaining
    }
}

/// A model that the engine is building in the background, on threads of its own, made by ``Bart/bartMachineNoWait(_:_:options:run:)``,
/// ``Bart/bartMachineExtendedNoWait(_:_:options:extendedOptions:run:)`` or ``Bart/bartMachineOrdinalNoWait(_:_:labels:options:extendedOptions:run:)`` (R's
/// `bartMachine(wait = FALSE)`). It is no model yet: ``bartMachineWait(stop:)`` returns that. Its ``description`` is what R prints of it.
///
/// Several threads can use it at once. When nothing refers to it any more, the build is given up; a model that it returned stays.
public final class BartMachineBuild<Model>: @unchecked Sendable {
    private let build: OpaquePointer
    private let complete: (OpaquePointer) throws -> Model
    private let lock = NSLock()
    private var model: Model?

    /// Takes over the engine's build. `complete` makes the model of it when it is done.
    init(_ build: OpaquePointer, _ complete: @escaping (OpaquePointer) throws -> Model) {
        self.build = build
        self.complete = complete
    }

    deinit {
        bart_build_free(build) // which does not wait for its thread
    }

    /// The engine's numbers and, if asked for, R's text of them.
    private func now(whole: Bool, withText: Bool) throws -> (Results, String) {
        var out: OpaquePointer?
        try check(bart_build_progress(build, &out))
        let text = Result { withText ? try textOf { bart_build_text(out, whole ? 1 : 0, $0, $1) } : "" }
        let results = Results(taking: out!) // frees them, also when the text failed
        return (results, try text.get())
    }

    /// How far the model is (R's `bart_machine_progress()`).
    /// - Parameter verbose: whether to also print it, as R does
    public func bartMachineProgress(verbose: Bool = false) throws -> BuildProgress {
        let (results, text) = try now(whole: false, withText: verbose)
        print(text, terminator: "")
        return try BuildProgress(results)
    }

    /// Ends the build early, and returns at once (R's `bart_machine_stop()`). ``bartMachineWait(stop:)`` then gives the model with the draws that were made after the burn-in, the
    /// same number from every chain: the chains behind the furthest one first catch up with it, and the last ones that are less than half as far are left out. It is the model that a run
    /// with its seed, chains and samples gives. A build that has ended stays as it is. (A ``StopFlag``, in contrast, gives a fit up.)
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
    /// ``BartError/failed(_:)`` if the build failed, or was stopped before the burn-in was over, as there are no draws then.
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
        (try? now(whole: true, withText: true).1.trimmingCharacters(in: .newlines)) ?? "BartMachineBuild"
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
    /// returns another type. There is none for three or more classes, cross-validation, causal forests and the models built on the fits.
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
        return BartMachineBuild(started!) { build in
            var model: OpaquePointer?
            try check(bart_build_model(build, &model))
            return try BartModel(model!, classLabels: labels).illustrated(run)
        }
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
        BartMachineBuild(started) { build in
            var model: OpaquePointer?
            try check(bart_build_extended(build, &model))
            let built = try ExtendedModel(model!)
            if run.printTreeIllustrations { _ = try built.trees().illustrated(run) }
            return built
        }
    }
}
