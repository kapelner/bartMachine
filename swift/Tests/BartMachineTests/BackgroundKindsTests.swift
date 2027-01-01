@testable import BartMachine
import Foundation
import XCTest

/// Models with several forests or fits and cross-validations that are built in the background (BackgroundTests has the others), and the convergence so far, as R's
/// test-background-models.R and test-background-cv.R.
final class BackgroundKindsTests: XCTestCase {
    /// Far more samples than any test waits for
    private static let long = 400_000
    private static let n = 120
    private static let two = RunOptions(threads: 2)
    /// Numbers between 0 and 1 that look random
    private static func parts(_ seed: Double) -> [Double] {
        (1...n).map { let v = sin(Double($0) * 12.9898 + seed * 78.233) * 43758.5453; return v - v.rounded(.down) }
    }
    private static let a = parts(1), b = parts(2), c = parts(3), noise = parts(4).map { $0 - 0.5 }, other = parts(5)
    private static let y = zip(a, noise).map { 5 * $0 + $1 }
    private static let varying = (0..<n).map { 5 * a[$0] + 4 * noise[$0] * (b[$0] > 0.5 ? 3 : 0.1) }
    private static let classes = (0..<n).map { i -> String in let v = y[i] + 3 * (other[i] - 0.5); return v < 1.5 ? "a" : v < 3.5 ? "b" : "c" }
    private static let treatment = zip(other, b).map { $0 < 0.3 + 0.4 * $1 ? 1.0 : 0.0 }
    private static let times = parts(6).map { ($0 * 4).rounded(.down) + 1 }
    private static let histories = times.map { $0 > 2 ? [1.0, 2.0] : [] }
    private static let counts = zip(a, parts(7)).map { ($1 * 2 * exp($0)).rounded(.down) }
    private static let x: DataTable = {
        var t = DataTable()
        for (name, values) in [("a", a), ("b", b), ("c", c)] { try! t.append(name, numbers: values) }
        return t
    }()

    private static func options(_ samples: Int, chains: Int = 1, burnIn: Int = 20, trees: Int = 8) -> BartOptions {
        var o = BartOptions()
        (o.numTrees, o.numBurnIn, o.numSamples, o.numChains, o.seed) = (trees, burnIn, samples, chains, 3)
        return o
    }

    /// What the tests ask of any kind of model
    private struct Made {
        let bytes: Data, numDraws: Int
        let results: Results
        let object: AnyObject
    }
    /// A build of any kind of model
    private struct Build {
        let progress: (Bool) throws -> BuildProgress, stop: () throws -> Void, wait: () throws -> Made, text: () -> String
        init<M: AnyObject>(_ build: BartMachineBuild<M>, _ made: @escaping (M) throws -> Made) {
            progress = { try build.bartMachineProgress(convergence: $0) }
            stop = { try build.bartMachineStop() }
            wait = { try made(build.bartMachineWait()) }
            text = { build.description }
        }
    }
    private struct Kind {
        let name: String
        /// The fit that waits, given the propensity scores if there are any
        let fit: (BartOptions, [Double]?) throws -> Made
        let start: (BartOptions, RunOptions) throws -> Build
        func start(_ o: BartOptions) throws -> Build { try start(o, two) }
    }

    private static func of(_ m: MulticlassModel) throws -> Made { Made(bytes: try m.serialized(), numDraws: m.numDraws, results: try m.fitResults(), object: m) }
    private static func of(_ m: WrapperModel) throws -> Made { Made(bytes: try m.serialized(), numDraws: m.numDraws, results: try m.fitResults(), object: m) }
    private static func of(_ m: BcfModel) throws -> Made { Made(bytes: try m.serialized(), numDraws: m.numDraws, results: try m.fitResults(), object: m) }

    private static func causal(_ scores: [Double]? = nil, none: Bool = false) -> WrapperOptions {
        var w = WrapperOptions()
        if none { w.propensity = .none }
        if let scores { (w.propensity, w.propensityScores) = (.given, scores) }
        return w
    }
    private static func bcf(_ scores: [Double]? = nil) -> BcfOptions {
        var b = BcfOptions()
        (b.numEffectTrees, b.propensity) = (5, scores)
        return b
    }

    private static let kinds: [Kind] = {
        let response = try! Response.classes(classes), hurdle = zip(classes, y).map { $0 == "a" ? 0 : abs($1) + 0.1 }
        let single = other.map { $0 < 0.7 ? 1 : 0 }, types = c.map { Int($0 * 3) }
        var negative = WrapperOptions()
        negative.family = .negativeBinomial
        let w = WrapperOptions(), family = negative
        return ([("sequential", .sequential), ("probit_independent", .probitIndependent), ("probit", .probit), ("logit", .logit)] as [(String, MulticlassOptions.Method)]).map {
            var m = MulticlassOptions()
            m.multiclassMethod = $1
            let method = m
            return Kind(name: $0, fit: { o, _ in try of(Bart.bartMachineMulticlass(x, response, options: o, multiclassOptions: method, run: two)) },
                        start: { Build(try Bart.bartMachineMulticlassNoWait(x, response, options: $0, multiclassOptions: method, run: $1), of) })
        } + [
            Kind(name: "survival", fit: { o, _ in try of(Bart.bartMachineSurvival(x, time: times, event: single, options: o, run: two)) },
                 start: { Build(try Bart.bartMachineSurvivalNoWait(x, time: times, event: single, options: $0, run: $1), of) }),
            Kind(name: "competing_risks", fit: { o, _ in try of(Bart.bartMachineCompetingRisks(x, time: times, event: types, options: o, run: two)) },
                 start: { Build(try Bart.bartMachineCompetingRisksNoWait(x, time: times, event: types, options: $0, run: $1), of) }),
            Kind(name: "recurrent", fit: { o, _ in try of(Bart.bartMachineRecurrent(x, eventTimes: histories, endTime: times, options: o, run: two)) },
                 start: { Build(try Bart.bartMachineRecurrentNoWait(x, eventTimes: histories, endTime: times, options: $0, run: $1), of) }),
            Kind(name: "hurdle", fit: { o, _ in try of(Bart.bartMachineHurdle(x, y: hurdle, options: o, wrapperOptions: w, run: two)) },
                 start: { Build(try Bart.bartMachineHurdleNoWait(x, y: hurdle, options: $0, wrapperOptions: w, run: $1), of) }),
            Kind(name: "count", fit: { o, _ in try of(Bart.bartMachineCount(x, y: counts, options: o, wrapperOptions: family, run: two)) },
                 start: { Build(try Bart.bartMachineCountNoWait(x, y: counts, options: $0, wrapperOptions: family, run: $1), of) }),
            Kind(name: "causal_without_scores",
                 fit: { o, _ in try of(Bart.bartMachineCausal(x, treatment: treatment, y: y, options: o, wrapperOptions: causal(none: true), run: two)) },
                 start: { Build(try Bart.bartMachineCausalNoWait(x, treatment: treatment, y: y, options: $0, wrapperOptions: causal(none: true), run: $1), of) }),
        ]
    }()
    /// Those that estimate propensity scores first
    private static let withScores = [
        Kind(name: "causal", fit: { try of(Bart.bartMachineCausal(x, treatment: treatment, y: y, options: $0, wrapperOptions: causal($1), run: two)) },
             start: { Build(try Bart.bartMachineCausalNoWait(x, treatment: treatment, y: y, options: $0, run: $1), of) }),
        Kind(name: "bcf", fit: { try of(Bart.bartMachineBcf(x, treatment: treatment, y: y, options: $0, bcfOptions: bcf($1), run: two)) },
             start: { Build(try Bart.bartMachineBcfNoWait(x, treatment: treatment, y: y, options: $0, bcfOptions: bcf(), run: $1), of) }),
    ]
    private static func kind(_ name: String) -> Kind { (kinds + withScores).first { $0.name == name }! }

    private func until(_ build: Build, _ reached: (BuildProgress) -> Bool) throws {
        let end = Date().addingTimeInterval(60)
        while !reached(try build.progress(false)), Date() < end { Thread.sleep(forTimeInterval: 0.01) }
    }

    private func stoppedAfterSamples(_ build: Build) throws -> Made {
        try until(build) { $0.numSamplesCompleted >= 5 }
        try build.stop()
        return try build.wait()
    }

    /// The bits, as NaN is equal to nothing
    private func same(_ a: Results?, _ b: Results?, _ what: String, line: UInt = #line) {
        XCTAssertEqual(a?.names, b?.names, what, line: line)
        for (one, other) in zip(a?.arrays ?? [], b?.arrays ?? []) {
            XCTAssertEqual(one.dims, other.dims, "\(what) \(one.name)", line: line)
            XCTAssertTrue(one.values.elementsEqual(other.values) { $0 == $1 || $0.isNaN && $1.isNaN }, "\(what) \(one.name)", line: line)
        }
    }

    private func fails(_ part: String, _ what: String = "", line: UInt = #line, _ call: () throws -> Void) {
        XCTAssertThrowsError(try call(), what, line: line) {
            guard case BartError.failed(let message) = $0 else { return XCTFail("\(what): \($0)", line: line) }
            XCTAssertTrue(message.contains(part), "\(what): \(message)", line: line)
        }
    }

    func testTheModelIsThatOfAFitThatWaits() throws {
        for kind in Self.kinds + Self.withScores {
            for chains in [1, 2] {
                let what = "\(kind.name), \(chains) chains", o = Self.options(31, chains: chains)
                let build = try kind.start(o), model = try build.wait(), waited = try kind.fit(o, nil)
                XCTAssertTrue(try build.wait().object === model.object, what)
                XCTAssertEqual(model.bytes, waited.bytes, what)
                same(model.results, waited.results, what)
                let now = try build.progress(true)
                XCTAssertTrue(now.progress == 1 && now.numSamplesCompleted == 31 && now.done && !now.stopped && !now.failed, what)
                XCTAssertTrue(now.convergence == nil && now.samplingError == nil && now.crossValidated == nil, what)
            }
        }
        guard case .multiclass(let model) = try Bart.bartMachineClassesNoWait(Self.x, .classes(Self.classes), options: Self.options(10), run: Self.two).bartMachineWait() else {
            return XCTFail("not a multiclass model")
        }
        XCTAssertEqual(try model.serialized(), try Bart.bartMachineMulticlass(Self.x, .classes(Self.classes), options: Self.options(10), run: Self.two).serialized())
        guard case .bart = try Bart.bartMachineClassesNoWait(Self.x, .numeric(Self.y), options: Self.options(10), run: Self.two).bartMachineWait() else {
            return XCTFail("not a BartModel")
        }
    }

    func testAStoppedModelIsThatOfAShorterRun() throws {
        for kind in Self.kinds {
            for chains in [1, 2] {
                let build = try kind.start(Self.options(Self.long, chains: chains)), model = try stoppedAfterSamples(build)
                XCTAssertTrue(model.numDraws >= 2 && model.numDraws < Self.long, kind.name)
                // a chain that had not begun is left out where the forests are updated in turn, and the file has no number of chains to ask for: both are tried
                let shorter = try (1...chains).map { try kind.fit(Self.options(model.numDraws, chains: $0), nil) }
                let run = shorter.first { $0.bytes == model.bytes }
                XCTAssertNotNil(run, "\(kind.name), \(chains) chains")
                same(model.results, run?.results, kind.name)
                XCTAssertTrue(try build.progress(false).stopped)
            }
        }
        for kind in Self.withScores {
            // the propensity model of a Bayesian causal forest is short, that of the other model as long as its outcome model
            let model = try stoppedAfterSamples(kind.start(Self.options(kind.name == "causal" ? 20_000 : Self.long)))
            XCTAssertGreaterThanOrEqual(model.numDraws, 5)
            same(model.results, try kind.fit(Self.options(model.numDraws), model.results.vector("propensity")).results, kind.name)
        }
    }

    func testStoppedBeforeThereIsAModel() throws {
        for kind in Self.kinds {
            let build = try kind.start(Self.options(10, burnIn: Self.long))
            try build.stop()
            fails("burn-in", kind.name) { _ = try build.wait() }
            XCTAssertFalse(try build.progress(false).failed, kind.name)
        }
        for kind in Self.withScores {
            let build = try kind.start(Self.options(Self.long, burnIn: Self.long))
            try build.stop()
            // the scores of a Bayesian causal forest are there soon: it can be in its burn-in already
            fails(kind.name == "causal" ? "propensity scores" : "The build was stopped", kind.name) { _ = try build.wait() }
        }
        let build = try Self.kind("bcf").start(Self.options(10, burnIn: Self.long)) // the scores are there, but the outcome model is in its burn-in
        try until(build) { $0.iterations[1] > 0 }
        try build.stop()
        fails("burn-in") { _ = try build.wait() }
    }

    func testTheProgressOfSeveralForests() throws {
        var build = try Self.kind("competing_risks").start(Self.options(Self.long, chains: 2))
        try until(build) { $0.numSamplesCompleted > 0 }
        var now = try build.progress(true)
        XCTAssertEqual(now.models, ["event_1", "event_2"])
        XCTAssertTrue(now.iterations.count == 4 && now.numIterationsByModel.count == 2 && now.numIterationsByModel.reduce(0, +) == now.numIterations)
        XCTAssertTrue(now.progress > 0 && now.progress < 1 && now.timeRemainingEstimate! > 0)
        XCTAssertTrue(build.text().contains("% of the work"), build.text())
        build = try Self.kind("causal").start(Self.options(Self.long))
        try until(build) { $0.iterations[0] > 100 }
        now = try build.progress(true)
        XCTAssertTrue(now.models == ["propensity", "outcome"] && now.numSamplesCompleted == 0 && now.progress > 0 && now.progress < 0.5)
        XCTAssertEqual(try Self.kind("sequential").start(Self.options(10)).progress(true).models, ["a vs later", "b vs later"])
        XCTAssertEqual(try Self.kind("hurdle").start(Self.options(10)).progress(true).models, ["zero", "positive"])
        now = try Self.kind("probit").start(Self.options(10, chains: 2)).progress(true)
        XCTAssertTrue(now.models == nil && now.iterations.count == 2 && now.numIterationsByModel == [now.numIterations])
    }

    func testForgottenBuildsAndMistakes() throws {
        let before = Date()
        for kind in Self.kinds + Self.withScores { _ = try kind.start(Self.options(Self.long)) }
        XCTAssertLessThan(Date().timeIntervalSince(before), 60)
        func refused(_ part: String, _ what: String, line: UInt = #line, _ call: () throws -> Void) {
            XCTAssertThrowsError(try call(), what, line: line) {
                guard case BartError.invalidArgument(let message) = $0 else { return XCTFail("\(what): \($0)", line: line) }
                XCTAssertTrue(message.contains(part), "\(what): \(message)", line: line)
            }
        }
        let few = [Double](repeating: 0, count: Self.n - 2) + [1, 2]
        refused("at least 5 positive", "hurdle") { _ = try Bart.bartMachineHurdleNoWait(Self.x, y: few) } // which the engine finds
        for kind in Self.kinds + Self.withScores {
            refused("progress", kind.name) { _ = try kind.start(Self.options(10), RunOptions(progress: { _ in true })) }
            refused("stop", kind.name) { _ = try kind.start(Self.options(10), RunOptions(stop: StopFlag())) }
            refused("num_trees", kind.name) { _ = try kind.start(Self.options(10, trees: 0)) }
        }
        let cv = { (change: (inout CvOptions) -> Void) in var o = CvOptions(); change(&o); return o }
        refused("k must be positive", "k") { _ = try Bart.bartMachineCVNoWait(Self.x, .numeric(Self.y), cvOptions: cv { $0.kCvs = [-1] }) }
        refused("grid only", "search") { _ = try Bart.bartMachineMulticlassCVNoWait(Self.x, .classes(Self.classes), cvOptions: cv { $0.search = .random }) }
        refused("progress", "progress") { _ = try Bart.bartMachineCVNoWait(Self.x, .numeric(Self.y), run: RunOptions(progress: { _ in true })) }
        refused("bartMachineClassesCV", "heteroskedastic") { _ = try Bart.bartMachineCVNoWait(Self.x, .numeric(Self.y), cvOptions: cv { $0.heteroskedasticCvs = [false, true] }) }
    }

    func testTheConvergenceSoFar() throws {
        let o = Self.options(60, chains: 2, trees: 10)
        let build = try Bart.bartMachineNoWait(Self.x, .numeric(Self.y), options: o, run: Self.two)
        let model = try build.bartMachineWait()
        var now = try build.bartMachineProgress()
        let seen = try XCTUnwrap(now.convergence)
        XCTAssertEqual(seen.diagnostics.map(\.quantity), ["f(x)", "sigma^2"])
        XCTAssertTrue(seen.reason == nil && seen.every == 1)
        XCTAssertEqual([seen.numRows, seen.numChains, seen.numDrawsPerChain], [50, 2, 30])
        XCTAssertEqual(seen.diagnostics[0].rhat, try model.summaryValues().values.scalar("rhat"))
        XCTAssertGreaterThan(try XCTUnwrap(now.samplingError), 0)
        XCTAssertTrue(build.description.contains("Split R-hat (ESS): f(x) ") && build.description.contains("Sampling error of the mean prediction: 0."), build.description)
        now = try build.bartMachineProgress(convergence: false)
        XCTAssertTrue(now.convergence == nil && now.samplingError == nil)

        let early = try Bart.bartMachineNoWait(Self.x, .numeric(Self.y), options: Self.options(60, chains: 2, burnIn: Self.long), run: Self.two)
        now = try early.bartMachineProgress()
        XCTAssertEqual(now.convergence?.reason, "too few draws after the burn-in")
        XCTAssertNil(now.samplingError)
        XCTAssertTrue(early.description.contains("Split R-hat: not known (too few draws after the burn-in)."), early.description)

        let ordinal = try Bart.bartMachineOrdinalNoWait(Self.x, Self.classes, labels: ["a", "b", "c"], options: o, run: Self.two)
        _ = try ordinal.bartMachineWait()
        now = try ordinal.bartMachineProgress()
        XCTAssertEqual(now.convergence?.diagnostics.map(\.quantity), ["f(x)"])
        XCTAssertTrue(now.samplingError == nil && !ordinal.description.contains("Sampling error"))
    }

    // ---- cross-validations

    private func tries(_ change: (inout CvOptions) -> Void = { _ in }) -> CvOptions {
        var cv = CvOptions()
        (cv.numTreesCvs, cv.kCvs, cv.kFolds) = ([4, 8], [1, 2], 2)
        change(&cv)
        return cv
    }

    private func bytes(_ model: SavedModel) throws -> Data {
        switch model {
        case .bart(let m): return try m.serialized()
        case .extended(let m): return try m.serialized()
        case .multiclass(let m): return try m.serialized()
        case .wrapper(let m): return try m.serialized()
        case .bcf(let m): return try m.serialized()
        }
    }

    private func same<M>(_ build: BartMachineBuild<CvFit<M>>, _ waited: CvFit<M>, _ what: String, _ bytes: (M) throws -> Data, line: UInt = #line) throws {
        let fit = try build.bartMachineWait()
        same(fit.cvStats, waited.cvStats, what, line: line)
        same(fit.cvTrials, waited.cvTrials, what, line: line)
        XCTAssertEqual(fit.folds, waited.folds, what, line: line)
        XCTAssertEqual(try bytes(fit.model), try bytes(waited.model), what, line: line)
        let now = try build.bartMachineProgress()
        XCTAssertTrue(now.progress == 1 && now.crossValidated == 1 && now.convergence == nil && now.numSamplesCompleted == now.numSamples, what, line: line)
    }

    func testACrossValidationGivesWhatOneThatWaitsGives() throws {
        let y = Response.numeric(Self.y), varying = Response.numeric(Self.varying), binary = try Response.classes(Self.y.map { $0 > 2.5 ? "high" : "low" })
        let classes = try Response.classes(Self.classes), o = Self.options(30)
        var all = ExtendedOptions()
        (all.heteroskedastic, all.variancePriorSd) = (true, 0.4)
        let cases: [(String, Response, ExtendedOptions?, CvOptions)] = [
            ("regression", y, nil, tries()), ("flags", y, nil, tries { ($0.shareModels, $0.numCutsCvs, $0.sparseCvs) = (false, [0, 5], [true, false]) }),
            ("sample_k", y, nil, tries { $0.sampleKCvs = [false, true] }), ("random", y, nil, tries { ($0.search, $0.searchBudget, $0.alphaCvs) = (.random, 3, [0.5, 0.95]) }),
            ("halving", y, nil, tries { ($0.search, $0.searchBudget) = (.halving, 3) }), ("bayesopt", y, nil, tries { ($0.search, $0.searchBudget) = (.bayesopt, 4) }),
            ("log_density", y, nil, tries { $0.lossFunction = .logDensity }), ("classification", binary, nil, tries()),
            ("either kind, one noise", y, nil, tries { $0.heteroskedasticCvs = [false, true] }),
            ("either kind, two noises", varying, nil, tries { $0.heteroskedasticCvs = [false, true] }), ("heteroskedastic", varying, all, tries()),
            ("multiclass", classes, nil, tries()),
        ]
        for (what, response, parts, cv) in cases {
            try same(Bart.bartMachineClassesCVNoWait(Self.x, response, options: o, extendedOptions: parts, cvOptions: cv, run: Self.two),
                     Bart.bartMachineClassesCV(Self.x, response, options: o, extendedOptions: parts, cvOptions: cv, run: Self.two), what, bytes)
        }
        try same(Bart.bartMachineCVNoWait(Self.x, binary, options: o, cvOptions: tries { $0.lossFunction = .misclassification }, run: Self.two),
                 Bart.bartMachineCV(Self.x, binary, options: o, cvOptions: tries { $0.lossFunction = .misclassification }, run: Self.two), "misclassification") { try $0.serialized() }
        var logs = o, sequential = MulticlassOptions()
        logs.responseTransform = .log
        sequential.multiclassMethod = .sequential
        let positive = Response.numeric(Self.y.map { exp($0 / 5) })
        for cv in [tries(), tries { $0.heteroskedasticCvs = [false, true] }] {
            try same(Bart.bartMachineExtendedCVNoWait(Self.x, positive, options: logs, cvOptions: cv, run: Self.two),
                     Bart.bartMachineExtendedCV(Self.x, positive, options: logs, cvOptions: cv, run: Self.two), "log") { try $0.serialized() }
        }
        for cv in [tries(), tries { ($0.search, $0.searchBudget) = (.random, 3) }] {
            try same(Bart.bartMachineCVNoWait(Self.x, Self.classes, labels: ["a", "b", "c"], options: o, cvOptions: cv, run: Self.two),
                     Bart.bartMachineCV(Self.x, Self.classes, labels: ["a", "b", "c"], options: o, cvOptions: cv, run: Self.two), "ordinal") { try $0.serialized() }
        }
        let log = tries { $0.lossFunction = .log }
        try same(Bart.bartMachineMulticlassCVNoWait(Self.x, classes, options: o, multiclassOptions: sequential, cvOptions: log, run: Self.two),
                 Bart.bartMachineMulticlassCV(Self.x, classes, options: o, multiclassOptions: sequential, cvOptions: log, run: Self.two), "sequential") { try $0.serialized() }
    }

    func testAStoppedCrossValidation() throws {
        let y = Response.numeric(Self.y), varying = Response.numeric(Self.varying), many = Self.options(Self.long)
        var all = ExtendedOptions()
        (all.heteroskedastic, all.numVarianceTrees) = (true, 5)
        let plain = try Bart.bartMachineCVNoWait(Self.x, y, options: many, cvOptions: tries(), run: Self.two)
        let now = try plain.bartMachineProgress()
        XCTAssertTrue(now.crossValidated! < 1 && now.numSamplesCompleted == 0)
        try plain.bartMachineStop()
        fails("during the cross-validation") { _ = try plain.bartMachineWait() }
        // whose kind of model is not known yet
        let either = try Bart.bartMachineClassesCVNoWait(Self.x, y, options: many, cvOptions: tries { $0.heteroskedasticCvs = [false, true] }, run: Self.two)
        let extended = try Bart.bartMachineExtendedCVNoWait(Self.x, varying, options: many, extendedOptions: all, cvOptions: tries(), run: Self.two)
        try either.bartMachineStop()
        try extended.bartMachineStop()
        fails("during the cross-validation") { _ = try either.bartMachineWait() }
        fails("during the cross-validation") { _ = try extended.bartMachineWait() }

        // few and short chains in the folds, so that the last model is the long one
        let short = tries { $0.cvChainShare = 0.0001 }
        func stopped<M>(_ build: BartMachineBuild<CvFit<M>>) throws -> CvFit<M> {
            let end = Date().addingTimeInterval(60)
            while try build.bartMachineProgress(convergence: false).numSamplesCompleted < 5, Date() < end { Thread.sleep(forTimeInterval: 0.01) }
            try build.bartMachineStop()
            return try build.bartMachineWait()
        }
        let one = try stopped(Bart.bartMachineCVNoWait(Self.x, y, options: many, cvOptions: short, run: Self.two))
        XCTAssertTrue(one.model.numDraws >= 5 && one.model.numDraws < Self.long)
        XCTAssertEqual(try one.cvStats.vector("k").count, 12)
        let best = try Self.options(one.model.numDraws).withBest(one.cvStats, regression: true)
        XCTAssertEqual(try one.model.serialized(), try Bart.bartMachine(Self.x, y, options: best, run: Self.two).serialized())
        let two = try stopped(Bart.bartMachineExtendedCVNoWait(Self.x, varying, options: many, extendedOptions: all, cvOptions: short, run: Self.two))
        XCTAssertEqual(try two.cvStats.vector("k").count, 4)
        let chosen = try Self.options(two.model.numDraws).withBest(two.cvStats, regression: true)
        XCTAssertEqual(try two.model.serialized(), try Bart.bartMachineExtended(Self.x, varying, options: chosen, extendedOptions: all, run: Self.two).serialized())
    }
}
