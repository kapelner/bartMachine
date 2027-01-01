@testable import BartMachine
import Foundation
import XCTest

/// Models that are built in the background: the functions with `NoWait` and ``BartMachineBuild``.
final class BackgroundTests: XCTestCase {
    /// Far more samples than any test waits for
    private let long = 2_000_000
    private let levels = ["low", "mid", "high"]
    private static func parts(_ by: Double) -> [Double] { (1...120).map { (Double($0) * by).truncatingRemainder(dividingBy: 1) } }
    private let a = parts(0.6180339887), b = parts(0.7548776662)
    private lazy var y: [Double] = zip(a, Self.parts(0.5698402910)).map { 1 + 5 * $0 + $1 }
    private lazy var ordinal: [String] = y.map { $0 < 3 ? "low" : $0 < 5 ? "mid" : "high" }
    private let two = RunOptions(threads: 2)

    private func options(_ change: (inout BartOptions) -> Void = { _ in }) -> BartOptions {
        var o = BartOptions()
        (o.numTrees, o.numBurnIn, o.numSamples, o.numChains, o.seed) = (10, 20, 40, 2, 3)
        change(&o)
        return o
    }

    private func table() throws -> DataTable {
        var t = DataTable()
        try t.append("a", numbers: a)
        try t.append("b", numbers: b)
        return t
    }

    private func untilSamples<M>(_ build: BartMachineBuild<M>) throws -> BuildProgress {
        let end = Date().addingTimeInterval(60)
        var now = try build.bartMachineProgress(convergence: false)
        while now.numSamplesCompleted < 5, Date() < end {
            Thread.sleep(forTimeInterval: 0.01)
            now = try build.bartMachineProgress(convergence: false)
        }
        return now
    }

    func testTheModelIsThatOfAFitThatWaits() throws {
        let x = try table()
        for o in [options(), options { $0.thin = 2 }] {
            let build = try Bart.bartMachineNoWait(x, .numeric(y), options: o, run: two)
            let model = try build.bartMachineWait()
            XCTAssertEqual(try model.serialized(), try Bart.bartMachine(x, .numeric(y), options: o, run: two).serialized())
            XCTAssertTrue(try build.bartMachineWait() === model)
            let now = try build.bartMachineProgress()
            XCTAssertTrue(now.done && !now.stopped && !now.failed && now.timeRemainingEstimate == nil)
            XCTAssertEqual(now.progress, 1)
            XCTAssertEqual(now.numSamplesCompleted, 40)
            XCTAssertFalse(try build.bartMachineStop())
        }
        let classes = try Response.classes(y.map { $0 > 4 ? "high" : "low" })
        XCTAssertEqual(try Bart.bartMachineNoWait(x, classes, options: options(), run: two).bartMachineWait().serialized(),
                       try Bart.bartMachine(x, classes, options: options(), run: two).serialized())
        var unequal = ExtendedOptions(), linear = ExtendedOptions(), censored = ExtendedOptions()
        unequal.heteroskedastic = true
        linear.linearCovariates = ["b"]
        censored.censored = y.map { $0 > 5 }
        for (o, e) in [(options(), unequal), (options(), linear), (options(), censored), (options { $0.quantile = 0.8 }, ExtendedOptions()),
                       (options { $0.nonparametricErrors = true }, ExtendedOptions()), (options { $0.responseTransform = .log }, ExtendedOptions())] {
            XCTAssertEqual(try Bart.bartMachineExtendedNoWait(x, .numeric(y), options: o, extendedOptions: e, run: two).bartMachineWait().serialized(),
                           try Bart.bartMachineExtended(x, .numeric(y), options: o, extendedOptions: e, run: two).serialized())
        }
        XCTAssertEqual(try Bart.bartMachineOrdinalNoWait(x, ordinal, labels: levels, options: options(), run: two).bartMachineWait().serialized(),
                       try Bart.bartMachineOrdinal(x, ordinal, labels: levels, options: options(), run: two).serialized())
    }

    func testAStoppedModelIsThatOfAShorterRun() throws {
        let x = try table()
        for thin in [1, 3] {
            let one = { (samples: Int) in self.options { ($0.thin, $0.numChains, $0.numSamples) = (thin, 1, samples) } }
            let build = try Bart.bartMachineNoWait(x, .numeric(y), options: one(long), run: two)
            let now = try untilSamples(build)
            XCTAssertTrue(!now.done && !now.stopped && now.progress > 0 && now.progress < 1 && now.timeRemainingEstimate! > 0)
            XCTAssertEqual([now.iterations.count, now.numSamples], [1, long])
            XCTAssertTrue(build.description.contains("draws after the burn-in"))
            XCTAssertTrue(try build.bartMachineStop())
            let model = try build.bartMachineWait()
            XCTAssertTrue(model.numDraws >= 5 && model.numDraws < long)
            XCTAssertEqual(try model.serialized(), try Bart.bartMachine(x, .numeric(y), options: one(model.numDraws), run: two).serialized())
            XCTAssertTrue(try build.bartMachineProgress().stopped)
        }
        let build = try Bart.bartMachineNoWait(x, .numeric(y), options: options { $0.numBurnIn = long }, run: two)
        try build.bartMachineStop()
        XCTAssertThrowsError(try build.bartMachineWait()) { XCTAssertTrue("\($0)".contains("burn-in"), "\($0)") }
    }

    func testWaitingDroppingAndRefusals() throws {
        let x = try table(), many = options { $0.numSamples = long }
        let build = try Bart.bartMachineNoWait(x, .numeric(y), options: many, run: two)
        let flag = StopFlag()
        flag.request()
        XCTAssertThrowsError(try build.bartMachineWait(stop: flag)) {
            guard case BartError.interrupted = $0 else { return XCTFail("\($0)") }
        }
        XCTAssertFalse(try build.bartMachineProgress().done)
        for _ in 0..<5 {
            _ = try Bart.bartMachineNoWait(x, .numeric(y), options: many, run: two)
        }
        let refused: [() throws -> Void] = [
            { _ = try Bart.bartMachineNoWait(x, .classes(self.ordinal), options: self.options()) },
            { _ = try Bart.bartMachineNoWait(x, .numeric(self.y), run: RunOptions(progress: { _ in true })) },
            { _ = try Bart.bartMachineNoWait(x, .numeric(self.y), run: RunOptions(stop: flag)) },
            { _ = try Bart.bartMachineNoWait(x, .numeric(self.y), options: self.options { $0.numTrees = 0 }) },
            { _ = try Bart.bartMachineNoWait(x, .numeric(self.y), options: self.options { $0.quantile = 0.5 }) },
        ]
        for (i, call) in refused.enumerated() {
            XCTAssertThrowsError(try call(), "\(i)") {
                guard case BartError.invalidArgument = $0 else { return XCTFail("\(i): \($0)") }
            }
        }
    }

    private func watched<M>(_ build: BartMachineBuild<M>, ofSigsq: Bool) throws -> M {
        var looks = 0
        // the build may have ended before the first look
        let last = try build.bartMachineWatch(timeDelayInSeconds: 0.1) { now in
            looks += 1
            return now.figure != nil
        }
        let draws = last.draws, n = 2 * (last.progress.numIterations + 1)
        XCTAssertTrue(looks >= 1 && last.progress.done && !last.progress.failed)
        XCTAssertEqual(last.progress.numSamplesCompleted, 300)
        XCTAssertEqual([draws.chain.count, draws.iteration.count, draws.numLeaves.count], [n, n, n])
        XCTAssertEqual([draws.chain[0], draws.iteration[0], draws.chain[n - 1], draws.iteration[n - 1]], [1, 0, 2, last.progress.numIterations])
        XCTAssertEqual(draws.sigsq?.count, ofSigsq ? n : nil)
        XCTAssertTrue(try last.figure!.json().contains(ofSigsq ? "Sigsq by MCMC Iteration" : "Number of Leaves by MCMC Iteration"))
        XCTAssertEqual(Array(try last.figure!.png(width: 400, height: 300)[1..<4]), Array("PNG".utf8))
        XCTAssertTrue(try build.bartMachineWatch().progress.done) // after the end: one look, whatever the delay
        return try build.bartMachineWait()
    }

    func testABuildThatIsWatchedIsThatOfAFit() throws {
        let x = try table(), o = options { $0.numSamples = 300 }
        XCTAssertEqual(try watched(try Bart.bartMachineNoWait(x, .numeric(y), options: o, run: two), ofSigsq: true).serialized(),
                       try Bart.bartMachine(x, .numeric(y), options: o, run: two).serialized())
        let classes = try Response.classes(y.map { $0 > 4 ? "high" : "low" })
        XCTAssertEqual(try watched(try Bart.bartMachineNoWait(x, classes, options: o, run: two), ofSigsq: false).serialized(),
                       try Bart.bartMachine(x, classes, options: o, run: two).serialized())
        var unequal = ExtendedOptions()
        unequal.heteroskedastic = true
        XCTAssertEqual(try watched(try Bart.bartMachineExtendedNoWait(x, .numeric(y), options: o, extendedOptions: unequal, run: two), ofSigsq: false).serialized(),
                       try Bart.bartMachineExtended(x, .numeric(y), options: o, extendedOptions: unequal, run: two).serialized())
        XCTAssertEqual(try watched(try Bart.bartMachineOrdinalNoWait(x, ordinal, labels: levels, options: o, run: two), ofSigsq: false).serialized(),
                       try Bart.bartMachineOrdinal(x, ordinal, labels: levels, options: o, run: two).serialized())
    }

    func testWatchingABuildThatRuns() throws {
        let x = try table(), build = try Bart.bartMachineNoWait(x, .numeric(y), options: options { $0.numSamples = long }, run: two)
        _ = try untilSamples(build)
        var calls = 0
        let once = try build.bartMachineWatch(timeDelayInSeconds: nil) { _ in
            calls += 1
            return true
        }
        XCTAssertTrue(calls == 1 && !once.progress.done && once.progress.convergence != nil && once.draws.chain.count > 20)
        try build.bartMachineWatch(timeDelayInSeconds: 0.1) { _ in // false ends the watching
            calls += 1
            return calls < 4
        }
        XCTAssertEqual(calls, 4)
        struct Enough: Error {}
        XCTAssertThrowsError(try build.bartMachineWatch { _ in throw Enough() }) { XCTAssertTrue($0 is Enough, "\($0)") }
        let flag = StopFlag()
        flag.request()
        XCTAssertThrowsError(try build.bartMachineWatch(timeDelayInSeconds: 60, stop: flag)) {
            guard case BartError.interrupted = $0 else { return XCTFail("\($0)") }
        }
        let now = try build.bartMachineProgress()
        XCTAssertTrue(!now.done && !now.stopped) // and not the build
        for wrong in [0, 0.05, -1, .nan, .infinity] {
            XCTAssertThrowsError(try build.bartMachineWatch(timeDelayInSeconds: wrong)) { XCTAssertTrue("\($0)".contains("timeDelayInSeconds"), "\($0)") }
        }
        // not the long one: after a stop the convergence is that of all its draws, which takes long
        let small = try Bart.bartMachineNoWait(x, .numeric(y), options: options(), run: two)
        let model = try small.bartMachineWait()
        XCTAssertEqual(try small.bartMachineWatch(timeDelayInSeconds: nil).draws.sigsq, try model.sigsqRecord().values)
        let several = try Bart.bartMachineMulticlassNoWait(x, .classes(ordinal), options: options(), run: two)
        XCTAssertThrowsError(try several.bartMachineWatch(timeDelayInSeconds: nil)) {
            XCTAssertTrue("\($0)".contains("There is nothing to plot: this kind of model does not show its draws while it is built."), "\($0)")
        }
    }
}
