@testable import BartMachine
import Foundation
import XCTest

/// The files of bindings/reference/checks
let checksFolder = Reference.root.appendingPathComponent("checks")

func checksNumbers(_ name: String) throws -> [String: [Double]] { try numbersOf(checksFolder.appendingPathComponent("\(name).txt")) }

func assertNear(_ want: [Double]?, _ got: [Double], _ name: String) {
    for (a, b) in zip(want ?? [.nan], got) { XCTAssertEqual(a, b, accuracy: 1e-9 * abs(a), name) }
}

/// Every number of the reference is there, and nothing else is but the time of the build and, of a loaded model, the threads.
func sameSummary(_ want: [String: [Double]], _ name: String, _ got: SummaryValues) throws {
    let names = want.keys.filter { $0.hasPrefix(name + ".") }.map { String($0.dropFirst(name.count + 1)) }
    XCTAssertFalse(names.isEmpty, name)
    for what in names {
        let values = try got.values.vector(what), key = "\(name).\(what)"
        if what.hasSuffix("_p_val") { assertNear(want[key], values, key) } else { assertSame(want, key, values) }
    }
    XCTAssertTrue(Set(got.values.names).subtracting(names).isSubset(of: ["time_to_build", "num_cores"]), name)
    XCTAssertEqual(got.version, Bart.engineVersion)
}

/// The held-out errors of data given as test data, in the list and in the text.
func sameErrors(_ want: [String: [Double]], _ name: String, _ without: SummaryValues, _ with: SummaryValues, _ textWithout: String, _ textWith: String) throws {
    let names = want.keys.filter { $0.hasPrefix(name + ".") }.map { String($0.dropFirst(name.count + 1)) }
    XCTAssertEqual(names.count, 3, name)
    XCTAssertEqual(Set(with.values.names).subtracting(without.values.names), Set(names + (name == "errors_of_log" ? ["unreliable_means"] : [])))
    for what in names { assertSame(want, "\(name).\(what)", try with.values.vector(what)) }
    XCTAssertTrue(textWith.contains("held-out statistics (n = ") && !textWith.contains("held-out error:"), textWith)
    XCTAssertTrue(textWithout.contains("held-out error:"), textWithout)
}

/// The checks of the assumptions about the noise, the list of summary(), glance(), tidy() and augment() against bindings/reference/checks
/// (make_checks_reference.R): every number equal, but the p-values of R's own shapiro.test() and t.test().
final class ChecksTests: XCTestCase {
    private static let tests = ["breusch_pagan", "white", "bart", "ljung_box", "durbin_watson", "bart_order", "groups", "bart_groups", "morans_i",
                                "bart_coordinates", "shapiro_wilk", "t_test_mean_zero"]
    private let two = RunOptions(threads: 2)

    private func same(_ want: [String: [Double]], _ name: String, _ got: AssumptionChecks) {
        let t = got.tests
        assertSame(want, "\(name).test", t.map { Double(Self.tests.firstIndex(of: $0.test)!) })
        if name == "normality" {
            assertNear(want["\(name).statistic"], t.map(\.statistic), name)
            assertNear(want["\(name).p_value"], t.map(\.pValue), name)
            XCTAssertTrue(t.allSatisfy { $0.df == nil })
        } else {
            assertSame(want, "\(name).statistic", t.map(\.statistic))
            assertSame(want, "\(name).p_value", t.map(\.pValue))
            assertSame(want, "\(name).df", t.map { $0.df ?? .nan })
        }
        assertSame(want, "\(name).n", t.map { Double($0.n) })
        assertSame(want, "\(name).residuals", got.residuals)
    }

    private func refused(_ part: String, line: UInt = #line, _ call: () throws -> Void) {
        XCTAssertThrowsError(try call(), part, line: line) { error in
            guard case BartError.invalidArgument(let message) = error else { return XCTFail("\(error)", line: line) }
            XCTAssertTrue(message.contains(part), message, line: line)
        }
    }

    func testTheChecksAreRs() throws {
        let want = try checksNumbers("regression"), r = try Reference("regression"), model = try r.fit(threads: 2)
        let x1 = Reference.numbers(r.raw["x1"]!), x2 = Reference.numbers(r.raw["x2"]!)
        let places = Matrix(rows: zip(x1, x2).map { [$0, $1] }), groups = r.raw["group"]!
        for threads in [1, 3] {
            var shares: [Double] = []
            let run = RunOptions(threads: threads, progress: { shares.append($0); return true })
            let h = try model.checkAssumptionHomoskedasticity(training: r.data, numPermutations: 19, numTrees: 5, seed: 3, run: run)
            same(want, "homoskedasticity", h)
            for (y, (f, e)) in zip(Reference.numbers(r.raw["y"]!), zip(h.fitted!, h.residuals)) { XCTAssertEqual(y, f + e, accuracy: 1e-12) }
            let folds = try model.checkAssumptionHomoskedasticity(training: r.data, residuals: "out_of_fold", kFolds: 4, numPermutations: 19, numTrees: 5, seed: 3,
                                                                  run: run)
            same(want, "homoskedasticity_folds", folds)
            // the plot has the residuals that were tested, against their fitted values or the response
            let inSamplePlot = try XCTUnwrap(h.figure).json(), foldsPlot = try XCTUnwrap(folds.figure).json()
            XCTAssertEqual(inSamplePlot, try Plots.checkAssumptionHomoskedasticity(h.fitted!, residuals: h.residuals).json())
            XCTAssertEqual(foldsPlot, try Plots.checkAssumptionHomoskedasticity(folds.fitted!, residuals: folds.residuals).json())
            XCTAssertNotEqual(inSamplePlot, foldsPlot)
            let ys = try model.checkAssumptionHomoskedasticity(training: r.data, tests: ["white"], residuals: "out_of_fold", kFolds: 4, seed: 3, heteroPlot: "ys",
                                                               run: run)
            XCTAssertEqual(ys.residuals, folds.residuals)
            XCTAssertEqual(try XCTUnwrap(ys.figure).json(),
                           try Plots.checkAssumptionHomoskedasticity(zip(ys.fitted!, ys.residuals).map { $0 + $1 }, residuals: ys.residuals, xIsFitted: false).json())
            same(want, "independence", try model.checkAssumptionIndependence(order: want["order"], groups: groups, coordinates: places, numPermutations: 99,
                                                                    bartPermutations: 19, numTrees: 5, seed: 4, run: run))
            XCTAssertFalse(shares.isEmpty)
        }
        let white = try model.checkAssumptionHomoskedasticity(training: r.data, tests: ["white"])
        XCTAssertEqual(white.tests.map(\.test), ["white"])
        XCTAssertNotNil(white["white"])
        XCTAssertNil(white["bart"])
        let some = try model.checkAssumptionIndependence(order: want["order"], coordinates: places, tests: ["morans_i", "ljung_box"], maxLag: 3, kNeighbors: 4,
                                               numPermutations: 99, seed: 4, run: two)
        same(want, "independence_some", some)
        XCTAssertEqual(some.tests.map(\.structure), ["order", "coordinates"])
        XCTAssertNil(some.fitted)
        same(want, "normality", try model.checkAssumptionErrorNormality())

        func drawn(_ figure: Figure?, _ text: String) throws {
            let figure = try XCTUnwrap(figure)
            XCTAssertGreaterThan(try figure.png(width: 300, height: 200).count, 1000)
            XCTAssertTrue(try figure.json().contains(text), text)
        }
        try drawn(try model.checkAssumptionErrorNormality().figure, "Assessment of Normality")
        let noFigure = try model.checkAssumptionErrorNormality(plot: false)
        XCTAssertNil(noFigure.figure)
        same(want, "normality", noFigure)
        try drawn(white.figure, "Fitted Values")
        try drawn(try model.checkAssumptionHomoskedasticity(training: r.data, tests: ["white"], heteroPlot: "ys").figure, "Actual Values")
        let plain = try model.checkAssumptionHomoskedasticity(training: r.data, numPermutations: 19, numTrees: 5, seed: 3, plot: false)
        XCTAssertNil(plain.figure)
        same(want, "homoskedasticity", plain)
        XCTAssertNil(some.figure)
        refused("yhats") { _ = try model.checkAssumptionHomoskedasticity(training: r.data, heteroPlot: "x") }
        refused("out_of_fold") { _ = try model.checkAssumptionHomoskedasticity(training: r.data, residuals: "x") }
        refused("kFolds") { _ = try model.checkAssumptionHomoskedasticity(training: r.data, residuals: "out_of_fold", kFolds: 1) }

        refused("there is no test") { _ = try model.checkAssumptionHomoskedasticity(training: r.data, tests: ["levene"]) }
        refused("ljung_box") { _ = try model.checkAssumptionHomoskedasticity(training: r.data, tests: ["ljung_box"]) }
        refused("structure") { _ = try model.checkAssumptionIndependence() }
        refused("per training row") { _ = try model.checkAssumptionIndependence(order: [1, 2]) }
        XCTAssertThrowsError(try model.checkAssumptionHomoskedasticity(training: r.data, run: RunOptions(threads: 1, progress: { _ in false }))) { error in
            guard case BartError.interrupted = error else { return XCTFail("\(error)") }
        }
        let loaded = try BartModel(serialized: try model.serialized())
        refused("loaded model") { _ = try loaded.checkAssumptionErrorNormality() }
        refused("loaded model") { _ = try loaded.checkAssumptionIndependence(order: want["order"]) }
    }

    func testSummaryGlanceAndTidyAreRs() throws {
        for name in ["regression", "classification"] {
            let want = try checksNumbers(name), model = try Reference(name).fit(threads: 2), loaded = try BartModel(serialized: try model.serialized())
            let summary = try model.summaryValues()
            try sameSummary(want, "summary", summary)
            XCTAssertEqual([summary.predType, summary.rhatOf], [name, "f(x)"])
            XCTAssertGreaterThanOrEqual(try summary.values.scalar("time_to_build"), 0)
            try sameSummary(want, "summary_loaded", try loaded.summaryValues())
            let g = try model.glance()
            for (what, value) in [("nobs", g.nobs.map(Double.init)), ("num_predictors", Double(g.numPredictors)), ("num_trees", Double(g.numTrees)),
                                  ("num_samples", Double(g.numSamples)), ("num_chains", Double(g.numChains)), ("rhat", g.rhat), ("sigma", g.sigma),
                                  ("rmse", g.rmse), ("r.squared", g.rSquared), ("misclassification_error", g.misclassificationError)] as [(String, Double?)] {
                XCTAssertEqual(value, want["glance.\(what)"]?[0], "\(name) \(what)")
            }
            let l = try loaded.glance()
            XCTAssertTrue(l.nobs == nil && l.rmse == nil && l.misclassificationError == nil)
            for (of, type) in [("tidy", CountType.splits), ("tidy_trees", .trees)] {
                let tidy = try model.tidy(type: type)
                assertSame(want, "\(of).term", tidy.map { Double(model.featureNames.firstIndex(of: $0.term)!) })
                assertSame(want, "\(of).inclusion_proportion", tidy.map(\.inclusionProportion))
                assertSame(want, "\(of).count", tidy.map { Double($0.count) })
            }
            let r = try Reference(name), pHat = try model.predict(r.data)
            if name == "regression" {
                let tested = try model.bartPredictForTestData(r.data, Reference.numbers(r.raw["y"]!), threads: 2), e = try XCTUnwrap(tested.regressionErrors)
                XCTAssertEqual(tested.yHat, pHat) // the training rows, so the errors are those of R's summary
                XCTAssertTrue(tested.pHat == nil && tested.yHatLabels == nil && tested.classificationErrors == nil)
                XCTAssertEqual(tested.e, zip(Reference.numbers(r.raw["y"]!), pHat).map { $0 - $1 })
                for (what, value) in [("L1_err", e.l1), ("L2_err", e.l2), ("rmse", e.rmse), ("PseudoRsq", e.pseudoRsq)] {
                    assertNear(want["summary.\(what)"], [value], what)
                }
                refused("newY has 1 values") { _ = try model.bartPredictForTestData(r.data, [1.0]) }
                refused("classes") { _ = try model.bartPredictForTestData(r.data, r.raw["y"]!) }
            } else {
                let classes = r.raw["y"]!, tested = try model.bartPredictForTestData(r.data, classes, threads: 2)
                XCTAssertEqual(tested.pHat, pHat)
                XCTAssertEqual(tested.yHatLabels, try model.predictClass(r.data))
                XCTAssertTrue(tested.yHat == nil && tested.e == nil && tested.regressionErrors == nil)
                XCTAssertEqual(try XCTUnwrap(tested.classificationErrors).misclassified, try XCTUnwrap(want["glance.misclassification_error"])[0], accuracy: 5e-4)
                let strict = try model.bartPredictForTestData(r.data, classes, probRuleClass: 0.7)
                XCTAssertEqual(strict.yHatLabels, try model.predictClass(r.data, probRuleClass: 0.7))
                XCTAssertEqual(strict.classificationErrors?.counts, try Bart.classificationErrors(r.response.values, pHat, probRuleClass: 0.7).counts)
                refused("newY has 1 values") { _ = try model.bartPredictForTestData(r.data, ["1"]) }
                refused("new_y has levels the model was not trained on: x") { _ = try model.bartPredictForTestData(r.data, classes.map { _ in "x" }) }
                refused("give the classes") { _ = try model.bartPredictForTestData(r.data, pHat) }
                XCTAssertEqual(try loaded.bartPredictForTestData(r.data, classes).pHat, pHat)
                let unnamed = try BartModel(serialized: try model.serialized(version: 2))
                refused("names of its classes") { _ = try unnamed.bartPredictForTestData(r.data, classes) }
            }
            if name == "classification" {
                refused("regression") { _ = try model.checkAssumptionErrorNormality() }
                refused("prob_rule") { _ = try model.summaryValues(probRuleClass: 1) }
            }
        }
    }

    func testTheHeldOutErrorsAreRs() throws {
        for name in ["regression", "classification"] {
            let r = try Reference(name), model = try r.fit(threads: 2), y = r.raw["y"]!
            let test = name == "regression" ? HeldOutData(r.data, Reference.numbers(y).reversed()) : HeldOutData(r.data, Array(y.reversed()))
            let with = try model.summary(test: test, threads: 2)
            try sameErrors(try checksNumbers(name), "errors", try model.summaryValues(), try model.summaryValues(test: test, threads: 2), try model.summary(), with)
            func lines(_ text: String) -> [Substring] { text.split(separator: "\n").filter { !$0.hasPrefix("built in") } }
            XCTAssertEqual(lines(with), lines(try String(contentsOf: Reference.root.appendingPathComponent("\(name)/summary_held_out.txt"), encoding: .utf8)))
            refused("newY has 1 values") { _ = try model.summary(test: name == "regression" ? HeldOutData(r.data, [1.0]) : HeldOutData(r.data, ["1"])) }
        }
    }

    func testTidyAndAugmentOfACausalModelAreRs() throws {
        let want = try checksNumbers("causal"), wrappers = Reference.root.appendingPathComponent("wrappers")
        let loaded = try WrapperModel(contentsOf: wrappers.appendingPathComponent("causal.bart"))
        for (name, level) in [("tidy", nil), ("tidy_80", 0.8)] as [(String, Double?)] {
            let t = try loaded.tidy(confLevel: level)
            XCTAssertEqual(t.map(\.term), ["ATE", "ATT", "ATC"])
            assertSame(want, "\(name).estimate", t.map(\.estimate))
            assertSame(want, "\(name).std.error", t.map(\.stdError))
            assertSame(want, "\(name).conf.low", t.map(\.confLow))
            assertSame(want, "\(name).conf.high", t.map(\.confHigh))
            assertSame(want, "\(name).n", t.map { Double($0.n) })
        }
        let r = try WrapperReference("wrappers"), z = r.numbers("treatment", 0..<r.rows)
        let fitted = try Bart.bartMachineCausal(try r.table(0..<r.rows), treatment: z, y: r.numbers("y", 0..<r.rows), options: r.options, run: two)
        let fit = try fitted.fitResults(), rows = try fitted.augment(treatment: z)
        XCTAssertEqual(rows.map(\.cate), try fit.vector("cate_mean"))
        XCTAssertEqual(rows.map(\.cateUpper), try fit.vector("cate_upper"))
        let mu0 = try fit.vector("mu_0"), mu1 = try fit.vector("mu_1")
        XCTAssertEqual(rows.map(\.fitted), z.indices.map { z[$0] == 1 ? mu1[$0] : mu0[$0] })
        refused("training rows") { _ = try loaded.augment(treatment: z) }
        refused("1 values") { _ = try fitted.augment(treatment: [1]) }
        refused("causal") { _ = try WrapperModel(contentsOf: wrappers.appendingPathComponent("hurdle.bart")).tidy() }
    }

    func testTheBuildOfTheLibrary() throws {
        let info = try Bart.bartMachineBuildInfo()
        XCTAssertEqual(info.keys.sorted(), ["compiler", "fast_math", "kernels", "openmp", "version"])
        XCTAssertEqual(info["version"], Bart.engineVersion)
    }

    func testTheChoiceOfAGpu() throws {
        defer { try? Bart.setBartMachineGpu("off") }
        try Bart.setBartMachineGpu("off")
        XCTAssertEqual(try Bart.bartMachineGpuStatus(), "CPU (no GPU was asked for)")
        try Bart.setBartMachineGpu()
        XCTAssertFalse(try Bart.bartMachineGpuStatus().isEmpty)
        XCTAssertTrue(try Bart.bartMachineGpuDevices().allSatisfy { $0.memory > 0 })
        refused("gpu must be auto, off") { try Bart.setBartMachineGpu("cuda") }
    }
}
