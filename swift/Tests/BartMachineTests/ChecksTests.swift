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
            same(want, "homoskedasticity_folds",
                 try model.checkAssumptionHomoskedasticity(training: r.data, numFolds: 4, numPermutations: 19, numTrees: 5, seed: 3, run: run))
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
            XCTAssertEqual([summary.predType, summary.rhatOf], [name, name == "regression" ? "sigsq" : "num leaves"])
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
            for (of, trees) in [("tidy", false), ("tidy_trees", true)] {
                let tidy = try model.tidy(countTrees: trees)
                assertSame(want, "\(of).term", tidy.map { Double(model.featureNames.firstIndex(of: $0.term)!) })
                assertSame(want, "\(of).inclusion_proportion", tidy.map(\.inclusionProportion))
                assertSame(want, "\(of).count", tidy.map { Double($0.count) })
            }
            if name == "classification" {
                refused("regression") { _ = try model.checkAssumptionErrorNormality() }
                refused("prob_rule") { _ = try model.summaryValues(probRule: 1) }
            }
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
        let fitted = try WrapperModel.fitCausal(try r.table(0..<r.rows), treatment: z, y: r.numbers("y", 0..<r.rows), options: r.options, run: two)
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
        let info = try Bart.buildInfo()
        XCTAssertEqual(info.keys.sorted(), ["compiler", "fast_math", "kernels", "openmp", "version"])
        XCTAssertEqual(info["version"], Bart.engineVersion)
    }
}
