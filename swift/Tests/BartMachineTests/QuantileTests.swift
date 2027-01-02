@testable import BartMachine
import Foundation
import XCTest

/// The models of a quantile against bindings/reference/quantile (what R gives: make_quantile_reference.R): the same files, numbers and texts, fitted and loaded.
final class QuantileTests: XCTestCase {
    private static let folder = Reference.root.appendingPathComponent("quantile")
    private static let texts = StudiesTests.textsOf(folder.appendingPathComponent("messages.txt"))
    private static let r = try! WrapperReference("wrappers")
    private var r: WrapperReference { Self.r }
    private var y: [Double] { r.numbers("y", 0..<r.rows) }
    private let two = RunOptions(threads: 2)

    private func options(_ quantile: Double?, k: Double? = nil) -> BartOptions {
        var o = BartOptions()
        (o.numTrees, o.numBurnIn, o.numSamples, o.numChains, o.seed, o.quantile) = (10, 50, 100, 2, 7, quantile)
        if let k { o.k = k }
        return o
    }

    private func table(_ rows: [Int], lastGroup: String? = nil) throws -> DataTable {
        let x1 = r.numbers("x1", 0..<r.rows), x2 = r.numbers("x2", 0..<r.rows)
        var g = rows.map { r.columns["g"]![$0] }, t = DataTable()
        g[g.count - 1] = lastGroup ?? g[g.count - 1]
        try t.append("x1", numbers: rows.map { x1[$0] })
        try t.append("x2", numbers: rows.map { x2[$0] })
        try t.append("g", factor: g)
        return t
    }

    private func all() throws -> DataTable { try table(Array(0..<r.rows)) }

    private func refused(_ part: String, line: UInt = #line, _ call: () throws -> Void) {
        XCTAssertThrowsError(try call(), part, line: line) { error in
            guard case BartError.invalidArgument(let message) = error else { return XCTFail("\(error)", line: line) }
            XCTAssertTrue(message.contains(part), message, line: line)
        }
    }

    func testTheModelsAreRs() throws {
        for (name, quantile, k) in [("upper", 0.8, nil), ("upper_k2", 0.8, 2), ("mixed", 0.3, nil)] as [(String, Double, Double?)] {
            let want = try numbersOf(Self.folder.appendingPathComponent("\(name).txt"))
            let file = try Data(contentsOf: Self.folder.appendingPathComponent("\(name).bart"))
            var e = ExtendedOptions()
            if name == "mixed" { (e.linearCovariates, e.randomIntercepts) = (["x2"], "g") }
            let one = try Bart.bartMachineExtended(try all(), .numeric(y), options: options(quantile, k: k), extendedOptions: e, run: RunOptions(threads: 1))
            let model = try Bart.bartMachineExtended(try all(), .numeric(y), options: options(quantile, k: k), extendedOptions: e, run: two)
            XCTAssertEqual(try one.serialized(), file, name)
            XCTAssertEqual(try model.serialized(), file, name)
            guard case .extended(let loaded) = try Bart.bartMachineLoad(serialized: file) else { return XCTFail("not an extended model") }
            XCTAssertEqual(try loaded.serialized(), file, name)
            let fresh = try table(Array(0..<9) + [0], lastGroup: name == "mixed" ? "d" : nil) // a group that the training data did not have
            for (state, m) in [("fit", model), ("loaded", loaded)] {
                func same(_ key: String, _ values: [Double], line: UInt = #line) {
                    XCTAssertEqual(want[key]?.map(\.bitPattern), values.map(\.bitPattern), "\(name).\(state) \(key)", line: line)
                }
                XCTAssertEqual(m.kind, .quantile)
                XCTAssertEqual(m.quantile, quantile)
                let p = try m.predict(fresh, keepDraws: true, threads: 2)
                XCTAssertEqual(p.arrays.map(\.name).sorted(), ["draws", "lower", "mean", "upper", "y_hat"])
                for a in p.arrays + (name == "mixed" ? try m.getLinearPart().arrays : []) { same(a.name == "y_hat" ? "mean" : a.name, a.values) }
                same("sigsqs", try m.trees().getSigsqs())
                let masked = try m.summary().replacingOccurrences(of: "built in [0-9.e-]+ secs on [0-9]+ cores?,", with: "built in <time> secs on 2 cores,", options: .regularExpression)
                XCTAssertEqual(Self.texts["\(name).\(state)"], masked)
                let test = try m.bartPredictForTestData(try all(), y.reversed(), threads: 2)
                same("test.y_hat", test.yHat)
                same("test.e", test.e)
                same("test.check_loss", [test.errors.checkLoss])
                same("test.PseudoR1", [test.errors.pseudoR1])
                same("test.share_below", [test.errors.shareBelow])
                let v = try m.summaryValues().values, g = try m.glance()
                for key in ["quantile", "prior_k", "sigsq_mean"] + (state == "fit" ? ["check_loss", "PseudoR1", "share_below", "rhat", "sig_sq_est"] : []) {
                    same("summary.\(key)", try v.vector(key))
                }
                XCTAssertNil(v["rmse"])
                XCTAssertEqual([g.sigma, g.rmse, g.rSquared], [nil, nil, nil])
                XCTAssertEqual(g.quantile, quantile)
                XCTAssertEqual(g.checkLoss, state == "fit" ? want["glance.check_loss"]![0] : nil)
                XCTAssertEqual(g.pseudoR1, state == "fit" ? want["glance.pseudo.r1"]![0] : nil)
                let no = "does not support quantile models (this one was built with quantile = \(quantile))"
                refused(no) { _ = try m.trees().calcPredictionIntervals(try all()) }
                refused(no) { _ = try m.checkAssumptionErrorNormality(plot: false) }
                refused(no) { _ = try m.summary(test: HeldOutData(try all(), y)) }
            }
            XCTAssertEqual(try model.fitResults().vector("check_loss"), want["summary.check_loss"])
        }
    }

    func testKFoldCvGivesTheCheckLoss() throws {
        let want = try numbersOf(Self.folder.appendingPathComponent("cv.txt")), folds = (0..<r.rows).map { $0 % 3 }
        for (name, k) in [("upper", nil), ("upper_k2", 2)] as [(String, Double?)] {
            let cv = try Bart.kFoldCv(try all(), .numeric(y), options: options(0.8, k: k), grid: Grid(), kFolds: 3, foldsVec: folds, run: two)
            XCTAssertEqual(cv.predictions.column(0), want["\(name).y_hat"])
            let e = try XCTUnwrap(cv.quantileErrors)[0]
            XCTAssertEqual([[e.checkLoss], [e.pseudoR1], [e.shareBelow]], [want["\(name).check_loss"], want["\(name).PseudoR1"], want["\(name).share_below"]])
            XCTAssertEqual(cv.oosError, [e.checkLoss])
            XCTAssertNil(cv.rmse)
        }
    }

    func testTheDefaultOfKAndWhatIsRefused() throws {
        func file(_ o: BartOptions) throws -> Data { try Bart.bartMachineExtended(try all(), .numeric(y), options: o, run: two).serialized() }
        XCTAssertEqual(try file(options(0.8)), try file(options(0.8, k: 5)))
        XCTAssertNotEqual(try file(options(0.8)), try file(options(0.8, k: 2)))
        XCTAssertEqual(try Bart.bartMachine(try all(), .numeric(y), options: options(nil), run: two).serialized(),
                       try Bart.bartMachine(try all(), .numeric(y), options: options(nil, k: 2), run: two).serialized())
        func fit(_ o: BartOptions, _ change: (inout ExtendedOptions) -> Void = { _ in }) throws {
            var e = ExtendedOptions()
            change(&e)
            _ = try Bart.bartMachineExtended(try all(), .numeric(y), options: o, extendedOptions: e, run: two)
        }
        for bad in [0, 1, -0.1, 1.1, .nan] {
            refused("strictly between 0 and 1") { try fit(options(bad)) }
            refused("strictly between 0 and 1") { _ = try Bart.kFoldCv(try all(), .numeric(y), options: options(bad), grid: Grid(), run: two) }
        }
        refused("censored") { try fit(options(0.5)) { $0.censored = y.map { $0 > 1 } } }
        refused("heteroskedastic") { try fit(options(0.5)) { $0.heteroskedastic = true } }
        var o = options(0.5)
        o.responseTransform = .log
        refused("exp() of the predictions") { try fit(o) }
        o = options(0.5)
        o.numWarmStart = 2
        refused("num_warm_start") { try fit(o) }
        refused("must be numeric") { _ = try Bart.bartMachineExtended(try all(), .classes(r.columns["event"]!), options: options(0.5), run: two) }
        refused("bart_machine_extended") { _ = try Bart.bartMachine(try all(), .numeric(y), options: options(0.5), run: two) }
        refused("check loss") { _ = try Bart.bartMachineCV(try all(), .numeric(y), options: options(0.5), run: two) }
        var e = ExtendedOptions()
        e.linearCovariates = ["x2"]
        let plain = try Bart.bartMachineExtended(try all(), .numeric(y), options: options(nil), extendedOptions: e, run: two)
        XCTAssertNil(plain.quantile)
        refused("for quantile models") { _ = try plain.bartPredictForTestData(try all(), y) }
    }
}
