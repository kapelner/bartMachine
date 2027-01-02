@testable import BartMachine
import Foundation
import XCTest

/// summarize_posterior_via against what R gives (bindings/reference/posterior_summary, make_posterior_summary_reference.R).
final class PosteriorSummaryTests: XCTestCase {
    private static let vias: [(String, SummarizePosteriorVia)] = [("mean", .mean), ("median", .median), ("mode", .mode)]
    private static let no = "is for regression: the predictions of this model are the posterior means of class probabilities"
    private static let folder = Reference.root.appendingPathComponent("posterior_summary")
    private static let want = try! numbersOf(folder.appendingPathComponent("numbers.txt"))
    private static let warnings = try! String(contentsOf: folder.appendingPathComponent("warnings.txt"), encoding: .utf8).split(separator: "\n").map(String.init)
    private static let r = try! WrapperReference("wrappers")

    private func numbers(_ name: String) -> [Double] { Self.r.numbers(name, 0..<Self.r.rows) }

    private func all() throws -> DataTable {
        var t = DataTable()
        try t.append("x1", numbers: numbers("x1"))
        try t.append("x2", numbers: numbers("x2"))
        try t.append("g", factor: Self.r.columns["g"]!)
        return t
    }

    private func same(_ key: String, _ values: [Double], line: UInt = #line) {
        XCTAssertEqual(Self.want[key]?.map(\.bitPattern), values.map(\.bitPattern), key, line: line)
    }

    private func bytes(_ file: String) throws -> Data { try Data(contentsOf: Reference.root.appendingPathComponent(file)) }

    private func extended(_ file: String) throws -> ExtendedModel {
        guard case .extended(let model) = try Bart.bartMachineLoad(serialized: try bytes(file)) else { throw BartError.invalidArgument("not an extended model") }
        return model
    }

    private func refused(_ part: String, line: UInt = #line, _ call: () throws -> Void) {
        XCTAssertThrowsError(try call(), part, line: line) { error in
            guard case BartError.invalidArgument(let message) = error else { return XCTFail("\(error)", line: line) }
            XCTAssertTrue(message.contains(part), message, line: line)
        }
    }

    func testAPlainModel() throws {
        let reference = try Reference("regression"), y = Reference.numbers(reference.raw["y"]!)
        guard case .bart(let model) = try Bart.bartMachineLoad(serialized: try bytes("regression/model.bart")) else { return XCTFail("not a plain model") }
        for (name, via) in Self.vias {
            same("regression.\(name)", try model.predict(reference.data, summarizePosteriorVia: via, threads: 2))
            let e = try model.bartPredictForTestData(reference.data, Array(y.reversed()), summarizePosteriorVia: via, threads: 2).regressionErrors!
            same("test.\(name).L1_err", [e.l1])
            same("test.\(name).L2_err", [e.l2])
            same("test.\(name).rmse", [e.rmse])
        }
    }

    func testModelsWithAdditions() throws {
        for (model, file) in [("upper", "quantile/upper.bart"), ("heteroskedastic", "extended/heteroskedastic.bart"), ("of_log", "extended/of_log.bart"),
                              ("unreliable", "posterior_summary/unreliable.bart")] {
            let m = try extended(file)
            for (name, via) in Self.vias {
                var p: Results!
                let said = try StudiesTests.printed { p = try m.predict(try all(), summarizePosteriorVia: via, threads: 2, verbose: true) }.error
                let bad = model == "unreliable" && name == "mean"
                XCTAssertEqual(said, bad ? "Warning: \(Self.warnings[0])\n" : "", model)
                same("\(model).\(name)", try p.vector("y_hat"))
                same("\(model).mean", try p.vector("mean"))
                if bad { same("unreliable_means", try p.vector("unreliable_means")) }
                if model == "upper" {
                    let e = try m.bartPredictForTestData(try all(), Array(numbers("y").reversed()), summarizePosteriorVia: via, threads: 2).errors
                    same("test_upper.\(name).check_loss", [e.checkLoss])
                    same("test_upper.\(name).PseudoR1", [e.pseudoR1])
                    same("test_upper.\(name).share_below", [e.shareBelow])
                }
            }
            if model == "of_log" || model == "unreliable" {  // the held-out RMSE is that of the means
                let warning = model == "unreliable" ? "Warning: \(Self.warnings[0])\n" : "", test = HeldOutData(try all(), numbers("time"))
                var s: SummaryValues!
                XCTAssertEqual(try StudiesTests.printed { s = try m.summaryValues(test: test, threads: 2, verbose: true) }.error, warning)
                XCTAssertEqual(try s.values.vector("unreliable_means"), model == "unreliable" ? Self.want["unreliable_means"]! : [0])
                XCTAssertEqual(try StudiesTests.printed { _ = try m.summary(test: test, threads: 2, verbose: true) }.error, warning)
                XCTAssertEqual(try StudiesTests.printed { _ = try m.summary(test: test, threads: 2) }.error, "")
            }
        }
        refused(Self.no) { _ = try extended("extended/ordinal.bart").predict(try all(), summarizePosteriorVia: .mode) }
    }

    func testCrossValidation() throws {
        var options = BartOptions()
        (options.numTrees, options.numBurnIn, options.numSamples, options.numChains, options.seed) = (10, 50, 100, 2, 7)
        var ofLog = options
        ofLog.responseTransform = .log
        var noise = ExtendedOptions()
        (noise.heteroskedastic, noise.numVarianceTrees) = (true, 5)
        var wild = noise
        wild.variancePriorSd = 10
        let y = numbers("y"), time = numbers("time"), folds = (0..<y.count).map { $0 % 3 }
        var run = RunOptions(threads: 2)
        run.verbose = true
        for (model, response, o, e) in [("cv", y, options, nil), ("cv_hetero", y, options, noise), ("cv_log", time, ofLog, nil),
                                        ("cv_unreliable", time, ofLog, wild)] as [(String, [Double], BartOptions, ExtendedOptions?)] {
            for (name, via) in Self.vias {
                var cv: CrossValidation!
                let said = try StudiesTests.printed {
                    cv = try Bart.kFoldCv(try all(), .numeric(response), options: o, extendedOptions: e, grid: Grid(), foldsVec: folds, summarizePosteriorVia: via, run: run)
                }.error
                XCTAssertEqual(said, model == "cv_unreliable" && name == "mean" ? "Warning: \(Self.warnings[1])\n" : "", model)
                same("\(model).\(name).y_hat", cv.predictions.values)
                same("\(model).\(name).L1_err", cv.l1Err!)
                same("\(model).\(name).L2_err", cv.l2Err!)
                same("\(model).\(name).rmse", cv.rmse!)
                same("\(model).\(name).PseudoRsq", cv.pseudoRsq!)
            }
        }
        let classes = try Response.classes(y.indices.map { $0 % 2 == 0 ? "a" : "b" })
        refused(Self.no) { _ = try Bart.kFoldCv(try all(), classes, options: options, grid: Grid(), summarizePosteriorVia: .median, run: run) }
    }
}
