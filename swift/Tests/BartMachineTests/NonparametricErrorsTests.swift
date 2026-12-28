@testable import BartMachine
import Foundation
import XCTest

/// Models with nonparametric errors against bindings/reference/dpm (make_dpm_reference.R): the same files, numbers and texts.
final class NonparametricErrorsTests: XCTestCase {
    private static let folder = Reference.root.appendingPathComponent("dpm")
    private static let r = try! WrapperReference("wrappers")
    private let two = RunOptions(threads: 2)

    private func numbers(_ name: String) -> [Double] { Self.r.numbers(name, 0..<Self.r.rows) }

    private var options: BartOptions {
        var o = BartOptions()
        (o.numTrees, o.numBurnIn, o.numSamples, o.numChains, o.seed, o.nonparametricErrors) = (10, 50, 100, 2, 7, true)
        return o
    }

    /// The first rows; x2 is missing in every seventh row, if asked for.
    private func table(_ rows: Int, missing: Bool) throws -> DataTable {
        var t = DataTable()
        try t.append("x1", numbers: Array(numbers("x1")[..<rows]))
        try t.append("x2", numbers: numbers("x2")[..<rows].enumerated().map { i, v in missing && i % 7 == 2 ? .nan : v })
        try t.append("g", factor: Array(Self.r.columns["g"]![..<rows]))
        return t
    }

    private func fit(_ name: String, _ run: RunOptions) throws -> ExtendedModel {
        var o = options, e = ExtendedOptions()
        switch name {
        case "linear":
            e.linearCovariates = ["x2"]
            o.errorPrior = .init(nu: 5, q: 0.9, meanScale: 5, concentration: 0.7)
        case "missing":
            o.useMissingData = true
            o.errorPrior = .init(maxClusters: 20, power: 0)
        case "mean": o.varianceEstimate = .variance
        default: break
        }
        return try Bart.bartMachineExtended(try table(Self.r.rows, missing: name == "missing"), .numeric(numbers("y")), options: o, extendedOptions: e, run: run)
    }

    private func sameText(_ name: String, _ text: String, line: UInt = #line) {
        let masked = text.replacingOccurrences(of: "built in [0-9.e-]+ secs on [0-9]+ cores?,", with: "built in <time> secs on 2 cores,", options: .regularExpression)
        let want = StudiesTests.textsOf(Self.folder.appendingPathComponent("messages.txt"))[name]
        XCTAssertEqual(want?.trimmingCharacters(in: .newlines), masked.trimmingCharacters(in: .newlines), name, line: line)
    }

    private func refused(_ part: String, line: UInt = #line, _ call: () throws -> Void) {
        XCTAssertThrowsError(try call(), part, line: line) { error in
            guard case BartError.invalidArgument(let message) = error else { return XCTFail("\(error)", line: line) }
            XCTAssertTrue(message.contains(part), message, line: line)
        }
    }

    func testTheModelsAreRs() throws {
        for name in ["plain", "linear", "missing", "mean"] {
            let want = try numbersOf(Self.folder.appendingPathComponent("\(name).txt"))
            let file = try Data(contentsOf: Self.folder.appendingPathComponent("\(name).bart"))
            XCTAssertEqual(try fit(name, RunOptions(threads: 1)).serialized(), file, name)
            let all = try table(Self.r.rows, missing: name == "missing"), rows = try table(9, missing: name == "missing")
            let test = try HeldOutData(all, Array(numbers("y").reversed()))
            let fitted = try fit(name, two)
            guard case .extended(let loaded) = try Bart.bartMachineLoad(serialized: file) else { return XCTFail("not an extended model") }
            for (m, state) in [(fitted, "fit"), (loaded, "loaded")] {
                XCTAssertEqual(try m.serialized(), file, name)
                XCTAssertEqual(m.kind, .nonparametricErrors)
                XCTAssertTrue(m.hasNonparametricErrors && !m.isHeteroskedastic)
                let got = try m.predict(rows, keepDraws: true, threads: 2)
                for key in ["mean", "lower", "upper", "draws", "prediction_lower", "prediction_upper"] { assertSame(want, key, try got.vector(key)) }
                let narrow = try m.predict(rows, confLevel: 0.8)
                assertSame(want, "prediction_80_lower", try narrow.vector("prediction_lower"))
                assertSame(want, "prediction_80_upper", try narrow.vector("prediction_upper"))
                let density = try m.getErrorDensity(threads: 2)
                XCTAssertEqual(density.names, ["grid", "density", "intervals", "density_posterior_samples", "num_clusters", "concentration"])
                XCTAssertEqual(try density.vector("density_posterior_samples").count, 201 * 100)
                for key in ["grid", "density", "intervals", "num_clusters", "concentration"] { assertSame(want, "density.\(key)", try density.vector(key)) }
                let at = try m.getErrorDensity(grid: [-1, -0.5, 0, 0.5, 1], confLevel: 0.8, threads: 1)
                for key in ["density", "intervals", "density_posterior_samples"] { assertSame(want, "density_at.\(key)", try at.vector(key)) }
                if want["beta"] != nil { assertSame(want, "beta", try m.getLinearPart().vector("beta")) }
                assertSame(want, "sigsqs", try m.trees().getSigsqs())
                sameText("\(name).\(state)", try m.summary())
                let errors = try m.summaryValues(test: test).values
                for key in ["held_out_n", "held_out_rmse", "held_out_coverage"] { assertSame(want, "errors.\(key)", try errors.vector(key)) }
            }
            if name == "plain" { sameText("plain.held_out", try fitted.summary(test: test)) }
            let values = try fitted.summaryValues().values
            XCTAssertNil(values["normality_p_val"])
            for key in ["sigsq_mean", "num_clusters_mean", "rmse", "rhat"] { assertSame(want, "summary.\(key)", try values.vector(key)) }
            XCTAssertEqual(try values.vector("zero_mean_p_val")[0], want["summary.zero_mean_p_val"]![0], accuracy: 1e-9)  // R's own t-test
            sameText("\(name).convergence", try fitted.bartMachineConvergenceDiagnostics(training: all).text)
            refused("does not assume normal errors") { _ = try fitted.checkAssumptionErrorNormality(plot: false) }
        }
    }

    func testWhatIsRefused() throws {
        let data = try table(Self.r.rows, missing: false), y = numbers("y")
        func refuses(_ part: String, line: UInt = #line, response: Response? = nil, _ change: (inout BartOptions, inout ExtendedOptions) -> Void) {
            var o = options, e = ExtendedOptions()
            change(&o, &e)
            refused(part, line: line) { _ = try Bart.bartMachineExtended(data, response ?? .numeric(y), options: o, extendedOptions: e, run: two) }
        }
        refuses("heteroskedastic") { $1.heteroskedastic = true }
        refuses("random_intercepts") { $1.randomIntercepts = "g" }
        refuses("censored") { $1.yUpper = y }
        refuses("response_transform") { o, _ in o.responseTransform = .log }
        refuses("num_warm_start") { o, _ in o.numWarmStart = 2 }
        refuses("numeric response", response: try .classes(y.map { $0 > 1 ? "a" : "b" })) { _, _ in }
        refuses("above 2") { o, _ in o.errorPrior.nu = 2 }
        refuses("max_clusters") { o, _ in o.errorPrior.maxClusters = 1 }
        refuses("finite") { o, _ in o.errorPrior.q = .nan }
        var priorOnly = options
        (priorOnly.nonparametricErrors, priorOnly.errorPrior.nu) = (false, 5)
        refused("only used with") { _ = try Bart.bartMachine(data, .numeric(y), options: priorOnly, run: two) }
        refused("nonparametric_errors") { _ = try Bart.bartMachine(data, .numeric(y), options: options, run: two) }
        refused("nonparametric_errors") { _ = try Bart.kFoldCv(data, .numeric(y), options: options, grid: Grid(), kFolds: 3, run: two) }
        let folder = Reference.root
        guard case .extended(let other) = try Bart.bartMachineLoad(serialized: try Data(contentsOf: folder.appendingPathComponent("extended/heteroskedastic.bart"))),
              case .extended(let model) = try Bart.bartMachineLoad(serialized: try Data(contentsOf: folder.appendingPathComponent("dpm/plain.bart"))) else {
            return XCTFail("not extended models")
        }
        XCTAssertFalse(other.hasNonparametricErrors)
        refused("not built with nonparametric_errors") { _ = try other.getErrorDensity() }
        refused("grid") { _ = try model.getErrorDensity(grid: []) }
        refused("conf_level") { _ = try model.getErrorDensity(confLevel: 1) }
    }
}
