@testable import BartMachine
import Foundation
import XCTest

/// The log-linear models (Murray 2021), counts and `MulticlassOptions.Method.logit`, against what R gives (bindings/reference/log_linear,
/// make_log_linear_reference.R): the bytes of the files, every number exactly and R's texts.
final class LogLinearTests: XCTestCase {
    private static let directory = Reference.root.appendingPathComponent("log_linear")
    private static let columns = try! Reference.csv(directory.appendingPathComponent("data.csv")).columns
    private static let texts = StudiesTests.textsOf(directory.appendingPathComponent("messages.txt")).mapValues { $0.trimmingCharacters(in: .newlines) }
    private let two = RunOptions(threads: 2)

    private func numbers(_ name: String) -> [Double] { Self.columns[name]!.map { Double($0)! } }

    /// The first rows of the covariates; with holes, x2 is missing in the rows 0, 3, 6, ...
    private func table(_ rows: Int, holes: Bool = false) throws -> DataTable {
        var t = DataTable()
        try t.append("x1", numbers: Array(numbers("x1").prefix(rows)))
        try t.append("x2", numbers: numbers("x2").prefix(rows).enumerated().map { holes && $0.offset % 3 == 0 ? .nan : $0.element })
        try t.append("g", factor: Array(Self.columns["g"]!.prefix(rows)), levels: ["a", "b", "c"])
        return t
    }

    private func settings(_ change: (inout BartOptions) -> Void = { _ in }) -> BartOptions {
        var o = BartOptions()
        (o.numTrees, o.numBurnIn, o.numSamples, o.numChains, o.seed) = (10, 50, 100, 2, 7)
        change(&o)
        return o
    }

    private func own(_ change: (inout WrapperOptions) -> Void) -> WrapperOptions {
        var w = WrapperOptions()
        change(&w)
        return w
    }

    private func sameText(_ name: String, _ text: String, line: UInt = #line) {
        let masked = text.replacingOccurrences(of: "built in [0-9.]+ secs", with: "built in <time> secs", options: .regularExpression)
        XCTAssertEqual(Self.texts[name], masked.trimmingCharacters(in: .newlines), name, line: line)
    }

    /// Every result `<prefix><what>` of the reference is that of the function.
    private func same(_ want: [String: [Double]], _ prefix: String, line: UInt = #line, _ got: (String) throws -> [Double]) rethrows {
        let names = want.keys.filter { $0.hasPrefix(prefix) }
        XCTAssertFalse(names.isEmpty, prefix, line: line)
        for name in names { assertSame(want, name, try got(String(name.dropFirst(prefix.count))), line: line) }
    }

    private func refused(_ part: String, line: UInt = #line, _ call: () throws -> Void) {
        XCTAssertThrowsError(try call(), part, line: line) { error in
            guard case BartError.invalidArgument(let message) = error else { return XCTFail("\(error)", line: line) }
            XCTAssertTrue(message.contains(part), message, line: line)
        }
    }

    func testCountsAreRs() throws {
        for name in ["poisson", "negative_binomial", "poisson_missing"] {
            let want = try numbersOf(Self.directory.appendingPathComponent("\(name).txt")), file = Self.directory.appendingPathComponent("\(name).bart")
            let holes = name == "poisson_missing", negativeBinomial = name == "negative_binomial", exposure = numbers("exposure")
            let options = settings {
                guard holes else { return }
                ($0.useMissingData, $0.missingIndicators, $0.k) = (true, true, 3)
                $0.covPriorVec = [1, 2, 1, 1, 1, 1]
                $0.interactionConstraints = [["x1"], ["x2", "g"]]
            }
            let w = own {
                $0.exposure = holes ? nil : exposure
                if negativeBinomial { ($0.family, $0.priorSd, $0.dispersionPrior, $0.confLevel) = (.negativeBinomial, 0.7, (4, 2), 0.9) }
            }
            guard case .wrapper(let loaded) = try Bart.bartMachineLoad(contentsOf: file) else { return XCTFail("not a WrapperModel") }
            sameText("\(name).loaded", try loaded.summary())
            XCTAssertTrue(try loaded.fitResults().isEmpty)
            var models = [loaded]
            for threads in [1, 4] {
                let model = try Bart.bartMachineCount(try table(80, holes: holes), y: numbers(negativeBinomial ? "y_nb" : "y_poisson"), options: options, wrapperOptions: w,
                                                      run: RunOptions(threads: threads))
                sameText("\(name).fit", try model.summary())
                let fitted = try model.fitResults()
                XCTAssertEqual(fitted.names, negativeBinomial ? ["dispersion_trace"] : [])
                if negativeBinomial {
                    assertSame(want, "dispersion_trace", try fitted.vector("dispersion_trace"))
                    XCTAssertEqual(try fitted.matrix("dispersion_trace").rowCount, 101)
                }
                models.append(model)
            }
            let first = try table(10, holes: holes)
            for model in models {
                XCTAssertEqual(model.kind, .count)
                XCTAssertEqual(model.kind.label, "count")
                XCTAssertEqual(try model.serialized(), try Data(contentsOf: file), name)
                let expected = try model.predictCount(first, exposure: holes ? nil : Array(exposure.prefix(10)), keepDraws: true, threads: 2)
                try same(want, "expected.") { try expected.vector($0) }
                let rates = try model.predictCount(first, confLevel: 0.8)
                XCTAssertNil(rates["mean_draws"])
                try same(want, "rates.") { try rates.vector($0) }
                let summary = try model.summaryValues()
                try same(want, "summary.") { try summary.vector($0 == "n" ? "num_rows" : $0) }
                XCTAssertEqual(try summary.vector("negative_binomial"), [negativeBinomial ? 1 : 0])
                XCTAssertEqual(try summary.vector("dispersion"), want["dispersion"] ?? [])
            }
        }
    }

    func testOneExposureStandsForAllRowsAndRefusals() throws {
        let model = try WrapperModel(contentsOf: Self.directory.appendingPathComponent("poisson.bart")), first = try table(10)
        let tens = [Double](repeating: 10, count: 10)
        XCTAssertEqual(try model.predictCount(first, exposure: [10]).vector("pi_upper"), try model.predictCount(first, exposure: tens).vector("pi_upper"))
        refused("exposure must be positive") { _ = try model.predictCount(first, exposure: [0]) }
        refused("exposure") { _ = try model.predictCount(first, exposure: [1, 2]) }
        refused("another kind") { _ = try model.predictHurdle(first) }
        let x = try table(80), y = numbers("y_poisson"), exposure = numbers("exposure")
        func fit(_ counts: [Double], _ options: BartOptions? = nil, _ w: WrapperOptions = WrapperOptions(), _ data: DataTable? = nil) throws {
            _ = try Bart.bartMachineCount(data ?? x, y: counts, options: options ?? settings(), wrapperOptions: w, run: two)
        }
        refused("whole numbers") { try fit(y.map { $0 + 0.5 }) }
        refused("not negative") { try fit(y.map { -$0 }) }
        refused("All counts are 0") { try fit(y.map { _ in 0 }) }
        refused("rows") { try fit(Array(y.dropFirst())) }
        refused("missing") { try fit(y, nil, WrapperOptions(), try table(80, holes: true)) }
        refused("exposure must be positive") { try fit(y, nil, own { $0.exposure = exposure.map { -$0 } }) }
        refused("the exposure has 79 values") { try fit(y, nil, own { $0.exposure = Array(exposure.dropFirst()) }) }
        refused("prior_sd") { try fit(y, nil, own { $0.priorSd = 0 }) }
        refused("dispersion_prior") { try fit(y, nil, own { $0.dispersionPrior = (0, 3) }) }
        refused("does not support sample_k") { try fit(y, settings { $0.sampleK = true }) }
        refused("does not support num_warm_start") { try fit(y, settings { $0.numWarmStart = 5 }) }
        refused("does not support dispersed_starts") { try fit(y, settings { $0.dispersedStarts = true }) }
        refused("q is for the error variance") { try fit(y, settings { $0.q = 0.99 }) }
        XCTAssertThrowsError(try Bart.bartMachineCount(x, y: y, options: settings(), run: RunOptions(threads: 2, progress: { _ in false }))) { error in
            guard case BartError.interrupted = error else { return XCTFail("\(error)") }
        }
    }

    private var logit: MulticlassOptions {
        var m = MulticlassOptions()
        m.multiclassMethod = .logit
        return m
    }

    func testLogitIsRs() throws {
        let want = try numbersOf(Self.directory.appendingPathComponent("logit.txt")), file = Self.directory.appendingPathComponent("logit.bart")
        let r = MulticlassTests.r, y = r.columns["y"]!, x = try r.table(0..<r.rows), first = try r.table(0..<10), response = try Response.classes(y)
        sameText("logit.messages", try StudiesTests.printed {
            _ = try Bart.bartMachineMulticlass(x, response, options: settings(), multiclassOptions: logit, run: RunOptions(threads: 2, verbose: true))
        }.out)
        guard case .multiclass(let loaded) = try Bart.bartMachineLoad(contentsOf: file) else { return XCTFail("not a MulticlassModel") }
        sameText("logit.loaded", try loaded.summary())
        var models = [loaded]
        for threads in [1, 4] {
            let model = try Bart.bartMachineMulticlass(x, response, options: settings(), multiclassOptions: logit, run: RunOptions(threads: threads))
            sameText("logit.fit", try model.summary())
            let fitted = try model.fitResults()
            try same(want, "fit.") { try fitted.vector($0) }
            let d = try model.bartMachineConvergenceDiagnostics(training: x, numRows: 5, threads: 2)
            sameText("logit.convergence", d.text)
            try same(want, "convergence.") { try d.values.vector($0) }
            models.append(model)
        }
        for model in models {
            XCTAssertEqual(model.method, .logit)
            XCTAssertEqual(try model.summaryValues().multiclassMethod, "logit")
            XCTAssertEqual(try Bart.kind(of: try model.serialized()), .multiclassLogit)
            XCTAssertEqual(try model.serialized(), try Data(contentsOf: file))
            XCTAssertEqual(try model.predict(first, threads: 2).values, want["probabilities.mean"])
            let draws = try model.bartMachineGetPosterior(first, threads: 2), intervals = try model.calcCredibleIntervals(first, confLevel: 0.95, threads: 2)
            XCTAssertEqual(model.classLabels.flatMap { draws[$0]!.values }, want["probabilities.draws"])
            XCTAssertEqual(model.classLabels.flatMap { intervals[$0]!.lower + intervals[$0]!.upper }, want["credible_intervals"])
            for (name, type) in [("importance", CountType.splits), ("importance_trees", .trees)] {
                let importance = try model.investigateVarImportance(type: type)
                XCTAssertEqual(importance.byForest.values, want["\(name).by_forest"])
                XCTAssertEqual(importance.mean, want["\(name).mean"])
                XCTAssertEqual(importance.forests, ["hi", "lo", "mid"])
            }
            let averages = try model.pdPlot(x, j: "x1", values: want["pd.values"]!, confLevel: 0.95, threads: 2).averages
            XCTAssertEqual(model.classLabels.flatMap { averages[$0]!.values }, want["pd.draws"])
            let errors = try model.summaryValues(test: HeldOutData(x, Array(y.reversed()))).values
            try same(want, "errors.") { try errors.vector($0) }
        }
        let t = try MulticlassModel.covImportanceTest(x, response, options: settings(), multiclassOptions: logit, covariates: ["g"], numPermutations: 7, run: two)
        XCTAssertEqual([[t.fit], t.permutedFits, [t.pValue]], [want["test_g.fit"], want["test_g.permuted_fits"], want["test_g.p_value"]])
    }

    func testCrossValidationOfLogitIsRs() throws {
        let want = try numbersOf(Self.directory.appendingPathComponent("logit.txt")), r = MulticlassTests.r
        let x = try r.table(0..<r.rows), response = try Response.classes(r.columns["y"]!)
        var cv = CvOptions()
        (cv.numTreesCvs, cv.foldsVec) = ([5, 10], want["cv.folds"]!.map { Int($0) - 1 })
        var found: CvFit<MulticlassModel>?
        let said = try StudiesTests.printed {
            found = try Bart.bartMachineMulticlassCV(x, response, options: settings(), multiclassOptions: logit, cvOptions: cv, run: RunOptions(threads: 2, verbose: true))
        }.out
        let fit = try XCTUnwrap(found)
        XCTAssertTrue(said.hasPrefix(Self.texts["logit.cv"]!), said)
        XCTAssertEqual(fit.model.method, .logit)
        XCTAssertEqual(Set(try fit.cvStats.vector("k")), [1, 2, 3.5])
        let mean = try fit.model.predict(try r.table(0..<10)).values
        try same(want, "cv.") { what in
            what == "folds" ? fit.folds.map { Double($0) + 1 } : what == "mean" ? mean : try fit.cvStats.vector(what)
        }
        for (part, bad) in [("does not support sample_k", settings { $0.sampleK = true }), ("does not support num_warm_start", settings { $0.numWarmStart = 5 }),
                            ("does not support dispersed_starts", settings { $0.dispersedStarts = true })] {
            refused(part) { _ = try Bart.bartMachineMulticlass(x, response, options: bad, multiclassOptions: logit) }
            refused(part) { _ = try Bart.bartMachineMulticlassCV(x, response, options: bad, multiclassOptions: logit, cvOptions: cv) }
        }
        var other = logit
        other.referenceClass = "lo"
        refused("only") { _ = try Bart.bartMachineMulticlass(x, response, options: settings(), multiclassOptions: other) }
        other = logit
        other.classOrder = ["lo", "hi"]
        refused("only") { _ = try Bart.bartMachineMulticlass(x, response, options: settings(), multiclassOptions: other) }
    }
}
