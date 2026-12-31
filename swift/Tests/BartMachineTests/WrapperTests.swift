@testable import BartMachine
import Foundation
import XCTest

/// The data of bindings/reference/wrappers or bindings/reference/multiclass.
struct WrapperReference {
    let directory: URL
    let columns: [String: [String]]
    let levels: [String]
    var options = BartOptions()
    var numTimePoints = 0
    var rows: Int { columns["x1"]!.count }

    init(_ name: String) throws {
        directory = Reference.root.appendingPathComponent(name)
        columns = try Reference.csv(directory.appendingPathComponent("data.csv")).columns
        levels = Set(columns["g"]!).sorted()
        for line in try String(contentsOf: directory.appendingPathComponent("options.txt"), encoding: .utf8).split(separator: "\n") {
            let setting = line.split(separator: " ")[0].split(separator: "=")
            guard setting.count == 2 else { continue } // the notes on the classes of the multiclass models, which the tests set
            let value = Int(setting[1])!
            switch setting[0] {
            case "num_trees": options.numTrees = value
            case "num_burn_in": options.numBurnIn = value
            case "num_samples": options.numSamples = value
            case "num_chains": options.numChains = value
            case "seed": options.seed = Int32(value)
            case "sparse": options.sparse = value != 0
            case "sample_k": options.sampleK = value < 0 ? nil : value != 0
            case "num_time_points": numTimePoints = value
            default: XCTFail("unknown option \(line)")
            }
        }
    }

    func numbers(_ name: String, _ range: Range<Int>) -> [Double] { columns[name]![range].map { Double($0)! } }

    func table(_ range: Range<Int>) throws -> DataTable {
        var t = DataTable()
        try t.append("x1", numbers: numbers("x1", range))
        try t.append("x2", numbers: numbers("x2", range))
        try t.append("g", factor: Array(columns["g"]![range]), levels: levels)
        return t
    }

    /// label to numbers; Double("inf") is infinity
    func expected(_ file: String) throws -> [(String, [Double])] {
        try String(contentsOf: directory.appendingPathComponent(file), encoding: .utf8).split(separator: "\n").map { line in
            let fields = line.split(separator: " ")
            let values = fields.dropFirst().map { Double($0)! }
            // the reference files hold record_time as the C interface gives it, from 1; the package gives it from 0
            return (String(fields[0]), fields[0].hasSuffix(".record_time") ? values.map { $0 - 1 } : values)
        }
    }
}

final class WrapperTests: XCTestCase {
    static let r = try! WrapperReference("wrappers")
    static let kinds = ["causal", "survival", "competing_risks", "recurrent", "hurdle"]

    var r: WrapperReference { Self.r }

    var histories: [[Double]] {
        let events = try! Reference.csv(r.directory.appendingPathComponent("event_times.csv")).columns
        var out = [[Double]](repeating: [], count: r.rows)
        for (subject, time) in zip(events["subject"]!, events["time"]!) {
            out[Int(subject)! - 1].append(Double(time)!)
        }
        return out
    }

    func wrapperOptions(_ kind: String) -> WrapperOptions {
        var w = WrapperOptions()
        if kind == "survival" || kind == "competing_risks" {
            w.numTimePoints = r.numTimePoints
        }
        return w
    }

    func fit(_ kind: String, _ options: BartOptions, _ w: WrapperOptions, _ run: RunOptions) throws -> WrapperModel {
        let n = r.rows, x = try r.table(0..<n)
        let codes = { (name: String) in self.r.columns[name]!.map { Int($0)! } }
        switch kind {
        case "causal": return try Bart.bartMachineCausal(x, treatment: r.numbers("treatment", 0..<n), y: r.numbers("y", 0..<n), options: options, wrapperOptions: w, run: run)
        case "survival": return try Bart.bartMachineSurvival(x, time: r.numbers("time", 0..<n), event: codes("event"), options: options, wrapperOptions: w, run: run)
        case "competing_risks":
            return try Bart.bartMachineCompetingRisks(x, time: r.numbers("time", 0..<n), event: codes("cause"), options: options, wrapperOptions: w, run: run)
        case "recurrent":
            return try Bart.bartMachineRecurrent(x, eventTimes: histories, endTime: r.numbers("end_time", 0..<n), options: options, wrapperOptions: w, run: run)
        default: return try Bart.bartMachineHurdle(x, y: r.numbers("y_hurdle", 0..<n), options: options, wrapperOptions: w, run: run)
        }
    }

    func predict(_ model: WrapperModel, threads: Int) throws -> [(String, Results)] {
        let first = try r.table(0..<10)
        switch model.kind {
        case .causal: return [("effects", try model.predictCausal(first, confLevel: 0.95, threads: threads))]
        case .survival, .competingRisks:
            return [("curves", try model.predictSurvival(first, confLevel: 0.95, threads: threads)),
                    ("hazard_ratio", try model.bartMachineHazardRatio(first, try r.table(10..<20), event: 1, confLevel: 0.95, threads: threads))]
        case .recurrent:
            return [("recurrent", try model.predictRecurrent(first, eventTimes: Array(histories.prefix(10)), endTime: r.numbers("end_time", 0..<10),
                                                      confLevel: 0.95, threads: threads))]
        default: return [("hurdle", try model.predictHurdle(first, confLevel: 0.95, threads: threads))]
        }
    }

    func testAFitIsTheReference() throws {
        for kind in Self.kinds {
            for threads in [1, 4] {
                var calls = 0
                let model = try fit(kind, r.options, wrapperOptions(kind), RunOptions(threads: threads, progress: { _ in calls += 1; return true }))
                XCTAssertGreaterThan(calls, 0)
                XCTAssertEqual(model.kind.label, kind)
                XCTAssertEqual(try Data(contentsOf: r.directory.appendingPathComponent("\(kind).bart")), try model.serialized(), kind)
                XCTAssertEqual(try String(contentsOf: r.directory.appendingPathComponent("summary_\(kind)_fit.txt"), encoding: .utf8), try model.summary())
                let fitted = try model.fitResults()
                XCTAssertEqual(kind == "hurdle", fitted.isEmpty)
                if kind == "causal" {
                    XCTAssertEqual(fitted["cate_draws"]?.dims, [r.rows, 100])
                } else if kind != "hurdle" {
                    XCTAssertNotNil(fitted["record_subject"])
                    XCTAssertEqual(fitted["record_time"]?.values.first, 0) // the first record of the first subject is at times[0]
                }
            }
        }
    }

    func testTheSparsePriorForTheCovariatesOnly() throws {
        XCTAssertFalse(WrapperOptions().sparseCovariatesOnly)
        var only = WrapperOptions()
        only.sparseCovariatesOnly = true
        let expected = try Data(contentsOf: r.directory.appendingPathComponent("causal_sparse_covariates_only.bart"))
        for threads in [1, 4] {
            let model = try fit("causal", r.options, only, RunOptions(threads: threads))
            XCTAssertEqual(expected, try model.serialized())
            let numbers = try r.expected("causal_sparse_covariates_only_predictions.txt")
            let got = try predict(model, threads: threads).flatMap { (label, results) in results.map { ("\(label).\($0.name)", $0.values) } }
            XCTAssertEqual(got.map(\.0), numbers.map(\.0))
            for (a, b) in zip(got, numbers) {
                XCTAssertEqual(a.1, b.1, a.0) // exact
            }
        }
        var options = r.options
        options.sparse = nil // it need not be given
        XCTAssertEqual(expected, try fit("causal", options, only, RunOptions(threads: 1)).serialized())
        options.sparse = false
        XCTAssertThrowsError(try fit("causal", options, only, RunOptions(threads: 1))) { error in
            XCTAssertTrue("\(error)".contains("cannot be combined with sparse = FALSE"), "\(error)")
        }
        options = r.options
        options.covPriorVec = [1, 1, 1]
        only.addedWeights = [1, 1]
        XCTAssertThrowsError(try fit("causal", options, only, RunOptions(threads: 1))) { error in
            XCTAssertTrue("\(error)".contains("of the covariates only"), "\(error)")
        }
    }

    func testSparseIsOffByDefaultForCausalEffectsOnly() throws {
        XCTAssertNil(BartOptions().sparse)
        for (kind, byDefault) in [("causal", false), ("hurdle", true)] {
            func bytes(_ sparse: Bool?) throws -> Data {
                var options = r.options
                options.sparse = sparse
                return try fit(kind, options, wrapperOptions(kind), RunOptions(threads: 1)).serialized()
            }
            XCTAssertEqual(try bytes(true), try Data(contentsOf: r.directory.appendingPathComponent("\(kind).bart")), kind)
            XCTAssertEqual(try bytes(nil), try bytes(byDefault), kind)
            XCTAssertNotEqual(try bytes(nil), try bytes(!byDefault), kind)
        }
    }

    func testTheFileOfTheReferenceGivesEveryNumber() throws {
        for kind in Self.kinds {
            let file = r.directory.appendingPathComponent("\(kind).bart")
            XCTAssertEqual(try Bart.kind(of: Data(contentsOf: file)).label, kind)
            guard case .wrapper(let model) = try Bart.bartMachineLoad(contentsOf: file) else { return XCTFail("not a wrapper model") }
            let expected = try r.expected("\(kind)_predictions.txt")
            for threads in [1, 4] {
                var got: [(String, [Double])] = []
                for (label, results) in try predict(model, threads: threads) {
                    got += results.map { ("\(label).\($0.name)", $0.values) }
                }
                XCTAssertEqual(got.map(\.0), expected.map(\.0), kind)
                for (a, b) in zip(got, expected) {
                    XCTAssertEqual(a.1, b.1, a.0) // exact
                }
            }
            XCTAssertEqual(try Data(contentsOf: file), try model.serialized())
            XCTAssertTrue(try model.fitResults().isEmpty)
            XCTAssertEqual(try String(contentsOf: r.directory.appendingPathComponent("summary_\(kind)_loaded.txt"), encoding: .utf8), try model.summary())
            XCTAssertEqual(try model.summaryValues().scalar("conf_level"), 0.95)
            XCTAssertEqual(model.confLevel, 0.95)
            XCTAssertEqual(model.trainingColumns.map(\.name), ["x1", "x2", "g"])
            XCTAssertEqual(model.featureNames, ["x1", "x2", "g_a", "g_b", "g_c"])
            XCTAssertEqual(model.numDraws, 100)
            XCTAssertEqual(try model.numTrees(role: model.roles[0]), 10)
            XCTAssertNil(model.eventLevel)
            XCTAssertTrue(model.description.contains(kind))
        }
    }

    func assertInvalid(_ call: () throws -> Void, file: StaticString = #filePath, line: UInt = #line) {
        XCTAssertThrowsError(try call(), file: file, line: line) { error in
            guard case BartError.invalidArgument = error else { return XCTFail("not an invalid argument: \(error)", file: file, line: line) }
        }
    }

    func testRefusals() throws {
        let n = r.rows
        let causal = try WrapperModel(contentsOf: r.directory.appendingPathComponent("causal.bart"))
        assertInvalid { _ = try causal.predictHurdle(try r.table(0..<10)) }
        assertInvalid { _ = try causal.predictSurvival(try r.table(0..<10)) }
        assertInvalid { _ = try causal.summaryValues().vector("nothing") }
        var without = DataTable()
        try without.append("x1", numbers: r.numbers("x1", 0..<10))
        assertInvalid { _ = try causal.predictCausal(without) }
        let survival = try WrapperModel(contentsOf: r.directory.appendingPathComponent("survival.bart"))
        assertInvalid { _ = try survival.bartMachineHazardRatio(try r.table(0..<10), try r.table(10..<20), event: 3) }
        let regression = try Data(contentsOf: Reference.root.appendingPathComponent("regression/model.bart"))
        assertInvalid { _ = try WrapperModel(serialized: regression) }
        assertInvalid { _ = try BartModel(serialized: Data(contentsOf: r.directory.appendingPathComponent("hurdle.bart"))) }
        guard case .bart = try Bart.bartMachineLoad(serialized: regression) else { return XCTFail("not a plain model") }
        let hurdle = try Data(contentsOf: r.directory.appendingPathComponent("hurdle.bart"))
        assertInvalid { _ = try WrapperModel(serialized: hurdle.dropLast()) }
        var x1 = r.numbers("x1", 0..<n)
        x1[3] = .nan
        var missing = try r.table(0..<n)
        missing = DataTable()
        try missing.append("x1", numbers: x1)
        try missing.append("x2", numbers: r.numbers("x2", 0..<n))
        try missing.append("g", factor: r.columns["g"]!, levels: r.levels)
        assertInvalid { _ = try Bart.bartMachineHurdle(missing, y: r.numbers("y_hurdle", 0..<n), options: r.options, run: RunOptions(threads: 1)) }
        var w = WrapperOptions()
        w.numTimePoints = 1
        assertInvalid { _ = try fit("survival", r.options, w, RunOptions(threads: 1)) }
        w = WrapperOptions()
        w.confLevel = 2
        assertInvalid { _ = try fit("causal", r.options, w, RunOptions(threads: 1)) }
        assertInvalid {
            _ = try Bart.bartMachineCausal(try r.table(0..<n), treatment: r.numbers("treatment", 0..<n), y: r.numbers("y", 0..<n), options: r.options,
                                           wrapperOptions: WrapperOptions(), run: RunOptions(threads: 1), propensityCode: 7)
        }
        var bad = r.options
        bad.numTrees = 0
        assertInvalid { _ = try fit("hurdle", bad, WrapperOptions(), RunOptions(threads: 1)) }
        assertInvalid {
            _ = try Bart.bartMachineSurvival(try r.table(0..<n), time: r.numbers("time", 0..<n), event: r.columns["cause"]!.map { Int($0)! },
                                             options: r.options)
        }
        assertInvalid {
            _ = try Bart.bartMachineCompetingRisks(try r.table(0..<n), time: r.numbers("time", 0..<n), event: r.columns["event"]!.map { Int($0)! },
                                                   options: r.options)
        }
        XCTAssertThrowsError(try fit("hurdle", r.options, WrapperOptions(), RunOptions(threads: 1, progress: { _ in false }))) { error in
            guard case BartError.interrupted = error else { return XCTFail("not interrupted: \(error)") }
        }
    }

    func testTheOptionsReachTheEngine() throws {
        let one = RunOptions(threads: 1)
        let reference = try fit("causal", r.options, WrapperOptions(), one).serialized()
        let n = r.rows
        let scores = [Double](repeating: 0.5, count: n)
        var variants: [WrapperOptions] = []
        var w = WrapperOptions(); w.propensity = .none; variants.append(w)
        w = WrapperOptions(); w.propensityScores = scores; variants.append(w)
        w = WrapperOptions(); w.overlapRule = .chisq; w.overlapCut = 0.1; w.excludeFlagged = true; variants.append(w)
        w = WrapperOptions(); w.confLevel = 0.9; variants.append(w)
        for v in variants {
            XCTAssertNotEqual(reference, try fit("causal", r.options, v, one).serialized())
        }
        var weighted = r.options
        weighted.covPriorVec = [1, 1, 1]
        w = WrapperOptions(); w.addedWeights = [5, 1]
        XCTAssertNotEqual(try fit("causal", weighted, WrapperOptions(), one).serialized(), try fit("causal", weighted, w, one).serialized())
        w = WrapperOptions(); w.propensityScores = scores
        let given = try fit("causal", r.options, w, one)
        XCTAssertEqual(given.roles, ["outcome"])
        XCTAssertEqual(try given.predictCausal(try r.table(0..<10), newPropensity: Array(scores.prefix(10))).vector("cate_mean").count, 10)
        var constrained = r.options
        constrained.interactionConstraints = [["x1", "treatment"], ["x2", "g"]]
        XCTAssertNotEqual(reference, try fit("causal", constrained, WrapperOptions(), one).serialized())
        w = WrapperOptions(); w.binary = true; w.eventLevel = "high"
        let binary = try Bart.bartMachineCausal(try r.table(0..<n), treatment: r.numbers("treatment", 0..<n), y: r.numbers("y", 0..<n).map { $0 > 1 ? 1 : 0 },
                                                options: r.options, wrapperOptions: w, run: one)
        XCTAssertEqual(binary.eventLevel, "high")
        w = WrapperOptions(); w.logTransform = false
        let model = try fit("hurdle", r.options, w, one)
        XCTAssertNotEqual(try fit("hurdle", r.options, WrapperOptions(), one).serialized(), try model.serialized())
        let draws = try model.predictHurdle(try r.table(0..<10), confLevel: 0.9, seed: 3, keepDraws: true, threads: 1)
        XCTAssertEqual(draws["predictive_draws"]?.dims, [10, 100])
        XCTAssertEqual(try draws.vector("predictive_draws"),
                       try model.predictHurdle(try r.table(0..<10), confLevel: 0.9, seed: 3, keepDraws: true, threads: 4).vector("predictive_draws"))
        w = WrapperOptions(); w.numTimePoints = 5
        XCTAssertEqual(try fit("survival", r.options, w, one).summaryValues().vector("times").count, 5)
    }

    func testVersion1Files() throws {
        for name in ["regression", "classification"] {
            let ref = try Reference(name)
            let model = try ref.fit(threads: 1)
            let v1 = try Data(contentsOf: ref.directory.appendingPathComponent("model_v1.bart"))
            XCTAssertEqual(v1, try model.serialized(version: 1))
            // versions 1 and 2 have no names of the classes
            let v2 = try Data(contentsOf: ref.directory.appendingPathComponent(model.isClassification ? "model_v2.bart" : "model.bart"))
            XCTAssertEqual(v2, try model.serialized(version: 2))
            XCTAssertThrowsError(try model.serialized(version: model.isClassification ? 4 : 3))
            guard case .bart(let loaded) = try Bart.bartMachineLoad(serialized: v1) else { return XCTFail("not a plain model") }
            XCTAssertEqual(loaded.kind, name == "regression" ? .regression : .classification)
            XCTAssertEqual(try loaded.predict(ref.data, threads: 1), try ref.column("predictions.csv", "mean"))
            XCTAssertEqual(try loaded.calcCredibleIntervals(ref.data, threads: 4).lower, try ref.column("predictions.csv", "credible_lower"))
            XCTAssertEqual(try loaded.bartMachineGetPosterior(ref.data, threads: 1).row(0), try ref.column("posterior_row1.csv", "draw"))
            XCTAssertEqual(v2, try loaded.serialized())
        }
    }
}

final class MulticlassTests: XCTestCase {
    static let r = try! WrapperReference("multiclass")
    static let methods = ["sequential", "probit_independent", "probit"]
    var r: WrapperReference { Self.r }
    var y: [String] { r.columns["y"]! }

    func options(_ method: String) -> MulticlassOptions {
        var m = MulticlassOptions()
        switch method {
        case "sequential": (m.multiclassMethod, m.classOrder) = (.sequential, ["lo", "mid", "hi"])
        case "probit": (m.multiclassMethod, m.referenceClass) = (.probit, "lo")
        default: m.multiclassMethod = .probitIndependent
        }
        return m
    }

    func testAFitIsTheReference() throws {
        for method in Self.methods {
            let expected = Dictionary(uniqueKeysWithValues: try r.expected("\(method)_predictions.txt"))
            for threads in [1, 4] {
                var calls = 0
                let model = try Bart.bartMachineMulticlass(try r.table(0..<r.rows), try Response.classes(y), options: r.options, multiclassOptions: options(method),
                                                    run: RunOptions(threads: threads, progress: { _ in calls += 1; return true }))
                XCTAssertGreaterThan(calls, 0)
                XCTAssertEqual(try Data(contentsOf: r.directory.appendingPathComponent("\(method).bart")), try model.serialized(), method)
                func masked(_ text: String) -> String {
                    text.replacingOccurrences(of: "built in [0-9.]+ (secs|mins)", with: "built in TIME", options: .regularExpression)
                }
                let printed = try String(contentsOf: r.directory.appendingPathComponent("summary_\(method)_fit.txt"), encoding: .utf8)
                XCTAssertEqual(masked(printed), masked(try model.summary()), method)
                let fit = try model.fitResults()
                for name in ["p_hat_train", "counts", "misclassified", "brier", "log_loss"] {
                    XCTAssertEqual(try fit.vector(name), expected["fit.\(name)"], name)
                }
                let errors = try MulticlassModel.errors(y, probabilities: try fit.matrix("p_hat_train"), classLabels: model.classLabels)
                XCTAssertEqual(try errors.vector("brier"), expected["fit.brier"])
                XCTAssertEqual(try errors.vector("counts"), expected["fit.counts"])
            }
        }
    }

    func testTheFileOfTheReferenceGivesEveryNumber() throws {
        for method in Self.methods {
            let file = r.directory.appendingPathComponent("\(method).bart")
            XCTAssertEqual(try Bart.kind(of: Data(contentsOf: file)).label, "multiclass_\(method)")
            guard case .multiclass(let model) = try Bart.bartMachineLoad(contentsOf: file) else { return XCTFail("not a multiclass model") }
            XCTAssertEqual(model.classLabels, ["hi", "lo", "mid"])
            let expected = Dictionary(uniqueKeysWithValues: try r.expected("\(method)_predictions.txt"))
            let first = try r.table(0..<10)
            for threads in [1, 4] {
                XCTAssertEqual(try model.predict(first, threads: threads).values, expected["probabilities.mean"])
                let draws = try model.bartMachineGetPosterior(first, threads: threads)
                XCTAssertEqual(model.classLabels.flatMap { draws[$0]!.values }, expected["probabilities.draws"])
                let intervals = try model.calcCredibleIntervals(first, confLevel: 0.95, threads: threads)
                XCTAssertEqual(model.classLabels.flatMap { intervals[$0]!.lower + intervals[$0]!.upper }, expected["credible_intervals"])
            }
            XCTAssertTrue(try model.fitResults().isEmpty)
            XCTAssertEqual(try String(contentsOf: r.directory.appendingPathComponent("summary_\(method)_loaded.txt"), encoding: .utf8), try model.summary())
            XCTAssertEqual(model.numDraws, 100)
            XCTAssertEqual(model.numTrees, 10)
            XCTAssertEqual(model.featureNames, ["x1", "x2", "g_a", "g_b", "g_c"])
            if method == "sequential" { XCTAssertEqual(model.classOrder, ["lo", "mid", "hi"]) }
            if method == "probit" {
                XCTAssertEqual(model.referenceClass, "lo")
                XCTAssertEqual(try model.covariances().count, 100)
            } else {
                XCTAssertNil(model.referenceClass)
                XCTAssertThrowsError(try model.covariances())
            }
            XCTAssertEqual(try model.predictClass(first).count, 10)
            XCTAssertTrue(model.description.contains(method))
        }
    }

    func testTheSummaryValuesAreRs() throws {
        for method in Self.methods {
            let model = try Bart.bartMachineMulticlass(try r.table(0..<r.rows), try Response.classes(y), options: r.options, multiclassOptions: options(method),
                                                run: RunOptions(threads: 2))
            let summary = try model.summaryValues()
            try sameSummary(try checksNumbers("multiclass"), "summary_\(method)", summary)
            XCTAssertEqual([summary.predType, summary.multiclassMethod], ["multiclass", method])
            XCTAssertEqual(summary.classes, ["hi", "lo", "mid"])
        }
    }

    /// pd_plot(), investigate_var_importance() and cov_importance_test() of a multiclass model, against bindings/reference/checks/multiclass.txt
    func testTheStudiesAreRs() throws {
        let want = try checksNumbers("multiclass"), data = try r.table(0..<r.rows), response = try Response.classes(y), two = RunOptions(threads: 2)
        func drawn(_ figure: Figure, _ text: String) throws {
            XCTAssertGreaterThan(try figure.png(width: 400, height: 300).count, 1000)
            XCTAssertTrue(try figure.json().contains(text), text)
        }
        func same(_ name: String, _ got: PermutationTest) {
            XCTAssertEqual(want["\(name).fit"], [got.fit], name)
            XCTAssertEqual(want["\(name).permuted_fits"], got.permutedFits, name)
            XCTAssertEqual(want["\(name).p_value"], [got.pValue], name)
        }
        for (method, forests) in [("sequential", ["lo vs later", "mid vs later"]), ("probit_independent", ["hi", "lo", "mid"]), ("probit", ["hi", "mid"])] {
            let values = try XCTUnwrap(want["pd_\(method).values"])
            let model = try Bart.bartMachineMulticlass(data, response, options: r.options, multiclassOptions: options(method), run: two)
            for (threads, m) in [(1, model), (3, try MulticlassModel(serialized: try model.serialized()))] {
                let pd = try m.pdPlot(data, j: "x1", values: values, confLevel: 0.9, threads: threads), averages = pd.averages
                XCTAssertEqual(pd.values, values)
                try drawn(try XCTUnwrap(pd.figure), "mid")
                XCTAssertEqual(m.classLabels.flatMap { averages[$0]!.values }, want["pd_\(method).draws"], method)
                for type in [CountType.splits, .trees] {
                    let name = (type == .trees ? "importance_trees_" : "importance_") + method, importance = try m.investigateVarImportance(type: type)
                    let order = try XCTUnwrap(want["\(name).term"]).map { Int($0) }
                    XCTAssertEqual(order.count, importance.featureNames.count)
                    XCTAssertEqual(order.map { importance.mean[$0] }, want["\(name).mean"], name)
                    XCTAssertEqual(order.flatMap { j in forests.indices.map { importance.byForest[$0, j] } }, want["\(name).by_forest"], name)
                    XCTAssertEqual(importance.forests, forests)
                    try drawn(try Plots.investigateVarImportance(importance, numVarPlot: 2), importance.featureNames[order[0]])
                }
            }
            XCTAssertNil(try model.pdPlot(data, j: "x1", values: values, plot: false).figure)
            let tested = try model.bartPredictForTestData(data, y, threads: 2), inSample = try model.fitResults() // the same rows
            XCTAssertEqual(tested.yHat, try model.predictClass(data))
            XCTAssertEqual(tested.pHat, try model.predict(data))
            for error in ["counts", "misclassified", "brier", "log_loss"] {
                for (a, b) in zip(try tested.errors.vector(error), try inSample.vector(error)) { XCTAssertEqual(a, b, accuracy: 1e-12, error) }
            }
            XCTAssertThrowsError(try model.bartPredictForTestData(data, ["hi"]))
            XCTAssertThrowsError(try model.bartPredictForTestData(data, y.map { _ in "x" })) {
                XCTAssertTrue("\($0)".contains("new_y has levels the model was not trained on: x"), "\($0)")
            }
            XCTAssertThrowsError(try model.pdPlot(data, j: "x9", values: values))
            let one = try MulticlassModel.covImportanceTest(data, response, options: r.options, multiclassOptions: options(method), covariates: ["g"],
                                                          numPermutations: 7, run: two)
            same("test_g_\(method)", one)
            same("test_all_\(method)", try MulticlassModel.covImportanceTest(data, response, options: r.options, multiclassOptions: options(method),
                                                                          numPermutations: 7, run: RunOptions(threads: 1)))
            if method == "probit_independent" { // the default method
                same("test_g_\(method)", try Bart.covImportanceTest(data, response, options: r.options, covariates: ["g"], numPermutations: 7, run: two))
                XCTAssertThrowsError(try Bart.covImportanceTest(data, response, options: r.options, covariates: ["g"], numPermutations: 7, stopAlpha: 0.05, run: two))
            }
            try drawn(try Plots.covImportanceTestMulticlass(one, title: "a test of g"), "a test of g")
        }
    }

    func testPlainFitsOfMoreClassesAreMulticlass() throws {
        XCTAssertEqual(MulticlassOptions().multiclassMethod, .probitIndependent)
        guard case .multiclass(let model) = try Bart.bartMachineClasses(try r.table(0..<r.rows), try Response.classes(y), options: r.options, run: RunOptions(threads: 1)) else {
            return XCTFail("not a multiclass model")
        }
        XCTAssertEqual(try Data(contentsOf: r.directory.appendingPathComponent("probit_independent.bart")), try model.serialized())
        XCTAssertEqual(try Response.classes(y).allClasses, ["hi", "lo", "mid"])
        XCTAssertThrowsError(try Bart.bartMachine(try r.table(0..<r.rows), try Response.classes(y), options: r.options, run: RunOptions(threads: 1)))
    }

    func testRefusals() throws {
        let n = r.rows, one = RunOptions(threads: 1)
        XCTAssertThrowsError(try Bart.bartMachineMulticlass(try r.table(0..<n), try Response.classes(y.map { $0 == "hi" ? "a" : "b" }), options: r.options, run: one))
        XCTAssertThrowsError(try Bart.bartMachineMulticlass(try r.table(0..<10), try Response.classes(y), options: r.options, run: one))
        var m = MulticlassOptions()
        m.referenceClass = "none"
        XCTAssertThrowsError(try Bart.bartMachineMulticlass(try r.table(0..<n), try Response.classes(y), options: r.options, multiclassOptions: m, run: one))
        XCTAssertThrowsError(try Bart.bartMachineMulticlass(try r.table(0..<n), try Response.classes(y), options: r.options, multiclassOptions: MulticlassOptions(),
                                                     run: one, methodCode: 9))
        var bad = r.options
        bad.numTrees = 0
        XCTAssertThrowsError(try Bart.bartMachineMulticlass(try r.table(0..<n), try Response.classes(y), options: bad, run: one))
        XCTAssertThrowsError(try Bart.bartMachineMulticlass(try r.table(0..<n), try Response.classes(y), options: r.options,
                                                     run: RunOptions(threads: 1, progress: { _ in false })))
        XCTAssertThrowsError(try Response.classes(y, positive: "hi"))
        XCTAssertThrowsError(try MulticlassModel(serialized: Data(contentsOf: Reference.root.appendingPathComponent("regression/model.bart"))))
        XCTAssertThrowsError(try BartModel(serialized: Data(contentsOf: r.directory.appendingPathComponent("probit.bart"))))
    }
}
