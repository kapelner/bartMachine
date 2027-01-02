@testable import BartMachine
import Foundation
import XCTest

/// bindings/reference/diagnostics, and the models of it, fitted when they are first asked for.
private struct Diagnostics {
    static let shared = try! Diagnostics()

    let levels = ["low", "mid", "high"]
    /// The labels of the models of classes without an order: the package sorts them by their bytes, which gives R's order of the levels.
    let sortedLevels = ["Low", "Mid", "high"]
    func sorted(_ of: [String]) -> [String] { of.map { sortedLevels[levels.firstIndex(of: $0)!] } }
    let want: [String: [Double]]
    let texts: [String: [String]]
    let columns: [String: [String]]
    let rowCount: Int
    let x1: [Double], x2: [Double], y: [Double], time: [Double], treatment: [Double], counts: [Double], hurdle: [Double], upper: [Double], missingX1: [Double]
    let event: [Int]
    let level: [String]
    let missingG: [String?]
    let data: DataTable, incomplete: DataTable
    var options = BartOptions()
    let two = RunOptions(threads: 2)

    init() throws {
        let folder = Reference.root.appendingPathComponent("diagnostics")
        var want: [String: [Double]] = [:], texts: [String: [String]] = [:]
        for part in ["calibration", "causal", "density", "extrapolation", "predictive", "regions", "survival"] {
            for file in [part, "more_" + part] {
                for (name, values) in try numbersOf(folder.appendingPathComponent(file + ".txt")) { want["\(part)/\(name)"] = values }
            }
        }
        for file in ["texts", "more_texts", "printed"] {
            var name = "", lines = try String(contentsOf: folder.appendingPathComponent(file + ".txt"), encoding: .utf8).components(separatedBy: "\n")
            if lines.last == "" { lines.removeLast() }
            for line in lines {
                if line.hasPrefix("== ") {
                    name = (file == "printed" ? "print/" : "") + line.dropFirst(3)
                    texts[name] = []
                } else {
                    texts[name]!.append(line)
                }
            }
        }
        (self.want, self.texts) = (want, texts)
        let columns = try Reference.csv(Reference.root.appendingPathComponent("wrappers/data.csv")).columns
        func numbers(_ name: String) -> [Double] { columns[name]!.map { Double($0)! } }
        self.columns = columns
        (x1, x2, y, time, treatment, hurdle) = (numbers("x1"), numbers("x2"), numbers("y"), numbers("time"), numbers("treatment"), numbers("y_hurdle"))
        rowCount = y.count
        event = numbers("event").map { Int($0) }
        counts = hurdle.map { (3 * $0).rounded(.toNearestOrEven) }
        upper = zip(time, event).map { $1 == 1 ? $0 : .infinity }
        level = y.map { $0 <= 0.8 ? "low" : $0 <= 1.6 ? "mid" : "high" }
        missingX1 = x1.enumerated().map { $0 % 10 == 2 && $0 < 73 ? .nan : $1 }
        missingG = columns["g"]!.enumerated().map { $0 % 20 == 4 && $0 < 65 ? nil : $1 }
        data = try Self.table(x1, x2, columns["g"]!)
        incomplete = try Self.table(missingX1, x2, missingG)
        (options.numTrees, options.numBurnIn, options.numSamples, options.numChains, options.seed) = (10, 50, 100, 1, 11)
    }

    static func table(_ x1: [Double], _ x2: [Double], _ g: [String?]) throws -> DataTable {
        var t = DataTable()
        try t.append("x1", numbers: x1)
        try t.append("x2", numbers: x2)
        try t.append("g", factor: g, levels: ["a", "b", "c"])
        return t
    }

    func table(of model: String) -> DataTable { model == "incomplete" ? incomplete : data }

    func causal(_ y: [Double], _ set: (inout WrapperOptions) -> Void = { _ in }) throws -> WrapperModel {
        var w = WrapperOptions()
        set(&w)
        return try Bart.bartMachineCausal(data, treatment: treatment, y: y, options: options, wrapperOptions: w, run: two)
    }

    private final class Models: @unchecked Sendable { var made: [String: any FittedModel] = [:] }
    private let models = Models()

    func model(_ name: String) throws -> any FittedModel {
        if let made = models.made[name] { return made }
        let made = try fit(name)
        models.made[name] = made
        return made
    }

    private func fit(_ name: String) throws -> any FittedModel {
        var o = options, e = ExtendedOptions(), m = MulticlassOptions(), w = WrapperOptions()
        let numeric = Response.numeric(y), times = Response.numeric(time)
        if name.hasPrefix("log_parts") || name == "log" { o.responseTransform = .log }
        if ["heteroskedastic", "log_parts"].contains(name) { (e.heteroskedastic, e.numVarianceTrees) = (true, 5) }
        if ["mixed", "class_parts", "ordinal_parts", "log_parts"].contains(name) { e.linearCovariates = ["x2"] }
        if ["mixed", "class_parts"].contains(name) { e.randomIntercepts = "g" }
        switch name {
        case "regression": return try Bart.bartMachine(data, numeric, options: o, run: two)
        case "class": return try Bart.bartMachine(data, try .classes(columns["event"]!), options: o, run: two)
        case "incomplete":
            (o.useMissingData, o.missingIndicators) = (true, true)
            return try Bart.bartMachine(incomplete, numeric, options: o, run: two)
        case "settings":
            (o.varianceEstimate, o.numTrees, o.numChains) = (.variance, 5, 2)
            return try Bart.bartMachine(data, numeric, options: o, run: two)
        case "nonparametric": o.nonparametricErrors = true
        case "quantile": o.quantile = 0.3
        case "censored": e.yUpper = upper
        case "ordinal", "ordinal_parts": return try Bart.bartMachineOrdinal(data, level, labels: levels, options: o, extendedOptions: e, run: two)
        case "sequential": m.multiclassMethod = .sequential
        case "multiclass": m.multiclassMethod = .probitIndependent
        case "probit": (m.multiclassMethod, m.numMc) = (.probit, 50)
        case "logit": m.multiclassMethod = .logit
        case "poisson": return try Bart.bartMachineCount(data, y: counts, options: o, run: two)
        case "negative_binomial":
            (w.family, w.exposure) = (.negativeBinomial, x1.map { 1 + $0 })
            return try Bart.bartMachineCount(data, y: counts, options: o, wrapperOptions: w, run: two)
        case "hurdle": return try Bart.bartMachineHurdle(data, y: hurdle, options: o, run: two)
        case "discrete": return try Bart.bartMachineSurvival(data, time: time, event: event, options: o, run: two)
        case "effect": return try causal(y)
        default: break
        }
        if ["sequential", "multiclass", "probit", "logit"].contains(name) {
            return try Bart.bartMachineMulticlass(data, try .classes(sorted(level)), options: o, multiclassOptions: m, run: two)
        }
        let response = name == "class_parts" ? try .classes(columns["event"]!) : ["log", "log_parts", "censored"].contains(name) ? times : numeric
        return try Bart.bartMachineExtended(data, response, options: o, extendedOptions: e, run: two)
    }

    /// The model as a file gives it.
    func loaded(_ name: String) throws -> any FittedModel {
        let bytes: Data
        switch try model(name) {
        case let m as BartModel: bytes = try m.serialized()
        case let m as ExtendedModel: bytes = try m.serialized()
        case let m as MulticlassModel: bytes = try m.serialized()
        case let m as WrapperModel: bytes = try m.serialized()
        case let m as BcfModel: bytes = try m.serialized()
        default: fatalError(name)
        }
        switch try Bart.bartMachineLoad(serialized: bytes) {
        case .bart(let m): return m
        case .extended(let m): return m
        case .multiclass(let m): return m
        case .wrapper(let m): return m
        case .bcf(let m): return m
        }
    }
}

/// The checks of fitted models against bindings/reference/diagnostics (make_diagnostics_reference.R): every number and text of R's equal, NaN equal to NaN.
/// cpp_tests/test_model_checks.py makes the same calls of the C interface.
final class ModelChecksTests: XCTestCase {
    private let d = Diagnostics.shared, two = RunOptions(threads: 2)
    private let foldsVec = (0..<80).map { [7, 2, 9, 2][$0 % 4] }

    private func same(_ name: String, _ values: [Double]?, line: UInt = #line) { assertSame(d.want, name, values ?? [], line: line) }

    /// Pairs of the name in the reference file and the column.
    private func sameColumns(_ at: String, _ table: CheckTable?, _ columns: KeyValuePairs<String, String>, line: UInt = #line) throws {
        let table = try XCTUnwrap(table, at, line: line)
        for (to, of) in columns { same("\(at).\(to)", try table.numbers(of), line: line) }
    }

    private func sameColumns(_ at: String, _ table: CheckTable?, _ columns: [String], line: UInt = #line) throws {
        let table = try XCTUnwrap(table, at, line: line)
        for of in columns { same("\(at).\(of)", try table.numbers(of), line: line) }
    }

    private func samePrint(_ name: String, _ text: String, line: UInt = #line) {
        guard let want = d.texts["print/" + name] else { return }
        XCTAssertEqual(text, want.joined(separator: "\n") + "\n", name, line: line)
    }

    private func refused(_ part: String, line: UInt = #line, _ call: () throws -> ModelCheck) {
        XCTAssertThrowsError(try call(), part, line: line) { error in
            guard case BartError.invalidArgument(let message) = error else { return XCTFail("\(error)", line: line) }
            XCTAssertTrue(message.contains(part), message, line: line)
        }
    }

    /// The numbers of R's checks of new data: the training rows, with the responses in reverse. nil: labels.
    private func newNumbers(_ model: String) -> [Double]? {
        switch model {
        case "class", "class_parts", "ordinal", "multiclass": return nil
        case "poisson", "negative_binomial": return d.counts.reversed()
        case "hurdle": return d.hurdle.reversed()
        case "log", "log_parts", "censored": return d.time.reversed()
        default: return d.y.reversed()
        }
    }

    private func newLabels(_ model: String) -> [String] {
        model.hasPrefix("class") ? d.columns["event"]!.reversed() : model == "multiclass" ? d.sorted(d.level).reversed() : d.level.reversed()
    }

    private func newExposure(_ model: String) -> [Double]? { ["poisson", "negative_binomial"].contains(model) ? d.x2.map { 1 + $0 } : nil }

    private func newCalibration(_ name: String, _ model: any FittedModel) throws -> ModelCheck {
        guard let y = newNumbers(name) else {
            return try model.checkCalibration(newData: d.table(of: name), newY: newLabels(name), numBins: 5, seed: 3, plot: false, run: two)
        }
        return try model.checkCalibration(newData: d.table(of: name), newY: y, newExposure: newExposure(name), newYUpper: name == "censored" ? d.upper.reversed() : nil,
                                          numBins: 5, seed: 3, plot: false, run: two)
    }

    private func newDensity(_ name: String, _ model: any FittedModel) throws -> ModelCheck {
        guard let y = newNumbers(name) else { return try model.logPredictiveDensity(newData: d.table(of: name), newY: newLabels(name), seed: 3, run: two) }
        return try model.logPredictiveDensity(newData: d.table(of: name), newY: y, newExposure: newExposure(name), newYUpper: name == "censored" ? d.upper.reversed() : nil,
                                              seed: 3, run: two)
    }

    private func sameCalibration(_ name: String, _ c: ModelCheck) throws {
        let at = "calibration/" + name, table = try XCTUnwrap(c.table)
        XCTAssertEqual(c.check, "check_calibration")
        try sameColumns(at, table, ["statistic", "df", "p_value"])
        XCTAssertTrue(try table.numbers("n").allSatisfy { $0 == Double(d.rowCount) })
        if d.want[at + ".folds"] == nil { XCTAssertNil(c.folds) } else { same(at + ".folds", c.folds?.map { Double($0) }) }
        if let pit = c.pit {
            XCTAssertEqual(c.tableNames, ["table", "histogram", "coverage", "coverage_by_prediction"])
            XCTAssertEqual(try table.texts("test"), ["location", "spread", "skewness", "omnibus", "coverage"])
            same(at + ".pit", pit)
            let histogram = try XCTUnwrap(c.histogram), coverage = try XCTUnwrap(c.coverage), bins = histogram.rowCount
            same(at + ".density", try histogram.numbers("density"))
            XCTAssertEqual(try histogram.numbers("from"), (0..<bins).map { Double($0) / Double(bins) })
            XCTAssertEqual(try histogram.numbers("to"), (1...bins).map { Double($0) / Double(bins) })
            for end in ["lower", "upper"] { same("\(at).density_\(end)", Array(Set(try histogram.numbers(end)))) }
            for column in ["from", "to", "n", "coverage", "lower", "upper"] { same("\(at).group_\(column)", try XCTUnwrap(c.coverageByPrediction).numbers(column)) }
            for (to, of) in ["coverage": "coverage", "coverage_lower": "lower", "coverage_upper": "upper"] {
                let v = try coverage.numbers(of)
                same("\(at).\(to)", [9, 24, 49, 74, 89, 94, 98].map { v[$0] })
            }
            XCTAssertEqual(coverage.rowCount, 99)
            XCTAssertNil(c.bins)
            return
        }
        let levels = try XCTUnwrap(c.levels), errors = try XCTUnwrap(c.calibrationError)
        XCTAssertEqual(levels, name.hasPrefix("class") ? ["1", "0"] : name.hasPrefix("ordinal") ? d.levels : d.sortedLevels)
        XCTAssertEqual(try table.texts("level").count, 2 * errors.count)
        same(at + ".bin_level", try c.bins?.texts("level").map { Double(levels.firstIndex(of: $0)!) })
        try sameColumns(at, c.bins, ["predicted": "predicted", "observed": "observed", "lower": "lower", "upper": "upper", "bin_n": "n"])
        same(at + ".calibration_error", errors)
        same(at + ".p_hat", c.pHat?.values)
        XCTAssertNil(c.coverage)
    }

    private func sameDensity(_ name: String, _ c: ModelCheck) throws {
        try sameColumns("density/" + name, c.table, ["log_density", "se", "mean"])
        same("density/\(name).pointwise", c.pointwise)
    }

    func testCalibrationAndDensityAreRs() throws {
        let names = d.want.keys.filter { $0.hasPrefix("density/") && $0.hasSuffix(".pointwise") }.map { String($0.dropFirst(8).dropLast(10)) }
            .filter { $0 != "soft" && $0 != "settings" }.sorted() // no language has soft splits
        XCTAssertGreaterThan(names.count, 14)
        for name in names {
            let c: ModelCheck, density: ModelCheck
            if name.hasSuffix("_new") {
                let base = String(name.dropLast(4)), model = try d.model(base)
                (c, density) = (try newCalibration(base, model), try newDensity(base, model))
            } else {
                let model = try d.model(name), training = d.table(of: name)
                c = try model.checkCalibration(training: training, kFolds: 3, numBins: 5, seed: 3, plot: false, run: two)
                density = try model.logPredictiveDensity(training: training, kFolds: 3, seed: 3, run: two)
            }
            try sameCalibration(name, c)
            try sameDensity(name, density)
            XCTAssertNil(density.figure)
            samePrint("calibration." + name, c.description.replacingOccurrences(of: "Low", with: "low").replacingOccurrences(of: "Mid", with: "mid"))
            samePrint("density." + name, density.description)
        }
        try sameDensity("settings", try d.model("settings").logPredictiveDensity(training: d.data, kFolds: .infinity, seed: 3, run: two))
        try sameCalibration("given_folds", try d.model("regression").checkCalibration(training: d.data, foldsVec: foldsVec, numBins: 5, seed: 3, plot: false, run: two))
        try sameCalibration("given_groups", try d.model("regression").checkCalibration(training: d.data, kFolds: 3, numBins: 5, numGroups: 3, coverageLevel: 0.8, seed: 3, plot: false,
                                                                                        run: two))
    }

    private func samePredictive(_ name: String, _ c: ModelCheck) throws {
        try sameColumns("predictive/" + name, c.table, ["observed", "mean", "lower", "upper", "p_value"])
        same("predictive/\(name).replicated", c.replicated?.values)
    }

    func testThePosteriorPredictiveChecksAreRs() throws {
        let all = ["mean", "variance", "skewness", "min", "max", "share_zeros"]
        for name in ["regression", "heteroskedastic", "nonparametric", "log", "mixed", "poisson", "negative_binomial", "hurdle"] {
            for how in ["in_sample", "out_of_fold"] {
                let c = try d.model(name).checkPosteriorPredictive(training: d.data, statistics: all.map { Statistic($0) }, predictions: how, kFolds: 3, numDraws: 40, seed: 3,
                                                                   plot: false, run: two)
                try samePredictive(name + (how == "in_sample" ? "" : "_folds"), c)
                XCTAssertEqual(try c.table?.texts("statistic"), all)
                XCTAssertEqual(try c.table?.numbers("num_draws"), [Double](repeating: 40, count: 6))
            }
        }
        for (name, model) in ["log_parts": "log_parts", "poisson_default": "poisson"] {
            let c = try d.model(model).checkPosteriorPredictive(training: d.data, seed: 3, plot: false, run: two)
            try samePredictive(name, c)
            XCTAssertEqual(try c.table?.texts("statistic"), d.texts["predictive." + name])
            samePrint("predictive." + name, c.description)
        }
    }

    func testYourOwnStatistics() throws {
        let statistics: [Statistic] = [Statistic(name: "above") { v in Double(v.filter { $0 > 2 }.count) / Double(v.count) }, "max",
                                       Statistic(name: nil) { v in v.reduce(0) { $0 + $1 * $1 } }, Statistic("min", name: "max"), "max"]
        let poisson = try d.model("poisson")
        let c = try poisson.checkPosteriorPredictive(training: d.data, statistics: statistics, numDraws: 40, confLevel: 0.8, seed: 3, plot: false, run: two)
        try samePredictive("functions", c)
        XCTAssertEqual(try c.table?.texts("statistic"), d.texts["predictive.functions"])
        XCTAssertNotNil(d.texts["print/predictive.functions"])
        samePrint("predictive.functions", c.description)
        refused("not defined for the data or for a simulated set: above.") {
            try poisson.checkPosteriorPredictive(training: d.data, statistics: [Statistic(name: "above") { _ in .nan }])
        }
        struct Mine: Error {}
        XCTAssertThrowsError(try poisson.checkPosteriorPredictive(training: d.data, statistics: [Statistic(name: "above") { _ in throw Mine() }])) { XCTAssertTrue($0 is Mine) }
    }

    private func sameSurvival(_ name: String, _ c: ModelCheck) throws {
        let at = "survival/" + name
        try sameColumns(at, c.summary, ["estimate", "lower", "upper"])
        try sameColumns(at, c.riskGroups, ["n", "observed", "expected", "statistic", "p_value"])
        try sameColumns(at, c.brier, ["time", "brier", "brier_km", "scaled_brier"])
        try sameColumns(at, c.curves, ["predicted": "predicted", "km": "observed", "km_lower": "lower", "km_upper": "upper", "at_risk": "at_risk"])
        XCTAssertEqual(c.survival?.rowCount, d.rowCount)
        XCTAssertEqual(c.survival?.columnCount, c.brier?.rowCount)
        samePrint("survival." + name, c.description)
        samePrint("survival.\(name).digits5", try c.text(digits: 5))
    }

    private func newSurvival(_ model: any FittedModel, event: [Int]? = nil, times: [Double]? = nil, numGroups: Int = 3, logScale: Bool = true) throws -> ModelCheck {
        try model.checkSurvivalPredictions(newData: d.data, newTime: d.time.reversed(), newEvent: event ?? d.event.reversed(), times: times, numGroups: numGroups, logScale: logScale,
                                           seed: 3, plot: false, run: two)
    }

    func testTheSurvivalChecksAreRs() throws {
        let discrete = try d.model("discrete"), ofTime = try d.model("censored"), data = d.data
        let logTime = d.want["survival/aft.response"]! // log() of another platform can differ by a last bit
        var w = WrapperOptions(), e = ExtendedOptions()
        w.numTimePoints = 8
        e.yUpper = zip(logTime, d.event).map { $1 == 1 ? $0 : .infinity }
        let grid = try Bart.bartMachineSurvival(data, time: d.time, event: d.event, options: d.options, wrapperOptions: w, run: two)
        let aft = try Bart.bartMachineExtended(data, .numeric(logTime), options: d.options, extendedOptions: e, run: two)
        try sameSurvival("discrete", try discrete.checkSurvivalPredictions(training: data, kFolds: 3, seed: 3, plot: false, run: two))
        let c = try grid.checkSurvivalPredictions(training: data, times: [0.5, 1, 2], kFolds: 3, seed: 3, plot: false, run: two)
        try sameSurvival("grid", c)
        same("survival/grid.survival", c.survival?.values)
        try sameSurvival("aft", try aft.checkSurvivalPredictions(training: data, kFolds: 3, seed: 3, plot: false, run: two))
        try sameSurvival("aft_new", try newSurvival(aft))
        try sameSurvival("new", try newSurvival(discrete, numGroups: 2))
        try sameSurvival("time", try ofTime.checkSurvivalPredictions(training: data, logScale: false, kFolds: 3, seed: 3, plot: false, run: two))
        try sameSurvival("time_new", try newSurvival(ofTime, times: [0.5, 1], numGroups: 1, logScale: false))
        try sameSurvival("settings", try discrete.checkSurvivalPredictions(training: data, numGroups: 5, foldsVec: foldsVec, confLevel: 0.8, seed: 3, plot: false, run: two))

        refused("Give new_data, new_time and new_event together.") { try discrete.checkSurvivalPredictions(training: data, newTime: d.time) }
        refused("There are no events, so there is nothing to compare") { try newSurvival(discrete, event: d.event.map { _ in 0 }) }
        refused("new_event must be 1 (or TRUE) for an event") { try newSurvival(discrete, event: d.event.map { _ in 2 }) }
        refused("needs a model of bart_machine_survival()") { try d.model("regression").checkSurvivalPredictions(training: data) }
        refused("check_calibration() does not support survival models: see check_survival_predictions().") { try discrete.checkCalibration(training: data) }
    }

    private func sameCausal(_ name: String, _ c: ModelCheck) throws {
        let at = "causal/\(name).", keys = d.want.keys.filter { $0.hasPrefix(at) }
        XCTAssertEqual(keys.count, 25)
        for key in keys {
            let what = key.dropFirst(at.count).split(separator: ".").map { String($0) }
            switch what[0] {
            case "propensity": same(key, c.propensity)
            case "weights": same(key, c.weights)
            default:
                let table = ["overlap": c.overlap, "balance": c.balance, "sensitivity": c.sensitivity, "benchmarks": c.benchmarks][what[0]] ?? nil
                same(key, try XCTUnwrap(table, key).numbers(what[1]))
            }
        }
        XCTAssertFalse(try XCTUnwrap(c.title).isEmpty)
        samePrint("causal." + name, c.description)
        samePrint("causal.\(name).digits5", try c.text(digits: 5))
    }

    func testTheCausalChecksAreRs() throws {
        let effect = try d.model("effect"), data = d.data, given = d.x1.map { 0.3 + 0.4 * $0 }
        try sameCausal("model", try effect.checkCausalAssumptions(training: data, estimand: "ATT", propensity: .model, seed: 3, plot: false, run: two))
        try sameCausal("given", try effect.checkCausalAssumptions(training: data, estimand: "ATC", propensity: .scores(given), seed: 3, plot: false, run: two))
        var ofBcf = BcfModel.defaultOptions, b = BcfOptions()
        (ofBcf.numTrees, ofBcf.numBurnIn, ofBcf.numSamples, ofBcf.numChains, ofBcf.seed) = (10, 50, 100, 1, 11)
        b.numEffectTrees = 5
        let none = try d.causal(d.y) { ($0.propensity, $0.confLevel) = (.none, 0.9) }
        let bcf = try Bart.bartMachineBcf(data, treatment: d.treatment, y: d.y, options: ofBcf, bcfOptions: b, run: two)
        let models: [(String, any FittedModel)] = [
            ("folds", effect), ("binary", try d.causal(d.event.map { Double($0) }) { $0.binary = true }),
            ("scores", try d.causal(d.y) { ($0.propensity, $0.propensityScores) = (.given, given) }), ("none", none), ("bcf", bcf),
        ]
        for (name, model) in models { try sameCausal(name, try model.checkCausalAssumptions(training: data, kFolds: 3, seed: 3, plot: false, run: two)) }
        refused("propensity = FALSE") { try none.checkCausalAssumptions(training: data, propensity: .model) }
        refused("this object has the class \"bartMachineBCF\"") { try bcf.checkCalibration(training: data) }
        refused("above 0 and below 1") { try effect.checkCausalAssumptions(training: data, propensity: .scores(given.map { _ in 0 })) }
        refused("a score, not missing, for each of the 80 training rows") { try effect.checkCausalAssumptions(training: data, propensity: .scores([0.5])) }
        refused("this object has the class \"bartMachineCount\"") { try d.model("poisson").checkCausalAssumptions(training: data) }
        refused("estimand must be \"ATE\" or \"ATT\" or \"ATC\", not \"ate\"") { try effect.checkCausalAssumptions(training: data, estimand: "ate") }
    }

    private func sameRegions(_ name: String, _ c: ModelCheck) throws {
        let at = "regions/" + name
        try sameColumns(at, c.table, ["n", "mean_error", "lower", "upper", "statistic", "p_value", "share_of_mse"])
        same(at + ".errors", c.errors)
        same(at + ".region_of_record", c.regionOfRecord?.map { Double($0) })
        XCTAssertEqual(try c.table?.texts("region"), d.texts["regions." + name])
        samePrint("regions." + name, c.description)
    }

    private func newRegions(_ name: String, _ model: any FittedModel) throws -> ModelCheck {
        guard let y = newNumbers(name) else {
            return try model.checkSystematicErrorRegions(newData: d.data, newY: newLabels(name), numSignFlips: 39, seed: 3, plot: false, run: two)
        }
        return try model.checkSystematicErrorRegions(newData: d.data, newY: y, newExposure: newExposure(name), numSignFlips: 39, seed: 3, plot: false, run: two)
    }

    func testTheErrorRegionsAreRs() throws {
        for name in ["regression", "class", "poisson", "hurdle", "mixed", "incomplete"] {
            try sameRegions(name, try d.model(name).checkSystematicErrorRegions(training: d.table(of: name), numSignFlips: 39, kFolds: 3, seed: 3, plot: false, run: two))
        }
        let regression = try d.model("regression"), back = [Double](d.y.reversed())
        try sameRegions("deep", try regression.checkSystematicErrorRegions(training: d.data, newData: d.data, newY: back, maxDepth: 3, minSize: 5, numSignFlips: 39, seed: 3, plot: false,
                                                                           run: two))
        var elsewhere = DataTable(), small = DataTable()
        try elsewhere.append("time", numbers: d.time)
        try elsewhere.append("end_time", numbers: d.columns["end_time"]!.map { Double($0)! })
        try small.append("a", numbers: [1, 1, 1, 1, 1])
        try sameRegions("elsewhere", try regression.checkSystematicErrorRegions(training: d.data, searchIn: elsewhere, numSignFlips: 39, kFolds: 3, seed: 3, plot: false, run: two))
        for name in ["negative_binomial", "hurdle", "class", "censored"] { try sameRegions(name + "_new", try newRegions(name, try d.model(name))) }
        refused("binary classification models, not for ordinal ones, which have an error per level.") { try d.model("ordinal").checkSystematicErrorRegions(training: d.data) }
        refused("does not support censored responses, whose errors are not known") { try d.model("censored").checkSystematicErrorRegions(training: d.data) }
        refused("search_in must have a row for each of the 80 records; it has 5.") { try regression.checkSystematicErrorRegions(training: d.data, searchIn: small) }
    }

    func testTheExtrapolationsAreRs() throws {
        let g: [String?] = d.columns["g"]![..<5].map { $0 }
        let far = try Diagnostics.table([-1.0, 0.2, 0.5, 3.0, 0.7], [0.5, 0.5, 9.0, -9.0, 0.1], g)
        let first = try Diagnostics.table(Array(d.missingX1[..<5]), Array(d.x2[..<5]), Array(d.missingG[..<5]))
        for name in ["regression", "multiclass", "mixed", "heteroskedastic", "class_parts", "ordinal", "quantile", "incomplete"] {
            let c = try d.model(name).checkExtrapolation(training: d.table(of: name), newData: name == "incomplete" ? first : far, plot: false, run: two)
            let at = "extrapolation/" + name, table: CheckTable = try XCTUnwrap(c.table)
            let flagged = try table.numbers("flagged")
            try sameColumns(at, table, ["dissimilarity", "flagged"])
            same(at + ".nearest", try table.numbers("nearest").map { $0 + 1 }) // from 0 here, from 1 in R
            same(at + ".threshold", c.threshold.map { [$0] })
            same(at + ".training", c.training)
            same(at + ".weights", c.weights)
            XCTAssertEqual(c.features?.count, c.weights?.count)
            XCTAssertEqual(try table.texts("outside"), d.texts["extrapolation." + name])
            XCTAssertEqual(try table.truths("flagged"), flagged.map { $0.isNaN ? nil : $0 == 1 })
            samePrint("extrapolation." + name, c.description)
        }
        refused("for models of bartMachine()") { try d.model("poisson").checkExtrapolation(training: d.data, newData: d.data) }
        refused("new_data") { try d.model("regression").checkExtrapolation(training: d.data, newData: nil) }
    }

    func testALoadedModelChecksNewDataOnly() throws {
        let main = "needs the training data, which an imported model does not have (see bart_machine_import): rebuild the model."
        let other = "needs the training data, which a model loaded from a file does not have: rebuild the model."
        for name in ["regression", "mixed", "class", "ordinal", "poisson", "hurdle"] {
            let loaded = try d.loaded(name)
            refused("check_calibration() " + (loaded is WrapperModel ? other : main)) { try loaded.checkCalibration(training: d.data) }
            if d.want["calibration/\(name)_new.statistic"] != nil { try sameCalibration(name + "_new", try newCalibration(name, loaded)) }
        }
        let discrete = try d.loaded("discrete")
        refused("check_survival_predictions() " + other) { try discrete.checkSurvivalPredictions(training: d.data) }
        try sameSurvival("new", try newSurvival(discrete, numGroups: 2))
        refused("check_causal_assumptions() " + other) { try d.loaded("effect").checkCausalAssumptions(training: d.data) }
        refused(other) { try d.loaded("poisson").checkPosteriorPredictive(training: d.data) }
        refused("check_extrapolation() " + main) { try d.loaded("regression").checkExtrapolation(training: d.data, newData: d.data) }
        try sameRegions("hurdle_new", try newRegions("hurdle", try d.loaded("hurdle")))
    }

    func testTheRefusalsAreRs() throws {
        let r = try d.model("regression"), data = d.data, back = [Double](d.y.reversed())
        refused("give the table the model was fitted to") { try r.checkCalibration() }
        refused("Give new_data and new_y together.") { try r.checkCalibration(training: data, newY: back) }
        refused("new_y must have a value, not missing, for each row of new_data.") { try r.checkCalibration(training: data, newData: data, newY: [1, 2, 3]) }
        refused("new_exposure is for count models.") { try r.checkCalibration(training: data, newData: data, newY: back, newExposure: [1]) }
        refused("new_data has rows with missing values") { try r.checkCalibration(training: data, newData: d.incomplete, newY: back) }
        refused("new_y must be positive: the model is one of log(y).") { try d.model("log").checkCalibration(training: data, newData: data, newY: back.map { _ in 0 }) }
        refused("new_y must have whole numbers: the model is of counts.") { try d.model("poisson").checkCalibration(training: data, newData: data, newY: back.map { _ in 0.5 }) }
        refused("check_calibration() does not support quantile models (this one was built with quantile = 0.3): it models one quantile") {
            try d.model("quantile").checkCalibration(training: data)
        }
        refused("k_folds must be at least 2 and at most the number of rows (Inf for leave-one-out).") { try r.checkCalibration(training: data, kFolds: 81) }
        refused("k_folds must be at least 2") { try r.checkCalibration(training: data, kFolds: .nan) }
        refused("folds_vec must have at least two folds.") { try r.checkCalibration(training: data, foldsVec: back.map { _ in 4 }) }
        refused("folds_vec must have the fold of each of the 80 training rows") { try r.checkCalibration(training: data, foldsVec: [1, 2]) }
        refused("conf_level") { try r.checkCalibration(training: data, confLevel: 1) }
        refused("num_bins") { try r.checkCalibration(training: data, numBins: 1) }
        refused("for the probabilities of a classification model see check_calibration().") { try d.model("class").checkPosteriorPredictive(training: data) }
        refused("check_posterior_predictive() does not support censored responses") { try d.model("censored").checkPosteriorPredictive(training: data) }
        refused("statistics must have names of statistics (mean, variance, skewness, min, max, share_zeros)") {
            try r.checkPosteriorPredictive(training: data, statistics: ["median"])
        }
        // the package's own
        var unknown = d.level
        unknown[3] = "highest"
        refused("new_y has levels the model was not trained on: highest.") { try d.model("ordinal").checkCalibration(newData: data, newY: unknown) }
        refused("an array of labels") { try d.model("class").checkCalibration(newData: data, newY: back) }
        refused("an array of numbers") { try r.checkCalibration(newData: data, newY: unknown) }
        refused("predictions must be \"in_sample\" or \"out_of_fold\"") { try r.checkPosteriorPredictive(training: data, predictions: "folds") }
    }

    private func stopped(_ name: String, _ call: () throws -> ModelCheck) {
        XCTAssertThrowsError(try call(), name) { error in
            guard case BartError.interrupted = error else { return XCTFail("\(name): \(error)") }
        }
    }

    func testACheckCanBeStopped() throws {
        for name in ["regression", "mixed", "ordinal", "multiclass", "poisson", "hurdle"] {
            let model = try d.model(name)
            stopped(name) { try model.checkCalibration(training: d.data, run: RunOptions(threads: 1, progress: { _ in false })) }
        }
        let stop = StopFlag(), effect = try d.model("effect")
        stop.request()
        stopped("effect") { try effect.checkCausalAssumptions(training: d.data, run: RunOptions(threads: 1, stop: stop)) }
        var shares: [Double] = []
        _ = try d.model("regression").logPredictiveDensity(training: d.data, run: RunOptions(threads: 2, progress: { shares.append($0); return true }))
        XCTAssertTrue(!shares.isEmpty && shares.allSatisfy { (0...1).contains($0) })
    }

    func testTheThreadsDoNotChangeTheResult() throws {
        let model = try d.model("mixed")
        let one = try model.checkCalibration(training: d.data, kFolds: 3, seed: 3, plot: false, run: RunOptions(threads: 1))
        let other = try model.checkCalibration(training: d.data, kFolds: 3, seed: 3, plot: false, run: two)
        XCTAssertEqual(one.pit, other.pit)
        XCTAssertEqual(try one.text(digits: 15), try other.text(digits: 15))
    }

    private func draws(_ figure: Figure?) throws -> String {
        let figure = try XCTUnwrap(figure), png = [UInt8](try figure.png(width: 400, height: 460)), json = try figure.json()
        XCTAssertEqual(Array(png[1..<4]), Array("PNG".utf8))
        let image = try figure.image(width: 400, height: 460), corner = Array(image.rgba[0..<4])
        XCTAssertGreaterThan(stride(from: 0, to: image.rgba.count, by: 4).filter { Array(image.rgba[$0..<($0 + 4)]) != corner }.count, 1000)
        XCTAssertTrue(json.contains("\"layers\""))
        return json
    }

    func testTheFigures() throws {
        let c = try d.model("ordinal").checkCalibration(training: d.data, kFolds: 3, seed: 3, run: two)
        XCTAssertTrue(c.figures.isEmpty)
        XCTAssertEqual(try c.plot().map { try $0.json() }, [try draws(c.figure)])
        _ = try draws(try d.model("poisson").checkPosteriorPredictive(training: d.data, run: two).figure)
        _ = try draws(try d.model("mixed").checkSystematicErrorRegions(training: d.data, kFolds: 3, run: two).figure)
        _ = try draws(try d.model("mixed").checkExtrapolation(training: d.data, newData: d.data, run: two).figure)
        let survival = try d.model("discrete").checkSurvivalPredictions(training: d.data, kFolds: 3, run: two)
        let causal = try d.model("effect").checkCausalAssumptions(training: d.data, propensity: .model, run: two)
        XCTAssertNil(survival.figure)
        XCTAssertEqual(survival.figures.keys.sorted(), ["brier", "risk_groups"])
        XCTAssertEqual(causal.figures.keys.sorted(), ["balance", "overlap", "sensitivity"])
        XCTAssertEqual(Set(try (Array(survival.figures.values) + Array(causal.figures.values)).map { try draws($0) }).count, 5)
        XCTAssertEqual(try causal.plot().map { try $0.json() }, try ["overlap", "balance", "sensitivity"].map { try causal.figures[$0]!.json() })
        let without = try d.model("effect").checkCausalAssumptions(training: d.data, propensity: .model, plot: false, run: two)
        XCTAssertTrue(without.figures.isEmpty)
        XCTAssertEqual(try without.plot().count, 3)
        for wrong in [{ _ = try without.overlap!.numbers("x") }, { _ = try without.overlap!.numbers("arm") }, { _ = try without.overlap!.texts("n") }] as [() throws -> Void] {
            XCTAssertThrowsError(try wrong())
        }
    }
}
