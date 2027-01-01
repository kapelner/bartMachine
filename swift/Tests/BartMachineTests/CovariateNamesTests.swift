import BartMachine
import XCTest

/// Covariates with the name of a column that the model adds, and the imputation of the covariates of causal forests.
final class CovariateNamesTests: XCTestCase {
    private let n = 60, one = RunOptions(threads: 1)
    private var x1: [Double] { (0..<n).map { Double($0 * 37 % n) / 60 } }
    private var x2: [Double] { (0..<n).map { Double($0 * 23 % n) / 60 } }
    private var z: [Double] { (0..<n).map { Double($0 % 2) } }
    private var time: [Double] { (0..<n).map { Double(1 + $0 % 4) } }
    private var y: [Double] {
        let a = x1, b = z
        return (0..<n).map { (i: Int) -> Double in
            let rest = 0.1 * Double(i % 3)
            return a[i] + b[i] + rest
        }
    }

    private func small(_ start: BartOptions) -> BartOptions {
        var o = start
        (o.numTrees, o.numBurnIn, o.numSamples, o.numChains, o.seed) = (5, 10, 20, 1, 3)
        return o
    }

    private func named(_ name: String, _ rows: Int) throws -> DataTable {
        var t = DataTable()
        try t.append(name, numbers: Array(x1.prefix(rows)))
        try t.append("x2", numbers: Array(x2.prefix(rows)))
        return t
    }

    private func histories(_ rows: Int) -> [[Double]] { time.prefix(rows).map { $0 > 2 ? [1] : [] } }

    private func fit(_ kind: String, _ x: DataTable, inBackground: Bool = false, constraints: [[String]] = []) throws -> SavedModel {
        var o = small(BartOptions())
        o.interactionConstraints = constraints
        let forest = small(BcfModel.defaultOptions), two = (0..<n).map { $0 % 2 }, three = (0..<n).map { $0 % 3 }
        switch (kind, inBackground) {
        case ("survival", false): return .wrapper(try Bart.bartMachineSurvival(x, time: time, event: two, options: o, run: one))
        case ("survival", true): return .wrapper(try Bart.bartMachineSurvivalNoWait(x, time: time, event: two, options: o, run: one).bartMachineWait())
        case ("competing_risks", false): return .wrapper(try Bart.bartMachineCompetingRisks(x, time: time, event: three, options: o, run: one))
        case ("competing_risks", true): return .wrapper(try Bart.bartMachineCompetingRisksNoWait(x, time: time, event: three, options: o, run: one).bartMachineWait())
        case ("recurrent", false): return .wrapper(try Bart.bartMachineRecurrent(x, eventTimes: histories(n), endTime: time, options: o, run: one))
        case ("recurrent", true): return .wrapper(try Bart.bartMachineRecurrentNoWait(x, eventTimes: histories(n), endTime: time, options: o, run: one).bartMachineWait())
        case ("causal", false): return .wrapper(try Bart.bartMachineCausal(x, treatment: z, y: y, options: o, run: one))
        case ("causal", true): return .wrapper(try Bart.bartMachineCausalNoWait(x, treatment: z, y: y, options: o, run: one).bartMachineWait())
        case (_, false): return .bcf(try Bart.bartMachineBcf(x, treatment: z, y: y, options: forest, run: one))
        case (_, true): return .bcf(try Bart.bartMachineBcfNoWait(x, treatment: z, y: y, options: forest, run: one).bartMachineWait())
        }
    }

    private func predicted(_ model: SavedModel, _ x: DataTable) throws -> [Double] {
        switch model {
        case .bcf(let m): return try m.bcfEffects(x).vector("cate_mean")
        case .wrapper(let m) where m.kind == .causal: return try m.predictCausal(x).vector("cate_mean")
        case .wrapper(let m) where m.kind == .recurrent:
            return try m.predictRecurrent(x, eventTimes: histories(x.rowCount), endTime: Array(time.prefix(x.rowCount))).vector("expected_mean")
        case .wrapper(let m): return try m.predictSurvival(x).vector("survival_mean")
        default: throw BartError.failed("not a model of these tests")
        }
    }

    private func file(_ model: SavedModel) throws -> Data {
        switch model {
        case .bcf(let m): return try m.serialized()
        case .wrapper(let m): return try m.serialized()
        default: throw BartError.failed("not a model of these tests")
        }
    }

    private func refused(_ part: String, line: UInt = #line, _ call: () throws -> Void) {
        XCTAssertThrowsError(try call(), part, line: line) { error in
            guard case BartError.invalidArgument(let message) = error else { return XCTFail("\(error)", line: line) }
            XCTAssertTrue(message.contains(part), message, line: line)
        }
    }

    func testACovariateNamedAsAnAddedColumnIsRenamedInTheTrees() throws {
        for (kind, name) in [("survival", "time"), ("competing_risks", "time"), ("recurrent", "num_previous"), ("causal", "treatment"), ("causal", "propensity_score"), ("bcf", "propensity")] {
            var models: [SavedModel] = []
            for inBackground in [false, true] {
                let printed = try StudiesTests.printed { models.append(try fit(kind, named(name, n), inBackground: inBackground)) }
                XCTAssertEqual(printed.out, "", kind)
                XCTAssertTrue(printed.error.contains("Warning: ") && printed.error.contains("\"\(name)\" is called \"x_\(name)\""), "\(kind): \(printed.error)")
            }
            let bytes = try file(models[0])
            XCTAssertEqual(bytes, try file(models[1]), kind)
            XCTAssertEqual(try StudiesTests.printed { models.append(try Bart.bartMachineLoad(serialized: bytes)) }.error, "", kind)
            let plain = try predicted(fit(kind, named("x1", n)), named("x1", 5)) // the name changes nothing but the name
            for model in models { XCTAssertEqual(try predicted(model, named(name, 5)), plain, kind) }
        }
    }

    func testInInteractionConstraintsTheNameIsTheCovariate() throws {
        let plain = try predicted(fit("survival", named("x1", n), constraints: [["x1", "x2"], ["time"]]), named("x1", 5))
        XCTAssertEqual(try predicted(fit("survival", named("time", n), constraints: [["time", "x2"], ["2"]]), named("time", 5)), plain)
        refused("\"3\"") { _ = try fit("survival", named("x1", n), constraints: [["3"]]) }
    }

    /// x3 misses every 7th value and g every 9th.
    private func missing(_ rows: Int) throws -> DataTable {
        let first = Array(x1.prefix(rows))
        let x3: [Double] = first.enumerated().map { i, v in i % 7 == 0 ? Double.nan : v }
        let g: [String?] = first.enumerated().map { i, v -> String? in
            if i % 9 == 0 { return nil }
            return v > 0.66 ? "c" : v > 0.33 ? "b" : "a"
        }
        var t = DataTable()
        try t.append("x1", numbers: first)
        try t.append("x3", numbers: x3)
        try t.append("g", factor: g, levels: ["a", "b", "c"])
        return t
    }

    func testCausalForestsImputeTheirCovariates() throws {
        let options = small(BcfModel.defaultOptions)
        let m = try Bart.bartMachineBcf(missing(n), treatment: z, y: y, options: options, run: one), loaded = try BcfModel(serialized: m.serialized())
        let text = try m.summary()
        XCTAssertTrue(text.contains("missing values imputed: 9 of x3, 7 of g\n"), text)
        var b = BcfOptions()
        b.propensity = [Double](repeating: 0.5, count: n) // given, as scores that are estimated anew can differ in the last bit and then fall on the other side of a split
        let given = try Bart.bartMachineBcf(missing(n), treatment: z, y: y, options: options, bcfOptions: b, run: one)
        for (fitted, again) in zip(try given.fitResults().vector("cate_mean"), try given.bcfEffects(missing(n), propensity: b.propensity).vector("cate_mean")) { XCTAssertEqual(fitted, again, accuracy: 1e-12) }
        var complete = DataTable()
        try complete.append("x1", numbers: [0.2])
        try complete.append("x3", numbers: [0.2])
        try complete.append("g", factor: ["a"])
        XCTAssertEqual(try m.bcfEffects(complete).vector("cate_mean"), try loaded.bcfEffects(complete).vector("cate_mean"))
        refused("no models to impute") { _ = try loaded.bcfEffects(missing(3)) }
        _ = try m.checkCausalAssumptions(training: missing(n), plot: false)
        var refusing = BcfOptions()
        refusing.impute = false
        refused("missing values") { _ = try Bart.bartMachineBcf(missing(n), treatment: z, y: y, options: options, bcfOptions: refusing, run: one) }
    }
}
