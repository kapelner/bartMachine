import BartMachine
import Foundation
import XCTest

/// One of the reference models in bindings/reference of the repository.
struct Reference {
    /// bindings/reference: BARTMACHINE_REFERENCE if set (the tests of a copy of the package outside the repository, as the split repository
    /// that foreign_language_releases/ready_releases.sh builds), else found from this file's place in the repository.
    static let root: URL = {
        if let given = ProcessInfo.processInfo.environment["BARTMACHINE_REFERENCE"], !given.isEmpty {
            return URL(fileURLWithPath: given)
        }
        return URL(fileURLWithPath: #filePath).deletingLastPathComponent().deletingLastPathComponent().deletingLastPathComponent()
            .deletingLastPathComponent().appendingPathComponent("bindings/reference")
    }()

    let directory: URL
    let data: DataTable
    let response: Response
    let options: BartOptions
    let raw: [String: [String]]

    init(_ name: String) throws {
        directory = Self.root.appendingPathComponent(name)
        raw = try Self.csv(directory.appendingPathComponent("data.csv")).columns
        var table = DataTable()
        try table.append("x1", numbers: Self.numbers(raw["x1"]!))
        try table.append("x2", numbers: Self.numbers(raw["x2"]!))
        try table.append("group", factor: raw["group"]!.map { $0.isEmpty ? nil : $0 })
        data = table
        var o = BartOptions()
        var classification = false
        for line in try String(contentsOf: directory.appendingPathComponent("options.txt"), encoding: .utf8).split(separator: "\n") {
            let setting = line.split(separator: "=")
            let value = Int(setting[1])!
            switch setting[0] {
            case "num_trees": o.numTrees = value
            case "num_burn_in": o.numBurnIn = value
            case "num_samples": o.numSamples = value
            case "num_chains": o.numChains = value
            case "seed": o.seed = Int32(value)
            case "sparse": o.sparse = value != 0
            case "sample_k": o.sampleK = value < 0 ? nil : value != 0
            case "use_missing_data": o.useMissingData = value != 0
            case "missing_indicators": o.missingIndicators = value != 0
            case "classification": classification = value != 0
            default: XCTFail("unknown option \(line)")
            }
        }
        options = o
        response = classification ? try Response.classes(raw["y"]!) : .numeric(Self.numbers(raw["y"]!))
    }

    func fit(threads: Int) throws -> BartModel {
        try Bart.bartMachine(data, response, options: options, run: RunOptions(threads: threads))
    }

    func column(_ file: String, _ name: String) throws -> [Double] {
        Self.numbers(try Self.csv(directory.appendingPathComponent(file)).columns[name]!)
    }

    static func csv(_ url: URL) throws -> (names: [String], columns: [String: [String]]) {
        let lines = try String(contentsOf: url, encoding: .utf8).split(separator: "\n", omittingEmptySubsequences: true)
        let names = lines[0].split(separator: ",", omittingEmptySubsequences: false).map(String.init)
        var columns = Dictionary(uniqueKeysWithValues: names.map { ($0, [String]()) })
        for line in lines.dropFirst() {
            let fields = line.split(separator: ",", omittingEmptySubsequences: false)
            XCTAssertEqual(fields.count, names.count)
            for (name, field) in zip(names, fields) {
                columns[name]!.append(String(field))
            }
        }
        return (names, columns)
    }

    /// Double(String) reads the shortest decimals of the files exactly.
    static func numbers(_ texts: [String]) -> [Double] {
        texts.map { $0.isEmpty ? .nan : Double($0)! }
    }
}

/// NaN is not equal to itself, so missing values are compared as bits.
func bits(_ x: [Double]) -> [UInt64] { x.map(\.bitPattern) }

final class ReferenceTests: XCTestCase {
    /// The same numbers, to the last bit, as every other language has: XCTAssertEqual on arrays of Double is ==.
    private func check(_ r: Reference, _ model: BartModel, threads: Int) throws {
        XCTAssertEqual(try r.column("predictions.csv", "mean"), try model.predict(r.data, threads: threads))
        let credible = try model.calcCredibleIntervals(r.data, confLevel: 0.95, threads: threads)
        XCTAssertEqual(try r.column("predictions.csv", "credible_lower"), credible.lower)
        XCTAssertEqual(try r.column("predictions.csv", "credible_upper"), credible.upper)
        XCTAssertEqual(try r.column("posterior_row1.csv", "draw"), try model.bartMachineGetPosterior(r.data, threads: threads).row(0))
        XCTAssertEqual(r.response.classLabels != nil, model.isClassification)
        if !model.isClassification {
            let future = try model.calcPredictionIntervals(r.data, confLevel: 0.95, threads: threads)
            XCTAssertEqual(try r.column("predictions.csv", "prediction_lower"), future.lower)
            XCTAssertEqual(try r.column("predictions.csv", "prediction_upper"), future.upper)
            XCTAssertEqual(try r.column("sigsqs.csv", "sigsq"), try model.getSigsqs())
        }
        let expected = try Reference.csv(r.directory.appendingPathComponent("split_counts.csv"))
        XCTAssertEqual(expected.names, model.featureNames)
        let counts = try model.getVarCountsOverChain()
        XCTAssertEqual(counts.count, 100)
        for (j, feature) in model.featureNames.enumerated() {
            XCTAssertEqual(expected.columns[feature]!.map { Int($0)! }, counts.map { $0[j] })
        }
    }

    func testAFitIsTheReference() throws {
        for name in ["regression", "classification"] {
            for threads in [1, 4] {
                let r = try Reference(name)
                let model = try r.fit(threads: threads)
                try check(r, model, threads: threads)
                let expected = try Data(contentsOf: r.directory.appendingPathComponent("model.bart"))
                XCTAssertEqual(expected, try model.serialized())
                let file = FileManager.default.temporaryDirectory.appendingPathComponent("modèle-\(UUID().uuidString).bart")
                defer { try? FileManager.default.removeItem(at: file) }
                try model.bartMachineSave(to: file)
                XCTAssertEqual(expected, try Data(contentsOf: file))
            }
        }
    }

    private func masked(_ text: String) -> String {
        text.replacingOccurrences(of: "built in [0-9.]+ (secs|mins)", with: "built in TIME", options: .regularExpression)
    }

    private func checkSummary(_ r: Reference, _ file: String, _ actual: String) throws {
        let expected = try String(contentsOf: r.directory.appendingPathComponent(file), encoding: .utf8)
        XCTAssertEqual(masked(expected), masked(actual), file)
    }

    func testTheSummaryIsRs() throws {
        let labels = ClassLabels(negative: "0", positive: "1")
        for name in ["regression", "classification"] {
            let r = try Reference(name)
            let model = try r.fit(threads: 1)
            XCTAssertEqual(model.numRows, r.data.rowCount)
            try checkSummary(r, "summary_fit.txt", model.summary(classLabels: labels))
            try checkSummary(r, "summary_fit.txt", model.summary())
            if model.isClassification {
                try checkSummary(r, "summary_fit_prob_rule_0.7.txt", model.summary(classLabels: labels, probRuleClass: 0.7))
            }
            XCTAssertTrue(model.description.hasPrefix("BartModel("))
            let loaded = try BartModel(contentsOf: r.directory.appendingPathComponent("model.bart"))
            XCTAssertEqual(loaded.numRows, 0)
            try checkSummary(r, "summary_loaded.txt", loaded.summary(classLabels: labels))
            try checkSummary(r, "summary_loaded.txt", loaded.summary())
        }
    }

    func testTheFileOfTheReferenceGivesTheSame() throws {
        for name in ["regression", "classification"] {
            let r = try Reference(name)
            let model = try BartModel(contentsOf: r.directory.appendingPathComponent("model.bart"))
            try check(r, model, threads: 1)
            try check(r, model, threads: 4)
            XCTAssertEqual(model.trainingColumns.map(\.name), ["x1", "x2", "group"])
            XCTAssertEqual(model.trainingColumns[2].levels, ["blue", "green", "red"])
            XCTAssertFalse(model.trainingColumns[0].isFactor)
            XCTAssertTrue(model.trainingColumns[2].isFactor)
            XCTAssertEqual(model.classLabels, model.isClassification ? ClassLabels(negative: "0", positive: "1") : nil)
        }
    }

    func testFilesWithoutNamesGiveTheSame() throws {
        let r = try Reference("classification")
        let names = ClassLabels(negative: "0", positive: "1")
        let without = try Data(contentsOf: r.directory.appendingPathComponent("model_v2.bart"))
        for file in ["model_v1.bart", "model_v2.bart"] {
            let url = r.directory.appendingPathComponent(file)
            let model = try BartModel(contentsOf: url)
            try check(r, model, threads: 1)
            XCTAssertNil(model.classLabels)
            XCTAssertEqual(without, try model.serialized())
            XCTAssertEqual(try Data(contentsOf: r.directory.appendingPathComponent("model.bart")), try BartModel(contentsOf: url, classLabels: names).serialized())
        }
    }
}

final class BartModelTests: XCTestCase {
    static let regression = try! Reference("regression")
    static let classification = try! Reference("classification")
    static let model = try! regression.fit(threads: 1)
    static let classifier = try! classification.fit(threads: 1)
    static let one = RunOptions(threads: 1)

    var regression: Reference { Self.regression }
    var classification: Reference { Self.classification }
    var model: BartModel { Self.model }
    var classifier: BartModel { Self.classifier }
    var y: [Double] { Reference.numbers(regression.raw["y"]!) }
    var x1: [Double] { Reference.numbers(regression.raw["x1"]!) }
    var x2: [Double] { Reference.numbers(regression.raw["x2"]!) }
    var group: [String?] { regression.raw["group"]!.map { $0 } }

    static var small: BartOptions {
        var o = BartOptions()
        (o.numTrees, o.numBurnIn, o.numSamples, o.numChains, o.seed) = (10, 50, 100, 2, 1)
        return o
    }

    /// About 20 seconds
    static var long: BartOptions {
        var o = small
        (o.numTrees, o.numBurnIn) = (50, 300_000)
        return o
    }

    func changed(_ options: BartOptions, _ change: (inout BartOptions) -> Void) -> BartOptions {
        var o = options
        change(&o)
        return o
    }

    func assertInvalid(_ part: String, file: StaticString = #filePath, line: UInt = #line, _ call: () throws -> Void) {
        XCTAssertThrowsError(try call(), file: file, line: line) { error in
            guard case BartError.invalidArgument(let message) = error else {
                return XCTFail("not an invalid argument: \(error)", file: file, line: line)
            }
            XCTAssertTrue(message.contains(part), message, file: file, line: line)
        }
    }

    func table(_ columns: [(String, [Double])], group: [String?]? = nil, levels: [String]? = nil) throws -> DataTable {
        var t = DataTable()
        for (name, values) in columns {
            try t.append(name, numbers: values)
        }
        if let group {
            try t.append("group", factor: group, levels: levels)
        }
        return t
    }

    func testTheEngineHasAVersion() {
        XCTAssertNotNil(Bart.engineVersion.range(of: #"^\d+\.\d+\.\d+"#, options: .regularExpression))
    }

    /// The copy of the header that the package links the machine's library with is the engine's.
    func testTheHeaderIsTheEngines() throws {
        let package = Reference.root.deletingLastPathComponent().deletingLastPathComponent().appendingPathComponent("swift")
        XCTAssertEqual(try Data(contentsOf: package.appendingPathComponent("Sources/CBartSystem/bart.h")),
                       try Data(contentsOf: Reference.root.deletingLastPathComponent().appendingPathComponent("c/bart.h")))
    }

    func testTheDefaultsAreTheEngines() {
        let o = BartOptions()
        XCTAssertEqual(o.numTrees, 50)
        XCTAssertEqual(o.alpha, 0.95)
        XCTAssertNil(o.k)
        XCTAssertNil(o.quantile)
        XCTAssertNil(o.seed)
        XCTAssertNil(o.sigSqEst)
        XCTAssertNil(o.covPriorVec)
    }

    /// Every option reaches its place in the struct: each changes the model.
    func testEveryOptionReachesTheEngine() throws {
        let before = try model.serialized()
        let changes: [(inout BartOptions) -> Void] = [
            { $0.alpha = 0.5 }, { $0.beta = 1 }, { $0.k = 5 }, { $0.q = 0.5 }, { $0.nu = 10 }, { $0.mhProbSteps = (1, 1, 5) }, { $0.thin = 2 },
            { $0.numCuts = 5 }, { $0.dispersedStarts = true }, { $0.changeAnyNode = true }, { $0.sampleK = true }, { $0.sparse = false },
            { $0.numWarmStart = 3 }, { $0.factorOrders = 4 }, { $0.varianceEstimate = .variance }, { $0.varianceEstimate = .olsDf }, { $0.sigSqEst = 9 }, { $0.seed = 3 },
            { $0.covPriorVec = [1, 1, 50] }, { $0.interactionConstraints = [["x1"], ["x2", "group"]] }, { $0.numTrees = 11 }, { $0.numBurnIn = 51 },
            { $0.numSamples = 102 }, { $0.numChains = 1 },
        ]
        for (i, change) in changes.enumerated() {
            let other = try Bart.bartMachine(regression.data, regression.response, options: changed(regression.options, change), run: Self.one)
            XCTAssertNotEqual(before, try other.serialized(), "change \(i)")
        }
        // the two that need missing values
        let c = classification
        let without = try Bart.bartMachine(c.data, c.response, options: changed(c.options) { $0.missingIndicators = false }, run: Self.one)
        XCTAssertEqual(without.featureNames.count, 5)
        XCTAssertEqual(classifier.featureNames.count, 9)
    }

    func testConstraintsHold() throws {
        let o = changed(regression.options) { $0.interactionConstraints = [["x1"], ["group", "x2"]] }
        let pairs = try Bart.bartMachine(regression.data, regression.response, options: o, run: Self.one).interactionCounts()
        XCTAssertEqual(Array(pairs[0][1...]), [0, 0, 0, 0])
        XCTAssertGreaterThan(pairs[1][2] + pairs[1][3] + pairs[1][4], 0)
        assertInvalid("no column \"x9\"") {
            _ = try Bart.bartMachine(regression.data, regression.response, options: changed(Self.small) { $0.interactionConstraints = [["x9"]] })
        }
    }

    func testWhatIsInAModel() throws {
        XCTAssertEqual(model.numTrees, 10)
        XCTAssertEqual(model.numDraws, 100)
        XCTAssertFalse(model.isClassification)
        XCTAssertNil(model.classLabels)
        let share = try model.getVarPropsOverChain()
        XCTAssertEqual(share.reduce(0, +), 1, accuracy: 1e-12)
        let counts = try model.getVarCountsOverChain()
        XCTAssertEqual(Double(counts.reduce(0) { $0 + $1[0] }) / Double(counts.reduce(0) { $0 + $1.reduce(0, +) }), share[0])
        let pairs = try model.interactionCounts()
        XCTAssertGreaterThan(pairs[0][1], 0)
        XCTAssertEqual(pairs[1][0], 0)
        let c = try model.convergence()
        XCTAssertTrue(c.rhat > 0.9 && c.essBulk > 0 && c.essTail > 0)
        XCTAssertGreaterThan(try classifier.convergence().essBulk, 0)
        assertInvalid("no sigma^2") { _ = try classifier.getSigsqs() }
        XCTAssertEqual(model.description, "BartModel(regression, 10 trees, 100 draws, 5 features)")
    }

    func testIntervalsAndDraws() throws {
        let draws = try model.bartMachineGetPosterior(regression.data)
        XCTAssertEqual([draws.rowCount, draws.columnCount], [60, 100])
        let mean = try model.predict(regression.data)
        XCTAssertEqual(draws[3, 7], draws.row(3)[7])
        XCTAssertEqual(draws[3, 7], draws.column(7)[3])
        let narrow = try model.calcCredibleIntervals(regression.data)
        let wide = try model.calcPredictionIntervals(regression.data)
        let simulated = try model.calcPredictionIntervals(regression.data, numDrawsPerRow: 2000, threads: 1)
        for i in 0..<60 {
            XCTAssertEqual(mean[i], draws.rowMeans[i], accuracy: 1e-12)
            XCTAssertTrue(narrow.lower[i] < mean[i] && mean[i] < narrow.upper[i])
            XCTAssertTrue(wide.lower[i] < mean[i] && mean[i] < wide.upper[i])
            // a new response has noise on top of what is not known of its mean
            XCTAssertGreaterThan(wide.upper[i] - wide.lower[i], narrow.upper[i] - narrow.lower[i])
            XCTAssertEqual(wide.lower[i], simulated.lower[i], accuracy: 0.5)
            XCTAssertEqual(wide.upper[i], simulated.upper[i], accuracy: 0.5)
        }
        assertInvalid("conf_level") { _ = try model.calcCredibleIntervals(regression.data, confLevel: 2) }
        assertInvalid("classification") { _ = try classifier.calcPredictionIntervals(classification.data) }
    }

    func testPartialDependence() throws {
        let values = [0.1, 0.5, 0.9]
        let pd = try model.pdPlot(regression.data, j: "x1", values: values)
        XCTAssertEqual(pd.values, values)
        XCTAssertEqual([pd.averages.rowCount, pd.averages.columnCount], [3, 100])
        XCTAssertTrue(try XCTUnwrap(pd.figure).json().contains("x1"))
        let bare = try model.pdPlot(regression.data, j: "x1", values: values, plot: false, threads: 2)
        XCTAssertNil(bare.figure)
        XCTAssertEqual(bare.averages, pd.averages)
        let narrow = try model.pdPlot(regression.data, j: "x1", values: values, confLevel: 0.5)
        XCTAssertNotEqual(try narrow.figure?.json(), try pd.figure?.json())
        for (v, value) in values.enumerated() {
            let changed = try table([("x1", [Double](repeating: value, count: 60)), ("x2", x2)], group: group)
            XCTAssertEqual(try model.predict(changed).reduce(0, +) / 60, pd.averages.rowMeans[v], accuracy: 1e-10)
        }
        assertInvalid("no feature \"group\"") { _ = try model.pdPlot(regression.data, j: "group", values: values) }
        assertInvalid("no values") { _ = try model.pdPlot(regression.data, j: "x1", values: []) }
    }

    func testColumnsAreFoundByName() throws {
        var shuffled = DataTable()
        try shuffled.append("group", factor: group)
        try shuffled.append("other", numbers: x1)
        try shuffled.append("x2", numbers: x2)
        try shuffled.append("x1", numbers: x1)
        XCTAssertEqual(try model.predict(regression.data), try model.predict(shuffled))
        assertInvalid("no column \"group\"") { _ = try model.predict(try table([("x1", x1), ("x2", x2)])) }
        assertInvalid("must be a factor") { _ = try model.predict(try table([("x1", x1), ("x2", x2), ("group", x2)])) }
    }

    func testTheListedLevelsDoNotMatter() throws {
        func predict(_ group: String?, _ levels: [String]?) throws -> Double {
            try classifier.predict(try table([("x1", [0.5]), ("x2", [0.6])], group: [group], levels: levels))[0]
        }
        let missing = try predict(nil, ["blue", "green", "red"])
        for levels in [nil, [], ["red"], ["zzz"], ["zzz", "green"]] as [[String]?] {
            XCTAssertEqual(missing, try predict(nil, levels))
        }
        XCTAssertEqual(try predict("red", ["red"]), try predict("red", ["blue", "green", "red"]))
        // a new level is none of the known ones, which is not the same as missing
        let unseen = try predict("zzz", nil)
        XCTAssertEqual(unseen, try predict("zzz", ["blue", "green", "red", "zzz"]))
        XCTAssertNotEqual(missing, unseen)
        let first = try table([("x1", [.nan]), ("x2", [0.8868])], group: [nil])
        XCTAssertEqual(try classifier.predict(classification.data)[0], try classifier.predict(first)[0])
    }

    func testClasses() throws {
        XCTAssertEqual(classifier.classLabels, ClassLabels(negative: "0", positive: "1"))
        let p = try classifier.predict(classification.data)
        let classes = try classifier.predictClass(classification.data)
        XCTAssertEqual(p.map { $0 > 0.5 ? "1" : "0" }, classes)
        let y = Reference.numbers(classification.raw["y"]!)
        let text = y.map { $0 == 1 ? "yes" : "no" }
        XCTAssertEqual(try Response.classes(y.map { $0 == 1 ? 10 : 9 }).classLabels, ClassLabels(negative: "9", positive: "10"))
        XCTAssertEqual(try Response.classes(y.map { $0 == 1 }).classLabels, ClassLabels(negative: "false", positive: "true"))
        XCTAssertEqual(try Response.classes(text).classLabels, ClassLabels(negative: "no", positive: "yes"))
        XCTAssertEqual(try Response.classes(text, positive: "no").classLabels, ClassLabels(negative: "yes", positive: "no"))
        // the same model whatever the classes are called, and the other one with the classes turned round
        let o = classification.options
        let bytes = try classifier.serialized(version: 2)
        XCTAssertEqual(bytes, try Bart.bartMachine(classification.data, try Response.classes(text), options: o, run: Self.one).serialized(version: 2))
        let reversed = try Bart.bartMachine(classification.data, try Response.classes(text, positive: "no"), options: o, run: Self.one)
        XCTAssertNotEqual(bytes, try reversed.serialized(version: 2))
        assertInvalid("two classes, not 1") { _ = try Response.classes([1, 1]) }
        assertInvalid("not a class") { _ = try Response.classes(text, positive: "maybe") }
        assertInvalid("no classes") { _ = try model.predictClass(regression.data) }

        // the file has the names; others, or these in the other order, are an error
        let saved = try classifier.serialized()
        let own = try BartModel(serialized: saved)
        XCTAssertEqual(own.classLabels, classifier.classLabels)
        XCTAssertEqual(classes, try own.predictClass(classification.data))
        XCTAssertEqual(saved, try own.serialized())
        XCTAssertEqual(try BartModel(serialized: reversed.serialized()).classLabels, ClassLabels(negative: "yes", positive: "no"))
        _ = try BartModel(serialized: saved, classLabels: ClassLabels(negative: "0", positive: "1"))
        assertInvalid("in the other order") { _ = try BartModel(serialized: saved, classLabels: ClassLabels(negative: "1", positive: "0")) }
        assertInvalid("the classes of the model are \"1\"") { _ = try BartModel(serialized: saved, classLabels: ClassLabels(negative: "no", positive: "yes")) }
        let odd = try Bart.bartMachine(classification.data, try Response.classes(y.map { $0 == 1 ? "是 🌳" : "" }), options: o, run: Self.one)
        XCTAssertEqual(try BartModel(serialized: odd.serialized()).classLabels, ClassLabels(negative: "", positive: "是 🌳"))
        // damaged names: "1" and "0" end the file
        func integer(_ n: Int) -> Data { withUnsafeBytes(of: Int64(n).littleEndian) { Data($0) } }
        func damaged(_ names: [[UInt8]]) throws -> BartModel {
            try BartModel(serialized: names.reduce(saved.dropLast(26) + integer(names.count)) { $0 + integer($1.count) + Data($1) })
        }
        XCTAssertEqual(try damaged([[98], [97]]).classLabels, ClassLabels(negative: "a", positive: "b"))
        for names: [[UInt8]] in [[], [[97]], [[97], [98], [99]], [[97], [97]], [[97], [255]], [[97, 0, 98], [97]]] {
            assertInvalid("label") { _ = try damaged(names) }
        }

        // a file of version 1 or 2 does not hold the names, and says so
        let loaded = try BartModel(serialized: bytes)
        XCTAssertEqual(bytes, try loaded.serialized())
        XCTAssertNil(loaded.classLabels)
        assertInvalid("names of its classes") { _ = try loaded.predictClass(classification.data) }
        XCTAssertEqual(p, try loaded.predict(classification.data))
        let named = try BartModel(serialized: bytes, classLabels: classifier.classLabels)
        XCTAssertEqual(classes, try named.predictClass(classification.data))
        XCTAssertEqual(saved, try named.serialized())
        assertInvalid("no classes") { _ = try BartModel(serialized: try model.serialized(), classLabels: classifier.classLabels) }
    }

    func testLevelsAreSortedByTheirBytes() throws {
        // Swift compares texts by their characters, which puts "ä" before "z", and UTF-16 would put the emoji before U+FF5E
        let emoji = "\u{1F600}"
        var t = DataTable()
        try t.append("fü", factor: [emoji, "\u{FF5E}", "z", "Z", "ä", nil, "10", "9"])
        try t.append("x", numbers: [1, 2.5, nil, 4, 5, 6, 7, 8])
        let o = changed(Self.small) { $0.useMissingData = true }
        let m = try Bart.bartMachine(t, .numeric([1, 2, 3, 4, 5, 6, 7, 8]), options: o, run: Self.one)
        XCTAssertEqual(m.trainingColumns[0].levels, ["10", "9", "Z", "z", "ä", "\u{FF5E}", emoji])
        XCTAssertTrue(m.featureNames.contains("fü_\(emoji)"))
        XCTAssertEqual(m.featureNames, try Bart.featureNames(t, options: o))
    }

    func testConcatenatedGrids() throws {
        // the points of grids made one are those of one grid with the same points, in their order, with the same predictions
        let one = Grid(q: [0.9, 0.99], nu: [3], numTrees: [5])
        let two = Grid.concat([Grid(q: [0.9], nu: [3], numTrees: [5]), Grid(q: [0.99], nu: [3], numTrees: [5])])
        let a = try Bart.kFoldCv(regression.data, regression.response, options: Self.small, grid: one, kFolds: 4, run: Self.one)
        let b = try Bart.kFoldCv(regression.data, regression.response, options: Self.small, grid: two, kFolds: 4, run: Self.one)
        XCTAssertEqual(a.predictions, b.predictions)
        XCTAssertEqual(b.points[1].q, 0.99)
        // pairs that no product of values has
        let pairs = Grid.concat([Grid(q: [0.9], nu: [3]), Grid(q: [0.75], nu: [10])]).points(from: Self.small)
        XCTAssertEqual([pairs[1].nu, pairs[1].q], [10, 0.75])
        let m = Matrix(rows: [[1, 2, 3], [4, 5, 6]])
        XCTAssertEqual([Double(m.rowCount), m[1, 2]], [2, 6])
        XCTAssertEqual(m.column(2), [3, 6])
    }

    func testCrossValidation() throws {
        let grid = Grid(k: [2, 5], numTrees: [5, 10])
        let cv = try Bart.kFoldCv(regression.data, regression.response, options: Self.small, grid: grid, kFolds: 4, run: Self.one)
        XCTAssertEqual([cv.predictions.rowCount, cv.predictions.columnCount], [60, 4])
        XCTAssertEqual([cv.points[2].k, Double(cv.points[2].numTrees), Double(cv.points[2].numBurnIn)], [5, 5, 50])
        XCTAssertEqual(cv.errors.min(), cv.errors[cv.best])
        let sum = zip(cv.predictions.column(1), y).reduce(0.0) { $0 + ($1.0 - $1.1) * ($1.0 - $1.1) }
        XCTAssertEqual((sum / 60).squareRoot(), cv.errors[1], accuracy: 1e-12)
        let again = try Bart.kFoldCv(regression.data, regression.response, options: Self.small, grid: grid, kFolds: 4,
                                           run: RunOptions(threads: 4))
        XCTAssertEqual(cv.predictions, again.predictions)

        let folds = (0..<60).map { $0 % 3 }  // folds 0 to 2, from 0 as Swift indexes
        let given = try Bart.kFoldCv(classification.data, classification.response, options: classification.options,
                                           grid: Grid(q: [0.9], nu: [3], alpha: [0.9, 0.95]), foldsVec: folds, run: Self.one)
        XCTAssertTrue(given.errors.allSatisfy { $0 < 0.5 })
        assertInvalid("one fold per row") {
            _ = try Bart.kFoldCv(regression.data, regression.response, options: Self.small, grid: grid, foldsVec: [0, 1])
        }
        assertInvalid("from 0") {
            _ = try Bart.kFoldCv(regression.data, regression.response, options: Self.small, grid: grid, foldsVec: folds.map { $0 - 1 })
        }
        assertInvalid("num_folds") { _ = try Bart.kFoldCv(regression.data, regression.response, options: Self.small, grid: grid, kFolds: 1) }
        assertInvalid("no points") { _ = try Bart.kFoldCv(regression.data, regression.response, options: Self.small, grid: Grid(k: [])) }
    }

    func testPermutationTest() throws {
        let useful = try Bart.covImportanceTest(regression.data, regression.response, options: Self.small, covariates: ["x1", "x2"], numPermutations: 19,
                                              run: Self.one)
        XCTAssertEqual(useful.pValue, 1.0 / 20, accuracy: 1e-12)
        XCTAssertEqual(useful.permutedFits.count, 19)
        XCTAssertGreaterThan(useful.fit, 0.8)
        XCTAssertLessThan(useful.permutedFits.max()!, useful.fit)
        let all = try Bart.covImportanceTest(regression.data, regression.response, options: Self.small, numPermutations: 4, run: Self.one)
        XCTAssertEqual(all.pValue, 0.2, accuracy: 1e-12)
        assertInvalid("no column \"x9\"") {
            _ = try Bart.covImportanceTest(regression.data, regression.response, options: Self.small, covariates: ["x9"], numPermutations: 4)
        }
        assertInvalid("permutation") { _ = try Bart.covImportanceTest(regression.data, regression.response, options: Self.small, numPermutations: 0) }
    }

    func testVariableSelection() throws {
        // one predictor that matters and one that does not, as in the test of the C interface
        let signal = (0..<200).map { Double($0 % 37) / 37 + Double($0) / 4000 }
        let noise = (0..<200).map { Double(($0 * 7919) % 101) / 101 }
        let y = signal.enumerated().map { 5 * $1 + 0.2 * (Double(($0 * 104729) % 53) / 53 - 0.5) }
        let data = try table([("noise", noise), ("signal", signal)])
        // the procedure, not the prior, is tested: with the sparse prior (the default since 2.3.0) the inclusion proportions follow the prior's
        // concentration, so the test of the C interface turns it off too
        var plain = Self.small
        plain.sparse = false
        let s = try Bart.varSelectionByPermute(data, .numeric(y), options: plain, numReplicates: 2, numPermutations: 19, numTrees: 10, run: Self.one)
        XCTAssertEqual(s.featureNames, ["noise", "signal"])
        XCTAssertEqual(s.inclusion.reduce(0, +), 1, accuracy: 1e-12)
        XCTAssertGreaterThan(s.inclusion[1], s.inclusion[0])
        XCTAssertEqual(s.local, ["signal"])
        XCTAssertTrue(s.globalMax.allSatisfy(s.local.contains))
        for (j, feature) in s.featureNames.enumerated() {
            XCTAssertEqual(s.local.contains(feature), s.inclusion[j] > s.localCutoffs[j])
            XCTAssertEqual(s.globalSe.contains(feature), s.inclusion[j] > s.globalSeCutoffs[j])
            XCTAssertEqual(s.globalMax.contains(feature), s.inclusion[j] > s.globalMaxCutoff)
        }
        let again = try Bart.varSelectionByPermute(data, .numeric(y), options: plain, numReplicates: 2, numPermutations: 19, numTrees: 10, run: Self.one)
        XCTAssertEqual(s.inclusion, again.inclusion)
        assertInvalid("alpha") {
            _ = try Bart.varSelectionByPermute(data, .numeric(y), options: Self.small, numReplicates: 2, numPermutations: 19, numTrees: 10, alpha: 2)
        }
    }

    func testWrongArguments() throws {
        assertInvalid("num_trees") { _ = try Bart.bartMachine(regression.data, regression.response, options: changed(Self.small) { $0.numTrees = 0 }) }
        assertInvalid("use_missing_data") { _ = try Bart.bartMachine(classification.data, classification.response, options: Self.small) }
        assertInvalid("without use_missing_data") { _ = try model.predict(classification.data) }
        assertInvalid("3 values, the data 60 rows") { _ = try Bart.bartMachine(regression.data, .numeric([1, 2, 3]), options: Self.small) }
        assertInvalid("missing or infinite") { _ = try Bart.bartMachine(try DataTable(rows: [[1], [2]]), .numeric([1, .nan]), options: Self.small) }
        assertInvalid("2 weights") {
            _ = try Bart.bartMachine(regression.data, regression.response, options: changed(Self.small) { $0.covPriorVec = [1, 2] })
        }
        assertInvalid("has no levels") {
            var t = DataTable()
            try t.append("f", factor: [nil, nil])
            _ = try Bart.bartMachine(t, .numeric([1, 2]), options: Self.small)
        }
        assertInvalid("threads") { _ = try model.predict(regression.data, threads: 0) }
        assertInvalid("empty") { _ = try model.predict(DataTable()) }
        assertInvalid("has 3 values") { _ = try table([("a", [1, 2]), ("b", [1, 2, 3])]) }
        assertInvalid("two columns") { _ = try table([("a", [1, 2]), ("a", [1, 2])]) }
        assertInvalid("character 0") { _ = try table([("a\0b", [1, 2])]) }
        assertInvalid("not a level") {
            var t = DataTable()
            try t.append("a", factor: ["x"], levels: ["y"])
        }
        assertInvalid("different lengths") { _ = try DataTable(rows: [[1, 2], [3]]) }
        XCTAssertEqual(try DataTable(rows: [[1, 2], [3, 4]]).names, ["x1", "x2"])
    }

    func testDamagedAndMissingFiles() throws {
        let bytes = try model.serialized()
        assertInvalid("damaged") { _ = try BartModel(serialized: bytes.dropLast()) }
        assertInvalid("not a file of a bartMachine model") { _ = try BartModel(serialized: Data()) }
        let none = FileManager.default.temporaryDirectory.appendingPathComponent(UUID().uuidString).appendingPathComponent("model.bart")
        XCTAssertThrowsError(try BartModel(contentsOf: none))
        XCTAssertThrowsError(try model.bartMachineSave(to: none))
    }

    func testProgressIsToldAndStops() throws {
        var shares: [Double] = []
        let caller = Thread.current
        _ = try Bart.bartMachine(regression.data, regression.response, options: Self.small, run: RunOptions(threads: 1, progress: {
            XCTAssertTrue(Thread.current === caller)
            shares.append($0)
            return true
        }))
        XCTAssertFalse(shares.isEmpty)
        XCTAssertTrue(shares.allSatisfy { $0 >= 0 && $0 <= 1 })
        let start = Date()
        XCTAssertThrowsError(try Bart.bartMachine(regression.data, regression.response, options: Self.long, run: RunOptions(threads: 1, progress: { _ in false }))) {
            XCTAssertEqual($0 as? BartError, .interrupted("interrupted"))
        }
        // the engine can be used from a progress function
        var calls = 0
        XCTAssertThrowsError(try Bart.bartMachine(regression.data, regression.response, options: Self.long, run: RunOptions(threads: 1, progress: { _ in
            XCTAssertEqual(try? self.model.predict(self.regression.data, threads: 1).count, 60)
            calls += 1
            return calls < 3
        })))
        XCTAssertEqual(calls, 3)
        XCTAssertThrowsError(try Bart.kFoldCv(regression.data, regression.response, options: Self.small, grid: Grid(k: [1, 2, 3]),
                                                    run: RunOptions(threads: 1, progress: { _ in false })))
        XCTAssertLessThan(Date().timeIntervalSince(start), 10)
    }

    func testAFlagStopsAnyCall() throws {
        let stop = StopFlag()
        DispatchQueue.global().asyncAfter(deadline: .now() + 0.3) { stop.request() }
        let start = Date()
        XCTAssertThrowsError(try Bart.bartMachine(regression.data, regression.response, options: Self.long, run: RunOptions(threads: 1, stop: stop))) {
            XCTAssertEqual($0 as? BartError, .interrupted("interrupted"))
        }
        let took = Date().timeIntervalSince(start)
        XCTAssertTrue(took >= 0.3 && took < 5, "\(took) seconds")
        XCTAssertTrue(stop.isRequested)
        XCTAssertThrowsError(try model.predict(regression.data, threads: 1, stop: stop))
        XCTAssertThrowsError(try Bart.covImportanceTest(regression.data, regression.response, options: Self.small, numPermutations: 3,
                                                      run: RunOptions(threads: 1, stop: stop)))
        // without the flag, and after it is lowered, calls work again
        XCTAssertEqual(try model.predict(regression.data, threads: 1).count, 60)
        stop.reset()
        XCTAssertEqual(try model.predict(regression.data, threads: 1, stop: stop).count, 60)
    }

    func testCancellingATaskStopsAFit() async throws {
        let regression = Self.regression
        let task = Task { try await Bart.bartMachineAsync(regression.data, regression.response, options: Self.long, threads: 1) }
        try await Task.sleep(nanoseconds: 300_000_000)
        let start = Date()
        task.cancel()
        do {
            _ = try await task.value
            XCTFail("the fit was not stopped")
        } catch {
            XCTAssertTrue(error is CancellationError, "\(error)")
        }
        XCTAssertLessThan(Date().timeIntervalSince(start), 5)
    }

    func testAnAsyncFitIsTheSame() async throws {
        let regression = Self.regression
        let shares = Shares()
        let fitted = try await Bart.bartMachineAsync(regression.data, regression.response, options: regression.options, threads: 1) { shares.add($0) }
        XCTAssertEqual(try fitted.serialized(), try Self.model.serialized())
        XCTAssertGreaterThan(shares.count, 0)
        // a model can be used by several tasks at once
        let expected = try Self.model.predict(regression.data, threads: 1)
        try await withThrowingTaskGroup(of: [Double].self) { group in
            for _ in 0..<8 {
                group.addTask { try fitted.predict(regression.data, threads: 1) }
            }
            for try await prediction in group {
                XCTAssertEqual(prediction, expected)
            }
        }
    }

    /// Models that go out of scope are freed: their memory would be about 5 GB.
    func testModelsAreFreed() throws {
        let x = (0..<200).map { Double(($0 * 7919) % 211) / 211 }
        let o = changed(Self.small) { ($0.numTrees, $0.numSamples, $0.numBurnIn) = (50, 1000, 10) }
        let model = try Bart.bartMachine(try table([("x", x)]), .numeric(x), options: o, run: Self.one)
        let bytes = try model.serialized()
        let copies = 5_000_000_000 / (try model.serialized(version: 1).count)  // version 1 is about as large as the model in memory; version 2 is a third
        var most = 0
        for i in 0..<copies {
            _ = try BartModel(serialized: bytes)
            if i % 50 == 0, let status = try? String(contentsOfFile: "/proc/self/status", encoding: .utf8),
               let line = status.split(separator: "\n").first(where: { $0.hasPrefix("VmRSS") }) {
                most = max(most, Int(line.filter(\.isNumber)) ?? 0)
            }
        }
        XCTAssertLessThan(most, 3_000_000, "\(most) kB")
    }
}

final class Shares: @unchecked Sendable {
    private let lock = NSLock()
    private var values: [Double] = []
    func add(_ share: Double) {
        lock.lock()
        values.append(share)
        lock.unlock()
    }
    var count: Int {
        lock.lock()
        defer { lock.unlock() }
        return values.count
    }
}
