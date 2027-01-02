@testable import BartMachine
import Foundation
import XCTest

/// The models whose sampler does more than the trees and the causal forests against bindings/reference/extended (make_extended_reference.R): the same files,
/// numbers and texts, as cpp_tests/test_extended.py checks through the C interface.
final class ExtendedTests: XCTestCase {
    private static let folder = Reference.root.appendingPathComponent("extended")
    private static let texts = StudiesTests.textsOf(folder.appendingPathComponent("messages.txt"))
    private static let r = try! WrapperReference("wrappers")
    private static let labels = ["low", "mid", "high"]
    private var r: WrapperReference { Self.r }
    private var y: [Double] { numbers("y") }
    private let two = RunOptions(threads: 2)

    private var options: BartOptions {
        var o = BartOptions()
        (o.numTrees, o.numBurnIn, o.numSamples, o.numChains, o.seed) = (10, 50, 100, 2, 7)
        return o
    }

    private var logOptions: BartOptions {
        var o = options
        o.responseTransform = .log
        return o
    }

    private func numbers(_ name: String) -> [Double] { r.numbers(name, 0..<r.rows) }

    /// The rows given; the last one in the group given, if any, which the training data may not have.
    private func table(_ rows: [Int], lastGroup: String? = nil) throws -> DataTable {
        let x1 = numbers("x1"), x2 = numbers("x2")
        var g = rows.map { r.columns["g"]![$0] }, t = DataTable()
        g[g.count - 1] = lastGroup ?? g[g.count - 1]
        try t.append("x1", numbers: rows.map { x1[$0] })
        try t.append("x2", numbers: rows.map { x2[$0] })
        try t.append("g", factor: g)
        return t
    }

    private func all() throws -> DataTable { try table(Array(0..<r.rows)) }

    private func extra() throws -> DataTable {
        var t = DataTable()
        for name in ["x1", "x2", "extra"] { try t.append(name, numbers: [0.5]) }
        try t.append("g", factor: ["a"])
        return t
    }

    /// The tests may run with one core, as an engine that the package manager compiled does; the texts are of 2.
    private func sameText(_ name: String, _ text: String, line: UInt = #line) {
        let masked = text.replacingOccurrences(of: "built in [0-9.e-]+ secs on [0-9]+ cores?,", with: "built in <time> secs on 2 cores,", options: .regularExpression)
        XCTAssertEqual(Self.texts[name], masked, name, line: line)
    }

    private func refused(_ part: String, line: UInt = #line, _ call: () throws -> Void) {
        XCTAssertThrowsError(try call(), part, line: line) { error in
            guard case BartError.invalidArgument(let message) = error else { return XCTFail("\(error)", line: line) }
            XCTAssertTrue(message.contains(part), message, line: line)
        }
    }

    private func extendedOptions(_ change: (inout ExtendedOptions) -> Void) -> ExtendedOptions {
        var e = ExtendedOptions()
        change(&e)
        return e
    }

    private func fit(_ name: String, _ run: RunOptions) throws -> ExtendedModel {
        func of(_ response: Response, _ change: (inout ExtendedOptions) -> Void) throws -> ExtendedModel {
            try Bart.bartMachineExtended(try all(), response, options: options, extendedOptions: extendedOptions(change), run: run)
        }
        func ofLog(_ change: (inout ExtendedOptions) -> Void) throws -> ExtendedModel {
            try Bart.bartMachineExtended(try all(), .numeric(numbers("time")), options: logOptions, extendedOptions: extendedOptions(change), run: run)
        }
        func ordinal(_ change: (inout ExtendedOptions) -> Void) throws -> ExtendedModel {
            let levels = y.map { $0 <= 0.8 ? "low" : $0 <= 1.6 ? "mid" : "high" }
            return try Bart.bartMachineOrdinal(try all(), levels, labels: Self.labels, options: options, extendedOptions: extendedOptions(change), run: run)
        }
        switch name {
        case "mixed": return try of(.numeric(y)) { ($0.linearCovariates, $0.randomIntercepts) = (["x2"], "g") }
        case "mixed_class": return try of(try .classes(r.columns["event"]!)) { $0.randomIntercepts = "g" }
        case "censored": return try of(.numeric(try numbersOf(Self.folder.appendingPathComponent("censored_response.txt"))["log_time"]!)) { $0.censored = numbers("event").map { $0 == 0 } }
        case "interval":
            let upper = y.enumerated().map { i, v in v + (i % 3 == 0 ? 0.5 : 0) }
            return try of(.numeric(y)) { ($0.linearCovariates, $0.yUpper) = (["x2"], upper) }
        case "of_log": return try ofLog { _ in }
        case "of_log_mixed":
            return try ofLog { ($0.linearCovariates, $0.randomIntercepts, $0.heteroskedastic, $0.numVarianceTrees) = (["x2"], "g", true, 5) }
        case "ordinal": return try ordinal { $0.linearCovariates = ["x2"] }
        case "ordinal_cloglog": return try ordinal { $0.ordinalLink = .cloglog }
        case "heteroskedastic_prior": return try of(.numeric(y)) { ($0.heteroskedastic, $0.numVarianceTrees, $0.variancePriorSd) = (true, 5, 0.5) }
        default: return try of(.numeric(y)) { ($0.heteroskedastic, $0.numVarianceTrees) = (true, 5) }
        }
    }

    private func sameDiagnostics(_ name: String, _ d: ConvergenceDiagnostics) throws {
        let of = try numbersOf(Self.folder.appendingPathComponent("convergence.txt")).filter { $0.key.hasPrefix(name + ".") }
        try ConvergenceTests.checkValues(Dictionary(uniqueKeysWithValues: of.map { (String($0.key.dropFirst(name.count + 1)), $0.value) }), name, d)
        XCTAssertEqual(StudiesTests.textsOf(Self.folder.appendingPathComponent("convergence_messages.txt"))[name], d.text, name)
    }

    func testTheConvergenceDiagnosticsAreOfTheWholeModel() throws {
        for name in ["mixed", "mixed_class", "censored", "interval", "ordinal", "ordinal_cloglog", "heteroskedastic", "heteroskedastic_prior", "of_log", "of_log_mixed"] {
            let model = try fit(name, two)
            try sameDiagnostics(name, try model.bartMachineConvergenceDiagnostics(training: try all(), threads: 2))
            if ["mixed", "ordinal", "of_log"].contains(name) {
                let file = try Data(contentsOf: Self.folder.appendingPathComponent("\(name).bart"))
                guard case .extended(let loaded) = try Bart.bartMachineLoad(serialized: file) else { return XCTFail("not an extended model") }
                try sameDiagnostics(name + "_loaded", try loaded.bartMachineConvergenceDiagnostics())
            }
            if name == "mixed" {
                try sameDiagnostics("mixed_rows", try model.bartMachineConvergenceDiagnostics(training: try all(), rows: [4, 0, 59, 21, 36], rhatThreshold: 1.05,
                                                                                               gewekeFrac1: 0.2, gewekeFrac2: 0.4, gewekeZThreshold: 1, maxRowsShown: 1))
                var without = DataTable()
                try without.append("x1", numbers: numbers("x1"))
                refused("x2") { _ = try model.bartMachineConvergenceDiagnostics(training: without) }
            }
        }
    }

    func testTheNoiseOfAHeteroskedasticModel() throws {
        let model = try fit("heteroskedastic", RunOptions(threads: 2)), loaded = try ExtendedModel(serialized: try model.serialized())
        let values = try model.summaryValues().values, glance = try model.glance()  // the numbers are checked against R's with the summaries
        XCTAssertTrue(try XCTUnwrap(values["sigsq_mean"]?.values.first).isNaN)
        XCTAssertNil(glance.sigma)
        XCTAssertEqual([glance.noiseSdMin, glance.noiseSdMedian, glance.noiseSdMax], ["noise_sd_min", "noise_sd_median", "noise_sd_max"].map { values[$0]?.values.first })
        XCTAssertLessThan(try XCTUnwrap(glance.noiseSdMin), try XCTUnwrap(glance.noiseSdMax))
        XCTAssertNil(try loaded.glance().noiseSdMax)
    }

    func testTheExtendedModelsAreRs() throws {
        let kinds: [(String, ModelKind)] = [
            ("mixed", .randomIntercepts), ("mixed_class", .randomIntercepts), ("censored", .censored), ("interval", .linearPart), ("ordinal", .ordinal),
            ("ordinal_cloglog", .ordinal), ("heteroskedastic", .heteroskedastic), ("heteroskedastic_prior", .heteroskedastic), ("of_log", .logResponse), ("of_log_mixed", .logResponse),
        ]
        for (name, kind) in kinds {
            let want = try numbersOf(Self.folder.appendingPathComponent("\(name).txt"))
            let file = try Data(contentsOf: Self.folder.appendingPathComponent("\(name).bart"))
            var shares: [Double] = []
            let one = try fit(name, RunOptions(threads: 1, progress: { shares.append($0); return true }))
            XCTAssertEqual(try one.serialized(), file, name)
            XCTAssertTrue(!shares.isEmpty && shares.allSatisfy { (0...1).contains($0) })
            let mixed = name.contains("mixed")
            let at = try table([0, 1, 2, 3, 4, 5, 6, 7, 8, 0], lastGroup: mixed ? "d" : nil)
            let fitted = try fit(name, two)
            guard case .extended(let loaded) = try Bart.bartMachineLoad(serialized: file) else { return XCTFail("not an extended model") }
            for (m, state) in [(fitted, "fit"), (loaded, "loaded")] {
                XCTAssertEqual(try m.serialized(), file, name)
                XCTAssertEqual(m.kind, kind)
                XCTAssertEqual(m.numDraws, 100)
                XCTAssertEqual(m.isClassification, name == "mixed_class")
                XCTAssertEqual(m.isCensored, name == "censored" || name == "interval")
                XCTAssertEqual(m.isHeteroskedastic, name.hasPrefix("heteroskedastic") || name == "of_log_mixed")
                XCTAssertEqual(m.isLogResponse, kind == .logResponse)
                XCTAssertEqual(m.labels, kind == .ordinal ? Self.labels : m.isClassification ? ["1", "0"] : [])
                XCTAssertEqual(m.randomIntercepts, mixed ? "g" : nil)
                XCTAssertEqual(m.groups, mixed ? ["a", "b", "c"] : [])
                XCTAssertEqual(m.linearCovariates, want["beta"] == nil ? [] : ["x2"])
                let got = try m.predict(at, keepDraws: true, threads: 2)
                for key in ["mean", "lower", "upper", "draws", "prediction_lower", "prediction_upper", "sd_mean", "sd_draws", "class_probs", "class"] {
                    XCTAssertEqual(got[key] == nil, want[key] == nil, "\(name) \(key)")
                    if let numbers = got[key]?.values { assertSame(want, key, numbers) }
                }
                XCTAssertNil(try m.predict(at)["draws"])
                if want["beta"] != nil || want["tau_sq"] != nil {
                    let part = try m.getLinearPart()
                    XCTAssertEqual(Set(part.names), Set(["beta", "random_intercepts", "tau_sq"].filter { want[$0] != nil }))
                    for array in part { assertSame(want, array.name, array.values) }
                } else {
                    refused("neither") { _ = try m.getLinearPart() }
                }
                if kind == .ordinal {
                    assertSame(want, "cutpoints", try m.getCutpoints().values)
                    XCTAssertEqual(try m.predictClass(at), want["class"]!.map { Self.labels[Int($0)] })
                } else {
                    refused("ordinal") { _ = try m.getCutpoints() }
                    refused("ordinal") { _ = try m.predictClass(at) }
                }
                if name == "censored" {
                    let aft = try m.bartMachineAftSurvival(at, times: [0.5, 1, 2], keepDraws: true, threads: 2)
                    let keys = want.keys.filter { $0.hasPrefix("aft.") }
                    XCTAssertFalse(keys.isEmpty)
                    for key in keys { assertSame(want, key, try aft.vector(String(key.dropFirst(4)))) }
                } else if !m.isCensored {
                    XCTAssertThrowsError(try m.bartMachineAftSurvival(at, times: [1]))
                }
                if m.isHeteroskedastic {
                    let sd = try m.bartMachineGetSdPosterior(at, threads: 2)
                    XCTAssertEqual([sd.rowCount, sd.columnCount], [10, 100])
                    assertSame(want, "sd_draws", sd.values)
                    for (a, b) in zip(sd.rowMeans, try XCTUnwrap(want["sd_mean"])) { XCTAssertEqual(a, b, accuracy: 1e-12) } // R's sd_hat
                } else {
                    refused("This model was not built with heteroskedastic") { _ = try m.bartMachineGetSdPosterior(at) }
                }
                sameText("\(name).\(state)", try m.summary())
                XCTAssertTrue(m.description.contains(kind.label))
                let trees = try m.trees()
                XCTAssertEqual(trees.trainingColumns.count, 3 - m.linearCovariates.count - (m.randomIntercepts == nil ? 0 : 1))
                XCTAssertGreaterThan(try trees.getVarCountsOverChain().joined().reduce(0, +), 0)
            }
            let inSample = try fitted.fitResults().vector("in_sample_mean"), again = try fitted.predict(try all()).vector("mean")
            XCTAssertEqual(inSample.count, r.rows)
            if !fitted.isLogResponse { // there the fitted values are on the logarithmic scale
                XCTAssertTrue(zip(inSample, again).allSatisfy { abs($0 - $1) < 1e-11 })
            }
            XCTAssertTrue(try loaded.fitResults().isEmpty)
            let more = try extra(), every = try all()
            XCTAssertTrue(try StudiesTests.printed { _ = try fitted.predict(more, verbose: true) }.error.contains("    extra"))
            XCTAssertEqual(try StudiesTests.printed { _ = try fitted.predict(more) }.error, "")
            let warned = try StudiesTests.printed { _ = try fitted.predict(every, verbose: true) }.error
            if name == "of_log_mixed" {
                XCTAssertTrue(warned.contains("The predictions of 2 of the 80 rows are posterior means that a few extreme draws rule"), warned)
            } else {
                XCTAssertEqual(warned, "")
            }
        }
    }

    func testModelsOfTheLogarithmOfTheResponse() throws {
        XCTAssertEqual(BartOptions().responseTransform, .none)
        let want = try numbersOf(Self.folder.appendingPathComponent("of_log_cv.txt"))
        let every = try all(), time = numbers("time"), folds = (0..<r.rows).map { $0 % 3 }
        for threads in [1, 3] {
            let cv = try Bart.kFoldCv(every, .numeric(time), options: logOptions, grid: Grid(), foldsVec: folds, run: RunOptions(threads: threads))
            assertSame(want, "cv.y_hat", cv.predictions.values)
            for (name, errors) in [("L1_err", cv.l1Err), ("L2_err", cv.l2Err), ("rmse", cv.rmse), ("PseudoRsq", cv.pseudoRsq)] {
                assertSame(want, "cv.\(name)", try XCTUnwrap(errors))
            }
        }
        var tries = CvOptions()
        (tries.numTreesCvs, tries.kCvs, tries.nuQCvs, tries.foldsVec) = ([5, 10], [2, 3], [(nu: 3, q: 0.9)], folds)
        let tuned = try Bart.bartMachineExtendedCV(every, .numeric(time), options: logOptions, cvOptions: tries, run: two)
        assertSame(want, "tuned.stats", try ["k", "nu", "q", "num_trees", "oos_error", "alpha"].flatMap { try tuned.cvStats.vector($0) })
        assertSame(want, "tuned.mean", try tuned.model.predict(try table(Array(0..<9))).vector("mean"))
        XCTAssertEqual(tuned.model.kind, .logResponse)

        let forest = extendedOptions { $0.numVarianceTrees = 5 }, all = extendedOptions { ($0.heteroskedastic, $0.numVarianceTrees) = (true, 5) }
        let cv = try Bart.kFoldCv(every, .numeric(time), options: logOptions, extendedOptions: all, grid: Grid(), foldsVec: folds, lossFunction: .logDensity, run: two)
        assertSame(want, "cv_hetero.y_hat", cv.predictions.values)
        assertSame(want, "cv_hetero.pointwise_log_density", try XCTUnwrap(cv.pointwiseLogDensity).values)
        for (name, errors) in [("L1_err", cv.l1Err), ("L2_err", cv.l2Err), ("rmse", cv.rmse), ("PseudoRsq", cv.pseudoRsq), ("log_density", cv.logDensity)] {
            assertSame(want, "cv_hetero.\(name)", try XCTUnwrap(errors))
        }
        var compared = tries
        compared.heteroskedasticCvs = [false, true]
        let either = try Bart.bartMachineExtendedCV(every, .numeric(time), options: logOptions, extendedOptions: forest, cvOptions: compared, run: two)
        assertSame(want, "tuned_hetero.stats",
                   try ["k", "nu", "q", "num_trees", "oos_error", "alpha", "heteroskedastic"].flatMap { try either.cvStats.vector($0) })
        assertSame(want, "tuned_hetero.mean", try either.model.predict(try table(Array(0..<9))).vector("mean"))
        XCTAssertTrue(either.model.isLogResponse)
        XCTAssertEqual(either.model.isHeteroskedastic, try either.cvStats.vector("heteroskedastic")[0] == 1)

        var withZero = time
        withZero[0] = 0
        refused("needs y > 0") { _ = try Bart.bartMachineExtended(every, .numeric(withZero), options: logOptions, run: two) }
        refused("needs y > 0") { _ = try Bart.kFoldCv(every, .numeric(withZero), options: logOptions, grid: Grid(), run: two) }
        refused("does not support censored") {
            _ = try Bart.bartMachineExtended(every, .numeric(time), options: logOptions, extendedOptions: extendedOptions { $0.censored = folds.map { $0 == 0 } }, run: two)
        }
        let event = try Response.classes(r.columns["event"]!)
        refused("for regression") { _ = try Bart.bartMachineExtended(every, event, options: logOptions, run: two) }
        // the plain model has no such response
        refused("response_transform") { _ = try Bart.bartMachine(every, .numeric(time), options: logOptions, run: two) }
        refused("response_transform") { _ = try Bart.bartMachineCV(every, .numeric(time), options: logOptions, cvOptions: tries, run: two) }
        refused("response_transform") { _ = try Bart.bartMachineExtendedCV(every, .numeric(time), options: options, cvOptions: tries, run: two) }
    }

    func testTheCausalForestsAreRs() throws {
        for name in ["bcf", "bcf_given"] {
            let want = try numbersOf(Self.folder.appendingPathComponent("\(name).txt"))
            var o = BcfModel.defaultOptions, b = BcfOptions()
            XCTAssertEqual([o.numTrees, o.numBurnIn, o.numSamples, b.numEffectTrees], [200, 500, 1000, 50])
            (o.numTrees, o.numBurnIn, o.numSamples, o.numChains, o.seed, b.numEffectTrees) = (10, 50, 100, 2, 7, 5)
            let scores = name == "bcf" ? nil : numbers("x1").map { 0.3 + 0.4 * $0 }
            b.propensity = scores
            let z = numbers("treatment"), every = try all(), nine = try table(Array(0..<9))
            let file = try Bart.bartMachineBcf(every, treatment: z, y: y, options: o, bcfOptions: b, run: RunOptions(threads: 1)).serialized()
            if scores != nil {  // R's file of the other is too large to keep: its MD5 sum, which md5sum gives
                XCTAssertEqual(file, try Data(contentsOf: Self.folder.appendingPathComponent("\(name).bart")))
            } else {
                XCTAssertEqual(try md5(file), Self.texts["bcf.md5"]!.trimmingCharacters(in: .newlines))
            }
            let fitted = try Bart.bartMachineBcf(every, treatment: z, y: y, options: o, bcfOptions: b, run: two)
            guard case .bcf(let loaded) = try Bart.bartMachineLoad(serialized: file) else { return XCTFail("not a causal forest") }
            for (m, state) in [(fitted, "fit"), (loaded, "loaded")] {
                XCTAssertEqual(try m.serialized(), file)
                XCTAssertEqual(m.kind, .bcf)
                XCTAssertEqual([m.numDraws, m.numTrees, m.numEffectTrees], [100, 10, 5])
                XCTAssertEqual(m.estimatedPropensity, scores == nil)
                XCTAssertEqual(m.trainingColumns.map(\.name), ["x1", "x2", "g"])
                XCTAssertEqual(m.trainingColumns[2].levels, ["a", "b", "c"])
                let got = try m.bcfEffects(nine, propensity: scores.map { Array($0.prefix(9)) }, threads: 2)
                for key in ["ate_draws", "cate_mean", "cate_draws", "cate_lower", "cate_upper", "mu_0", "mu_1"] { assertSame(want, key, try got.vector(key)) }
                assertSame(want, "ate_draws_training", try m.summaryValues().vector("ate_draws"))
                XCTAssertEqual(try m.summaryValues().scalar("num_units"), Double(r.rows))
                XCTAssertEqual(try m.summaryValues().scalar("num_treated"), z.reduce(0, +))
                sameText("\(name).\(state)", try m.summary())
            }
            let results = try fitted.summaryValues(), fit = try fitted.fitResults()
            for key in want.keys where key.hasPrefix("causal.") {
                let bare = String(key.dropFirst(7))
                assertSame(want, key, try (results[bare] == nil ? fit : results).vector(bare))
            }
            assertSame(want, "propensity", try fit.vector("propensity"))
            let effects = try fitted.tidy() // R's estimates, column by column
            assertSame(want, "causal.estimates", effects.map(\.estimate) + effects.map(\.stdError) + effects.map(\.confLow) + effects.map(\.confHigh))
            assertSame(want, "causal.num_averaged", effects.map { Double($0.n) })
            let units = try fitted.augment(treatment: z), mu0 = try fit.vector("mu_0"), mu1 = try fit.vector("mu_1")
            XCTAssertEqual(units.map(\.cate), try fit.vector("cate_mean"))
            XCTAssertEqual(units.map(\.fitted), z.indices.map { z[$0] == 1 ? mu1[$0] : mu0[$0] })
            refused("fitted in this program") { _ = try loaded.tidy() }
            refused("training rows") { _ = try loaded.augment(treatment: z) }
            XCTAssertTrue(try loaded.fitResults().isEmpty)
            if scores != nil {
                refused("propensity scores") { _ = try fitted.bcfEffects(nine) }
                refused("1 propensity scores") { _ = try fitted.bcfEffects(nine, propensity: [0.5]) }
            }
            let more = try extra(), half = scores == nil ? nil : [0.5]
            XCTAssertTrue(try StudiesTests.printed { _ = try loaded.bcfEffects(more, propensity: half, verbose: true) }.error.contains("    extra"))
            XCTAssertEqual(try StudiesTests.printed { _ = try loaded.bcfEffects(more, propensity: half) }.error, "")
        }
    }

    private func md5(_ data: Data) throws -> String {
        let file = FileManager.default.temporaryDirectory.appendingPathComponent("\(UUID().uuidString).bart")
        try data.write(to: file)
        defer { try? FileManager.default.removeItem(at: file) }
        let process = Process(), pipe = Pipe()
        process.executableURL = URL(fileURLWithPath: "/usr/bin/env")
        process.arguments = ["python3", "-c", "import hashlib, sys; print(hashlib.md5(open(sys.argv[1], 'rb').read()).hexdigest())", file.path]
        process.standardOutput = pipe
        try process.run()
        let out = pipe.fileHandleForReading.readDataToEndOfFile()
        process.waitUntilExit()
        return String(decoding: out, as: UTF8.self).trimmingCharacters(in: .newlines)
    }

    func testFilesOfEveryKind() throws {
        let mixed = try Data(contentsOf: Self.folder.appendingPathComponent("mixed.bart")), bcf = try Data(contentsOf: Self.folder.appendingPathComponent("bcf_given.bart"))
        let file = FileManager.default.temporaryDirectory.appendingPathComponent("\(UUID().uuidString).bart")
        defer { try? FileManager.default.removeItem(at: file) }
        try ExtendedModel(contentsOf: Self.folder.appendingPathComponent("mixed.bart")).bartMachineSave(to: file)
        XCTAssertEqual(try Data(contentsOf: file), mixed)
        try BcfModel(contentsOf: Self.folder.appendingPathComponent("bcf_given.bart")).bartMachineSave(to: file)
        XCTAssertEqual(try Bart.bartMachineLoad(contentsOf: file).kind.label, "bcf")
        XCTAssertEqual((30...36).map { ModelKind(rawValue: $0)?.label }, ["linear_part", "random_intercepts", "ordinal", "heteroskedastic", "bcf", "censored", "log_response"])
        XCTAssertThrowsError(try ExtendedModel(serialized: bcf))
        XCTAssertThrowsError(try BcfModel(serialized: mixed))
        XCTAssertThrowsError(try WrapperModel(serialized: bcf))
        XCTAssertThrowsError(try BartModel(serialized: mixed))
        XCTAssertThrowsError(try ExtendedModel(serialized: mixed.dropLast()))
    }

    func testRefusalsAndStopping() throws {
        let every = try all(), y = y, censored = numbers("event").map { $0 == 0 }, z = numbers("treatment")
        func extended(_ change: (inout ExtendedOptions) -> Void) throws {
            _ = try Bart.bartMachineExtended(every, .numeric(y), options: options, extendedOptions: extendedOptions(change), run: two)
        }
        refused("none of the parts") { try extended { _ in } }
        refused("x9") { try extended { $0.linearCovariates = ["x9"] } }
        refused("numbers") { try extended { $0.linearCovariates = ["g"] } }
        refused("twice") { try extended { $0.linearCovariates = ["x1", "x1"] } }
        refused("factor") { try extended { $0.randomIntercepts = "x1" } }
        refused("below y") { try extended { $0.yUpper = y.map { $0 - 1 } } }
        refused("at least one predictor") { try extended { ($0.linearCovariates, $0.randomIntercepts) = (["x1", "x2"], "g") } }
        refused("not both") { try extended { ($0.yUpper, $0.censored) = (y, censored) } }
        refused("1 values") { try extended { $0.yUpper = [1] } }
        refused("1 values") { try extended { $0.censored = [true] } }
        let ab = (0..<r.rows).map { $0 % 2 == 0 ? "a" : "b" }
        refused("every level") { _ = try Bart.bartMachineOrdinal(every, ab, labels: ["a", "b", "c"], options: options) }
        refused("not one of the labels") { _ = try Bart.bartMachineOrdinal(every, ab, labels: ["a", "c", "d"], options: options) }
        refused("needs a regression") {
            _ = try Bart.bartMachineOrdinal(every, ab, labels: ["a", "b", "c"], options: options, extendedOptions: extendedOptions { $0.censored = censored })
        }
        refused("both values") { _ = try Bart.bartMachineBcf(every, treatment: [Double](repeating: 1, count: y.count), y: y) }
        var b = BcfOptions()
        b.propensity = [0.5, 0.5]
        refused("2 propensity scores") { _ = try Bart.bartMachineBcf(every, treatment: z, y: y, bcfOptions: b) }
        let stop = RunOptions(threads: 1, progress: { _ in false })
        for call in [
            { _ = try Bart.bartMachineExtended(every, .numeric(y), options: self.options, extendedOptions: self.extendedOptions { $0.heteroskedastic = true }, run: stop) },
            { _ = try Bart.bartMachineBcf(every, treatment: z, y: y, run: stop) },
        ] as [() throws -> Void] {
            XCTAssertThrowsError(try call()) { error in
                guard case BartError.interrupted = error else { return XCTFail("\(error)") }
            }
        }
        let estimating = StudiesTests.textsOf(checksFolder.appendingPathComponent("messages.txt"))["bcf"]!.trimmingCharacters(in: .newlines) + "\n"
        for (given, verbose) in [(false, true), (true, true), (false, false)] { // a stopped fit prints first too
            let printed = try StudiesTests.printed {
                var b = BcfOptions()
                b.propensity = given ? [Double](repeating: 0.5, count: y.count) : nil
                XCTAssertThrowsError(try Bart.bartMachineBcf(every, treatment: z, y: y, bcfOptions: b, run: RunOptions(threads: 1, progress: { _ in false }, verbose: verbose)))
            }
            XCTAssertEqual(printed.out + printed.error, verbose && !given ? estimating : "")
        }
        let quiet = try StudiesTests.printed { _ = try fit("mixed", RunOptions(threads: 2)) }
        XCTAssertEqual(quiet.out + quiet.error, "")
    }

    func testTheHeldOutErrorsAreRs() throws {
        let want = try checksNumbers("extended"), x = try all()
        for name in ["mixed", "mixed_class", "ordinal", "heteroskedastic", "of_log"] {
            let test: HeldOutData
            switch name {
            case "mixed_class": test = HeldOutData(x, Array(r.columns["event"]!.reversed()))
            case "ordinal": test = HeldOutData(x, y.reversed().map { $0 <= 0.8 ? "low" : $0 <= 1.6 ? "mid" : "high" })
            default: test = HeldOutData(x, Array(numbers(name == "of_log" ? "time" : "y").reversed()))
            }
            let m = try fit(name, two), with = try m.summary(test: test)
            try sameErrors(want, "errors_\(name)", try m.summaryValues(), try m.summaryValues(test: test), try m.summary(), with)
            XCTAssertEqual(with.contains("on the scale of y"), name == "of_log")
        }
        let censored = try fit("censored", two)
        XCTAssertFalse(try censored.summary().contains("held-out error:"))
        refused("censored") { _ = try censored.summary(test: HeldOutData(x, y)) }
    }

    /// The list of summary(), glance() and the messages of a fit, against bindings/reference/checks
    func testTheSummariesAndMessagesAreRs() throws {
        let want = try checksNumbers("extended"), texts = StudiesTests.textsOf(checksFolder.appendingPathComponent("messages.txt"))
        for (name, predType) in [("mixed", "regression"), ("mixed_class", "classification"), ("censored", "regression"), ("ordinal", "ordinal"),
                                 ("heteroskedastic", "regression")] {
            var model: ExtendedModel?
            let printed = try StudiesTests.printed { model = try fit(name, RunOptions(threads: 2, verbose: true)) }
            XCTAssertEqual(printed.out.trimmingCharacters(in: .newlines), texts[name]?.trimmingCharacters(in: .newlines), name)
            XCTAssertEqual(printed.error, "")
            let quiet = try StudiesTests.printed { _ = try fit(name, RunOptions(threads: 2)) }
            XCTAssertEqual(quiet.out + quiet.error, "", name)
            let m = model!
            try sameSummary(want, "summary_\(name)", try m.summaryValues())
            let g = try m.glance()
            XCTAssertEqual(g.predType, predType)
            XCTAssertEqual(g.nobs, 80)
            if name == "mixed" { // R's plot_y_vs_yhat() of such a model
                let at = try m.predict(try all())
                let future = Intervals(lower: try at.vector("prediction_lower"), upper: try at.vector("prediction_upper"))
                let figure = try Plots.plotYVsYhat(y: y, yHat: try at.vector("mean"), ends: future, intervals: .prediction)
                XCTAssertGreaterThan(try figure.png(width: 300, height: 200).count, 1000)
            }
            if predType == "regression" {
                let normality = try m.checkAssumptionErrorNormality(), of = "normality_\(name)"
                XCTAssertNotNil(normality.figure)
                XCTAssertNil(try m.checkAssumptionErrorNormality(plot: false).figure)
                XCTAssertEqual(normality.tests.map(\.test), ["shapiro_wilk", "t_test_mean_zero"])
                XCTAssertEqual(want["\(of).n"], normality.tests.map { Double($0.n) }, name)
                assertNear(want["\(of).statistic"], normality.tests.map(\.statistic), name)
                assertNear(want["\(of).p_value"], normality.tests.map(\.pValue), name)
                let residuals = try XCTUnwrap(want["\(of).residuals"])
                XCTAssertEqual(residuals.count, normality.residuals.count)
                for (a, b) in zip(residuals, normality.residuals) { XCTAssertEqual(a, b, accuracy: 1e-12, name) }
                refused("linear part") { _ = try m.trees().checkAssumptionHomoskedasticity(training: try all()) }
            } else {
                refused("regression") { _ = try m.checkAssumptionErrorNormality() }
            }
        }
    }

    func testTheMessagesOfTheOtherAdditionsAreRs() throws {
        let texts = StudiesTests.textsOf(checksFolder.appendingPathComponent("messages.txt"))
        for name in ["interval", "ordinal_cloglog"] {
            let printed = try StudiesTests.printed { _ = try fit(name, RunOptions(threads: 2, verbose: true)) }
            XCTAssertEqual(printed.out.trimmingCharacters(in: .newlines), texts[name]?.trimmingCharacters(in: .newlines), name)
            let quiet = try StudiesTests.printed { _ = try fit(name, RunOptions(threads: 2)) }
            XCTAssertEqual(printed.error + quiet.out + quiet.error, "", name)
        }
    }

    /// tidy() where flagged units are left out of the averages, against bindings/reference/checks/causal.txt
    func testTheTidyEffectsWithoutFlaggedUnitsAreRs() throws {
        let want = try checksNumbers("causal")
        var options = BcfModel.defaultOptions, b = BcfOptions()
        (options.numTrees, options.numBurnIn, options.numSamples, options.numChains, options.seed) = (10, 50, 100, 2, 7)
        (b.numEffectTrees, b.propensity, b.overlapCut, b.excludeFlagged) = (5, numbers("x1").map { 0.3 + 0.4 * $0 }, 0.1, true)
        let model = try Bart.bartMachineBcf(try all(), treatment: numbers("treatment"), y: y, options: options, bcfOptions: b, run: two)
        for (name, level) in [("forest", 0.95), ("forest_80", 0.8)] {
            let t = try model.tidy(confLevel: level)
            XCTAssertEqual(want["\(name).estimate"], t.map(\.estimate), name)
            XCTAssertEqual(want["\(name).std.error"], t.map(\.stdError), name)
            XCTAssertEqual(want["\(name).conf.low"], t.map(\.confLow), name)
            XCTAssertEqual(want["\(name).conf.high"], t.map(\.confHigh), name)
            XCTAssertEqual(want["\(name).n"], t.map { Double($0.n) }, name)
        }
    }

    func testTheOtherSettingsReachTheEngine() throws {
        var small = BcfModel.defaultOptions, b = BcfOptions()
        (small.numTrees, small.numBurnIn, small.numSamples, small.numChains, small.seed, b.numEffectTrees) = (5, 20, 40, 1, 1, 4)
        let every = try all(), z = numbers("treatment")
        let plain = try Bart.bartMachineBcf(every, treatment: z, y: y, options: small, bcfOptions: b, run: two).summaryValues()
        b.confLevel = 0.5
        let half = try Bart.bartMachineBcf(every, treatment: z, y: y, options: small, bcfOptions: b, run: two).summaryValues()
        XCTAssertEqual(try plain.vector("ate_draws"), try half.vector("ate_draws"))
        (b.effectAlpha, b.effectBeta, b.effectK, b.overlapRule, b.overlapCut, b.excludeFlagged) = (0.5, 2, 1, .chisq, 0.5, true)
        let changed = try Bart.bartMachineBcf(every, treatment: z, y: y, options: small, bcfOptions: b, run: two)
        let other = try changed.summaryValues(), effects = try changed.tidy(confLevel: 0.5)
        XCTAssertGreaterThan(try other.scalar("num_flagged"), 0) // the ATE is then without them, and so are its draws
        assertSame(["estimates": try other.vector("estimates")], "estimates",
                   effects.map(\.estimate) + effects.map(\.stdError) + effects.map(\.confLow) + effects.map(\.confHigh)) // NaN if no unit is left to average
        XCTAssertNotEqual(try plain.vector("ate_draws"), try other.vector("ate_draws"))
        let a = try plain.matrix("estimates"), c = try half.matrix("estimates")
        XCTAssertLessThan(c[0, 3] - c[0, 2], a[0, 3] - a[0, 2]) // the 50% interval of the ATE is shorter
    }
}
