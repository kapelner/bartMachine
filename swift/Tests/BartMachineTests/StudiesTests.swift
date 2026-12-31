@testable import BartMachine
import Foundation
import XCTest

/// Messages, cross-validation, the search for the settings, counts of trees, split probabilities and the multiclass diagnostics against
/// bindings/reference/studies (make_studies_reference.R), as cpp_tests/test_studies.py checks through the C interface.
final class StudiesTests: XCTestCase {
    private static let directory = Reference.root.appendingPathComponent("studies")
    private static let kinds = ["regression", "classification"]
    private let two = RunOptions(threads: 2)
    private let verbose = RunOptions(threads: 2, verbose: true)

    /// The numbers of one file, and which of them were not compared yet.
    private final class Expected {
        let numbers: [String: [Double]]
        var left: Set<String>

        init(_ kind: String) throws {
            numbers = try numbersOf(StudiesTests.directory.appendingPathComponent("\(kind).txt"))
            left = Set(numbers.keys)
        }

        func same(_ name: String, _ values: [Double], line: UInt = #line) {
            assertSame(numbers, name, values, line: line)
            left.remove(name)
        }

        /// Every number whose name starts with the prefix.
        func all(_ prefix: String, line: UInt = #line, _ values: (String) throws -> [Double]) rethrows {
            let names = numbers.keys.filter { $0.hasPrefix(prefix) }
            XCTAssertFalse(names.isEmpty, prefix, line: line)
            for name in names { same(name, try values(String(name.dropFirst(prefix.count))), line: line) }
        }
    }

    private static let texts = textsOf(directory.appendingPathComponent("messages.txt")).mapValues { $0.trimmingCharacters(in: .newlines) }

    /// What follows every "== name" of a file of texts, each line with its end.
    static func textsOf(_ url: URL) -> [String: String] {
        var out: [String: [String]] = [:], name = ""
        let file = try! String(contentsOf: url, encoding: .utf8)
        for line in file.split(separator: "\n", omittingEmptySubsequences: false).dropLast().map(String.init) {
            if line.hasPrefix("== ") {
                name = String(line.dropFirst(3))
                out[name] = []
            } else {
                out[name]!.append(line)
            }
        }
        return out.mapValues { $0.map { $0 + "\n" }.joined() }
    }

    private func sameText(_ name: String, _ text: String, line: UInt = #line) {
        let bare = text.hasPrefix("Warning: ") ? String(text.dropFirst(9)) : text
        XCTAssertEqual(Self.texts[name], bare.trimmingCharacters(in: .newlines), name, line: line)
    }

    /// What the call prints to the standard output and to the standard error.
    static func printed(_ call: () throws -> Void) throws -> (out: String, error: String) {
        let file = FileManager.default.temporaryDirectory.appendingPathComponent("bartmachine-\(UUID().uuidString)")
        defer { [1, 2].forEach { try? FileManager.default.removeItem(at: file.appendingPathExtension("\($0)")) } }
        fflush(nil)
        let saved = [dup(1), dup(2)]
        for descriptor: Int32 in [1, 2] {
            let to = open(file.appendingPathExtension("\(descriptor)").path, O_WRONLY | O_CREAT | O_TRUNC, 0o600)
            dup2(to, descriptor)
            close(to)
        }
        defer {
            fflush(nil)
            for (i, descriptor) in saved.enumerated() {
                dup2(descriptor, Int32(i + 1))
                close(descriptor)
            }
        }
        try call()
        fflush(nil)
        return (try String(contentsOf: file.appendingPathExtension("1"), encoding: .utf8), try String(contentsOf: file.appendingPathExtension("2"), encoding: .utf8))
    }

    private func printed(_ call: () throws -> Void) throws -> (out: String, error: String) { try Self.printed(call) }

    /// The settings, the chosen one and then the messages of a fit with it.
    private func cvText(_ r: Reference, _ cv: CvOptions, _ name: String, extendedOptions: ExtendedOptions? = nil) throws {
        var best = r.options
        let text = try printed {
            let stats = try Bart.bartMachineClassesCV(r.data, r.response, options: r.options, extendedOptions: extendedOptions, cvOptions: cv, run: verbose).cvStats
            best = try best.withBest(stats, regression: r.response.classLabels == nil)
            XCTAssertEqual(best.numTrees, Int(try stats.vector("num_trees")[0]))
        }.out
        let fit = try printed { _ = try Bart.bartMachine(r.data, r.response, options: best, run: verbose) }.out
        XCTAssertTrue(text.hasSuffix(fit), text)
        sameText(name, String(text.dropLast(fit.count)))
    }

    private func refused(_ part: String, line: UInt = #line, _ call: () throws -> Void) {
        XCTAssertThrowsError(try call(), part, line: line) { error in
            guard case BartError.invalidArgument(let message) = error else { return XCTFail("\(error)", line: line) }
            XCTAssertTrue(message.contains(part), message, line: line)
        }
    }

    private func interrupted(line: UInt = #line, _ call: () throws -> Void) {
        XCTAssertThrowsError(try call(), line: line) { error in
            guard case BartError.interrupted = error else { return XCTFail("\(error)", line: line) }
        }
    }

    private func rows(_ r: Reference, _ n: Int) throws -> DataTable {
        var t = DataTable()
        try t.append("x1", numbers: Array(Reference.numbers(r.raw["x1"]!).prefix(n)))
        try t.append("x2", numbers: Array(Reference.numbers(r.raw["x2"]!).prefix(n)))
        try t.append("group", factor: r.raw["group"]!.prefix(n).map { $0.isEmpty ? nil : $0 })
        return t
    }

    private func fromOne(_ folds: [Int]) -> [Double] { folds.map { Double($0 + 1) } }

    private func kFold(_ cv: CrossValidation, _ name: String) -> [Double] {
        switch name {
        case "y_hat": return cv.predictions.values
        case "folds": return fromOne(cv.folds)
        case "L1_err": return cv.l1Err!
        case "L2_err": return cv.l2Err!
        case "rmse": return cv.rmse!
        case "PseudoRsq": return cv.pseudoRsq!
        case "confusion_matrix": return cv.confusionMatrix![0].values.values
        case "misclassification_error": return cv.misclassificationError!
        case "brier_score": return cv.brierScore!
        case "log_loss": return cv.logLoss!
        case "log_density": return cv.logDensity!
        case "pointwise_log_density": return cv.pointwiseLogDensity!.values
        default: fatalError(name)
        }
    }

    private func ofFit<M>(_ fit: CvFit<M>, _ prediction: [Double], _ name: String) throws -> [Double] {
        if name == "prediction" { return prediction }
        if name == "folds" { return fromOne(fit.folds) }
        return name.hasPrefix("trial_") ? try fit.cvTrials!.vector(String(name.dropFirst(6))) : try fit.cvStats.vector(name)
    }

    private func grid(_ regression: Bool, more: Bool = false, _ change: (inout CvOptions) -> Void = { _ in }) -> CvOptions {
        var cv = CvOptions()
        (cv.numTreesCvs, cv.kCvs, cv.kFolds) = ([5, 10], [2, 3], 3)
        if regression { cv.nuQCvs = [(nu: 3, q: 0.9), (nu: 10, q: 0.75)] }
        if more { (cv.alphaCvs, cv.numCutsCvs) = ([0.95, 0.5], [0, 20]) }
        change(&cv)
        return cv
    }

    private func forest(all: Bool = false, prior: Double = 1.5) -> ExtendedOptions {
        var e = ExtendedOptions()
        (e.heteroskedastic, e.numVarianceTrees, e.variancePriorSd) = (all, 5, prior)
        return e
    }

    /// The log density as the loss, and heteroskedastic models
    private func noiseIsRs(_ r: Reference, _ expected: Expected, _ first: DataTable) throws {
        let cases: [(name: String, parts: ExtendedOptions?, cvOptions: CvOptions)] = [
            ("cv_density", nil, grid(true) { $0.lossFunction = .logDensity }),
            ("density_bayesopt", nil, grid(true) { ($0.lossFunction, $0.search, $0.searchBudget) = (.logDensity, .bayesopt, 6) }),
            ("cv_hetero", forest(), grid(true) { $0.heteroskedasticCvs = [false, true] }),
            ("hetero_random", forest(), grid(true) {
                ($0.heteroskedasticCvs, $0.search, $0.searchBudget, $0.lossFunction) = ([false, true], .random, 2, .rmse)
            }),
            ("cv_hetero_prior", forest(prior: 0.5), grid(true) { $0.heteroskedasticCvs = [false, true] }),
            ("cv_all_hetero", forest(all: true), grid(true)),
        ]
        for (name, parts, cvOptions) in cases {
            let fit = try Bart.bartMachineClassesCV(r.data, r.response, options: r.options, extendedOptions: parts, cvOptions: cvOptions, run: two)
            let heteroskedastic = name == "cv_all_hetero" || fit.cvStats["heteroskedastic"]?.values[0] == 1
            let prediction: [Double]
            switch fit.model {
            case .bart(let model):
                XCTAssertFalse(heteroskedastic, name)
                prediction = try model.predict(first)
            case .extended(let model):
                XCTAssertTrue(heteroskedastic && model.isHeteroskedastic, name)
                prediction = try model.predict(first).vector("mean")
            default: return XCTFail(name)
            }
            try expected.all("\(name).") { try ofFit(fit, prediction, $0) }
        }
        for (name, parts) in [("k_fold_density", nil), ("k_fold_hetero", forest(all: true)),
                              ("k_fold_hetero_prior", forest(all: true, prior: 0.5))] as [(String, ExtendedOptions?)] {
            let cv = try Bart.kFoldCv(r.data, r.response, options: r.options, extendedOptions: parts, grid: Grid(k: [2]), lossFunction: .logDensity, run: two)
            expected.all("\(name).") { kFold(cv, $0) }
            XCTAssertEqual(cv.oosError, cv.logDensity!.map { -$0 })
        }
        let cv = try Bart.kFoldCv(r.data, r.response, options: r.options, grid: Grid(k: [2]), kFolds: 2, lossFunction: .rmse, run: two)
        XCTAssertTrue(cv.logDensity == nil && cv.pointwiseLogDensity == nil)
    }

    func testTheStudiesAreRs() throws {
        for kind in Self.kinds {
            let r = try Reference(kind), expected = try Expected(kind), regression = kind == "regression"
            let first = try rows(r, 9), one = Grid(k: [2])
            for threads in [1, 3] {
                let cv = try Bart.kFoldCv(r.data, r.response, options: r.options, grid: one, run: RunOptions(threads: threads))
                expected.all("k_fold.") { kFold(cv, $0) }
                XCTAssertEqual(cv.best, 0)
                XCTAssertEqual(cv.oosError, regression ? cv.rmse : cv.brierScore)
                XCTAssertEqual(cv.errors, cv.oosError)
                XCTAssertEqual(cv.confusionMatrix == nil, regression)
                XCTAssertEqual(cv.l1Err == nil && cv.rmse == nil, !regression)
            }
            var noChains = r.options
            noChains.numChains = 0
            let oneChain = try Bart.kFoldCv(r.data, r.response, options: noChains, grid: one, run: two)
            expected.all("k_fold_one_chain.") { kFold(oneChain, $0) }
            let given = try Bart.kFoldCv(r.data, r.response, options: r.options, grid: one, foldsVec: oneChain.folds, lossFunction: .misclassification, run: two)
            XCTAssertEqual(given.predictions.values, expected.numbers["k_fold.y_hat"])
            if !regression {
                XCTAssertEqual(given.oosError[0], given.misclassificationError![0], accuracy: 5e-4)
                XCTAssertEqual(given.confusionMatrix![0].classes, ["1", "0"])
                let log = try Bart.kFoldCv(r.data, r.response, options: r.options, grid: Grid(k: [1, 2, 5]), lossFunction: .log, probRuleClass: 0.7, run: two)
                XCTAssertEqual(log.oosError, log.logLoss)
                XCTAssertEqual(log.confusionMatrix!.count, 3)
                XCTAssertEqual(log.logLoss![log.best], log.logLoss!.min())
            }

            let cases = [
                "cv": grid(regression), "cv_more": grid(regression, more: true) { ($0.cvChainShare, $0.lossFunction) = (0.5, regression ? .brier : .log) },
                "random": grid(regression) { ($0.search, $0.searchBudget) = (.random, 6) },
                "halving": grid(regression) { ($0.search, $0.searchBudget) = (.halving, 6) },
                "bayesopt": grid(regression) { ($0.search, $0.searchBudget) = (.bayesopt, 6) },
                "cv_flags": grid(regression) { ($0.sampleKCvs, $0.sparseCvs) = ([false, true], [true, false]) },
                "flags_random": grid(regression) {
                    ($0.sampleKCvs, $0.sparseCvs, $0.search, $0.searchBudget) = ([false, true], [true, false], .random, 2)
                },
            ]
            for (name, cvOptions) in cases {
                var shares: [Double] = []
                let fit = try Bart.bartMachineCV(r.data, r.response, options: r.options, cvOptions: cvOptions,
                                              run: RunOptions(threads: 2, progress: { shares.append($0); return true }))
                let prediction = try fit.model.predict(first, threads: 2)
                try expected.all("\(name).") { try ofFit(fit, prediction, $0) }
                XCTAssertEqual(fit.cvTrials == nil, name.hasPrefix("cv"))
                XCTAssertEqual(fit.model.classLabels, r.response.classLabels)
                XCTAssertFalse(shares.isEmpty)
                XCTAssertEqual(shares, shares.sorted())
                XCTAssertTrue(shares.first! >= 0 && shares.last! <= 1)
            }

            if regression { try noiseIsRs(r, expected, first) }

            let plain = try Bart.varSelectionByPermute(r.data, r.response, options: r.options, numReplicates: 2, numPermutations: 39, numTrees: 10, run: two)
            var chosen: [Double] = []
            for rule in [plain.local, plain.globalMax, plain.globalSe] {
                for name in plain.featureNames { chosen.append(rule.contains(name) ? 1 : 0) }
            }
            expected.same("select.inclusion", plain.inclusion)
            expected.same("select.chosen", chosen)
            expected.same("select.local_cutoffs", plain.localCutoffs)
            expected.same("select.global_max_cutoff", [plain.globalMaxCutoff])
            expected.same("select.global_se_cutoffs", plain.globalSeCutoffs)

            let selection = try Bart.varSelectionByPermuteCv(r.data, r.response, options: r.options, kFolds: 3, numReplicates: 2, numPermutations: 39,
                                                       numTrees: 10, numTreesFinal: 10, run: two)
            expected.same("selection.error_by_method", selection.errorByMethod.values)
            expected.same("selection.best_method", [Double(["local", "global_max", "global_se"].firstIndex(of: selection.bestMethod.rawValue)!)])
            expected.same("selection.important_vars_cv", selection.importantVars.map { Double(selection.featureNames.firstIndex(of: $0)!) })
            XCTAssertEqual(Set(selection.chosen[selection.bestMethod]!), Set(selection.importantVars))
            XCTAssertEqual(selection.inclusion.count, selection.featureNames.count)
            let again = try Bart.varSelectionByPermuteCv(r.data, r.response, options: r.options, foldsVec: selection.folds, numReplicates: 2,
                                                   numPermutations: 39, numTrees: 10, numTreesFinal: 10, run: two)
            XCTAssertEqual(again.errorByMethod, selection.errorByMethod)

            let model = try r.fit(threads: 2), counts = try model.getVarCountsOverChain(type: .trees)
            expected.same("tree_counts", model.featureNames.indices.flatMap { j in counts.map { Double($0[j]) } })
            expected.same("tree_shares", try model.getVarPropsOverChain(type: .trees))
            expected.same("split_shares", try model.getVarPropsOverChain())
            expected.same("split_probs", try model.splitProbabilities())
            expected.same("split_concentrations", try model.splitConcentrations().values)
            let y = r.response.values
            if regression {
                let weights = try model.getProjectionWeights(training: r.data, y: y, newData: first, threads: 2).values, want = expected.numbers["scaled_weights"]!
                XCTAssertEqual(weights.count, want.count)
                XCTAssertTrue(zip(want, weights).allSatisfy { abs($0 - $1) <= 1e-10 * abs($0) })
                expected.left.remove("scaled_weights")
                XCTAssertEqual(try model.getProjectionWeights(training: r.data, y: y).rowCount, r.data.rowCount)
                refused("3 values") { _ = try model.getProjectionWeights(training: r.data, y: [1, 2, 3]) }
            } else {
                refused("regression") { _ = try model.getProjectionWeights(training: r.data, y: y, newData: first) }
            }

            var three = DataTable()
            try three.append("x1", numbers: Array(Reference.numbers(r.raw["x1"]!).prefix(3)))
            try three.append("x2", numbers: Array(Reference.numbers(r.raw["x2"]!).prefix(3)))
            try three.append("extra", numbers: [1.0, 2, 3])
            try three.append("group", factor: ["violet", "blue", "red"])
            let calls: [() throws -> Void] = [
                { _ = try model.predict(three, verbose: true) }, { _ = try model.bartMachineGetPosterior(three, verbose: true) },
                { _ = try model.calcCredibleIntervals(three, verbose: true) },
                { if regression { _ = try model.calcPredictionIntervals(three, verbose: true) } else { _ = try model.predictClass(three, verbose: true) } },
            ]
            for call in calls {
                let text = try printed(call)
                XCTAssertEqual(text.out, "")
                XCTAssertTrue(text.error.hasPrefix("Warning: "))
                sameText("\(kind).new_data", text.error)
            }
            for quiet in [try printed { _ = try model.predict(three) }, try printed { _ = try model.predict(first, verbose: true) }] {
                XCTAssertEqual(quiet.out + quiet.error, "")
            }

            let loaded = try BartModel(serialized: try model.serialized())
            refused("loaded") { _ = try loaded.splitProbabilities() }
            refused("loaded") { _ = try loaded.splitConcentrations() }
            XCTAssertEqual(try loaded.getVarCountsOverChain(type: .trees), counts)
            var withoutSparse = r.options
            withoutSparse.sparse = false
            let uniform = try Bart.bartMachine(r.data, r.response, options: withoutSparse, run: two)
            refused("sparse") { _ = try uniform.splitProbabilities() }
            XCTAssertEqual(expected.left, [])
        }
    }

    func testTheMessagesAreRs() throws {
        for kind in Self.kinds {
            let r = try Reference(kind), regression = kind == "regression"
            let text = try printed { _ = try Bart.bartMachine(r.data, r.response, options: r.options, run: verbose) }
            sameText("\(kind).fit", text.out)
            XCTAssertEqual(text.error, "")
            var all = r.options
            (all.numTrees, all.dispersedStarts, all.thin, all.numCuts) = (7, true, 2, 20)
            if regression { all.sigSqEst = 2 }
            sameText("\(kind).fit_all", try printed { _ = try Bart.bartMachineClasses(r.data, r.response, options: all, run: verbose) }.out)
            try cvText(r, grid(regression), "\(kind).cv")
            let random = grid(regression, more: true) { ($0.search, $0.searchBudget) = (.random, 3) }
            try cvText(r, random, "\(kind).cv_random")
            try cvText(r, grid(regression) { ($0.sampleKCvs, $0.sparseCvs) = ([false, true], [true, false]) }, "\(kind).cv_flags")
            let flags = grid(regression) { ($0.sampleKCvs, $0.sparseCvs, $0.numCutsCvs, $0.search) = ([false, true], [true, false], [0, 20], .random) }
            try cvText(r, flags, "\(kind).flags_random")
            if regression {
                try cvText(r, grid(true) { $0.heteroskedasticCvs = [false, true] }, "\(kind).cv_hetero", extendedOptions: forest())
                let random = grid(true) { ($0.heteroskedasticCvs, $0.numCutsCvs, $0.search, $0.lossFunction) = ([false, true], [0, 20], .random, .rmse) }
                try cvText(r, random, "\(kind).hetero_random", extendedOptions: forest())
            }
            let quiet = try printed {
                _ = try Bart.bartMachine(r.data, r.response, options: r.options, run: two)
                _ = try Bart.bartMachineCV(r.data, r.response, options: r.options, cvOptions: grid(regression), run: two)
            }
            XCTAssertEqual(quiet.out + quiet.error, "")
            if regression {
                var few = r.options
                few.numTrees = 5
                let four = try rows(r, 4), y = Response.numeric(Array(r.response.values.prefix(4)))
                sameText("few_rows.fit", try printed { _ = try Bart.bartMachine(four, y, options: few, run: verbose) }.out)
                func select(_ numPermutations: Int, _ alpha: Double, _ run: RunOptions) throws -> String {
                    try printed {
                        _ = try Bart.varSelectionByPermute(r.data, r.response, options: r.options, numReplicates: 1, numPermutations: numPermutations, numTrees: 5,
                                                     alpha: alpha, run: run)
                    }.error
                }
                sameText("permutations.10_0.05", try select(10, 0.05, verbose))
                sameText("permutations.100_0.001", try select(100, 0.001, verbose))
                XCTAssertEqual(try select(10, 0.05, two), "")
                XCTAssertEqual(try select(19, 0.05, verbose), "")
                sameText("permutations.5_0", try printed {
                    _ = try Bart.varSelectionByPermuteCv(r.data, r.response, options: r.options, kFolds: 2, numReplicates: 1, numPermutations: 5, numTrees: 5,
                                                   alpha: 0, numTreesFinal: 5, run: verbose)
                }.error)
            } else {
                let named = try Response.classes(r.response.values.map { $0 == 1 ? "yes" : "no" })
                let labels = try printed { _ = try Bart.bartMachine(r.data, named, options: r.options, run: verbose) }.out
                XCTAssertTrue(labels.contains("where \"yes\" is considered the target level"), labels)
            }
        }
    }

    private func zebra(extra: Bool = true) throws -> DataTable {
        var t = DataTable()
        try t.append("x1", numbers: [0.0])
        try t.append("x2", numbers: [0.0])
        try t.append("g", factor: ["zebra"])
        if extra { try t.append("extra", numbers: [0.0]) }
        return t
    }

    func testTheMulticlassStudiesAreRs() throws {
        let r = MulticlassTests.r, expected = try Expected("multiclass")
        let data = try r.table(0..<r.rows), first = try r.table(0..<9), y = try Response.classes(r.columns["y"]!)
        for method in MulticlassTests.methods {
            var m = MulticlassOptions()
            if method == "sequential" { (m.multiclassMethod, m.classOrder) = (.sequential, ["lo", "mid", "hi"]) }
            if method == "probit" { (m.multiclassMethod, m.referenceClass) = (.probit, "lo") }
            let model = try Bart.bartMachineMulticlass(data, y, options: r.options, multiclassOptions: m, run: two)
            let d = try model.bartMachineConvergenceDiagnostics(training: data, numRows: 4, threads: 2)
            try expected.all("convergence_\(method).") { name in
                name == "row" ? try d.values.vector(name).map { $0 + 1 } : try d.values.vector(name)
            }
            sameText("multiclass.convergence_\(method)", d.text)
            XCTAssertEqual(try d.values.vector("class").count, try d.values.vector("rhat").count)
            XCTAssertEqual(try d.values.vector("class").last, 2)
            XCTAssertFalse(try model.bartMachineConvergenceDiagnostics().values.vector("quantity").contains(4))
            let quiet = try printed { _ = try model.predict(data, threads: 2, verbose: true) }
            XCTAssertEqual(quiet.out + quiet.error, "")
            let loaded = try MulticlassModel(serialized: try model.serialized())
            refused("no record") { _ = try loaded.bartMachineConvergenceDiagnostics(training: data) }
        }
        var cv = CvOptions()
        (cv.numTreesCvs, cv.kCvs, cv.kFolds) = ([5, 10], [1, 2], 3)
        for threads in [1, 3] {
            let fit = try Bart.bartMachineClassesCV(data, y, options: r.options, cvOptions: cv, run: RunOptions(threads: threads))
            guard case .multiclass(let model) = fit.model else { return XCTFail("not a multiclass model") }
            let prediction = try model.predict(first).values
            try expected.all("cv.") { try ofFit(fit, prediction, $0) }
            XCTAssertNil(fit.cvTrials)
            let extra = try zebra()
            let calls: [() throws -> Void] = [
                { _ = try model.predict(extra, verbose: true) }, { _ = try model.bartMachineGetPosterior(extra, verbose: true) },
                { _ = try model.calcCredibleIntervals(extra, verbose: true) }, { _ = try model.predictClass(extra, verbose: true) },
            ]
            for call in calls { XCTAssertTrue(try printed(call).error.contains("extra, g_zebra")) }
        }
        XCTAssertEqual(expected.left, [])
        let chosen = try printed { _ = try Bart.bartMachineClasses(data, y, options: r.options, run: verbose) }.out
        sameText("multiclass.fit", chosen)
        let text = try printed { _ = try Bart.bartMachineMulticlassCV(data, y, options: r.options, cvOptions: cv, run: verbose) }.out
        XCTAssertTrue(text.hasSuffix(chosen), text)
        sameText("multiclass.cv", String(text.dropLast(chosen.count)))
        var random = CvOptions()
        random.search = .random
        refused("grid") { _ = try Bart.bartMachineClassesCV(data, y, options: r.options, cvOptions: random) }
        refused("3 classes") { _ = try Bart.bartMachineCV(data, y, options: r.options, cvOptions: cv) }
        refused("3 classes") { _ = try Bart.kFoldCv(data, y, options: r.options, grid: Grid(k: [2])) }
    }

    func testWrappersWarnOfNewData() throws {
        func model(_ kind: String) throws -> WrapperModel {
            try WrapperModel(contentsOf: Reference.root.appendingPathComponent("wrappers/\(kind).bart"))
        }
        let extra = try zebra(), hurdle = try model("hurdle"), survival = try model("survival"), causal = try model("causal"), recurrent = try model("recurrent")
        let calls: [() throws -> Void] = [
            { _ = try hurdle.predictHurdle(extra, seed: 1, verbose: true) }, { _ = try survival.predictSurvival(extra, verbose: true) },
            { _ = try causal.predictCausal(extra, verbose: true) }, { _ = try recurrent.predictRecurrent(extra, eventTimes: [[]], endTime: [1], verbose: true) },
        ]
        for call in calls { XCTAssertTrue(try printed(call).error.contains("extra, g_zebra")) }
        XCTAssertEqual(try printed { _ = try survival.bartMachineHazardRatio(extra, extra, verbose: true) }.error.components(separatedBy: "Warning: ").count, 3)
        XCTAssertEqual(try printed { _ = try hurdle.predictHurdle(extra, seed: 1) }.error, "")
    }

    func testRefusalsAndStopping() throws {
        let r = try Reference("regression"), c = try Reference("classification")
        func fit(_ cv: CvOptions, _ run: RunOptions = RunOptions(threads: 2)) throws -> CvFit<SavedModel> {
            try Bart.bartMachineClassesCV(r.data, r.response, options: r.options, cvOptions: cv, run: run)
        }
        func options(_ change: (inout CvOptions) -> Void) -> CvOptions {
            var cv = CvOptions()
            change(&cv)
            return cv
        }
        refused("search_budget") { _ = try fit(options { $0.searchBudget = 3 }) }
        refused("num_folds") { _ = try fit(options { $0.kFolds = 1 }) }
        refused("k_cvs") { _ = try fit(options { $0.kCvs = [] }) }
        refused("one fold per row") { _ = try fit(options { $0.foldsVec = [0, 1] }) }
        refused("regression only") {
            _ = try Bart.bartMachineClassesCV(c.data, c.response, options: c.options, cvOptions: options { $0.nuQCvs = [(nu: 3, q: 0.9)] })
        }
        refused("num_folds") { _ = try Bart.varSelectionByPermuteCv(r.data, r.response, options: r.options, kFolds: 1) }
        refused("for ordinal responses") { _ = try fit(options { $0.lossFunction = .rankedProbability }) }
        let compared = options { $0.heteroskedasticCvs = [false, true] }, all = forest(all: true)
        refused("not both") { _ = try Bart.bartMachineClassesCV(r.data, r.response, options: r.options, extendedOptions: all, cvOptions: compared) }
        refused("none of them twice") { _ = try fit(options { $0.heteroskedasticCvs = [true, true] }) }
        refused("bartMachineClassesCV") { _ = try Bart.bartMachineCV(r.data, r.response, options: r.options, cvOptions: compared) }
        refused("bartMachineClassesCV") { _ = try Bart.bartMachineExtendedCV(r.data, r.response, options: r.options, cvOptions: compared) }
        for loss in [CvOptions.Loss.rmse, .logDensity] {
            refused("for regression") { _ = try Bart.bartMachineCV(c.data, c.response, options: c.options, cvOptions: options { $0.lossFunction = loss }) }
            refused("for regression") { _ = try Bart.kFoldCv(c.data, c.response, options: c.options, grid: Grid(k: [2]), lossFunction: loss) }
        }
        refused("for regression") { _ = try Bart.bartMachineClassesCV(c.data, c.response, options: c.options, cvOptions: compared) }
        refused("for regression") { _ = try Bart.bartMachineClassesCV(c.data, c.response, options: c.options, extendedOptions: all) }
        refused("for regression") { _ = try Bart.kFoldCv(c.data, c.response, options: c.options, extendedOptions: all, grid: Grid(k: [2])) }
        let small = grid(true)
        var shares: [Double] = []
        interrupted { _ = try fit(small, RunOptions(threads: 1, progress: { shares.append($0); return $0 < 0.3 })) }
        XCTAssertFalse(shares.isEmpty)
        XCTAssertLessThan(shares.last ?? 1, 1)
        let stop = RunOptions(threads: 1, progress: { _ in false })
        interrupted { _ = try Bart.varSelectionByPermuteCv(r.data, r.response, options: r.options, run: stop) }
        let m = MulticlassTests.r
        interrupted { _ = try Bart.bartMachineMulticlassCV(try m.table(0..<m.rows), try Response.classes(m.columns["y"]!), options: m.options, run: stop) }
        // the folds that a cross-validation drew, given
        let drawn = try fit(small)
        let given = try fit(grid(true) { $0.foldsVec = drawn.folds })
        XCTAssertEqual(given.folds, drawn.folds)
        XCTAssertEqual(try given.cvStats.vector("oos_error"), try drawn.cvStats.vector("oos_error"))
    }
}
