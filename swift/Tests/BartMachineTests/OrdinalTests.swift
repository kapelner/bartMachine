@testable import BartMachine
import Foundation
import XCTest

/// What is done with many models of an ordinal response, and the partial dependence of one, against bindings/reference/ordinal (what R gives, make_ordinal_reference.R):
/// every number with ==, whatever the number of threads.
final class OrdinalTests: XCTestCase {
    private static let folder = Reference.root.appendingPathComponent("ordinal")
    private static let r = try! WrapperReference("wrappers")
    private let labels = ["low", "mid", "high"]
    private let two = RunOptions(threads: 2)

    private var y: [Double] { Self.r.numbers("y", 0..<Self.r.rows) }
    private var response: [String] { y.map { $0 <= 0.8 ? "low" : $0 <= 1.6 ? "mid" : "high" } }
    private var options: BartOptions {
        var o = BartOptions()
        (o.numTrees, o.numBurnIn, o.numSamples, o.numChains, o.seed) = (10, 50, 100, 2, 7)
        return o
    }

    private func first(_ n: Int) throws -> DataTable {
        var t = DataTable()
        try t.append("x1", numbers: Self.r.numbers("x1", 0..<n))
        try t.append("x2", numbers: Self.r.numbers("x2", 0..<n))
        try t.append("g", factor: Array(Self.r.columns["g"]!.prefix(n)))
        return t
    }

    private func additions(_ name: String) -> ExtendedOptions {
        var e = ExtendedOptions()
        if name == "mixed" { (e.linearCovariates, e.randomIntercepts) = (["x2"], "g") }
        if name == "cloglog" { e.ordinalLink = .cloglog }
        return e
    }

    /// The settings of the reference cv, cv_more, random, halving, bayesopt or cv_random (that of the messages).
    private func tuning(_ name: String, _ what: String) -> CvOptions {
        var cv = CvOptions()
        (cv.numTreesCvs, cv.kFolds) = ([5, 10], 3)
        if name != "cloglog" { cv.kCvs = [1, 2] }
        if what == "cv_more" || what == "cv_random" { (cv.alphaCvs, cv.numCutsCvs) = ([0.95, 0.5], [0, 20]) }
        switch what {
        case "cv_more": (cv.cvChainShare, cv.lossFunction) = (0.5, .log)
        case "cv_random": (cv.search, cv.searchBudget) = (.random, 3)
        case "cv_flags": (cv.sparseCvs, cv.sampleKCvs) = ([true, false], name == "cloglog" ? nil : [false, true])
        case "random": (cv.search, cv.searchBudget) = (.random, 4)
        case "halving": (cv.search, cv.searchBudget) = (.halving, 4)
        case "bayesopt": (cv.search, cv.searchBudget) = (.bayesopt, 4)
        default: break
        }
        return cv
    }

    private func refused(_ part: String, line: UInt = #line, _ call: () throws -> Void) {
        XCTAssertThrowsError(try call(), part, line: line) { error in
            guard case BartError.invalidArgument(let message) = error else { return XCTFail("\(error)", line: line) }
            XCTAssertTrue(message.contains(part), message, line: line)
        }
    }

    func testPlain() throws { try check("plain") }
    func testMixed() throws { try check("mixed") }
    func testCloglog() throws { try check("cloglog") }

    private func check(_ name: String) throws {
        let want = try numbersOf(Self.folder.appendingPathComponent("\(name).txt"))
        var compared = Set<String>()
        func same(_ what: String, _ got: [Double], line: UInt = #line) {
            let expected = want[what] ?? []
            XCTAssertEqual(expected.count, got.count, what, line: line)
            let other = zip(expected, got).first { $0 != $1 && !($0.isNaN && $1.isNaN) }
            XCTAssertNil(other, "\(what): \(String(describing: other))", line: line)
            compared.insert(what)
        }
        let x = try first(Self.r.rows), response = response, e = additions(name)

        for threads in [1, 2] {
            let r = try Bart.kFoldCv(x, response, labels: labels, options: options, extendedOptions: e, kFolds: 3, run: RunOptions(threads: threads))
            same("k_fold.phat", r.probabilities[0].values)
            same("k_fold.y_hat", r.predictions.values)
            same("k_fold.folds", r.folds.map { Double($0 + 1) })
            same("k_fold.confusion_matrix", r.confusionMatrix[0].values.values)
            same("k_fold.misclassification_error", r.misclassificationError)
            same("k_fold.ranked_probability_score", r.rankedProbabilityScore)
            same("k_fold.brier_score", r.brierScore)
            same("k_fold.log_loss", r.logLoss)
            XCTAssertEqual(r.oosError, r.rankedProbabilityScore)
            XCTAssertEqual(r.best, 0)
        }
        let r = try Bart.kFoldCv(x, response, labels: labels, options: options, extendedOptions: e, grid: Grid(numTrees: [5, 10]), kFolds: 3, lossFunction: .log, run: two)
        same("k_fold.phat", r.probabilities[1].values)
        XCTAssertEqual(r.oosError, r.logLoss)

        for what in ["cv", "cv_more", "random", "halving", "bayesopt", "cv_flags"] {
            let fit = try Bart.bartMachineCV(x, response, labels: labels, options: options, extendedOptions: e, cvOptions: tuning(name, what), run: two)
            XCTAssertEqual(fit.model.kind, .ordinal)
            same("\(what).prediction", try fit.model.predict(try first(9), threads: 2).vector("class_probs"))
            same("\(what).folds", fit.folds.map { Double($0 + 1) })
            for (prefix, results) in [("\(what).", fit.cvStats), ("\(what).trial_", fit.cvTrials ?? Results(arrays: []))] {
                for array in results.arrays where want[prefix + array.name] != nil { same(prefix + array.name, array.values) }
            }
            XCTAssertEqual(fit.cvTrials == nil, what.hasPrefix("cv"))
        }
        let texts = StudiesTests.textsOf(Self.folder.appendingPathComponent("messages.txt"))
        for what in ["cv", "cv_random", "cv_flags"] {
            let said = try StudiesTests.printed {
                _ = try Bart.bartMachineCV(x, response, labels: labels, options: options, extendedOptions: e, cvOptions: tuning(name, what),
                                           run: RunOptions(threads: 2, verbose: true))
            }
            let lines = said.out.components(separatedBy: "\n").filter { $0.hasPrefix("  bartMachine CV") }
            XCTAssertEqual(texts["\(name).\(what)"]?.trimmingCharacters(in: .newlines), lines.joined(separator: "\n"))
        }

        var tests: [(String, [String], Int, Double)] = [("x1", ["x1"], 5, .nan), ("all", [], 5, .nan), ("stop", name == "mixed" ? ["x1"] : ["x1", "x2"], 19, 0.15)]
        if name == "mixed" { tests += [("linear", ["x2"], 5, .nan), ("groups", ["g"], 5, .nan)] }
        for (what, covariates, numPermutations, stopAlpha) in tests {
            for threads in [1, 2] {
                let t = try Bart.covImportanceTest(x, response, labels: labels, options: options, extendedOptions: e, covariates: covariates,
                                                   numPermutations: numPermutations, stopAlpha: stopAlpha, run: RunOptions(threads: threads))
                same("test_\(what).fit", [t.fit])
                same("test_\(what).permuted_fits", t.permutedFits)
                same("test_\(what).p_value", [t.pValue])
                _ = try Plots.covImportanceTestOrdinal(t)
            }
        }

        let model = try Bart.bartMachineOrdinal(x, response, labels: labels, options: options, extendedOptions: e, run: two)
        for (what, j) in [("pd", "x1")] + (name == "mixed" ? [("pd_linear", "x2")] : []) {
            let pd = try model.pdPlot(x, j: j, values: want["\(what).values"]!, threads: 2)
            same("\(what).values", pd.values)
            same("\(what).averages", labels.flatMap { pd.averages[$0]!.values })
            same("\(what).latent", pd.latent.values)
            XCTAssertNotNil(pd.figure)
            XCTAssertNil(try model.pdPlot(x, j: j, values: [0.5], plot: false).figure)
        }
        refused("no feature") { _ = try model.pdPlot(x, j: "g", values: [0.5]) }

        let features = name == "mixed" ? ["x1"] : ["x1", "x2", "g_a", "g_b", "g_c"]
        for (what, type) in [("inclusion", CountType.splits), ("inclusion_trees", .trees)] {
            let r = try Bart.investigateVarImportance(x, response, labels: labels, options: options, extendedOptions: e, numReplicates: 3, numTrees: 5, type: type, run: two)
            XCTAssertEqual(r.featureNames, features)
            same(what, r.inclusion.values)
        }
        let pairs = try Bart.interactionInvestigator(x, response, labels: labels, options: options, extendedOptions: e, numReplicates: 3, numTrees: 5, run: two)
        same("interactions.mean", pairs.mean.values)
        same("interactions.sd", pairs.sd.values)
        let s = try Bart.varSelectionByPermute(x, response, labels: labels, options: options, extendedOptions: e, numReplicates: 2, numPermutations: 19, numTrees: 5, run: two)
        same("select.inclusion", s.inclusion)
        same("select.chosen", [s.local, s.globalMax, s.globalSe].flatMap { rule in features.map { rule.contains($0) ? 1 : 0 } })
        let cv = try Bart.varSelectionByPermuteCv(x, response, labels: labels, options: options, extendedOptions: e, kFolds: 3, numReplicates: 2, numPermutations: 19,
                                                  numTrees: 5, numTreesFinal: 10, run: two)
        same("selection.error_by_method", cv.errorByMethod.values)
        same("selection.best_method", [Double(SelectionRule.allCases.firstIndex(of: cv.bestMethod)!)])
        same("selection.important_vars_cv", cv.importantVars.map { Double(features.firstIndex(of: $0)!) })
        XCTAssertEqual(Set(want.keys).subtracting(compared), [], "not compared")
    }

    func testErrorsAndStopping() throws {
        var o = options
        (o.numTrees, o.numBurnIn, o.numSamples, o.numChains) = (5, 5, 10, 1)
        let x = try first(Self.r.rows), response = response
        refused("nu and q") { _ = try Bart.kFoldCv(x, response, labels: labels, options: o, grid: Grid(nu: [3])) }
        refused("not one of the labels") { _ = try Bart.kFoldCv(x, response, labels: ["low", "mid", "top"], options: o) }
        refused("rows") { _ = try Bart.kFoldCv(x, Array(response.dropFirst()), labels: labels, options: o) }
        var cv = CvOptions()
        cv.kCvs = [1, 2]
        refused("k has no effect") { _ = try Bart.bartMachineCV(x, response, labels: labels, options: o, extendedOptions: additions("cloglog"), cvOptions: cv) }
        let twoClasses = try Response.classes(response.map { $0 == "low" ? "low" : "more" })
        refused("ordinal") { _ = try Bart.kFoldCv(x, twoClasses, options: o, grid: Grid(), lossFunction: .rankedProbability) }
        let other = try Bart.bartMachineExtended(x, .numeric(y), options: o, extendedOptions: additions("mixed"))
        refused("ordinal") { _ = try other.pdPlot(x, j: "x1", values: [0.5]) }
        XCTAssertThrowsError(try Bart.covImportanceTest(x, response, labels: labels, options: o, covariates: ["x1"], numPermutations: 19,
                                                        run: RunOptions(threads: 1, progress: { _ in false }))) { error in
            guard case BartError.interrupted = error else { return XCTFail("\(error)") }
        }
    }
}
