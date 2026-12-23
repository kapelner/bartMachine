import BartMachine
import Foundation
import XCTest

/// The lines "name numbers..." of a reference file.
func numbersOf(_ url: URL) throws -> [String: [Double]] {
    var out: [String: [Double]] = [:]
    for line in try String(contentsOf: url, encoding: .utf8).split(separator: "\n") {
        let fields = line.split(separator: " ")
        out[String(fields[0])] = fields.dropFirst().map { $0 == "nan" ? .nan : Double(String($0))! }
    }
    return out
}

/// Equal number for number, NaN to NaN.
func assertSame(_ reference: [String: [Double]], _ name: String, _ values: [Double], file: StaticString = #filePath, line: UInt = #line) {
    guard let expected = reference[name] else { return XCTFail("\(name): not in the reference", file: file, line: line) }
    XCTAssertEqual(expected.count, values.count, name, file: file, line: line)
    XCTAssertTrue(zip(expected, values).allSatisfy { $0 == $1 || ($0.isNaN && $1.isNaN) }, name, file: file, line: line)
}

/// The node functions, the model matrix, the linearity test and the early stop of permutation tests against bindings/reference/nodes
/// (make_nodes_reference.R): every number equal, as cpp_tests/test_c_nodes.c checks in C.
final class NodesTests: XCTestCase {
    private let k = 9

    func testTheNodesAreRs() throws {
        for name in ["regression", "classification"] {
            let r = try Reference(name)
            let reference = try numbersOf(Reference.root.appendingPathComponent("nodes/\(name).txt"))
            let y = Reference.numbers(r.raw["y"]!)
            assertSame(reference, "ols_residuals", try Bart.olsResiduals(r.data, y))
            assertSame(reference, "model_matrix", try Bart.dummifyData(r.data).values)
            var options = r.options
            options.keepLeafYAvg = true
            let n = r.data.rowCount
            let model = try Bart.bartMachine(r.data, r.response, options: options, run: RunOptions(threads: 1))
            let g = model.numDraws, m = model.numTrees
            var first = DataTable()
            try first.append("x1", numbers: Array(Reference.numbers(r.raw["x1"]!).prefix(k)))
            try first.append("x2", numbers: Array(Reference.numbers(r.raw["x2"]!).prefix(k)))
            try first.append("group", factor: r.raw["group"]!.prefix(k).map { $0.isEmpty ? nil : $0 })
            let weights = try model.getProjectionWeights(training: r.data, newData: first, threads: 1)
            assertSame(reference, "projection_weights", weights.values)
            let all = try model.getProjectionWeights(training: r.data, threads: 3)
            for i in 0..<n {
                for s in 0..<k { XCTAssertEqual(weights[s, i], all[s, i]) }
            }
            let same = try model.nodePredictionTrainingDataIndices(training: r.data, newData: first)
            var counts = [Double](repeating: 0, count: k * g * m), firstTwo = [Double](repeating: 0, count: k * 2 * m * n)
            let leaf = try model.leaves(r.data), leafStar = try model.leaves(first)
            XCTAssertGreaterThanOrEqual(leaf.min() ?? -1, 0, "a leaf below 0, the root")
            var agree = true
            for i in 0..<n {
                for t in 0..<m {
                    for d in 0..<g {
                        for s in 0..<k {
                            let v = same[s + k * (d + g * (t + m * i))]
                            counts[s + k * (d + g * t)] += v ? 1 : 0
                            if d < 2 { firstTwo[s + k * (d + 2 * (t + m * i))] = v ? 1 : 0 }
                            agree = agree && v == (leafStar[s + k * (d + g * t)] == leaf[i + n * (d + g * t)])
                        }
                    }
                }
            }
            XCTAssertTrue(agree)
            assertSame(reference, "same_leaf_counts", counts)
            assertSame(reference, "same_leaf_samples_1_2", firstTwo)
            for sample in [0, 39] {
                let nodes = try model.extractRawNodeData(training: r.data, g: sample)
                XCTAssertEqual(nodes.count, 13)
                // the base: the first tree is 0, its root node 0 at depth 0 (as the reference, from 0 like Swift)
                XCTAssertEqual([try nodes.vector("tree")[0], try nodes.vector("node")[0], try nodes.vector("depth")[0]], [0, 0, 0])
                for column in nodes.arrays { assertSame(reference, "nodes_\(sample + 1).\(column.name)", column.values) }
                let without = try model.extractRawNodeData(training: nil, g: sample)
                XCTAssertTrue(try without.vector("num_records").allSatisfy(\.isNaN))
                XCTAssertEqual(try nodes.vector("leaf_value").map(\.bitPattern), try without.vector("leaf_value").map(\.bitPattern))
            }
            XCTAssertThrowsError(try model.extractRawNodeData(training: first, g: 0))
            XCTAssertThrowsError(try model.extractRawNodeData(training: r.data, g: g))
            let loaded = try BartModel(serialized: try model.serialized())
            assertSame(reference, "nodes_40.num_records", try loaded.extractRawNodeData(training: r.data, g: 39).vector("num_records"))
            assertSame(reference, "projection_weights", try loaded.getProjectionWeights(training: r.data, newData: first, threads: 2).values)
            if reference["permutation.fit"] != nil {
                assertSame(reference, "permutation.stop_after", [Double(try Bart.permutationStopAfter(0.2, numPermutations: 19))])
                for threads in [1, 3] {
                    let test = try Bart.covImportanceTest(r.data, r.response, options: options, covariates: ["x2"], numPermutations: 19, stopAlpha: 0.2,
                                                        run: RunOptions(threads: threads))
                    assertSame(reference, "permutation.fit", [test.fit])
                    assertSame(reference, "permutation.permuted_fits", test.permutedFits)
                    assertSame(reference, "permutation.p_value", [test.pValue])
                }
                XCTAssertEqual(try Bart.permutationStopAfter(.nan, numPermutations: 19), 0)
                XCTAssertEqual(try Bart.permutationStopAfter(0.05, numPermutations: 99), 5)
                XCTAssertThrowsError(try Bart.permutationStopAfter(1.5, numPermutations: 19))
            }
        }
    }

    func testTheLinearityTestIsRs() throws {
        let csv = try Reference.csv(Reference.root.appendingPathComponent("wrappers/data.csv")).columns
        var data = DataTable()
        try data.append("x1", numbers: Reference.numbers(csv["x1"]!))
        try data.append("x2", numbers: Reference.numbers(csv["x2"]!))
        try data.append("g", factor: csv["g"]!)
        let endTime = Reference.numbers(csv["end_time"]!)
        let reference = try numbersOf(Reference.root.appendingPathComponent("nodes/linearity.txt"))
        assertSame(reference, "ols_residuals", try Bart.olsResiduals(data, endTime))
        var options = BartOptions()
        options.numTrees = 10
        options.numBurnIn = 50
        options.numSamples = 100
        options.numChains = 2
        options.seed = 11
        for threads in [1, 4] {
            let test = try Bart.linearityTest(data, endTime, options: options, numPermutations: 19, stopAlpha: 0.2, run: RunOptions(threads: threads))
            XCTAssertLessThan(test.permutedFits.count, 19)
            assertSame(reference, "permutation.fit", [test.fit])
            assertSame(reference, "permutation.permuted_fits", test.permutedFits)
            assertSame(reference, "permutation.p_value", [test.pValue])
        }
    }
}

/// R's bart_machine_convergence_diagnostics() and its print() of the reference models (make_convergence_reference.R), number for number.
final class ConvergenceTests: XCTestCase {
    private func check(_ r: Reference, _ name: String, _ d: ConvergenceDiagnostics, file: StaticString = #filePath, line: UInt = #line) throws {
        try Self.checkValues(try numbersOf(r.directory.appendingPathComponent("convergence_\(name)_values.txt")), name, d, file: file, line: line)
        XCTAssertEqual(try String(contentsOf: r.directory.appendingPathComponent("convergence_\(name).txt"), encoding: .utf8), d.text, name,
                       file: file, line: line)
        XCTAssertEqual(d.description, d.text)
    }

    static func checkValues(_ values: [String: [Double]], _ name: String, _ d: ConvergenceDiagnostics, file: StaticString = #filePath, line: UInt = #line) throws {
        XCTAssertEqual(Set(values.keys), Set(d.values.arrays.map(\.name)), name, file: file, line: line)
        // the reference counts the rows and chains from 1, as R does; Swift counts them from 0
        var shifted = values
        for key in ["row", "rows", "chains_f"] { shifted[key] = values[key]?.map { $0 - 1 } }
        for (key, _) in values { assertSame(shifted, key, try d.values.vector(key), file: file, line: line) }
    }

    func testTheDiagnosticsAreRs() throws {
        for kind in ["regression", "classification"] {
            let r = try Reference(kind)
            let model = try r.fit(threads: 1)
            try check(r, "fit", try model.bartMachineConvergenceDiagnostics(training: r.data, threads: 2))
            if kind == "regression" {
                // R's rows 5, 1, 60, 22, 37, from 0
                let rows = try model.bartMachineConvergenceDiagnostics(training: r.data, rows: [4, 0, 59, 21, 36], rhatThreshold: 1.05, gewekeFrac1: 0.2,
                                                            gewekeFrac2: 0.4, gewekeZThreshold: 1, maxRowsShown: 1, threads: 1)
                try check(r, "rows", rows)
                // the base: the first f(x) entry is row 4 (R's 5), the rows checked include row 0 (R's 1), the chains used for f(x) start at 0
                let quantity = try rows.values.vector("quantity"), row = try rows.values.vector("row")
                let first = try XCTUnwrap(quantity.firstIndex(of: 3))
                XCTAssertEqual(row[first], 4)
                XCTAssertTrue(row[0].isNaN)
                XCTAssertTrue(try rows.values.vector("rows").contains(0))
                XCTAssertEqual(try rows.values.vector("chains_f").first, 0)
                var uneven = r.options
                uneven.numChains = 3
                uneven.thin = 2
                uneven.dispersedStarts = true
                let three = try Bart.bartMachine(r.data, r.response, options: uneven, run: RunOptions(threads: 2))
                try check(r, "uneven", try three.bartMachineConvergenceDiagnostics(training: r.data, numRows: 7, threads: 1))
            }
            // a row beyond the data (60 rows: 0 to 59) or before it
            XCTAssertThrowsError(try model.bartMachineConvergenceDiagnostics(training: r.data, rows: [60], threads: 1))
            XCTAssertThrowsError(try model.bartMachineConvergenceDiagnostics(training: r.data, rows: [-1], threads: 1))
            let loaded = try BartModel(contentsOf: r.directory.appendingPathComponent("model.bart"))
            try check(r, "loaded", try loaded.bartMachineConvergenceDiagnostics())
        }
    }
}
