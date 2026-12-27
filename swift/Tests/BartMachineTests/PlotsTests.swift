import BartMachine
import Foundation
import XCTest

/// Every plot of the R package, and the numbers behind them.
final class PlotsTests: XCTestCase {
    var regression: Reference { BartModelTests.regression }
    var classification: Reference { BartModelTests.classification }
    var model: BartModel { BartModelTests.model }
    var classifier: BartModel { BartModelTests.classifier }
    var y: [Double] { Reference.numbers(regression.raw["y"]!) }
    let one = RunOptions(threads: 1)

    /// That a figure is one: a PNG file of the right size, pixels with something drawn on them, and a description with a text of it.
    func check(_ figure: Figure, _ inTheDescription: String, file: StaticString = #filePath, line: UInt = #line) throws {
        let png = [UInt8](try figure.png(width: 400, height: 300))
        XCTAssertEqual(Array(png[0..<8]), [0x89, 0x50, 0x4E, 0x47, 13, 10, 26, 10], file: file, line: line)
        XCTAssertEqual(Array(png[12..<24]), Array("IHDR".utf8) + [0, 0, 1, 144, 0, 0, 1, 44], file: file, line: line)
        let image = try figure.image(width: 400, height: 300)
        XCTAssertEqual([image.width, image.height, image.rgba.count], [400, 300, 400 * 300 * 4], file: file, line: line)
        let corner = Array(image.rgba[0..<4])
        let different = stride(from: 0, to: image.rgba.count, by: 4).filter { Array(image.rgba[$0..<($0 + 4)]) != corner }.count
        XCTAssertGreaterThan(different, 1000, "pixels that differ from the corner", file: file, line: line)
        XCTAssertEqual(try figure.image(width: 200, height: 150, scale: 2).rgba.count, 200 * 150 * 4, file: file, line: line)
        let json = try figure.json()
        let parsed = try JSONSerialization.jsonObject(with: Data(json.utf8)) as? [String: Any]
        XCTAssertFalse((parsed?["panels"] as? [Any] ?? []).isEmpty, file: file, line: line)
        XCTAssertTrue(json.contains(inTheDescription), json, file: file, line: line)
    }

    func testEveryPlotOfAModel() throws {
        let fitted = try model.predict(regression.data), residuals = zip(y, fitted).map { $0 - $1 }
        try check(try Plots.checkAssumptionErrorNormality(residuals), "p-val")
        try check(try Plots.checkAssumptionHomoskedasticity(fitted, residuals: residuals), "Fitted Values")
        try check(try Plots.checkAssumptionHomoskedasticity(y, residuals: [Double](repeating: 0, count: 60), xIsFitted: false), "Actual Values")
        let sampler = try Plots.plotConvergenceDiagnostics(model), figures = try [sampler.sigsqs, sampler.mhAcceptance, sampler.numNodes, sampler.treeDepths].map { try XCTUnwrap($0) }
        for (figure, what) in zip(figures, ["points", "layers", "layers", "layers"]) { try check(figure, what) }
        XCTAssertEqual(Set(try figures.map { try $0.json() }).count, 4)
        let ofClasses = try Plots.plotConvergenceDiagnostics(classifier)
        XCTAssertNil(ofClasses.sigsqs)
        try check(try XCTUnwrap(ofClasses.mhAcceptance), "layers")
        for kind in [Plots.IntervalKind.none, .credible, .prediction] {
            try check(try Plots.plotYVsYhat(model, data: regression.data, y: y, intervals: kind, confLevel: 0.9), "Fitted")
        }
        try check(try Plots.sigsqsHistogram(model), "bars")
        try check(try Plots.sigsqsHistogram(model, confLevel: 0.9, sigma: true), "bars")
        try check(try XCTUnwrap(try model.pdPlot(regression.data, j: "x1", values: [0.1, 0.3, 0.5, 0.7, 0.9]).figure), "x1")
        try check(try XCTUnwrap(try classifier.pdPlot(classification.data, j: "x2", values: [0.2, 0.8]).figure), "x2")
    }

    func testEveryPlotOfManyModels() throws {
        let small = BartModelTests.small
        let importance = try Bart.investigateVarImportance(regression.data, regression.response, options: small, numReplicates: 3, numTrees: small.numTrees, run: one)
        XCTAssertEqual(importance.featureNames, model.featureNames)
        XCTAssertEqual(importance.inclusion.rowCount, 3)
        XCTAssertEqual(importance.inclusion.row(1).reduce(0, +), 1, accuracy: 1e-12)
        XCTAssertEqual(importance.inclusion.column(0).reduce(0, +) / 3, importance.mean[0], accuracy: 1e-15)
        XCTAssertGreaterThan(importance.sd[0], 0)
        try check(try Plots.investigateVarImportance(importance), "x1")
        let single = try Bart.investigateVarImportance(regression.data, regression.response, options: small, numReplicates: 1, type: .trees, run: one)
        XCTAssertTrue(single.sd[0].isNaN)
        try check(try Plots.investigateVarImportance(single, numVarPlot: 3), "x1")

        let interactions = try Bart.interactionInvestigator(regression.data, regression.response, options: small, numReplicates: 3, numTrees: small.numTrees, run: one)
        XCTAssertEqual(interactions.mean.rowCount, 5)
        XCTAssertTrue(interactions.mean[0, 1] > 0 && interactions.mean[1, 0].isNaN)
        try check(try Plots.interactionInvestigator(interactions, numVarPlot: 6), "x1 x x2")
        try check(try Plots.interactionInvestigator(interactions), "x1 x x2")

        let numTrees = [2, 10, 20]
        let errors = try Bart.rmseByNumTrees(regression.data, regression.response, options: small, numTrees: numTrees, numReplicates: 2, run: one)
        XCTAssertEqual([errors.rowCount, errors.columnCount], [2, 3])
        XCTAssertTrue(errors.values.allSatisfy { $0 > 0 && $0 < 10 })
        try check(try Plots.rmseByNumTrees(numTrees: numTrees, rmses: errors), "layers")
        let inSample = try Bart.rmseByNumTrees(regression.data, regression.response, options: small, numTrees: numTrees, numReplicates: 2, inSample: true,
                                               run: one)
        try check(try Plots.rmseByNumTrees(numTrees: numTrees, rmses: inSample, inSample: true), "layers")
        XCTAssertThrowsError(try Bart.rmseByNumTrees(classification.data, classification.response, options: classification.options, numTrees: numTrees,
                                                     numReplicates: 2, inSample: true, run: one))

        // R's defaults: 20 trees whatever the options say; 9 numbers of trees, 4 replicates, 30% held out
        XCTAssertEqual(try Bart.investigateVarImportance(regression.data, regression.response, options: small, run: one).inclusion.values,
                       try Bart.investigateVarImportance(regression.data, regression.response, options: small, numReplicates: 5, numTrees: 20, run: one).inclusion.values)
        XCTAssertEqual(try Bart.interactionInvestigator(regression.data, regression.response, options: small, run: one).mean.row(0),
                       try Bart.interactionInvestigator(regression.data, regression.response, options: small, numReplicates: 5, numTrees: 20, run: one).mean.row(0))
        XCTAssertEqual(try Bart.rmseByNumTrees(regression.data, regression.response, options: small, run: one).values,
                       try Bart.rmseByNumTrees(regression.data, regression.response, options: small, numTrees: [5, 10, 20, 30, 40, 50, 100, 150, 200],
                                               numReplicates: 4, holdoutShare: 0.3, run: one).values)

        let test = try Bart.covImportanceTest(regression.data, regression.response, options: small, covariates: ["x1"], numPermutations: 9, run: one)
        try check(try Plots.covImportanceTest(test, classification: false, rowCount: 60, title: "a test of x1"), "a test of x1")

        let selection = try Bart.varSelectionByPermute(regression.data, regression.response, options: small, numReplicates: 2, numPermutations: 19,
                                                 numTrees: 10, run: one)
        let json = try Plots.varSelectionByPermute(selection).json()
        let panels = (try JSONSerialization.jsonObject(with: Data(json.utf8)) as? [String: Any])?["panels"] as? [Any]
        XCTAssertEqual(panels?.count, 2, "a panel for the local and one for the global rules")
        try check(try Plots.varSelectionByPermute(selection, numVarPlot: 3), "x2")
    }

    func testTheRecordOfTheSampler() throws {
        XCTAssertEqual([model.numChains, model.numBurnIn, model.numIterations], [2, 50, 100])
        let sigsqs = try model.sigsqRecord()
        XCTAssertEqual([sigsqs.rowCount, sigsqs.columnCount], [101, 2])
        // without thinning, the kept draw g of a chain is row numBurnIn + g of its record
        let kept = try model.getSigsqs()
        XCTAssertEqual(Array(kept[0..<50]), Array(sigsqs.column(0)[50..<100]))
        XCTAssertEqual(Array(kept[50..<100]), Array(sigsqs.column(1)[50..<100]))
        let accepted = try model.acceptanceRecord()
        XCTAssertEqual(accepted.rowCount, 101)
        XCTAssertEqual(accepted[0, 0], 0)
        XCTAssertTrue(accepted.values.allSatisfy { $0 >= 0 && $0 <= 1 })
        XCTAssertGreaterThan(accepted.values.reduce(0, +), 0)

        let depths = try model.treeDepths()
        let nodes = try model.treeNumNodes()
        XCTAssertEqual([depths.count, depths[0].count], [100, 10])
        var splits = 0
        for g in 0..<100 {
            for t in 0..<10 {
                XCTAssertTrue(nodes[g][t] % 2 == 1 && depths[g][t] <= (nodes[g][t] - 1) / 2 && (depths[g][t] > 0) == (nodes[g][t] > 1))
                splits += (nodes[g][t] - 1) / 2
            }
        }
        XCTAssertEqual(try model.getVarCountsOverChain().reduce(0) { $0 + $1.reduce(0, +) }, splits)

        // a file does not hold the record, and the plots of it say so
        let loaded = try BartModel(contentsOf: regression.directory.appendingPathComponent("model.bart"))
        XCTAssertEqual(loaded.numIterations, 0)
        XCTAssertThrowsError(try loaded.sigsqRecord())
        XCTAssertThrowsError(try Plots.plotConvergenceDiagnostics(loaded))
        for plot in ["sigsqs", "mh_acceptance", "nodes"] { XCTAssertThrowsError(try Plots.plotConvergenceDiagnostics(loaded, plots: [plot])) }
        let ofLoaded = try Plots.plotConvergenceDiagnostics(loaded, plots: ["num_nodes", "tree_depths"])
        XCTAssertTrue(ofLoaded.sigsqs == nil && ofLoaded.mhAcceptance == nil)
        try check(try XCTUnwrap(ofLoaded.numNodes), "layers")
        try check(try XCTUnwrap(ofLoaded.treeDepths), "layers")
        try check(try Plots.sigsqsHistogram(loaded), "bars")
    }

    func testShapiroWilkIsRs() throws {
        // sprintf("%.17g", ...) of shapiro.test(c(2.1, 3.4, 1.9, 5.6, 4.4, 3.8, 2.7, 6.1, 4.9, 3.3)) in R (r90668, October 2026)
        let test = try Bart.shapiroWilk([2.1, 3.4, 1.9, 5.6, 4.4, 3.8, 2.7, 6.1, 4.9, 3.3])
        XCTAssertEqual(test.w, 0.96086375635328003, accuracy: 1e-12)
        XCTAssertEqual(test.pValue, 0.79567565858813083, accuracy: 1e-9)
        XCTAssertThrowsError(try Bart.shapiroWilk([1, 2]))
    }

    func testWrongFigures() throws {
        let figure = try XCTUnwrap(try Plots.plotConvergenceDiagnostics(model).treeDepths)
        XCTAssertThrowsError(try figure.image(width: 0, height: 10))
        XCTAssertThrowsError(try Plots.checkAssumptionHomoskedasticity([1, 2, 3], residuals: [1, 2]))
        XCTAssertThrowsError(try Plots.checkAssumptionErrorNormality([]))
        XCTAssertThrowsError(try Plots.plotYVsYhat(y: [1, 2], yHat: [1, 2], ends: nil, intervals: .credible))
    }

    /// The trees drawn to files in the working directory, with the sizes of R's (bindings/reference/illustrations)
    func testTreesAreDrawnToFiles() throws {
        let files = FileManager.default, before = files.currentDirectoryPath
        let data = regression.data, response = regression.response, y = self.y
        let layouts = try String(contentsOf: Reference.root.appendingPathComponent("illustrations/layouts.txt"), encoding: .utf8)
        var sizes: [[Int]] = []
        var sizesOfLog: [[Int]] = []
        for line in layouts.split(separator: "\n") where line.hasPrefix("size\tsmall") {
            let fields: [Substring] = line.split(separator: "\t")
            let size = [Int(fields[3])!, Int(fields[4])!]
            if fields[1] == "small" { sizes.append(size) } else { sizesOfLog.append(size) }
        }
        XCTAssertEqual([sizes.count, sizesOfLog.count], [4, 4])
        let folder = files.temporaryDirectory.appendingPathComponent("illustrations-\(UUID().uuidString)")
        try files.createDirectory(at: folder, withIntermediateDirectories: true)
        XCTAssertTrue(files.changeCurrentDirectoryPath(folder.path))
        defer {
            _ = files.changeCurrentDirectoryPath(before)
            try? files.removeItem(at: folder)
        }
        func names() throws -> [String] { try files.contentsOfDirectory(atPath: folder.path).sorted() }
        func clear() throws { for name in try names() { try files.removeItem(atPath: name) } }
        func options(_ trees: Int, _ burnIn: Int, _ samples: Int, _ seed: Int32) -> BartOptions {
            var o = BartOptions()
            (o.numTrees, o.numBurnIn, o.numSamples, o.numChains, o.seed) = (trees, burnIn, samples, 1, seed)
            return o
        }
        let small = options(3, 50, 4, 5), drawing = RunOptions(threads: 1, printTreeIllustrations: true)
        let plain = try Bart.bartMachine(data, response, options: small, run: one).serialized()
        XCTAssertEqual(try names(), [])
        var drawn: BartModel?
        let said = try StudiesTests.printed {
            drawn = try Bart.bartMachine(data, response, options: small, run: RunOptions(threads: 1, verbose: true, printTreeIllustrations: true))
        }
        XCTAssertTrue(said.out.hasSuffix("printing the illustrations of the trees of 4 posterior samples, which is slow...\n"), said.out)
        XCTAssertEqual(try XCTUnwrap(drawn).serialized(), plain)
        XCTAssertEqual(try names(), (1...4).map { "BART_sample_0000\($0).png" })
        for (name, size) in zip(try names(), sizes) {
            let png = [UInt8](try Data(contentsOf: folder.appendingPathComponent(name)))
            func at(_ i: Int) -> Int { png[i..<(i + 4)].reduce(0) { (sum: Int, byte: UInt8) -> Int in sum * 256 + Int(byte) } }
            XCTAssertEqual(Array(png[0..<8]), [0x89, 0x50, 0x4E, 0x47, 13, 10, 26, 10])
            XCTAssertEqual([at(16), at(20)], size)
            XCTAssertEqual(Array(png[37..<41]), Array("PLTE".utf8))
            let end = 813 + 12 + at(813) + 4  // of the data, then the size and the name of the last part
            XCTAssertEqual(Array(png[end..<(end + 4)]), Array("IEND".utf8))
        }
        try clear()
        let few = options(2, 5, 2, 1), two = ["BART_sample_00001.png", "BART_sample_00002.png"]
        let thirds = y.map { $0 < 5 ? "a" : $0 < 9 ? "b" : "c" }
        var heteroskedastic = ExtendedOptions()
        heteroskedastic.heteroskedastic = true
        _ = try Bart.bartMachineExtended(data, response, options: few, extendedOptions: heteroskedastic, run: drawing)
        XCTAssertEqual(try names(), two)
        try clear()
        _ = try Bart.bartMachineOrdinal(data, thirds, labels: ["a", "b", "c"], options: few, run: drawing)
        XCTAssertEqual(try names(), two)
        try clear()
        var cv = CvOptions()
        (cv.numTreesCvs, cv.kCvs, cv.kFolds) = ([2], [2], 2)
        _ = try Bart.bartMachineCV(data, response, options: few, cvOptions: cv, run: drawing)
        XCTAssertEqual(try names(), two)
        try clear()
        _ = try Bart.bartMachineCV(data, thirds, labels: ["a", "b", "c"], options: few, cvOptions: cv, run: drawing)
        XCTAssertEqual(try names(), two)
        try clear()
        // with a response transform, by bartMachineExtended() and by the cross-validation: once
        let lowest = y.min()!, positive = Response.numeric(y.map { $0 - lowest + 1 })
        var ofLog = small, fewOfLog = few
        ofLog.responseTransform = .log
        fewOfLog.responseTransform = .log
        _ = try Bart.bartMachineExtended(data, positive, options: ofLog, run: drawing)
        let found = try names().map { name -> [Int] in
            let png = [UInt8](try Data(contentsOf: folder.appendingPathComponent(name)))
            return [16, 20].map { i in png[i..<(i + 4)].reduce(0) { (sum: Int, byte: UInt8) -> Int in sum * 256 + Int(byte) } }
        }
        XCTAssertEqual(found, sizesOfLog)
        try clear()
        let saidOfLog = try StudiesTests.printed {
            _ = try Bart.bartMachineExtendedCV(data, positive, options: fewOfLog, cvOptions: cv, run: RunOptions(threads: 1, verbose: true, printTreeIllustrations: true))
        }
        XCTAssertEqual(saidOfLog.out.components(separatedBy: "printing the illustrations of the trees of 2 posterior samples").count, 2)
        XCTAssertEqual(try names(), two)
        try clear()
        XCTAssertThrowsError(try Bart.bartMachineClasses(data, Response.classes(thirds), options: few, run: drawing))
        XCTAssertThrowsError(try Bart.bartMachineHurdle(data, y: y.map { abs($0) }, options: few, run: drawing))
        XCTAssertThrowsError(try Bart.bartMachineArr(data, response, options: few, numModels: 2, run: drawing))
        XCTAssertEqual(try names(), [])
    }
}
