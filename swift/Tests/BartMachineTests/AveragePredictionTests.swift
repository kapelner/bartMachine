import BartMachine
import XCTest

/// The average of the predictions of several models, by the engine as R's predict() of a bartMachineArr.
final class AveragePredictionTests: XCTestCase {
    func testAverages() throws {
        let r = try Reference("regression")
        var options = BartOptions()
        (options.numTrees, options.numBurnIn, options.numSamples, options.numChains, options.seed) = (10, 50, 100, 1, 1)
        let one = RunOptions(threads: 1)
        let m = try Bart.bartMachine(r.data, r.response, options: options, run: one)
        options.seed = 2
        let other = try Bart.bartMachine(r.data, r.response, options: options, run: one)
        let classifier = try Reference("classification").fit(threads: 1)
        XCTAssertEqual(try Bart.predictBartMachineArr([m, m], r.data, threads: 1), try m.predict(r.data, threads: 1))
        let average = try Bart.predictBartMachineArr([m, other], r.data, threads: 4)
        XCTAssertEqual(average, try Bart.predictBartMachineArr([m, other], r.data, threads: 1))
        XCTAssertNotEqual(average, try m.predict(r.data, threads: 1))
        XCTAssertThrowsError(try Bart.predictBartMachineArr([m, classifier], r.data, threads: 1))
        XCTAssertThrowsError(try Bart.predictBartMachineArr([], r.data, threads: 1))
    }
}
