import BartMachine
import XCTest

/// The errors of predictions come from the engine, as R's summary() and k_fold_cv() compute them.
final class ErrorsTests: XCTestCase {
    func testRegressionErrors() throws {
        let e = try Bart.regressionErrors([1, 2, 3, 6], [1.5, 2, 2, 6])
        XCTAssertEqual(e.l1, 1.5)
        XCTAssertEqual(e.l2, 1.25)
        XCTAssertEqual(e.rmse, (1.25 / 4).squareRoot())
        XCTAssertEqual(e.pseudoRsq, 1 - 1.25 / 14)
        XCTAssertThrowsError(try Bart.regressionErrors([1, 2], [1]))
    }

    func testClassificationErrors() throws {
        let y: [Double] = [1, 1, 0, 0, 1], p = [0.9, 0.4, 0.2, 0.7, 0.6]
        let e = try Bart.classificationErrors(y, p, probRule: 0.5)
        XCTAssertEqual(e.counts, [[2, 1], [1, 1]])
        XCTAssertEqual(e.misclassified, 2.0 / 5)
        XCTAssertEqual(e.brier, (0.01 + 0.36 + 0.04 + 0.49 + 0.16) / 5, accuracy: 1e-15)
        XCTAssertEqual(try Bart.classificationErrors(y, p, probRule: 0.65).counts[0][0], 1)
    }

    func testCrossValidationErrorsAreTheEngines() throws {
        let r = try Reference("regression")
        var options = BartOptions()
        (options.numTrees, options.numBurnIn, options.numSamples, options.numChains, options.seed) = (10, 50, 100, 1, 1)
        let cv = try Bart.crossValidate(r.data, r.response, options: options, grid: Grid(numTrees: [10, 20]), folds: .random(3), run: RunOptions(threads: 1))
        let y = try r.column("data.csv", "y")
        for g in 0..<2 {
            XCTAssertEqual(cv.errors[g], try Bart.regressionErrors(y, cv.predictions.column(g)).rmse)
        }
        let c = try Reference("classification")
        let ccv = try Bart.crossValidate(c.data, c.response, options: c.options, grid: Grid(numTrees: [10]), folds: .random(3), run: RunOptions(threads: 1))
        let e = try Bart.classificationErrors(try c.column("data.csv", "y"), ccv.predictions.column(0))
        XCTAssertEqual([ccv.oosError[0], ccv.logLoss![0]], [e.brier, e.logLoss])
    }
}
