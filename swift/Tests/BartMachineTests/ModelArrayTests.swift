import BartMachine
import XCTest

/// The reference fit and two replicates are R's bartMachineArr(fit, R = 3): their average is array_predictions.csv, to the last bit.
final class ModelArrayTests: XCTestCase {
    func testTheArrayIsRs() throws {
        for name in ["regression", "classification"] {
            for threads in [1, 4] {
                let r = try Reference(name)
                let expected = try r.column("array_predictions.csv", "mean")
                let run = RunOptions(threads: threads)
                let models = [try r.fit(threads: threads)] + (try Bart.replicates(r.data, r.response, options: r.options, numModels: 2, run: run))
                XCTAssertEqual(models.count, 3)
                XCTAssertEqual(try Bart.predictBartMachineArr(models, r.data, threads: threads), expected, name)
                let array = try Bart.bartMachineArr(r.data, r.response, options: r.options, numModels: 3, run: run)
                XCTAssertEqual(try Bart.predictBartMachineArr(array, r.data, threads: threads), expected)
                XCTAssertEqual(try models[2].serialized(), try array[2].serialized())
                XCTAssertThrowsError(try Bart.replicates(r.data, r.response, options: r.options, numModels: 0, run: run))
            }
        }
    }
}
