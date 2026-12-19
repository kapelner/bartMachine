@testable import BartMachine
import XCTest

/// The engine's reduction, through which every sum or mean that R also shows goes.
final class ReduceTests: XCTestCase {
    func testSumsAndMeans() {
        // 3 x 3, column by column: the second column is all NaN, the third has one NaN
        let x: [Double] = [1, 2, 4, .nan, .nan, .nan, 0.1, .nan, 0.2]
        let columnMeans = reduce(x, 3, 3, ofRows: false, mean: true, skipNaN: true)
        XCTAssertEqual(columnMeans[0], (1.0 + 2 + 4) / 3)
        XCTAssertTrue(columnMeans[1].isNaN)
        XCTAssertEqual(columnMeans[2], (0.1 + 0.2) / 2)
        XCTAssertEqual(reduce(x, 3, 3, ofRows: true, mean: false, skipNaN: true), [1 + 0.1, 2, 4 + 0.2])
        XCTAssertTrue(reduce(x, 3, 3, ofRows: true, mean: false, skipNaN: false).allSatisfy(\.isNaN))
        XCTAssertEqual(reduce([1, 2, 4], 3, 1, ofRows: false, mean: false, skipNaN: false), [7])
        XCTAssertEqual(Bart.mean([1, 2, 4]), 7.0 / 3)
        let matrix = Matrix(rowCount: 3, columnCount: 3, values: x)
        XCTAssertEqual(matrix.columnMeans(skippingNaN: true)[2], columnMeans[2])
        XCTAssertTrue(matrix.columnMeans()[2].isNaN)
    }

    func testTheAveragesAreTheReductions() {
        let values: [Double] = [0.1, 0.2, 0.3, 0.9, 0.8, 0.7]
        let importance = VariableImportance(featureNames: ["a", "b"], inclusion: Matrix(rowCount: 3, columnCount: 2, values: values))
        XCTAssertEqual(importance.mean, reduce(values, 3, 2, ofRows: false, mean: true, skipNaN: false))
        let draws: [Double] = [0.1, 0.2, 0.3, 0.4, 0.5, 0.6]
        XCTAssertEqual(Matrix(rowCount: 2, columnCount: 3, values: draws).rowMeans, reduce(draws, 2, 3, ofRows: true, mean: true, skipNaN: false))
        let sigsqs = [0.1, 0.7, 0.2, 0.3]
        XCTAssertEqual(Bart.mean(sigsqs), reduce(sigsqs, 4, 1, ofRows: false, mean: true, skipNaN: false)[0])
    }
}
