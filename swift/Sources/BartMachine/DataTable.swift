import CBart
import Foundation

/// What can go wrong in the engine, with its message.
public enum BartError: Error, Equatable, CustomStringConvertible {
    /// An argument is wrong: an option, the columns of the data, a missing value without ``BartOptions/useMissingData``, a damaged file.
    case invalidArgument(String)
    /// Something else went wrong, such as a lack of memory.
    case failed(String)
    /// The call was stopped by its progress function or its ``StopFlag``. A cancelled task throws `CancellationError` instead.
    case interrupted(String)

    /// The engine's message.
    public var description: String {
        switch self {
        case .invalidArgument(let message), .failed(let message), .interrupted(let message): return message
        }
    }
}

/// Turns a bad status of the C interface into an error. `bart_last_error()` belongs to the thread, and no suspension point lies between.
func check(_ status: bart_status) throws {
    guard status != 0 else { return }
    let message = String(cString: bart_last_error())
    switch status {
    case 1: throw BartError.invalidArgument(message)
    case 3: throw BartError.interrupted(message)
    default: throw BartError.failed(message)
    }
}

/// Texts as C wants them, for the time of a call.
func withCStrings<R>(_ texts: [String], _ body: (UnsafePointer<UnsafePointer<CChar>?>) throws -> R) rethrows -> R {
    let copies: [UnsafeMutablePointer<CChar>?] = texts.map { strdup($0) }
    defer { copies.forEach { free($0) } }
    var pointers: [UnsafePointer<CChar>?] = copies.map { UnsafePointer($0) }
    pointers.append(nil) // never empty, so that there is an address
    return try pointers.withUnsafeBufferPointer { try body($0.baseAddress!) }
}

/// Predictors: columns of numbers and factors, with names.
///
/// ```swift
/// var x = DataTable()
/// try x.append("age", numbers: ages)
/// try x.append("region", factor: regions)
/// ```
///
/// New data for a model need its training columns, found by name, in any order; other columns are ignored. The levels of a factor are sorted by
/// the bytes of their UTF-8 text. New data need not have all levels of the training data. A level that the training data did not have is none of
/// theirs; that is not the same as a missing value. `Double.nan` and `nil` are missing values.
public struct DataTable: Sendable {
    enum Storage: Sendable {
        case numbers([Double])
        /// -1 where the value is missing
        case factor(codes: [Int32], levels: [String])
    }

    struct Column: Sendable {
        let name: String
        let storage: Storage
    }

    private(set) var columns: [Column] = []

    /// The number of rows.
    public private(set) var rowCount = 0

    /// A table without columns.
    public init() {}

    /// A table of numbers from rows.
    /// - Parameters:
    ///   - rows: an array per row; `Double.nan` is a missing value
    ///   - names: a name per column, or none for x1, x2, ...
    public init(rows: [[Double]], names: [String] = []) throws {
        guard let width = rows.first?.count, width > 0 else { throw BartError.invalidArgument("the data are empty") }
        guard names.isEmpty || names.count == width else {
            throw BartError.invalidArgument("there are \(width) columns and \(names.count) names")
        }
        guard rows.allSatisfy({ $0.count == width }) else { throw BartError.invalidArgument("the rows have different lengths") }
        for j in 0..<width {
            try append(names.isEmpty ? "x\(j + 1)" : names[j], numbers: rows.map { $0[j] })
        }
    }

    /// The names of the columns, in order.
    public var names: [String] { columns.map(\.name) }

    /// Adds a column of numbers.
    /// - Parameters:
    ///   - name: its name
    ///   - numbers: its values; `Double.nan` is a missing value
    public mutating func append(_ name: String, numbers: [Double]) throws {
        try add(Column(name: name, storage: .numbers(numbers)), numbers.count)
    }

    /// Adds a column of numbers.
    /// - Parameters:
    ///   - name: its name
    ///   - numbers: its values; `nil` and `Double.nan` are missing values
    public mutating func append(_ name: String, numbers: [Double?]) throws {
        try append(name, numbers: numbers.map { $0 ?? .nan })
    }

    /// Adds a factor.
    /// - Parameters:
    ///   - name: its name
    ///   - factor: its values; `nil` is a missing value
    ///   - levels: the levels, in any order, of which some may not occur; `nil`: the different values
    public mutating func append(_ name: String, factor: [String?], levels: [String]? = nil) throws {
        let sorted = Array(Set(levels ?? factor.compactMap { $0 })).sorted { $0.utf8.lexicographicallyPrecedes($1.utf8) }
        try sorted.forEach(Self.checkText)
        let code = Dictionary(uniqueKeysWithValues: sorted.enumerated().map { ($1, Int32($0)) })
        let codes: [Int32] = try factor.map { value in
            guard let value else { return -1 }
            guard let at = code[value] else {
                throw BartError.invalidArgument("\"\(value)\" is not a level of the factor \"\(name)\"")
            }
            return at
        }
        try add(Column(name: name, storage: .factor(codes: codes, levels: sorted)), codes.count)
    }

    private mutating func add(_ column: Column, _ count: Int) throws {
        try Self.checkText(column.name)
        guard count > 0 else { throw BartError.invalidArgument("the data are empty") }
        guard columns.isEmpty || count == rowCount else {
            throw BartError.invalidArgument("column \"\(column.name)\" has \(count) values, the others have \(rowCount)")
        }
        guard !columns.contains(where: { $0.name == column.name }) else {
            throw BartError.invalidArgument("there are two columns \"\(column.name)\"")
        }
        guard count <= Int(Int32.max) else { throw BartError.invalidArgument("there are too many rows") }
        columns.append(column)
        rowCount = count
    }

    private static func checkText(_ text: String) throws {
        if text.utf8.contains(0) {
            throw BartError.invalidArgument("names and levels must not contain the character 0")
        }
    }

    func index(of name: String) throws -> Int32 {
        guard let at = columns.firstIndex(where: { $0.name == name }) else {
            throw BartError.invalidArgument("the data have no column \"\(name)\"")
        }
        return Int32(at)
    }

    /// Makes the engine's table for the time of a call. The engine does not copy the numbers, so they are held in place until the table is freed.
    func withTable<R>(_ body: (OpaquePointer) throws -> R) throws -> R {
        guard !columns.isEmpty else { throw BartError.invalidArgument("the data are empty") }
        guard let table = bart_table_new(Int32(rowCount)) else {
            throw BartError.failed(String(cString: bart_last_error()))
        }
        defer { bart_table_free(table) }
        return try add(0, to: table, body)
    }

    private func add<R>(_ at: Int, to table: OpaquePointer, _ body: (OpaquePointer) throws -> R) throws -> R {
        guard at < columns.count else { return try body(table) }
        let column = columns[at]
        switch column.storage {
        case .numbers(let numbers):
            return try numbers.withUnsafeBufferPointer { pointer in
                try check(bart_table_add_numbers(table, column.name, pointer.baseAddress))
                return try add(at + 1, to: table, body)
            }
        case .factor(let codes, let levels):
            try withCStrings(levels) { texts in
                try codes.withUnsafeBufferPointer { pointer in
                    try check(bart_table_add_factor(table, column.name, pointer.baseAddress, texts, Int32(levels.count)))
                }
            }
            return try add(at + 1, to: table, body)
        }
    }
}

/// The two classes of a classification model.
public struct ClassLabels: Sendable, Equatable {
    /// The other class.
    public let negative: String
    /// The class whose probability is predicted.
    public let positive: String

    /// - Parameters:
    ///   - negative: the other class
    ///   - positive: the class whose probability is predicted
    public init(negative: String, positive: String) {
        self.negative = negative
        self.positive = positive
    }
}

/// What a model predicts: numbers for regression, two classes for classification, or three or more for a ``MulticlassModel``.
public struct Response: Sendable {
    let values: [Double]

    /// The two classes, or `nil` for regression or more than two classes.
    public let classLabels: ClassLabels?

    /// The classes of a response of three or more classes, sorted, or `nil`.
    public var allClasses: [String]? = nil

    /// The number of values.
    public var count: Int { values.count }

    /// Numbers, for regression.
    /// - Parameter values: one per row of the data
    public static func numeric(_ values: [Double]) -> Response {
        Response(values: values, classLabels: nil)
    }

    /// Classes. Two make a classification model; three or more a ``MulticlassModel`` (``Bart/bartMachineClasses(_:_:options:run:)`` makes either, as R's
    /// `bartMachine()` does), with the classes sorted by the bytes of their UTF-8 text.
    /// - Parameters:
    ///   - values: one per row of the data, with two or more different values
    ///   - positive: of two classes, the one whose probability is predicted; `nil`: the second one, sorted by the bytes of their UTF-8 text
    public static func classes(_ values: [String], positive: String? = nil) throws -> Response {
        try classes(values, positive: positive) { $0.utf8.lexicographicallyPrecedes($1.utf8) }
    }

    /// Classes given as numbers, such as 0 and 1. Of two, the probability of the larger one is predicted; more are sorted by size.
    /// - Parameter values: one per row of the data, with two or more different values
    public static func classes(_ values: [Int]) throws -> Response {
        try classes(values.map(String.init), positive: nil) { Int($0)! < Int($1)! }
    }

    /// Two classes, "false" and "true". The probability of true is predicted.
    /// - Parameter values: one per row of the data
    public static func classes(_ values: [Bool]) throws -> Response {
        try classes(values.map { $0 ? "true" : "false" })
    }

    private static func classes(_ values: [String], positive: String?, by order: (String, String) -> Bool) throws -> Response {
        let found = Set(values).sorted(by: order)
        guard found.count >= 2 else {
            throw BartError.invalidArgument("the response must have at least two classes, not \(found.count)")
        }
        if found.count > 2 {
            guard positive == nil else { throw BartError.invalidArgument("a response of more than two classes has no positive class") }
            let code = Dictionary(uniqueKeysWithValues: found.enumerated().map { ($1, Double($0)) })
            return Response(values: values.map { code[$0]! }, classLabels: nil, allClasses: found)
        }
        let one = positive ?? found[1]
        guard found.contains(one) else { throw BartError.invalidArgument("\"\(one)\" is not a class of the response") }
        let zero = found[0] == one ? found[1] : found[0]
        return Response(values: values.map { $0 == one ? 1 : 0 }, classLabels: ClassLabels(negative: zero, positive: one))
    }
}

/// A matrix of numbers.
public struct Matrix: Sendable, Equatable {
    /// The number of rows.
    public let rowCount: Int
    /// The number of columns.
    public let columnCount: Int
    /// The elements column by column: element (i, j) is at `i + rowCount * j`.
    public let values: [Double]

    init(rowCount: Int, columnCount: Int, values: [Double]) {
        precondition(values.count == rowCount * columnCount)
        self.rowCount = rowCount
        self.columnCount = columnCount
        self.values = values
    }

    /// A matrix of rows, all of the same length, for example to combine results before they are plotted.
    public init(rows: [[Double]]) {
        let columnCount = rows.first?.count ?? 0
        precondition(rows.allSatisfy { $0.count == columnCount }, "the rows have different lengths")
        self.init(rowCount: rows.count, columnCount: columnCount, values: (0..<columnCount).flatMap { j in rows.map { $0[j] } })
    }

    /// One element.
    public subscript(row: Int, column: Int) -> Double {
        precondition(row >= 0 && row < rowCount && column >= 0 && column < columnCount, "there is no such element")
        return values[row + rowCount * column]
    }

    /// A row.
    public func row(_ row: Int) -> [Double] {
        (0..<columnCount).map { self[row, $0] }
    }

    /// A column.
    public func column(_ column: Int) -> [Double] {
        precondition(column >= 0 && column < columnCount, "there is no such column")
        return Array(values[(rowCount * column)..<(rowCount * (column + 1))])
    }

    /// The average of every row: of posterior draws, the posterior means. As R's summaries compute it (the engine's reduction: the same bits as R).
    public var rowMeans: [Double] {
        reduce(values, rowCount, columnCount, ofRows: true, mean: true, skipNaN: false)
    }

    /// The average of every column, as R's summaries compute it. With `skippingNaN`, as R's `colMeans(x, na.rm = TRUE)` in bartMachine's
    /// summaries, such as of the errors of ``Bart/rmseByNumTrees(_:_:options:numTrees:numReplicates:inSample:holdoutShare:run:)``; a column of NaN
    /// only then gives NaN.
    public func columnMeans(skippingNaN: Bool = false) -> [Double] {
        reduce(values, rowCount, columnCount, ofRows: false, mean: true, skipNaN: skippingNaN)
    }
}

/// The sums or means of the rows or columns of an n x m matrix, column by column, as R computes them (the engine's reduce_matrix): plain double sums
/// in index order from 0, a mean divided once by its count, and with `skipNaN` NaN left out of the sum and the count. The same bits on every
/// platform; every sum or mean that R also shows goes through it.
func reduce(_ x: [Double], _ n: Int, _ m: Int, ofRows: Bool, mean: Bool, skipNaN: Bool) -> [Double] {
    precondition(x.count == n * m, "the matrix has \(x.count) numbers, not \(n) x \(m)")
    let length = ofRows ? n : m
    var out = [Double](repeating: 0, count: max(1, length))
    let input = x.isEmpty ? [0] : x
    let status = bart_reduce(input, Int32(n), Int32(m), ofRows ? 1 : 0, mean ? 1 : 0, skipNaN ? 1 : 0, &out)
    precondition(status == 0, String(cString: bart_last_error()))
    return Array(out.prefix(length))
}
