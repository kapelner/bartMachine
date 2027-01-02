import CBart

/// Test data for the held-out errors of `summary` and `summaryValues`, R's `summary(new_data = , new_y = )`: rows that the model was not fitted to (this is not
/// checked) and their responses. The errors are, for a regression, `held_out_rmse` and `held_out_coverage` (the share of responses within their 95%
/// prediction interval), both on the scale of the response also for a model of its logarithm; else `held_out_misclassification_error` and
/// `held_out_brier_score`; and `held_out_n`, the rows. A model with a censored response has none.
public struct HeldOutData: Sendable {
    let newData: DataTable
    let numbers: [Double]?
    let labels: [String]

    /// Test data of a regression.
    /// - Parameters:
    ///   - newData: rows with the columns of the training data
    ///   - newY: their responses
    public init(_ newData: DataTable, _ newY: [Double]) {
        self.newData = newData
        numbers = newY
        labels = []
    }

    /// Test data of a model of classes or of an ordinal response.
    /// - Parameters:
    ///   - newData: rows with the columns of the training data
    ///   - newY: their classes, by the names that the model has
    public init(_ newData: DataTable, _ newY: [String]) {
        self.newData = newData
        numbers = nil
        labels = newY
    }

    /// The errors, and the text of a summary with them. classes: the place of each is its code; nil: a regression.
    func errors(in summary: String, classes: [String]?, threads: Int?, _ call: (OpaquePointer, [Double], Int32, inout OpaquePointer?) -> bart_status) throws
        -> (values: Results, text: String) {
        guard (classes == nil) == (numbers != nil) else {
            throw BartError.invalidArgument(classes == nil ? "the model is a regression: give the numbers of the rows" : "the model has classes: give the classes of the rows")
        }
        let y: [Double]
        if let classes {
            try checkLevels(labels, known: classes)
            y = labels.map { Double(classes.firstIndex(of: $0)!) }
        } else {
            y = numbers!
        }
        guard y.count == newData.rowCount else { throw BartError.invalidArgument("newY has \(y.count) values, the data \(newData.rowCount) rows") }
        let count = try RunOptions(threads: threads).threadCount()
        var results: OpaquePointer?
        try newData.withTable { table in try check(call(table, y, count, &results)) }
        let held = results!
        let text: String
        do {
            text = try textOf { bart_summary_with_held_out(summary, held, $0, $1) }
        } catch {
            bart_results_free(held)
            throw error
        }
        return (Results(taking: held), text)
    }
}

extension BartModel {
    func heldOut(_ test: HeldOutData, _ summary: String, _ names: ClassLabels?, _ probRuleClass: Double, _ threads: Int?) throws -> (values: Results, text: String) {
        if isClassification && names == nil {
            throw BartError.invalidArgument("the file of the model has no names of its classes: give them when loading it")
        }
        return try test.errors(in: summary, classes: isClassification ? names.map { [$0.negative, $0.positive] } : nil, threads: threads) {
            bart_held_out_errors(model, $0, $1, probRuleClass, $2, &$3)
        }
    }
}

extension ExtendedModel {
    /// The classes in the order of their codes; nil for a regression.
    var codedClasses: [String]? { kind == .ordinal ? labels : isClassification ? [labels[1], labels[0]] : nil }

    func heldOut(_ test: HeldOutData, _ summary: String, _ threads: Int?, _ verbose: Bool) throws -> (values: Results, text: String) {
        let held = try test.errors(in: summary, classes: codedClasses, threads: threads) {
            bart_extended_held_out_errors(model, $0, $1, $2, &$3)
        }
        try warnOfUnreliableMeans(held.values, rows: test.newData.rowCount, verbose)
        return held
    }
}

extension MulticlassModel {
    func heldOut(_ test: HeldOutData, _ summary: String, _ threads: Int?) throws -> (values: Results, text: String) {
        try test.errors(in: summary, classes: classLabels, threads: threads) {
            bart_multiclass_held_out_errors(model, $0, $1.map { Int32($0) }, $2, &$3)
        }
    }
}
