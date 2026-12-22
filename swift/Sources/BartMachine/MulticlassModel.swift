import CBart
import Foundation

/// The settings of a ``MulticlassModel`` besides those of its fits (``BartOptions``). The defaults are the engine's.
public struct MulticlassOptions: Sendable {
    /// How the classes are modelled.
    public enum Method: Int32, Sendable {
        /// K - 1 sequential binary probit models.
        case sequential = 0
        /// The multinomial probit with independent utilities (R's default).
        case probitIndependent = 1
        /// The multinomial probit with correlated utilities and their covariance.
        case probit = 2
    }

    /// The method.
    public var method: Method
    /// Sequential: the classes in the order of the binary models (all, or all but the last); `nil`: sorted.
    public var classOrder: [String]?
    /// Probit: the class whose utility is 0; `nil`: the last.
    public var referenceClass: String?
    /// Probit: the prior variance of the covariance's parameters.
    public var gammaVariance: Double
    /// Probit: the degrees of freedom of the prior of the covariance; `nil` for the engine's.
    public var phiDf: Double?
    /// Probit: the scale of the prior of the covariance; `nil` for the engine's.
    public var phiScale: Double?
    /// Probit: the normal vectors of the simulated probabilities of predictions.
    public var numMc: Int

    /// The engine's defaults.
    public init() {
        var m = bart_multiclass_options()
        bart_multiclass_options_default(&m, MemoryLayout<bart_multiclass_options>.size)
        method = Method(rawValue: m.method) ?? .probitIndependent
        classOrder = nil
        referenceClass = nil
        gammaVariance = m.gamma_variance
        phiDf = m.phi_df.isNaN ? nil : m.phi_df
        phiScale = m.phi_scale.isNaN ? nil : m.phi_scale
        numMc = Int(m.num_mc)
    }

    /// Makes the struct for a call with these classes, in the order of their codes. `methodCode` tests the engine's check.
    func withCOptions<R>(classes: [String], methodCode: Int32? = nil, _ body: (UnsafePointer<bart_multiclass_options>) throws -> R) throws -> R {
        func code(_ label: String) throws -> Int32 {
            guard let at = classes.firstIndex(of: label) else { throw BartError.invalidArgument("\"\(label)\" is not a class of the response") }
            return Int32(at)
        }
        var m = bart_multiclass_options()
        bart_multiclass_options_default(&m, MemoryLayout<bart_multiclass_options>.size)
        m.method = methodCode ?? method.rawValue
        if let referenceClass {
            m.reference_class = try code(referenceClass)
        }
        m.gamma_variance = gammaVariance
        m.phi_df = phiDf ?? .nan
        m.phi_scale = phiScale ?? .nan
        m.num_mc = Int32(clamping: numMc)
        let order = try (classOrder ?? []).map(code) + [0]
        let hasOrder = classOrder != nil
        let numOrder = Int32(classOrder?.count ?? 0)
        return try order.withUnsafeBufferPointer { o in
            m.class_order = hasOrder ? o.baseAddress : nil
            m.num_class_order = numOrder
            return try withUnsafePointer(to: &m, body)
        }
    }
}

/// A model of three or more classes, as R's `bartMachine()` with a factor of more than two levels: K - 1 sequential binary probit models, the
/// multinomial probit with independent utilities (R's default), or with correlated utilities. The file holds the class labels, so a loaded model
/// has them. Several threads and tasks can use it at once; its memory is freed with the object.
public final class MulticlassModel: @unchecked Sendable {
    let model: OpaquePointer

    /// Which kind of model it is: one of the kinds `multiclass...`.
    public let kind: ModelKind
    /// The method.
    public let method: MulticlassOptions.Method
    /// The classes, in the order of the columns of the probabilities (sorted).
    public let classLabels: [String]
    /// The number of posterior draws.
    public let numDraws: Int
    /// The number of trees of every forest.
    public let numTrees: Int
    /// The class of every forest and then the last class: sequential, the order of the binary models; probit, the classes of the utilities and
    /// then the reference class.
    public let classOrder: [String]
    /// Probit: the class whose utility is 0; `nil` for the other methods.
    public let referenceClass: String?
    /// The features that the trees split on.
    public let featureNames: [String]
    /// The columns of the data that the model was built with, which new data need too.
    public let trainingColumns: [TrainingColumn]

    init(_ model: OpaquePointer) throws {
        self.model = model
        guard let kind = ModelKind(rawValue: bart_multiclass_kind(model)),
              let method = MulticlassOptions.Method(rawValue: bart_multiclass_method(model)) else {
            bart_multiclass_free(model)
            throw BartError.invalidArgument("the model is of a kind that this version of the package does not know")
        }
        self.kind = kind
        self.method = method
        let labels = (0..<bart_multiclass_num_classes(model)).map { String(cString: bart_multiclass_class_label(model, $0)) }
        classLabels = labels
        numDraws = Int(bart_multiclass_num_samples(model))
        numTrees = Int(bart_multiclass_num_trees(model))
        var order = [Int32](repeating: 0, count: max(1, labels.count))
        let n = Int(bart_multiclass_class_order(model, &order))
        classOrder = order.prefix(n).map { labels[Int($0)] }
        let reference = Int(bart_multiclass_reference_class(model))
        referenceClass = reference < 0 ? nil : labels[reference]
        featureNames = (0..<bart_multiclass_num_features(model)).map { String(cString: bart_multiclass_feature_name(model, $0)) }
        trainingColumns = (0..<bart_multiclass_num_columns(model)).map { j in
            TrainingColumn(name: String(cString: bart_multiclass_column_name(model, j)),
                           levels: (0..<bart_multiclass_column_num_levels(model, j)).map { String(cString: bart_multiclass_column_level(model, j, $0)) })
        }
    }

    deinit {
        bart_multiclass_free(model)
    }

    /// Builds a model.
    /// - Parameters:
    ///   - data: the predictors
    ///   - response: ``Response/classes(_:positive:)`` of three or more classes
    ///   - options: the settings of the fits
    ///   - multiclassOptions: the method and its settings
    ///   - run: the number of threads, the progress function and the flag that stops the call
    public static func fit(_ data: DataTable, _ response: Response, options: BartOptions = BartOptions(),
                           multiclassOptions: MulticlassOptions = MulticlassOptions(), run: RunOptions = RunOptions()) throws -> MulticlassModel {
        try fit(data, response, options: options, multiclassOptions: multiclassOptions, run: run, methodCode: nil)
    }

    static func fit(_ data: DataTable, _ response: Response, options: BartOptions, multiclassOptions: MulticlassOptions, run: RunOptions,
                    methodCode: Int32?) throws -> MulticlassModel {
        guard let classes = response.allClasses else {
            throw BartError.invalidArgument("a multiclass model needs three or more classes; use BartModel.fit() for two")
        }
        guard response.count == data.rowCount else {
            throw BartError.invalidArgument("the response has \(response.count) values, the data \(data.rowCount) rows")
        }
        let y = response.values.map { Int32($0) }
        let threads = try run.threadCount()
        var model: OpaquePointer?
        try data.withTable { table in
            try options.withCOptions(for: data, classification: false) { o in
                try multiclassOptions.withCOptions(classes: classes, methodCode: methodCode) { m in
                    try withCStrings(classes) { labels in
                        try run.run { progress, user in
                            try check(bart_fit_multiclass(table, y, labels, Int32(classes.count), o, m, threads, progress, user, &model))
                        }
                    }
                }
            }
        }
        return try MulticlassModel(model!)
    }

    /// Reads a multiclass model that this or any other package of bartMachine's engine, or R's `bart_machine_save()`, saved.
    public convenience init(contentsOf url: URL) throws {
        try self.init(serialized: Data(contentsOf: url))
    }

    /// Reads a model from the bytes that ``serialized()`` gives.
    public convenience init(serialized data: Data) throws {
        var model: OpaquePointer?
        var none: UInt8 = 0
        try data.withUnsafeBytes { bytes in
            let first = bytes.bindMemory(to: UInt8.self).baseAddress
            try withUnsafePointer(to: &none) { try check(bart_multiclass_deserialize(first ?? $0, data.count, &model)) }
        }
        try self.init(model!)
    }

    /// Saves the model (version 3 of the model file, with the class labels), which the packages of every language and R read.
    public func write(to url: URL) throws {
        try serialized().write(to: url)
    }

    /// The content of the file that ``write(to:)`` writes.
    public func serialized() throws -> Data {
        var size = 0
        try check(bart_multiclass_serialize(model, nil, &size))
        var bytes = [UInt8](repeating: 0, count: max(1, size))
        try check(bart_multiclass_serialize(model, &bytes, &size))
        return Data(bytes.prefix(size))
    }

    private func results(_ data: DataTable, count: Int, stop: StopFlag?, _ call: (OpaquePointer, UnsafeMutablePointer<Double>) -> bart_status) throws -> [Double] {
        var out = [Double](repeating: 0, count: max(1, count))
        try data.withTable { table in
            try RunOptions(threads: 1, stop: stop).run { _, _ in
                try out.withUnsafeMutableBufferPointer { try check(call(table, $0.baseAddress!)) }
            }
        }
        return Array(out.prefix(count))
    }

    /// The posterior mean probability of every class at every row: a row per row of the data and a column per class (``classLabels``).
    public func probabilities(_ data: DataTable, threads: Int? = nil, stop: StopFlag? = nil) throws -> Matrix {
        let n = try RunOptions(threads: threads).threadCount()
        let values = try results(data, count: data.rowCount * classLabels.count, stop: stop) {
            bart_multiclass_probabilities(self.model, $0, n, $1, nil)
        }
        return Matrix(rowCount: data.rowCount, columnCount: classLabels.count, values: values)
    }

    /// Every posterior draw of the probability of every class: by class, a row per row of the data and a column per draw.
    public func probabilityDraws(_ data: DataTable, threads: Int? = nil, stop: StopFlag? = nil) throws -> [String: Matrix] {
        let n = try RunOptions(threads: threads).threadCount()
        let block = data.rowCount * numDraws
        let values = try results(data, count: block * classLabels.count, stop: stop) {
            bart_multiclass_probabilities(self.model, $0, n, nil, $1)
        }
        return Dictionary(uniqueKeysWithValues: classLabels.enumerated().map { k, label in
            (label, Matrix(rowCount: data.rowCount, columnCount: numDraws, values: Array(values[(block * k)..<(block * (k + 1))])))
        })
    }

    /// Central intervals of the probability of every class: by class, an interval per row.
    public func credibleIntervals(_ data: DataTable, confLevel: Double = 0.95, threads: Int? = nil, stop: StopFlag? = nil) throws -> [String: Intervals] {
        let n = try RunOptions(threads: threads).threadCount()
        let rows = data.rowCount
        let ends = try results(data, count: 2 * rows * classLabels.count, stop: stop) {
            bart_multiclass_credible_intervals(self.model, $0, confLevel, n, $1)
        }
        return Dictionary(uniqueKeysWithValues: classLabels.enumerated().map { k, label in
            (label, Intervals(lower: Array(ends[(2 * rows * k)..<(2 * rows * k + rows)]), upper: Array(ends[(2 * rows * k + rows)..<(2 * rows * (k + 1))])))
        })
    }

    /// The most probable class of every row.
    public func classify(_ data: DataTable, threads: Int? = nil) throws -> [String] {
        let p = try probabilities(data, threads: threads)
        return (0..<p.rowCount).map { i in classLabels[p.row(i).indices.max { p[i, $0] < p[i, $1] }!] }
    }

    /// The text R's `summary()` and `print()` show for the model, line for line, ending in a newline: the method, the order of the classes or the
    /// reference class and the mean covariance of the utilities, the size of the training data, how long the build took and the in-sample confusion
    /// matrix. A model that was loaded does not keep its training data, so its text says so, as in R. ``description`` stays one line.
    public func summary() throws -> String {
        try textOf { bart_multiclass_summary(model, $0, $1) }
    }

    /// What fitting gives (none after loading): `p_hat_train` (n x K), `counts` (K x K, actual by predicted), `misclassified`, `brier`,
    /// `log_loss` of the in-sample probabilities, `num_leaves_1`, ... per forest and, for the probit, `sigma22`.
    public func fitResults() throws -> Results {
        var results: OpaquePointer?
        try check(bart_multiclass_fit_results(model, &results))
        return Results(taking: results!)
    }

    /// Probit: the covariance of the utilities of every kept draw, in the order of ``classOrder``: a (K - 1) x (K - 1) matrix per draw. The other
    /// methods have none, and throw.
    public func covariances() throws -> [Matrix] {
        guard method == .probit else {
            // the engine gives nothing for the other methods, without an error
            throw BartError.invalidArgument("a model of the method \(method) has no covariances; only the probit has")
        }
        let d = classLabels.count - 1
        var out = [Double](repeating: 0, count: max(1, d * d * numDraws))
        try check(bart_multiclass_covariances(model, &out))
        return (0..<numDraws).map { Matrix(rowCount: d, columnCount: d, values: Array(out[(d * d * $0)..<(d * d * ($0 + 1))])) }
    }

    /// The errors of probabilities for the classes: `counts` (K x K, actual by predicted), `misclassified`, `brier`, `log_loss`.
    /// - Parameters:
    ///   - y: the class of every row
    ///   - probabilities: a row per row and a column per class, as ``probabilities(_:threads:stop:)`` gives
    ///   - classLabels: the classes of the columns
    public static func errors(_ y: [String], probabilities: Matrix, classLabels: [String]) throws -> Results {
        guard y.count == probabilities.rowCount, classLabels.count == probabilities.columnCount else {
            throw BartError.invalidArgument("the probabilities must have a row per class given and a column per class label")
        }
        let codes = try y.map { v -> Int32 in
            guard let at = classLabels.firstIndex(of: v) else { throw BartError.invalidArgument("\"\(v)\" is not one of the classes") }
            return Int32(at)
        } + [0]
        var results: OpaquePointer?
        try check(bart_multiclass_errors(codes, probabilities.values + [0], Int32(y.count), Int32(classLabels.count), &results))
        return Results(taking: results!)
    }
}

extension MulticlassModel: CustomStringConvertible {
    /// The kind, the classes and the size.
    public var description: String {
        "MulticlassModel(\(kind.label), classes \(classLabels.joined(separator: ", ")), \(numTrees) trees, \(numDraws) draws)"
    }
}
