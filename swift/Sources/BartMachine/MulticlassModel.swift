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
        /// Multinomial logistic regression (Murray 2021), which takes no drawn `k`, warm start or dispersed starts.
        case logit = 3
    }

    /// The method.
    public var multiclassMethod: Method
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
        multiclassMethod = Method(rawValue: m.method) ?? .probitIndependent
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
        m.method = methodCode ?? multiclassMethod.rawValue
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

    fileprivate static func build(_ data: DataTable, _ response: Response, _ options: BartOptions, _ multiclassOptions: MulticlassOptions, _ run: RunOptions,
                              methodCode: Int32? = nil,
                              _ body: (OpaquePointer, [Int32], UnsafePointer<UnsafePointer<CChar>?>, Int32, UnsafePointer<bart_options>,
                                       UnsafePointer<bart_multiclass_options>, bart_progress?, UnsafeMutableRawPointer?) throws -> Void) throws {
        try run.refuseTreeIllustrations("models of three or more classes")
        guard let classes = response.allClasses else {
            throw BartError.invalidArgument("a multiclass model needs three or more classes; use Bart.bartMachine() for two")
        }
        guard response.count == data.rowCount else {
            throw BartError.invalidArgument("the response has \(response.count) values, the data \(data.rowCount) rows")
        }
        let y = response.values.map { Int32($0) }
        try data.withTable { table in
            try options.withCOptions(for: data, classification: false) { o in
                try multiclassOptions.withCOptions(classes: classes, methodCode: methodCode) { m in
                    try withCStrings(classes) { labels in
                        try run.run { progress, user in try body(table, y, labels, Int32(classes.count), o, m, progress, user) }
                    }
                }
            }
        }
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
    public func bartMachineSave(to url: URL) throws {
        try serialized().write(to: url)
    }

    /// The content of the file that ``bartMachineSave(to:)`` writes.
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

    private func warnOfNewData(_ data: DataTable, _ verbose: Bool) throws {
        guard verbose else { return }
        try data.withTable { table in try printWarning(true) { bart_multiclass_new_data_warning(model, table, $0, $1) } }
    }

    /// The posterior mean probability of every class at every row: a row per row of the data and a column per class (``classLabels``). With `verbose`,
    /// this and the functions below print to the standard error R's warning about columns and levels that the training data did not have.
    public func predict(_ data: DataTable, threads: Int? = nil, stop: StopFlag? = nil, verbose: Bool = false) throws -> Matrix {
        try warnOfNewData(data, verbose)
        let n = try RunOptions(threads: threads).threadCount()
        let values = try results(data, count: data.rowCount * classLabels.count, stop: stop) {
            bart_multiclass_probabilities(self.model, $0, n, $1, nil)
        }
        return Matrix(rowCount: data.rowCount, columnCount: classLabels.count, values: values)
    }

    /// Every posterior draw of the probability of every class: by class, a row per row of the data and a column per draw.
    public func bartMachineGetPosterior(_ data: DataTable, threads: Int? = nil, stop: StopFlag? = nil, verbose: Bool = false) throws -> [String: Matrix] {
        try warnOfNewData(data, verbose)
        let n = try RunOptions(threads: threads).threadCount()
        let block = data.rowCount * numDraws
        let values = try results(data, count: block * classLabels.count, stop: stop) {
            bart_multiclass_probabilities(self.model, $0, n, nil, $1)
        }
        return Dictionary(uniqueKeysWithValues: classLabels.enumerated().map { k, label in
            (label, Matrix(rowCount: data.rowCount, columnCount: numDraws, values: Array(values[(block * k)..<(block * (k + 1))])))
        })
    }

    /// R's `pd_plot()`, partial dependence of the class probabilities on a feature: the averages over the rows of the data when the feature has each of the
    /// values, and a figure of a panel per class with one scale.
    /// - Parameters:
    ///   - data: the data to average over, such as the training data
    ///   - j: the feature, one of ``featureNames``
    ///   - values: the values of the feature (R's `levs` are quantiles of it)
    ///   - confLevel: the probability of the credible bands of the figure
    ///   - plot: whether the result has the figure
    ///   - threads: the most threads the engine uses; `nil`: one per processor
    ///   - stop: stops the call from elsewhere
    public func pdPlot(_ data: DataTable, j: String, values: [Double], confLevel: Double = 0.95, plot: Bool = true, threads: Int? = nil,
                       stop: StopFlag? = nil) throws -> MulticlassPartialDependence {
        guard let at = featureNames.firstIndex(of: j) else {
            throw BartError.invalidArgument("the model has no feature \"\(j)\"; it has \(featureNames.joined(separator: ", "))")
        }
        let n = try RunOptions(threads: threads).threadCount(), block = values.count * numDraws
        let all = try results(data, count: block * classLabels.count, stop: stop) {
            bart_multiclass_partial_dependence(self.model, $0, Int32(at), values + [0], Int32(values.count), n, $1)
        }
        let averages = Dictionary(uniqueKeysWithValues: classLabels.enumerated().map { k, label in
            (label, Matrix(rowCount: values.count, columnCount: numDraws, values: Array(all[(block * k)..<(block * (k + 1))])))
        })
        let figure = plot ? try Plots.pdPlotMulticlass(values: values, averages: all, numDraws: numDraws, classLabels: classLabels, feature: j,
                                                                  confLevel: confLevel) : nil
        return MulticlassPartialDependence(values: values, averages: averages, figure: figure)
    }

    /// R's `bart_predict_for_test_data()` for three or more classes: the predictions of rows whose class is known, and their errors, those of
    /// ``errors(_:probabilities:classLabels:)``.
    /// - Parameters:
    ///   - newData: new data
    ///   - newY: the class of every row
    ///   - threads: the most threads the engine uses; `nil`: one per processor
    ///   - stop: stops the call from elsewhere
    ///   - verbose: whether to print to the standard error R's warning about columns and levels that the training data did not have
    public func bartPredictForTestData(_ newData: DataTable, _ newY: [String], threads: Int? = nil, stop: StopFlag? = nil,
                                       verbose: Bool = false) throws -> MulticlassTestPredictions {
        guard newY.count == newData.rowCount else { throw BartError.invalidArgument("newY has \(newY.count) values, the data \(newData.rowCount) rows") }
        try checkLevels(newY, known: classLabels)
        let pHat = try predict(newData, threads: threads, stop: stop, verbose: verbose)
        return MulticlassTestPredictions(yHat: mostProbable(pHat), pHat: pHat, errors: try Self.errors(newY, probabilities: pHat, classLabels: classLabels))
    }

    private func mostProbable(_ p: Matrix) -> [String] {
        (0..<p.rowCount).map { i in classLabels[p.row(i).indices.max { p[i, $0] < p[i, $1] }!] }
    }

    /// How much every forest of the model uses each feature (R's `investigate_var_importance()` of a multiclass model, which fits no other models). A loaded model
    /// has it too.
    /// - Parameter type: what to count: the splits on a feature or the trees that split on it
    public func investigateVarImportance(type: CountType = .splits) throws -> MulticlassImportance {
        var out: OpaquePointer?
        try check(bart_multiclass_inclusion(model, type.rawValue, &out))
        let r = Results(taking: out!), suffix = method == .sequential ? " vs later" : ""
        return MulticlassImportance(featureNames: featureNames, forests: try r.integers("forest_class").map { classLabels[$0] + suffix },
                                    byForest: try r.matrix("by_forest"), mean: try r.vector("mean"))
    }

    /// Central intervals of the probability of every class: by class, an interval per row.
    public func calcCredibleIntervals(_ data: DataTable, confLevel: Double = 0.95, threads: Int? = nil, stop: StopFlag? = nil,
                                  verbose: Bool = false) throws -> [String: Intervals] {
        try warnOfNewData(data, verbose)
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
    public func predictClass(_ data: DataTable, threads: Int? = nil, verbose: Bool = false) throws -> [String] {
        mostProbable(try predict(data, threads: threads, verbose: verbose))
    }

    /// The text R's `summary()` and `print()` show for the model, line for line, ending in a newline: the method, the order of the classes or the
    /// reference class and the mean covariance of the utilities, the size of the training data, how long the build took and the in-sample confusion
    /// matrix. A model that was loaded does not keep its training data, so its text says so, as in R. ``description`` stays one line.
    /// - Parameters:
    ///   - test: rows that the model was not fitted to and their classes, for the held-out share misclassified and multiclass Brier score, as R's; `nil`: none
    ///   - threads: the most threads of the predictions of these rows; `nil`: one per processor
    public func summary(test: HeldOutData? = nil, threads: Int? = nil) throws -> String {
        let text = try textOf { bart_multiclass_summary(model, $0, $1) }
        return try test.map { try heldOut($0, text, threads).text } ?? text
    }

    /// R's `bart_machine_convergence_diagnostics()` of a multiclass model and its `print()`: the number of leaves of every forest and the probability of
    /// every class at the rows. The results are those of a ``BartModel`` and `class`, the place of the class of each quantity in ``classLabels``, from 0
    /// (for the leaves, that of the forest). Only for a model that this program built: a file has no record of the chains.
    /// - Parameters:
    ///   - training: the data the model was fitted to, to check the probabilities at training rows; `nil` not to
    ///   - numRows: the number of evenly spaced training rows checked (R's `num_rows`)
    ///   - rows: the training rows to check instead, counted from 0
    ///   - rhatThreshold: R-hat above which a quantity is flagged
    ///   - gewekeFrac1: the share of the first draws of a chain in Geweke's test
    ///   - gewekeFrac2: the share of the last draws
    ///   - gewekeZThreshold: |z| above which a quantity is flagged
    ///   - maxRowsShown: the most flagged rows that the text lists
    ///   - threads: the most threads the engine uses; `nil`: one per processor
    public func bartMachineConvergenceDiagnostics(training: DataTable? = nil, numRows: Int = 50, rows: [Int]? = nil, rhatThreshold: Double = 1.01,
                                       gewekeFrac1: Double = 0.1, gewekeFrac2: Double = 0.5, gewekeZThreshold: Double = 1.96, maxRowsShown: Int = 10,
                                       threads: Int? = nil) throws -> ConvergenceDiagnostics {
        let n = try RunOptions(threads: threads).threadCount()
        return try ConvergenceDiagnostics.of(training, numRows, rows, {
            bart_multiclass_convergence_diagnostics(model, $0, $1, $2, rhatThreshold, gewekeFrac1, gewekeFrac2, gewekeZThreshold, n, &$3)
        }, { bart_multiclass_convergence_text(model, $0, Int32(clamping: maxRowsShown), $1, $2) })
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
    ///   - probabilities: a row per row and a column per class, as ``predict(_:threads:stop:verbose:)`` gives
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

extension MulticlassModel {
    /// R's `cov_importance_test()` for three or more classes: compares the in-sample multiclass Brier score of the model of the data with those of models of
    /// permuted data. R has no early stop here.
    /// - Parameters:
    ///   - data: the predictors
    ///   - response: three or more classes (``Response/classes(_:positive:)``)
    ///   - options: the settings of the fits
    ///   - multiclassOptions: the method and its settings
    ///   - covariates: the columns whose rows are permuted together; empty to permute the response instead
    ///   - numPermutations: the number of models of permuted data
    ///   - run: the threads and the progress function
    /// - Returns: the scores and the p-value; the smaller a score, the better the fit
    public static func covImportanceTest(_ data: DataTable, _ response: Response, options: BartOptions = BartOptions(),
                                       multiclassOptions: MulticlassOptions = MulticlassOptions(), covariates: [String] = [], numPermutations: Int = 100,
                                       run: RunOptions = RunOptions()) throws -> PermutationTest {
        let at = try covariates.map(data.index(of:)) + [0] // never empty, so that there is an address
        var fit = 0.0, pValue = 0.0
        var permuted = [Double](repeating: 0, count: max(1, numPermutations))
        try build(data, response, options, multiclassOptions, run) { table, y, labels, k, o, m, progress, user in
            try check(bart_multiclass_permutation_test(table, y, labels, k, o, m, at, Int32(covariates.count), Int32(clamping: numPermutations), try run.threadCount(),
                                                       progress, user, &fit, &permuted, &pValue))
        }
        return PermutationTest(fit: fit, permutedFits: permuted, pValue: pValue)
    }
}

/// The result of ``MulticlassModel/investigateVarImportance(type:)``: how much the forests of a multiclass model use each feature.
public struct MulticlassImportance: Sendable {
    /// The features, in the order of the model.
    public let featureNames: [String]
    /// The class of every forest; of a sequential model followed by `" vs later"`.
    public let forests: [String]
    /// The share of every feature (columns) in every forest (rows).
    public let byForest: Matrix
    /// The average share of every feature over the forests, by which R sorts the features.
    public let mean: [Double]
}

extension Bart {
    /// Builds a model of three or more classes, as R's `bartMachine()` of a factor with as many levels, by the method of the options.
    /// - Parameters:
    ///   - data: the predictors
    ///   - response: ``Response/classes(_:positive:)`` of three or more classes
    ///   - options: the settings of the fits
    ///   - multiclassOptions: the method and its settings
    ///   - run: the number of threads, the progress function and the flag that stops the call
    public static func bartMachineMulticlass(_ data: DataTable, _ response: Response, options: BartOptions = BartOptions(),
                           multiclassOptions: MulticlassOptions = MulticlassOptions(), run: RunOptions = RunOptions()) throws -> MulticlassModel {
        try bartMachineMulticlass(data, response, options: options, multiclassOptions: multiclassOptions, run: run, methodCode: nil)
    }

    static func bartMachineMulticlass(_ data: DataTable, _ response: Response, options: BartOptions, multiclassOptions: MulticlassOptions, run: RunOptions,
                    methodCode: Int32?) throws -> MulticlassModel {
        var model: OpaquePointer?
        try MulticlassModel.build(data, response, options, multiclassOptions, run, methodCode: methodCode) { table, y, labels, numClasses, o, m, progress, user in
            try printMessages(run.verbose) { bart_multiclass_fit_messages(numClasses, m, $0, $1) }
            try check(bart_fit_multiclass(table, y, labels, numClasses, o, m, try run.threadCount(), progress, user, &model))
        }
        return try MulticlassModel(model!)
    }

    /// R's `bartMachineCV()` for three or more classes: tries every combination of numbers of trees, k and alpha by cross-validation and builds the model of
    /// all rows with the best one. The other values of ``CvOptions`` and the searches are for regression and two classes. The models of the folds have
    /// the settings of the model that is then built, so k is fixed unless ``BartOptions/sampleK`` is `true`.
    /// - Parameters:
    ///   - data: the predictors
    ///   - response: ``Response/classes(_:positive:)`` of three or more classes
    ///   - options: the settings that the cross-validation does not choose
    ///   - multiclassOptions: the method and its settings
    ///   - cvOptions: the settings to try, the folds and the loss
    ///   - run: the number of threads, the progress function and the flag that stops the call
    public static func bartMachineMulticlassCV(_ data: DataTable, _ response: Response, options: BartOptions = BartOptions(),
                             multiclassOptions: MulticlassOptions = MulticlassOptions(), cvOptions: CvOptions = CvOptions(),
                             run: RunOptions = RunOptions()) throws -> CvFit<MulticlassModel> {
        try cvOptions.withCOptions(rows: data.rowCount) { cv in
            var fit: CvFit<MulticlassModel>?
            try MulticlassModel.build(data, response, options, multiclassOptions, run) { table, y, labels, numClasses, o, m, progress, user in
                try printMessages(run.verbose) { bart_multiclass_cv_messages(o, m, cv, nil, $0, $1) }
                var handle: OpaquePointer?, stats: OpaquePointer?
                try check(bart_fit_multiclass_cv(table, y, labels, numClasses, o, m, cv, try run.threadCount(), progress, user, &handle, &stats))
                let found = stats!
                let built = Result {
                    let model = try MulticlassModel(handle!)
                    try printMessages(run.verbose) { bart_multiclass_cv_messages(o, m, cv, found, $0, $1) }
                    try printMessages(run.verbose) { bart_multiclass_fit_messages(numClasses, m, $0, $1) }
                    return model
                }
                let results = Results(taking: found)  // frees them, also when the message failed
                fit = try CvFit(try built.get(), results)
            }
            return fit!
        }
    }
}

/// The result of ``MulticlassModel/pdPlot(_:j:values:confLevel:plot:threads:stop:)``.
public struct MulticlassPartialDependence: Sendable {
    /// The values of the feature.
    public let values: [Double]
    /// By class, a matrix with a row per value and a column per posterior draw.
    public let averages: [String: Matrix]
    /// R's plot, a panel per class; `nil` with `plot: false`.
    public let figure: Figure?
}

/// The result of ``MulticlassModel/bartPredictForTestData(_:_:threads:stop:verbose:)``: the predictions of rows of known classes and the errors of them.
public struct MulticlassTestPredictions: Sendable {
    /// The most probable class of every row (R's `y_hat`).
    public let yHat: [String]
    /// The probabilities: a row per row and a column per class, in the order of ``MulticlassModel/classLabels`` (R's `p_hat`).
    public let pHat: Matrix
    /// The errors: `counts` (K x K, actual by predicted), `misclassified`, `brier`, `log_loss`.
    public let errors: Results
}
