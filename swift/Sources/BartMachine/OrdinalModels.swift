import CBart
import Foundation

// What is done with many models of an ordinal response, and the partial dependence of one: R's functions of an ordered factor of three or more levels

/// The result of ``Bart/kFoldCv(_:_:labels:options:extendedOptions:grid:kFolds:foldsVec:lossFunction:run:)`` of an ordinal response. The errors have a value per point of the grid.
public struct OrdinalCrossValidation: Sendable {
    /// By point, the out-of-fold probability of every label (columns, from the lowest) for every row (R's `phat`).
    public let probabilities: [Matrix]
    /// The place of the most probable label in the labels, from 0: a row per row of the data and a column per point.
    public let predictions: Matrix
    /// The fold of every row, from 0.
    public let folds: [Int]
    /// By point, the confusion matrix with the shares of errors in its last row and column.
    public let confusionMatrix: [ConfusionMatrix]
    /// The share of rows whose label is predicted wrongly, rounded to 3 decimals as in R.
    public let misclassificationError: [Double]
    /// The sum over the cutpoints of the Brier scores of P(y <= label).
    public let rankedProbabilityScore: [Double]
    /// The multiclass Brier score.
    public let brierScore: [Double]
    /// The mean negative log likelihood.
    public let logLoss: [Double]
    /// The error that decides, which the loss function names.
    public let oosError: [Double]
    /// The point with the smallest ``oosError``, the first of ties; -1 if it is defined for none.
    public let best: Int
    /// The settings of the points.
    public let points: [BartOptions]

    init(_ r: Results, labels: [String], points: [BartOptions]) throws {
        func split(_ name: String, _ rows: Int, _ columns: Int) throws -> [Matrix] {
            let all = try r.vector(name), size = rows * columns
            return points.indices.map { Matrix(rowCount: rows, columnCount: columns, values: Array(all[(size * $0)..<(size * ($0 + 1))])) }
        }
        predictions = try r.matrix("y_hat")
        probabilities = try split("phat", predictions.rowCount, labels.count)
        folds = try r.integers("folds").map { $0 - 1 }  // C counts the folds from 1
        confusionMatrix = try split("confusion_matrix", labels.count + 1, labels.count + 1).map { ConfusionMatrix(classes: labels, values: $0) }
        misclassificationError = try r.vector("misclassification_error")
        rankedProbabilityScore = try r.vector("ranked_probability_score")
        brierScore = try r.vector("brier_score")
        logLoss = try r.vector("log_loss")
        oosError = try r.vector("oos_error")
        let point = try r.scalar("best")
        best = point.isNaN ? -1 : Int(point)
        self.points = points
    }
}

/// What ``ExtendedModel/pdPlot(_:j:values:confLevel:plot:threads:stop:)`` gives of an ordinal model.
public struct OrdinalPartialDependence: Sendable {
    /// Those that the feature was set to.
    public let values: [Double]
    /// By label, its average probability over the rows of the data: a row per value and a column per posterior draw.
    public let averages: [String: Matrix]
    /// The average latent mean, whose larger values mean higher labels: a row per value and a column per posterior draw.
    public let latent: Matrix
    /// R's plot of the probabilities, a panel per label; `nil` with `plot: false`.
    public let figure: Figure?
}

/// The arguments that all functions of the engine for an ordinal response share.
struct OrdinalCall {
    let table: OpaquePointer
    let level: UnsafePointer<Int32>
    let names: UnsafePointer<UnsafePointer<CChar>?>
    let count: Int32
    let o: UnsafePointer<bart_options>
    let e: UnsafePointer<bart_extended_options>

    /// What the trees split on: linear covariates and the random intercepts are no features.
    func featureNames() throws -> [String] {
        var size = 0
        try check(bart_ordinal_feature_names_of(table, o, e, nil, &size))
        var names = [CChar](repeating: 0, count: max(1, size))
        try check(bart_ordinal_feature_names_of(table, o, e, &names, &size))
        return names.prefix(size).split(separator: 0, omittingEmptySubsequences: false).dropLast()
            .map { String(decoding: $0.map { UInt8(bitPattern: $0) }, as: UTF8.self) }
    }
}

func withOrdinalCall<R>(_ data: DataTable, _ response: [String], _ labels: [String], _ options: BartOptions, _ extendedOptions: ExtendedOptions,
                        _ body: (OrdinalCall) throws -> R) throws -> R {
    guard response.count == data.rowCount else {
        throw BartError.invalidArgument("the response has \(response.count) values, the data \(data.rowCount) rows")
    }
    let level = try response.map { v -> Int32 in
        guard let at = labels.firstIndex(of: v) else { throw BartError.invalidArgument("\"\(v)\" is not one of the labels") }
        return Int32(at)
    }
    return try data.withTable { table in
        try options.withCOptions(for: data, classification: false) { o in
            try extendedOptions.withCOptions(y: nil, rows: data.rowCount) { e in
                try withCStrings(labels) { names in
                    try (level + [0]).withUnsafeBufferPointer { level in  // never empty, so that there is an address
                        try body(OrdinalCall(table: table, level: level.baseAddress!, names: names, count: Int32(labels.count), o: o, e: e))
                    }
                }
            }
        }
    }
}

extension Bart {
    private typealias ResultsCall = (OrdinalCall, Int32, bart_progress?, UnsafeMutableRawPointer?, UnsafeMutablePointer<OpaquePointer?>) -> bart_status

    /// The results of a call of the engine, with the names of the features that the trees split on.
    private static func ordinalResults(_ data: DataTable, _ response: [String], _ labels: [String], _ options: BartOptions, _ extendedOptions: ExtendedOptions,
                                       _ run: RunOptions, _ call: ResultsCall) throws -> (Results, [String]) {
        var out: OpaquePointer?
        let features = try withOrdinalCall(data, response, labels, options, extendedOptions) { c in
            let threads = try run.threadCount(), features = try c.featureNames()
            try run.run { progress, user in try check(call(c, threads, progress, user, &out)) }
            return features
        }
        return (Results(taking: out!), features)
    }

    /// R's `k_fold_cv()` of an ordinal response, at every point of a grid without `nu` and `q`.
    /// - Parameters:
    ///   - data: the predictors
    ///   - response: the label of every row
    ///   - labels: the labels from the lowest to the highest
    ///   - options: the settings that the grid does not change
    ///   - extendedOptions: the link, and a linear part or random intercepts, if any
    ///   - grid: the values to compare
    ///   - kFolds: the number of random folds (with a seed, always the same ones)
    ///   - foldsVec: the fold of every row, from 0, in place of random ones
    ///   - lossFunction: the error that decides the best point; `nil`: the ranked probability score
    ///   - run: the number of threads, the progress function and the flag that stops the call
    public static func kFoldCv(_ data: DataTable, _ response: [String], labels: [String], options: BartOptions = BartOptions(),
                               extendedOptions: ExtendedOptions = ExtendedOptions(), grid: Grid = Grid(), kFolds: Int = 5, foldsVec: [Int]? = nil,
                               lossFunction: CvOptions.Loss? = nil, run: RunOptions = RunOptions()) throws -> OrdinalCrossValidation {
        guard !grid.setsNuOrQ else { throw BartError.invalidArgument("a grid for an ordinal response cannot have nu and q") }
        let points = grid.points(from: options)
        guard !points.isEmpty else { throw BartError.invalidArgument("the grid has no points") }
        let (fold, numFolds) = try foldsForC(kFolds, foldsVec, rows: data.rowCount)
        let k = points.map { $0.k ?? .nan }, alpha = points.map(\.alpha), trees = points.map { Int32(clamping: $0.numTrees) }
        let loss = (lossFunction ?? .rankedProbability).rawValue
        let (r, _) = try ordinalResults(data, response, labels, options, extendedOptions, run) { c, threads, progress, user, out in
            k.withUnsafeBufferPointer { k in
                alpha.withUnsafeBufferPointer { alpha in
                    trees.withUnsafeBufferPointer { trees in
                        var g = bart_grid(num_points: Int32(points.count), k: k.baseAddress, q: nil, nu: nil, alpha: alpha.baseAddress, num_trees: trees.baseAddress)
                        return bart_ordinal_k_fold_cv(c.table, c.level, c.names, c.count, c.o, c.e, &g, fold, numFolds, loss, threads, progress, user, out)
                    }
                }
            }
        }
        return try OrdinalCrossValidation(r, labels: labels, points: points)
    }

    /// R's `bartMachineCV()` of an ordinal response: tries settings by cross-validation, on a grid or by a search, and builds the model of all rows with the best one.
    /// - Parameters:
    ///   - data: the predictors
    ///   - response: the label of every row
    ///   - labels: the labels from the lowest to the highest
    ///   - options: the settings that the cross-validation does not choose
    ///   - extendedOptions: the link, and a linear part or random intercepts, if any
    ///   - cvOptions: the settings to try, without ``CvOptions/nuQCvs`` and, with the cloglog link, whose prior has no `k`, with at most one of
    ///     ``CvOptions/kCvs``; the folds, the search and the loss, by default the ranked probability score
    ///   - run: the number of threads, the progress function and the flag that stops the call
    public static func bartMachineCV(_ data: DataTable, _ response: [String], labels: [String], options: BartOptions = BartOptions(),
                                     extendedOptions: ExtendedOptions = ExtendedOptions(), cvOptions: CvOptions = CvOptions(),
                                     run: RunOptions = RunOptions()) throws -> CvFit<ExtendedModel> {
        try cvOptions.withCOptions(rows: data.rowCount, defaultLoss: .rankedProbability) { cv in
            try withOrdinalCall(data, response, labels, options, extendedOptions) { c in
                try printMessages(run.verbose) { bart_ordinal_cv_messages(c.o, c.e, cv, nil, $0, $1) }
                var handle: OpaquePointer?, stats: OpaquePointer?
                let threads = try run.threadCount()
                try run.run { progress, user in
                    try check(bart_fit_ordinal_cv(c.table, c.level, c.names, c.count, c.o, c.e, cv, threads, progress, user, &handle, &stats))
                }
                let found = stats!
                let printed = Result { try printMessages(run.verbose) { bart_ordinal_cv_messages(c.o, c.e, cv, found, $0, $1) } }
                let results = Results(taking: found)  // frees them, also when the message failed
                let model = try ExtendedModel(handle!)
                try printed.get()
                let made = try CvFit(model, results)
                if run.verbose { // the messages of the model that is built with the chosen setting
                    var o = c.o.pointee
                    let cuts = try results.vector("num_cuts")[0]
                    o.num_trees = Int32(try results.vector("num_trees")[0])
                    o.num_cuts = cuts.isNaN ? 0 : Int32(cuts)  // NaN: the values of the data
                    try printMessages(true) { bart_extended_fit_messages(c.table, &o, c.e, 1, nil, 0, $0, $1) }
                }
                if run.printTreeIllustrations { _ = try model.trees().illustrated(run) }
                return made
            }
        }
    }

    /// R's `cov_importance_test()` of an ordinal response. The fits are in-sample ranked probability scores, small for a good fit.
    /// - Parameters:
    ///   - data: the predictors
    ///   - response: the label of every row
    ///   - labels: the labels from the lowest to the highest
    ///   - options: the settings of the models
    ///   - extendedOptions: the link, and a linear part or random intercepts, if any
    ///   - covariates: the columns to test, which can be linear covariates and that of the random intercepts too; none for all of them, by permuting the response
    ///   - numPermutations: the number of models of permuted data
    ///   - stopAlpha: R's `stop_alpha`: stop once the p-value is above it whatever the rest gives; NaN never to stop
    ///   - run: the number of threads, the progress function and the flag that stops the call
    public static func covImportanceTest(_ data: DataTable, _ response: [String], labels: [String], options: BartOptions = BartOptions(),
                                         extendedOptions: ExtendedOptions = ExtendedOptions(), covariates: [String] = [], numPermutations: Int,
                                         stopAlpha: Double = .nan, run: RunOptions = RunOptions()) throws -> PermutationTest {
        let stopAfter = try permutationStopAfter(stopAlpha, numPermutations: numPermutations)
        let at = try covariates.map(data.index(of:)) + [0] // never empty, so that there is an address
        var fit = 0.0, pValue = 0.0
        var done: Int32 = 0
        var permuted = [Double](repeating: 0, count: max(1, numPermutations))
        try withOrdinalCall(data, response, labels, options, extendedOptions) { c in
            let threads = try run.threadCount()
            try run.run { progress, user in
                try check(bart_ordinal_permutation_test(c.table, c.level, c.names, c.count, c.o, c.e, at, Int32(covariates.count), int32(numPermutations), int32(stopAfter),
                                                        threads, progress, user, &fit, &permuted, &done, &pValue))
            }
        }
        return PermutationTest(fit: fit, permutedFits: Array(permuted.prefix(Int(done))), pValue: pValue)
    }

    /// R's `investigate_var_importance()` of an ordinal response. Linear covariates and random intercepts are no features.
    /// - Parameters:
    ///   - data: the predictors
    ///   - response: the label of every row
    ///   - labels: the labels from the lowest to the highest
    ///   - options: the settings of the models, except for the number of trees
    ///   - extendedOptions: the link, and a linear part or random intercepts, if any
    ///   - numReplicates: the number of models
    ///   - numTrees: the number of trees of every model
    ///   - type: what to count: the splits on a feature or the trees that split on it
    ///   - run: the number of threads, the progress function and the flag that stops the call
    public static func investigateVarImportance(_ data: DataTable, _ response: [String], labels: [String], options: BartOptions = BartOptions(),
                                                extendedOptions: ExtendedOptions = ExtendedOptions(), numReplicates: Int = 5, numTrees: Int = 20,
                                                type: CountType = .splits, run: RunOptions = RunOptions()) throws -> VariableImportance {
        var settings = options
        settings.numTrees = numTrees
        let (r, features) = try ordinalResults(data, response, labels, settings, extendedOptions, run) { c, threads, progress, user, out in
            bart_ordinal_replicate_inclusion(c.table, c.level, c.names, c.count, c.o, c.e, int32(numReplicates), type.rawValue, threads, progress, user, out)
        }
        return VariableImportance(featureNames: features, inclusion: try r.matrix("inclusion"))
    }

    /// R's `interaction_investigator()` of an ordinal response.
    /// - Parameters:
    ///   - data: the predictors
    ///   - response: the label of every row
    ///   - labels: the labels from the lowest to the highest
    ///   - options: the settings of the models, except for the number of trees
    ///   - extendedOptions: the link, and a linear part or random intercepts, if any
    ///   - numReplicates: the number of models
    ///   - numTrees: the number of trees of every model
    ///   - run: the number of threads, the progress function and the flag that stops the call
    public static func interactionInvestigator(_ data: DataTable, _ response: [String], labels: [String], options: BartOptions = BartOptions(),
                                               extendedOptions: ExtendedOptions = ExtendedOptions(), numReplicates: Int = 5, numTrees: Int = 20,
                                               run: RunOptions = RunOptions()) throws -> Interactions {
        var settings = options
        settings.numTrees = numTrees
        let (r, features) = try ordinalResults(data, response, labels, settings, extendedOptions, run) { c, threads, progress, user, out in
            bart_ordinal_replicate_interactions(c.table, c.level, c.names, c.count, c.o, c.e, int32(numReplicates), threads, progress, user, out)
        }
        return Interactions(featureNames: features, mean: try r.matrix("mean"), sd: try r.matrix("sd"), numReplicates: numReplicates)
    }

    /// R's `var_selection_by_permute()` of an ordinal response. The selection is among the features of the trees: linear covariates and random intercepts are in every model. As in
    /// R the models have one chain per thread, so the result depends on the number of threads.
    /// - Parameters:
    ///   - data: the predictors
    ///   - response: the label of every row
    ///   - labels: the labels from the lowest to the highest
    ///   - options: the settings of the models, except for the number of trees
    ///   - extendedOptions: the link, and a linear part or random intercepts, if any
    ///   - numReplicates: the number of models whose shares of splits are averaged
    ///   - numPermutations: the number of models of a permuted response
    ///   - numTrees: the number of trees of every model
    ///   - alpha: the level of the rules
    ///   - run: the number of threads, the progress function and the flag that stops the call
    public static func varSelectionByPermute(_ data: DataTable, _ response: [String], labels: [String], options: BartOptions = BartOptions(),
                                             extendedOptions: ExtendedOptions = ExtendedOptions(), numReplicates: Int, numPermutations: Int, numTrees: Int,
                                             alpha: Double = 0.05, run: RunOptions = RunOptions()) throws -> VariableSelection {
        try warnOfPermutations(numPermutations, alpha, run)
        let (r, features) = try ordinalResults(data, response, labels, options, extendedOptions, run) { c, threads, progress, user, out in
            bart_ordinal_select_variables(c.table, c.level, c.names, c.count, c.o, c.e, int32(numReplicates), int32(numPermutations), int32(numTrees), alpha, threads,
                                          progress, user, out)
        }
        let flags = try r.matrix("chosen")
        let rule = { (j: Int) in features.indices.filter { flags[$0, j] != 0 }.map { features[$0] } }
        // the engine's order of the rules: local, global max, global SE
        return VariableSelection(featureNames: features, inclusion: try r.vector("inclusion"), local: rule(0), globalSe: rule(2), globalMax: rule(1),
                                 localCutoffs: try r.vector("local_cutoffs"), globalSeCutoffs: try r.vector("global_se_cutoffs"),
                                 globalMaxCutoff: try r.scalar("global_max_cutoff"))
    }

    /// R's `var_selection_by_permute_cv()` of an ordinal response: the rules are compared by the ranked probability score, summed over the rows of a fold.
    /// - Parameters:
    ///   - data: the predictors
    ///   - response: the label of every row
    ///   - labels: the labels from the lowest to the highest
    ///   - options: the settings of the models, except for the numbers of trees
    ///   - extendedOptions: the link, and a linear part or random intercepts, if any
    ///   - kFolds: the number of random folds (with a seed, always the same ones)
    ///   - foldsVec: the fold of every row, from 0, in place of random ones
    ///   - numReplicates: the number of models whose shares of splits are averaged
    ///   - numPermutations: the number of models of a permuted response
    ///   - numTrees: the number of trees of the models that select
    ///   - alpha: the level of the rules
    ///   - numTreesFinal: the number of trees of the models that predict
    ///   - run: the number of threads, the progress function and the flag that stops the call
    public static func varSelectionByPermuteCv(_ data: DataTable, _ response: [String], labels: [String], options: BartOptions = BartOptions(),
                                               extendedOptions: ExtendedOptions = ExtendedOptions(), kFolds: Int = 5, foldsVec: [Int]? = nil, numReplicates: Int = 5,
                                               numPermutations: Int = 100, numTrees: Int = 20, alpha: Double = 0.05, numTreesFinal: Int = 50,
                                               run: RunOptions = RunOptions()) throws -> VariableSelectionCv {
        try warnOfPermutations(numPermutations, alpha, run)
        let (fold, numFolds) = try foldsForC(kFolds, foldsVec, rows: data.rowCount)
        let (r, features) = try ordinalResults(data, response, labels, options, extendedOptions, run) { c, threads, progress, user, out in
            bart_ordinal_select_variables_cv(c.table, c.level, c.names, c.count, c.o, c.e, fold, numFolds, int32(numReplicates), int32(numPermutations), int32(numTrees), alpha,
                                             int32(numTreesFinal), threads, progress, user, out)
        }
        return try VariableSelectionCv(r, featureNames: features)
    }
}

extension ExtendedModel {
    /// R's `pd_plot()` of an ordinal model: the averages over the rows of the data of the probability of every label and of the latent mean when a feature has each of some values.
    /// - Parameters:
    ///   - data: the rows to average over; R's are the training data
    ///   - j: a feature of ``trees()`` or a linear covariate
    ///   - values: the values to set it to
    ///   - confLevel: the probability of the bands of the plot
    ///   - plot: whether to draw R's plot of the probabilities too
    ///   - threads: the most threads the engine uses; `nil`: one per processor
    ///   - stop: stops the call from elsewhere
    public func pdPlot(_ data: DataTable, j: String, values: [Double], confLevel: Double = 0.95, plot: Bool = true, threads: Int? = nil,
                       stop: StopFlag? = nil) throws -> OrdinalPartialDependence {
        guard kind == .ordinal else {
            throw BartError.invalidArgument("pdPlot is for ordinal models here: R has none for the others with additions to the sampler")
        }
        let names = try trees().featureNames + linearCovariates
        guard let at = names.firstIndex(of: j) else {
            throw BartError.invalidArgument("the model has no feature \"\(j)\"; it has \(names.joined(separator: ", "))")
        }
        let n = try RunOptions(threads: threads).threadCount(), block = values.count * numDraws
        let r = try take(data, stop, false) { bart_ordinal_partial_dependence(model, $0, Int32(at), values + [0], Int32(values.count), n, &$1) }
        let all = try r.vector("averages")
        let averages = Dictionary(uniqueKeysWithValues: labels.enumerated().map { k, label in
            (label, Matrix(rowCount: values.count, columnCount: numDraws, values: Array(all[(block * k)..<(block * (k + 1))])))
        })
        let figure = plot ? try Plots.pdPlotMulticlass(values: values, averages: all, numDraws: numDraws, classLabels: labels, feature: j,
                                                                  confLevel: confLevel) : nil
        return OrdinalPartialDependence(values: values, averages: averages, latent: try r.matrix("latent"), figure: figure)
    }
}
