import CBart
import Foundation

/// R's `confusion_matrix` of out-of-fold predictions of two classes.
public struct ConfusionMatrix: Sendable, Equatable {
    /// The class whose probability is predicted, then the other: the names of the first two rows (the actual classes) and of the first two columns
    /// (the predicted ones).
    public let classes: [String]
    /// 3 x 3: the counts and, in the last column and the last row, the shares of errors, rounded to 3 decimals as in R.
    public let values: Matrix
}

/// The result of ``Bart/kFoldCv(_:_:options:extendedOptions:grid:kFolds:foldsVec:lossFunction:probRuleClass:summarizePosteriorVia:run:)``: the out-of-fold predictions and the errors of R's `k_fold_cv()` at
/// every point of the grid, computed by the engine. The errors of regression are `nil` for classification, and those of classification for
/// regression.
public struct CrossValidation: Sendable {
    /// The out-of-fold prediction for every row of the data (rows) at every point of the grid (columns); for classification, probabilities.
    public let predictions: Matrix
    /// The fold of every row, from 0.
    public let folds: [Int]
    /// Regression: the sum of the absolute errors at every point (R's `L1_err`).
    public let l1Err: [Double]?
    /// Regression: the sum of the squared errors (`L2_err`).
    public let l2Err: [Double]?
    /// Regression: the root mean squared error.
    public let rmse: [Double]?
    /// Regression: the pseudo R^2 (`PseudoRsq`).
    public let pseudoRsq: [Double]?
    /// Regression of a quantile (``BartOptions/quantile``), for which the four above are `nil`: the errors at every point.
    public let quantileErrors: [QuantileErrors]?
    /// Classification: a confusion matrix per point.
    public let confusionMatrix: [ConfusionMatrix]?
    /// Classification: the share of rows whose class is predicted wrongly, rounded to 3 decimals as in R.
    public let misclassificationError: [Double]?
    /// Classification: the Brier score.
    public let brierScore: [Double]?
    /// Classification: the mean negative log likelihood.
    public let logLoss: [Double]?
    /// Regression with the loss ``CvOptions/Loss/logDensity``: the mean log predictive density of the responses at every point (larger is better).
    public let logDensity: [Double]?
    /// Regression with this loss: the log predictive density of every response (rows) at every point (columns), on the scale of the response.
    public let pointwiseLogDensity: Matrix?
    /// The error that decides at every point: the RMSE, the check loss of a quantile or what `lossFunction` names (for classification the Brier score by default;
    /// minus ``logDensity``).
    public let oosError: [Double]
    /// The point with the smallest ``oosError``, from 0; -1 if none is defined.
    public let best: Int
    /// The options at every point.
    public let points: [BartOptions]

    /// The error that decides at every point: ``oosError``.
    public var errors: [Double] { oosError }

    init(_ r: Results, classLabels: ClassLabels?, points: [BartOptions]) throws {
        predictions = try r.matrix("y_hat")
        folds = try r.integers("folds").map { $0 - 1 }  // C counts the folds from 1
        l1Err = r["L1_err"]?.values
        l2Err = r["L2_err"]?.values
        rmse = r["rmse"]?.values
        pseudoRsq = r["PseudoRsq"]?.values
        quantileErrors = try r["check_loss"].map { loss in
            let pseudoR1 = try r.vector("PseudoR1"), below = try r.vector("share_below")
            return loss.values.indices.map { QuantileErrors(checkLoss: loss.values[$0], pseudoR1: pseudoR1[$0], shareBelow: below[$0]) }
        }
        confusionMatrix = try classLabels.map { labels in
            let all = try r.vector("confusion_matrix")
            return points.indices.map { g in
                ConfusionMatrix(classes: [labels.positive, labels.negative],
                                values: Matrix(rowCount: 3, columnCount: 3, values: Array(all[(9 * g)..<(9 * g + 9)])))
            }
        }
        misclassificationError = r["misclassification_error"]?.values
        brierScore = r["brier_score"]?.values
        logLoss = r["log_loss"]?.values
        logDensity = r["log_density"]?.values
        pointwiseLogDensity = try r["pointwise_log_density"].map { _ in try r.matrix("pointwise_log_density") }
        oosError = try r.vector("oos_error")
        let point = try r.scalar("best")
        best = point.isNaN ? -1 : Int(point)
        self.points = points
    }
}

/// How the posterior draws of a row become the one number that is predicted (R's `summarize_posterior_via`), for regression. Of a model of the logarithm of the response the draws are those of
/// E(y | x), on the scale of the response. For most models the three are close; for a model of the logarithm whose noise depends on the predictors use the median, as a few extreme draws can
/// make the mean far too large.
public enum SummarizePosteriorVia: Int32, Sendable {
    /// Their mean (the default).
    case mean = 0
    /// Their median: the middle draw, or the mean of the two in the middle.
    case median = 1
    /// Their mode: the peak of a kernel density of the draws, which takes some milliseconds per row.
    case mode = 2
}

/// Prints R's warning about means of a model of the logarithm of the response that a few extreme draws rule, if it is asked for and the results have any.
func warnOfUnreliableMeans(_ results: Results, rows: Int, _ verbose: Bool) throws {
    guard verbose, let most = results["unreliable_means"]?.values.max() else { return }
    try printWarning(verbose) { bart_unreliable_means_warning(Int32(most), Int32(clamping: rows), $0, $1) }
}

/// The settings of ``Bart/bartMachineClassesCV(_:_:options:extendedOptions:cvOptions:run:)``, R's arguments of `bartMachineCV()` besides those of the model. The defaults are the
/// engine's, which are R's; the engine checks the settings.
public struct CvOptions: Sendable {
    /// The error that a choice among settings minimizes (R's `loss_function`). The first three are for classification; for regression they mean none given.
    public enum Loss: Int32, Sendable {
        /// The Brier score (the default).
        case brier = 0
        /// The mean negative log likelihood.
        case log = 1
        /// The share of rows whose class is predicted wrongly.
        case misclassification = 2
        /// Of ordinal responses only, whose default it is: the ranked probability score, the sum over the cutpoints of the Brier scores of P(y <= label).
        case rankedProbability = 3
        /// Of regression only, whose default it is: the root mean squared error.
        case rmse = 4
        /// Of regression only: minus the mean log predictive density of the held-out responses, on the scale of the response. It judges the whole predictive distribution, not
        /// only its mean. It can have any sign, so `percent_diff` of ``CvFit/cvStats`` is that of the exponentials.
        case logDensity = 5
    }

    /// How the settings are found.
    public enum Search: Int32, Sendable {
        /// Every combination of the values (the default).
        case grid = 0
        /// Random settings between the smallest and the largest of the values.
        case random = 1
        /// Many settings with short chains, of which the best go on with longer ones (successive halving).
        case halving = 2
        /// Settings that a model of the errors so far proposes (Bayesian optimization).
        case bayesopt = 3
    }

    /// The numbers of trees; `nil`: 50 and 200.
    public var numTreesCvs: [Int]?
    /// The values of k; `nil`: 2, 3 and 5 for regression and 0.5, 1 and 2 for classification (1, 2 and 3.5 for logit), or only 2 if k is drawn.
    public var kCvs: [Double]?
    /// The pairs of nu and q; `nil`: (3, 0.9), (3, 0.99) and (10, 0.75). Regression only.
    public var nuQCvs: [(nu: Double, q: Double)]?
    /// The values of alpha; `nil`: that of the ``BartOptions``.
    public var alphaCvs: [Double]?
    /// The numbers of split points per feature, 0 for the values of the data (R's `NULL`); `nil`: that of the ``BartOptions``.
    public var numCutsCvs: [Int]?
    /// `[false, true]` compares a k that is drawn with the trees with the fixed values of k: one more setting for each combination of the others; `nil`: that of the
    /// ``BartOptions``. Not for multiclass models.
    public var sampleKCvs: [Bool]?
    /// `[true, false]` compares models with and without the sparse prior, twice the grid; `nil`: that of the ``BartOptions``. Not for multiclass models.
    public var sparseCvs: [Bool]?
    /// Regression only: `[false, true]` compares models with a constant variance of the noise with those of ``ExtendedOptions/heteroskedastic``, by ``Loss/logDensity`` unless
    /// ``lossFunction`` says otherwise. nu and q have no effect on the latter, so only the first pair of ``nuQCvs`` is tried with them. For
    /// ``Bart/bartMachineClassesCV(_:_:options:extendedOptions:cvOptions:run:)`` and
    /// ``Bart/bartMachineExtendedCV(_:_:options:extendedOptions:cvOptions:run:)``; `nil`: `false`, unless the ``ExtendedOptions`` are heteroskedastic.
    public var heteroskedasticCvs: [Bool]?
    /// The number of random folds, which follow from the seed; ignored with ``foldsVec``.
    public var kFolds: Int
    /// The fold of every row, from 0 to the number of folds - 1; `nil`: random folds.
    public var foldsVec: [Int]?
    /// The error to minimize; `nil`: R's for the kind of response, the Brier score, for an ordinal one the ranked probability score, or for numbers the RMSE, but
    /// ``Loss/logDensity`` if ``heteroskedasticCvs`` has both values.
    public var lossFunction: Loss?
    /// The probability above which the positive class is predicted, for the misclassification error.
    public var probRuleClass: Double
    /// All combinations of the values, or a search between the smallest and the largest of them.
    public var search: Search
    /// The work of a search, in settings; 0 for the size of the grid that the values make.
    public var searchBudget: Int
    /// The share of the burn-in and of the samples that the folds' models have, above 0 and at most 1.
    public var cvChainShare: Double
    /// Whether settings that differ in nu and q only share their models where that is accurate.
    public var shareModels: Bool

    /// Whether a heteroskedastic model is to be tried.
    var triesHeteroskedastic: Bool { heteroskedasticCvs?.contains(true) ?? false }

    private static func defaults() -> bart_cv_options {
        var cv = bart_cv_options()
        bart_cv_options_default(&cv, MemoryLayout<bart_cv_options>.size)
        return cv
    }

    /// The engine's defaults.
    public init() {
        let cv = Self.defaults()
        kFolds = Int(cv.num_folds)
        probRuleClass = cv.prob_rule
        search = Search(rawValue: cv.search) ?? .grid
        searchBudget = Int(cv.search_budget)
        cvChainShare = cv.cv_chain_share
        shareModels = cv.share_models != 0
    }

    /// Makes the struct for a call with data of this many rows.
    func withCOptions<R>(rows: Int, defaultLoss: Loss = .brier, _ body: (UnsafePointer<bart_cv_options>) throws -> R) throws -> R {
        var cv = Self.defaults()
        let (fold, numFolds) = try foldsForC(kFolds, foldsVec, rows: rows)
        cv.num_folds = numFolds
        cv.loss = (lossFunction ?? defaultLoss).rawValue
        cv.prob_rule = probRuleClass
        cv.search = search.rawValue
        cv.search_budget = Int32(clamping: searchBudget)
        cv.cv_chain_share = cvChainShare
        cv.share_models = shareModels ? 1 : 0
        cv.num_num_trees_cvs = Int32(numTreesCvs?.count ?? 0)
        cv.num_k_cvs = Int32(kCvs?.count ?? 0)
        cv.num_nu_q_cvs = Int32(nuQCvs?.count ?? 0)
        cv.num_alpha_cvs = Int32(alphaCvs?.count ?? 0)
        cv.num_num_cuts_cvs = Int32(numCutsCvs?.count ?? 0)
        cv.num_sample_k_cvs = Int32(sampleKCvs?.count ?? 0)
        cv.num_sparse_cvs = Int32(sparseCvs?.count ?? 0)
        cv.num_heteroskedastic_cvs = Int32(heteroskedasticCvs?.count ?? 0)
        let drawn: [Int32] = (sampleKCvs ?? []).map { $0 ? 1 : 0 }, sparse: [Int32] = (sparseCvs ?? []).map { $0 ? 1 : 0 }
        let noise: [Int32] = (heteroskedasticCvs ?? []).map { $0 ? 1 : 0 }
        // one array of each type, with a number more so that every part has an address
        let trees = (numTreesCvs ?? []).map { Int32(clamping: $0) }, cuts = (numCutsCvs ?? []).map { Int32(clamping: $0) }
        let k = kCvs ?? [], nu = (nuQCvs ?? []).map(\.nu), q = (nuQCvs ?? []).map(\.q), alpha = alphaCvs ?? []
        let has = (trees: numTreesCvs != nil, cuts: numCutsCvs != nil, k: kCvs != nil, nuQ: nuQCvs != nil, alpha: alphaCvs != nil, folds: fold != nil)
        let whole: [Int32] = [trees, cuts, drawn, sparse, noise, fold ?? [], [0]].flatMap { $0 }
        let real: [Double] = [k, nu, q, alpha, [0]].flatMap { $0 }
        return try whole.withUnsafeBufferPointer { integers in
            try real.withUnsafeBufferPointer { numbers in
                let i = integers.baseAddress!, d = numbers.baseAddress!
                cv.num_trees_cvs = has.trees ? i : nil
                cv.num_cuts_cvs = has.cuts ? i + trees.count : nil
                let flags = i + trees.count + cuts.count
                cv.sample_k_cvs = sampleKCvs != nil ? flags : nil
                cv.sparse_cvs = sparseCvs != nil ? flags + drawn.count : nil
                cv.heteroskedastic_cvs = heteroskedasticCvs != nil ? flags + drawn.count + sparse.count : nil
                cv.folds = has.folds ? flags + drawn.count + sparse.count + noise.count : nil
                cv.k_cvs = has.k ? d : nil
                cv.nu_cvs = has.nuQ ? d + k.count : nil
                cv.q_cvs = has.nuQ ? d + k.count + nu.count : nil
                cv.alpha_cvs = has.alpha ? d + k.count + nu.count + q.count : nil
                return try withUnsafePointer(to: &cv, body)
            }
        }
    }
}

/// The folds for C, which numbers them from 1, or `nil` for `kFolds` random ones, and their number.
func foldsForC(_ kFolds: Int, _ foldsVec: [Int]?, rows: Int) throws -> ([Int32]?, Int32) {
    guard let fold = foldsVec else { return (nil, Int32(clamping: kFolds)) }
    guard fold.count == rows else { throw BartError.invalidArgument("there must be one fold per row") }
    guard fold.allSatisfy({ $0 >= 0 && $0 < Int(Int32.max) }) else {
        throw BartError.invalidArgument("a fold must be from 0 to the number of folds - 1")
    }
    return (fold.map { Int32($0 + 1) }, Int32((fold.max() ?? -1) + 1))
}

/// The result of ``Bart/bartMachineClassesCV(_:_:options:extendedOptions:cvOptions:run:)``, R's `bartMachineCV()`: the model of all rows with the best setting, and what the
/// cross-validation found.
public struct CvFit<Model> {
    /// The model, one like any other.
    public let model: Model
    /// The settings tried, the chosen one first and the others in the order of their errors (R's `cv_stats`), an array per column: `k`, `nu`, `q`,
    /// `num_trees`, `oos_error`, `percent_diff` (from the lowest error; for ``CvOptions/Loss/logDensity`` that of the exponentials), `alpha`, `num_cuts` (NaN: the
    /// values of the data) and `share` (of the length of the chains that the error is from; only settings with 1 are chosen), and with two values of
    /// ``CvOptions/sampleKCvs``, ``CvOptions/sparseCvs`` or ``CvOptions/heteroskedasticCvs`` also `sample_k`, `sparse` or `heteroskedastic` (1 or 0). Of a ``MulticlassModel``: `k`, `num_trees`, `alpha`,
    /// `brier_score`, `log_loss`, `misclassification_error`, `oos_error`, `percent_diff`.
    public let cvStats: Results
    /// The fold of every row, from 0.
    public let folds: [Int]
    /// What a search tried, in its order (R's `cv_trials`): `k`, `nu`, `q`, `alpha`, `num_trees`, `share`, `oos_error`, `round` (the first is 1) and
    /// `num_cuts`; `nil` for a grid.
    public let cvTrials: Results?

    init(_ model: Model, _ all: Results) throws {
        self.model = model
        let trial = "trial_"
        cvStats = Results(arrays: all.arrays.filter { !$0.name.hasPrefix(trial) && $0.name != "folds" })
        folds = try all.integers("folds").map { $0 - 1 }  // C counts the folds from 1
        let trials = all.arrays.filter { $0.name.hasPrefix(trial) }
            .map { NamedArray(name: String($0.name.dropFirst(trial.count)), dims: $0.dims, values: $0.values) }
        cvTrials = trials.isEmpty ? nil : Results(arrays: trials)
    }

    private init(model: Model, cvStats: Results, folds: [Int], cvTrials: Results?) {
        (self.model, self.cvStats, self.folds, self.cvTrials) = (model, cvStats, folds, cvTrials)
    }

    func with<Other>(_ model: Other) -> CvFit<Other> {
        CvFit<Other>(model: model, cvStats: cvStats, folds: folds, cvTrials: cvTrials)
    }
}

extension CvFit: Sendable where Model: Sendable {}

/// The rules of ``Bart/varSelectionByPermute(_:_:options:numReplicates:numPermutations:numTrees:alpha:run:)`` (Bleich et al. 2014), by R's names.
public enum SelectionRule: String, Sendable, CaseIterable {
    /// The local rule: a cutoff per feature.
    case local
    /// The global max rule: one cutoff for all features.
    case globalMax = "global_max"
    /// The global SE rule.
    case globalSe = "global_se"
}

/// The result of
/// ``Bart/varSelectionByPermuteCv(_:_:options:kFolds:foldsVec:numReplicates:numPermutations:numTrees:alpha:numTreesFinal:probRuleClass:run:)``, R's
/// `var_selection_by_permute_cv()`.
public struct VariableSelectionCv: Sendable {
    /// The rule whose features predict best out of fold.
    public let bestMethod: SelectionRule
    /// The features that this rule selects from all rows, in the order of their names (R's `important_vars_cv`); may be empty.
    public let importantVars: [String]
    /// The error of every fold (rows) by rule (columns, in the order of `SelectionRule.allCases`): the sum of the squared errors or, for
    /// classification, the number of rows whose class is predicted wrongly.
    public let errorByMethod: Matrix
    /// The fold of every row, from 0.
    public let folds: [Int]
    /// The features of a model of these data, in its order.
    public let featureNames: [String]
    /// The average share of the splits on each feature, of all rows.
    public let inclusion: [Double]
    /// The features that each rule selects from all rows, in the order of ``featureNames``.
    public let chosen: [SelectionRule: [String]]

    init(_ r: Results, featureNames features: [String]) throws {
        let flags = try r.matrix("chosen"), rules = SelectionRule.allCases
        bestMethod = rules[Int(try r.scalar("best_method"))]
        importantVars = try r.integers("important_vars_cv").map { features[$0] }
        errorByMethod = try r.matrix("error_by_method")
        folds = try r.integers("folds").map { $0 - 1 }
        featureNames = features
        inclusion = try r.vector("inclusion")
        chosen = Dictionary(uniqueKeysWithValues: rules.enumerated().map { rule, name in (name, features.indices.filter { flags[$0, rule] != 0 }.map { features[$0] }) })
    }
}

extension Bart {
    /// R's `k_fold_cv()` at every point of a grid: predicts every row by models that did not see it. As in R, a fold's model of a regression has one
    /// chain unless ``BartOptions/numChains`` is set.
    /// - Parameters:
    ///   - data: the predictors
    ///   - response: what to predict
    ///   - options: the settings that the grid does not change
    ///   - extendedOptions: for regression: with ``ExtendedOptions/heteroskedastic`` the models have a noise whose standard deviation depends on the predictors, by a forest of
    ///     ``ExtendedOptions/numVarianceTrees`` trees with the prior ``ExtendedOptions/variancePriorSd``; nu and q have no effect on them. The other parts are not cross-validated
    ///   - grid: the settings to compare
    ///   - kFolds: the number of random folds, which follow from the seed
    ///   - foldsVec: the fold of every row, from 0, in place of random ones
    ///   - lossFunction: the error that ``CrossValidation/oosError`` has and ``CrossValidation/best`` minimizes; the default is for regression the RMSE. With
    ///     ``CvOptions/Loss/logDensity`` the models of the folds have other seeds, as in R
    ///   - probRuleClass: the probability above which the positive class is predicted
    ///   - summarizePosteriorVia: what the predictions of a regression are of the posterior draws; the errors are those of these predictions. Classification takes only the mean
    ///   - run: the number of threads, the progress function, the flag that stops the call, and whether R's warning about means of models of the logarithm of the response that a few
    ///     extreme draws rule is printed to the standard error
    public static func kFoldCv(_ data: DataTable, _ response: Response, options: BartOptions = BartOptions(), extendedOptions: ExtendedOptions? = nil, grid: Grid,
                                     kFolds: Int = 5, foldsVec: [Int]? = nil, lossFunction: CvOptions.Loss = .brier, probRuleClass: Double = 0.5,
                                     summarizePosteriorVia: SummarizePosteriorVia = .mean, run: RunOptions = RunOptions()) throws -> CrossValidation {
        let regression = response.classLabels == nil && response.allClasses == nil
        if !regression { try refuseHeteroskedastic(extendedOptions) }
        let points = grid.points(from: options)
        guard !points.isEmpty else { throw BartError.invalidArgument("the grid has no points") }
        let (fold, numFolds) = try foldsForC(kFolds, foldsVec, rows: data.rowCount)
        let (k, q, nu, alpha) = (points.map(\.k), points.map(\.q), points.map(\.nu), points.map(\.alpha))
        let trees = points.map { Int32(clamping: $0.numTrees) }
        var out: OpaquePointer?
        func predictFolds(_ e: UnsafePointer<bart_extended_options>?) throws {
            try build(data, response, options, run) { table, y, o, progress, user in
                let threads = try run.threadCount()
                try k.map { $0 ?? .nan }.withUnsafeBufferPointer { k in
                    try q.withUnsafeBufferPointer { q in
                        try nu.withUnsafeBufferPointer { nu in
                            try alpha.withUnsafeBufferPointer { alpha in
                                try trees.withUnsafeBufferPointer { trees in
                                    var g = bart_grid(num_points: Int32(points.count), k: k.baseAddress, q: q.baseAddress, nu: nu.baseAddress,
                                                      alpha: alpha.baseAddress, num_trees: trees.baseAddress)
                                    try check(bart_k_fold_cv_via(table, y, o, e, &g, fold, numFolds, lossFunction.rawValue, probRuleClass, summarizePosteriorVia.rawValue,
                                                                 threads, progress, user, &out))
                                }
                            }
                        }
                    }
                }
            }
        }
        if regression, let extendedOptions {
            try extendedOptions.withCOptions(y: response.values, rows: data.rowCount) { try predictFolds($0) }
        } else {
            try predictFolds(nil)
        }
        let results = Results(taking: out!)
        try warnOfUnreliableMeans(results, rows: data.rowCount, run.verbose)
        return try CrossValidation(results, classLabels: response.classLabels, points: points)
    }

    /// R's `bartMachineCV()`: tries settings by cross-validation and builds the model of all rows with the best one, of the type that the response asks for: a ``BartModel`` for numbers or two
    /// classes, a ``MulticlassModel`` (with the default method) for three or more classes. For numbers it is an ``ExtendedModel`` if the chosen setting is heteroskedastic
    /// (``CvOptions/heteroskedasticCvs``), and also with ``BartOptions/responseTransform`` where heteroskedastic models are tried.
    /// ``Bart/bartMachineCV(_:_:options:cvOptions:run:)`` and ``Bart/bartMachineMulticlassCV(_:_:options:multiclassOptions:cvOptions:run:)`` do the same for one
    /// kind.
    /// - Parameters:
    ///   - data: the predictors
    ///   - response: what to predict, one value per row
    ///   - options: the settings that the cross-validation does not choose
    ///   - extendedOptions: for regression: with ``ExtendedOptions/heteroskedastic`` all models are heteroskedastic; ``ExtendedOptions/numVarianceTrees`` is the size of the forest
    ///     of the variance and ``ExtendedOptions/variancePriorSd`` its prior, also with ``CvOptions/heteroskedasticCvs``. The other parts are not cross-validated
    ///   - cvOptions: the settings to try, the folds, the loss and the search
    ///   - run: the number of threads, the progress function and the flag that stops the call
    public static func bartMachineClassesCV(_ data: DataTable, _ response: Response, options: BartOptions = BartOptions(), extendedOptions: ExtendedOptions? = nil,
                             cvOptions: CvOptions = CvOptions(), run: RunOptions = RunOptions()) throws -> CvFit<SavedModel> {
        if response.classLabels != nil || response.allClasses != nil {
            try refuseHeteroskedastic(extendedOptions)
        } else if extendedOptions != nil || cvOptions.triesHeteroskedastic {
            return try regressionCrossValidated(data, response, options, extendedOptions ?? ExtendedOptions(), cvOptions, run)
        }
        if response.allClasses != nil {
            let fit = try Bart.bartMachineMulticlassCV(data, response, options: options, cvOptions: cvOptions, run: run)
            return fit.with(.multiclass(fit.model))
        }
        let fit = try Bart.bartMachineCV(data, response, options: options, cvOptions: cvOptions, run: run)
        return fit.with(.bart(fit.model))
    }

    static func refuseHeteroskedastic(_ extendedOptions: ExtendedOptions?) throws {
        guard extendedOptions?.heteroskedastic != true else { throw BartError.invalidArgument("heteroskedastic is for regression: it needs a numeric response") }
    }

    /// Models that are all heteroskedastic, as the engine wants them: as a cross-validation that tries only these.
    static func heteroskedasticAsTried(_ extendedOptions: ExtendedOptions, _ cvOptions: CvOptions) throws -> (ExtendedOptions, CvOptions) {
        var parts = extendedOptions, tries = cvOptions
        if parts.heteroskedastic {
            guard tries.heteroskedasticCvs == nil else { throw BartError.invalidArgument("give heteroskedasticCvs or heteroskedastic, not both") }
            (parts.heteroskedastic, tries.heteroskedasticCvs) = (false, [true])  // where the messages look for it too
        }
        return (parts, tries)
    }

    /// `bartMachineCV()` of a regression whose models may be heteroskedastic: the model is a `BartModel` or an `ExtendedModel`.
    static func regressionCrossValidated(_ data: DataTable, _ response: Response, _ options: BartOptions, _ extendedOptions: ExtendedOptions, _ cvOptions: CvOptions,
                                         _ run: RunOptions) throws -> CvFit<SavedModel> {
        let (parts, tries) = try heteroskedasticAsTried(extendedOptions, cvOptions)
        return try parts.withCOptions(y: response.values, rows: data.rowCount) { e in
            var isExtended = false
            let fit: CvFit<SavedModel> = try crossValidated(data, response, options, tries, run, fit: { table, y, o, cv, threads, progress, user, handle, stats in
                var plain: OpaquePointer?, extended: OpaquePointer?  // the engine sets one of them
                let status = bart_fit_regression_cv(table, y, o, e, cv, threads, progress, user, &plain, &extended, &stats)
                isExtended = extended != nil
                handle = extended ?? plain
                return status
            }, model: { isExtended ? .extended(try ExtendedModel($0)) : .bart(try BartModel($0, classLabels: nil)) })
            if run.printTreeIllustrations {
                switch fit.model {
                case .bart(let model): _ = try model.illustrated(run)
                case .extended(let model): _ = try model.trees().illustrated(run)
                default: break
                }
            }
            return fit
        }
    }

    /// R's `var_selection_by_permute_cv()`: which of the three rules of
    /// ``varSelectionByPermute(_:_:options:numReplicates:numPermutations:numTrees:alpha:run:)`` selects the features that predict best out of fold, and what
    /// this rule selects from all rows. The models that select have R's settings: one chain for regression, at most 250 iterations of burn-in, at
    /// least 100 samples, no sparse prior. For classification they have a chain per thread, as in R, so the result can depend on the number of
    /// threads.
    /// - Parameters:
    ///   - data: the predictors
    ///   - response: what to predict
    ///   - options: the settings of the models, except for the numbers of trees
    ///   - kFolds: the number of random folds, which follow from the seed
    ///   - foldsVec: the fold of every row, from 0, in place of random ones
    ///   - numReplicates: the number of models whose shares of splits are averaged
    ///   - numPermutations: the number of models of a permuted response
    ///   - numTrees: the number of trees of the models that select
    ///   - alpha: the level of the rules
    ///   - numTreesFinal: the number of trees of the models that predict
    ///   - probRuleClass: classification: the probability above which the positive class is predicted
    ///   - run: the number of threads, the progress function and the flag that stops the call
    public static func varSelectionByPermuteCv(_ data: DataTable, _ response: Response, options: BartOptions = BartOptions(), kFolds: Int = 5, foldsVec: [Int]? = nil,
                                         numReplicates: Int = 5, numPermutations: Int = 100, numTrees: Int = 20, alpha: Double = 0.05,
                                         numTreesFinal: Int = 50, probRuleClass: Double = 0.5, run: RunOptions = RunOptions()) throws -> VariableSelectionCv {
        try warnOfPermutations(numPermutations, alpha, run)
        let (fold, numFolds) = try foldsForC(kFolds, foldsVec, rows: data.rowCount)
        var out: OpaquePointer?
        try build(data, response, options, run) { table, y, o, progress, user in
            try check(bart_select_variables_cv(table, y, o, fold, numFolds, Int32(clamping: numReplicates), Int32(clamping: numPermutations),
                                               Int32(clamping: numTrees), alpha, Int32(clamping: numTreesFinal), probRuleClass, try run.threadCount(),
                                               progress, user, &out))
        }
        let r = Results(taking: out!)
        let features = try featureNames(data, options: options, classification: response.classLabels != nil)
        return try VariableSelectionCv(r, featureNames: features)
    }

    /// R's warning that the permutations are too few to select anything, if asked for
    static func warnOfPermutations(_ numPermutations: Int, _ alpha: Double, _ run: RunOptions) throws {
        try printWarning(run.verbose) { bart_permutations_warning(Int32(clamping: numPermutations), alpha, $0, $1) }
    }
}

/// Prints R's messages, if asked for. The last line may lack its end, as R goes on with it.
func printMessages(_ verbose: Bool, _ call: (UnsafeMutablePointer<CChar>?, UnsafeMutablePointer<Int>) -> bart_status) throws {
    guard verbose else { return }
    let text = try textOf(call)
    print(text, terminator: text.isEmpty || text.hasSuffix("\n") ? "" : "\n")
}

/// Prints R's warning to the standard error, if it is asked for and there is one.
func printWarning(_ verbose: Bool, _ call: (UnsafeMutablePointer<CChar>?, UnsafeMutablePointer<Int>) -> bart_status) throws {
    guard verbose else { return }
    let text = try textOf(call).trimmingCharacters(in: .newlines)
    if !text.isEmpty {
        FileHandle.standardError.write(Data("Warning: \(text)\n".utf8))
    }
}
