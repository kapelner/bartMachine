import CBart
import Foundation
#if canImport(CoreGraphics)
import CoreGraphics
#endif

/// The pixels of a plot.
public struct BartImage: Sendable, Equatable {
    /// The number of pixels in a row.
    public let width: Int
    /// The number of rows.
    public let height: Int
    /// 4 bytes per pixel (red, green, blue, opacity; not premultiplied), row by row from the top.
    public let rgba: [UInt8]

    #if canImport(CoreGraphics)
    /// The image for Apple's graphics, for an `NSImage`, a `UIImage` or SwiftUI's `Image(decorative:scale:)`.
    public var cgImage: CGImage? {
        guard let provider = CGDataProvider(data: Data(rgba) as CFData) else { return nil }
        return CGImage(width: width, height: height, bitsPerComponent: 8, bitsPerPixel: 32, bytesPerRow: 4 * width,
                       space: CGColorSpaceCreateDeviceRGB(), bitmapInfo: CGBitmapInfo(rawValue: CGImageAlphaInfo.last.rawValue),
                       provider: provider, decode: nil, shouldInterpolate: false, intent: .defaultIntent)
    }
    #endif
}

/// A plot, made by ``Plots``: the same figure that the R package draws. It can be had as pixels of any size, as a PNG file and as a description
/// in JSON (lines, points and texts) for programs that draw it themselves, with Swift Charts for example.
public final class Figure: @unchecked Sendable {
    private let figure: OpaquePointer

    init(_ figure: OpaquePointer) {
        self.figure = figure
    }

    deinit {
        bart_figure_free(figure)
    }

    /// Draws the figure.
    /// - Parameters:
    ///   - width: the width in pixels
    ///   - height: the height in pixels
    ///   - scale: 1, or more for larger text, marks and lines, such as 2 for a screen of high density
    public func image(width: Int, height: Int, scale: Double = 1) throws -> BartImage {
        var pixels = [UInt8](repeating: 0, count: max(1, 4 * max(0, width) * max(0, height)))
        try check(bart_figure_render(figure, Int32(clamping: width), Int32(clamping: height), scale, &pixels))
        return BartImage(width: width, height: height, rgba: Array(pixels.prefix(4 * width * height)))
    }

    /// Draws the figure as a PNG file: its content, not compressed.
    public func png(width: Int, height: Int, scale: Double = 1) throws -> Data {
        var size = 0
        try check(bart_figure_png(figure, Int32(clamping: width), Int32(clamping: height), scale, nil, &size))
        var bytes = [UInt8](repeating: 0, count: max(1, size))
        try check(bart_figure_png(figure, Int32(clamping: width), Int32(clamping: height), scale, &bytes, &size))
        return Data(bytes.prefix(size))
    }

    /// What the figure shows: its panels with their titles, axes and layers of points, lines and bars, as the file `bindings/plot/README.md` of
    /// bartMachine's repository explains.
    public func json() throws -> String {
        var size = 0
        try check(bart_figure_json(figure, nil, &size))
        var text = [CChar](repeating: 0, count: max(1, size))
        try check(bart_figure_json(figure, &text, &size))
        return String(cString: text)
    }
}

/// The plots of the R package bartMachine, drawn by the engine: each function gives a ``Figure``, which becomes an image of any size.
///
/// ```swift
/// let figure = try Plots.plotYVsYhat(model, data: x, y: y, intervals: .prediction)
/// try figure.png(width: 800, height: 600).write(to: URL(fileURLWithPath: "fit.png"))
/// ```
///
/// The plots of the sampler's record (`sigsqs` and `mh_acceptance` of ``plotConvergenceDiagnostics(_:plots:)``) need a model that was built in this program: a file of a model does not
/// hold the record.
public enum Plots {
    /// The intervals of ``plotYVsYhat(_:data:y:intervals:confLevel:)``.
    public enum IntervalKind: Int32, Sendable {
        /// No intervals.
        case none = 0
        /// Credible intervals, of the expected response.
        case credible = 1
        /// Prediction intervals, of a new response.
        case prediction = 2
    }

    private static func build(_ builder: (UnsafeMutablePointer<OpaquePointer?>) -> bart_status) throws -> Figure {
        var figure: OpaquePointer?
        try check(builder(&figure))
        return Figure(figure!)
    }

    private static func sameLength(_ n: Int, _ arrays: [Double]?...) throws {
        if arrays.contains(where: { $0 != nil && $0!.count != n }) {
            throw BartError.invalidArgument("the arrays have different lengths")
        }
    }

    /// The normal QQ plot of residuals, with the p-value of the Shapiro-Wilk test of normality (R's `check_assumption_error_normality()`).
    /// - Parameter residuals: the response less its prediction, per row
    public static func checkAssumptionErrorNormality(_ residuals: [Double]) throws -> Figure {
        try build { bart_plot_residuals_qq(residuals + [0], Int32(residuals.count), $0) }
    }

    /// Residuals against the fitted values or the response, to see whether their spread is the same everywhere.
    /// - Parameters:
    ///   - x: the fitted values or the response, per row
    ///   - residuals: the response less its prediction, per row
    ///   - xIsFitted: whether x are the fitted values, for the label
    public static func checkAssumptionHomoskedasticity(_ x: [Double], residuals: [Double], xIsFitted: Bool = true) throws -> Figure {
        try sameLength(x.count, residuals)
        return try build { bart_plot_residuals_vs(x + [0], residuals + [0], Int32(x.count), xIsFitted ? 1 : 0, $0) }
    }

    /// R's `plot_convergence_diagnostics()`: sigma^2 (regression only) and the share of accepted proposals by iteration of every chain, and the numbers of
    /// nodes and the depths of the trees by posterior draw. A model that was loaded has no record of the sampler, which
    /// `sigsqs` and `mh_acceptance` need: ask for the others only.
    /// - Parameters:
    ///   - model: a model
    ///   - plots: which figures to draw, by R's names; the others are `nil`
    public static func plotConvergenceDiagnostics(_ model: BartModel, plots: [String] = ["sigsqs", "mh_acceptance", "num_nodes", "tree_depths"]) throws
        -> ConvergencePlots {
        let known = ["sigsqs", "mh_acceptance", "num_nodes", "tree_depths"]
        if let other = plots.first(where: { !known.contains($0) }) {
            throw BartError.invalidArgument("there is no plot \"\(other)\"; the plots are \(known.joined(separator: ", "))")
        }
        return ConvergencePlots(sigsqs: plots.contains("sigsqs") && !model.isClassification ? try sigsqs(model) : nil,
                                mhAcceptance: plots.contains("mh_acceptance") ? try acceptance(model) : nil,
                                numNodes: plots.contains("num_nodes") ? try treeNumNodes(model) : nil,
                                treeDepths: plots.contains("tree_depths") ? try treeDepths(model) : nil)
    }

    private static func sigsqs(_ model: BartModel) throws -> Figure {
        try build { bart_plot_sigsqs(model.model, $0) }
    }

    private static func acceptance(_ model: BartModel) throws -> Figure {
        try build { bart_plot_acceptance(model.model, $0) }
    }

    private static func treeNumNodes(_ model: BartModel) throws -> Figure {
        try build { bart_plot_tree_num_nodes(model.model, $0) }
    }

    private static func treeDepths(_ model: BartModel) throws -> Figure {
        try build { bart_plot_tree_depths(model.model, $0) }
    }

    /// Fitted against actual values from numbers of your own (R's `plot_y_vs_yhat()`).
    /// - Parameters:
    ///   - y: the response, per row
    ///   - yHat: its prediction, per row
    ///   - ends: the intervals of the predictions; `nil` with `.none`
    ///   - intervals: what they are
    ///   - confLevel: their probability, for the title
    ///   - inSample: whether the rows are the training data, for the title
    public static func plotYVsYhat(y: [Double], yHat: [Double], ends: Intervals?, intervals: IntervalKind, confLevel: Double = 0.95,
                               inSample: Bool = true) throws -> Figure {
        let ends = intervals == .none ? nil : ends
        if intervals != .none && ends == nil {
            throw BartError.invalidArgument("there are no intervals")
        }
        try sameLength(y.count, yHat, ends?.lower, ends?.upper)
        return try build { out in
            if let ends {
                return bart_plot_y_vs_yhat(y + [0], yHat + [0], ends.lower + [0], ends.upper + [0], Int32(y.count), intervals.rawValue, confLevel,
                                           inSample ? 1 : 0, out)
            }
            return bart_plot_y_vs_yhat(y + [0], yHat + [0], nil, nil, Int32(y.count), intervals.rawValue, confLevel, inSample ? 1 : 0, out)
        }
    }

    /// Fitted against actual values of a regression model on data, with its intervals.
    /// - Parameters:
    ///   - model: a regression model
    ///   - data: the data, taken to be the training data in the title
    ///   - y: the response, per row
    ///   - intervals: which intervals to draw
    ///   - confLevel: their probability
    public static func plotYVsYhat(_ model: BartModel, data: DataTable, y: [Double], intervals: IntervalKind = .credible, confLevel: Double = 0.95) throws -> Figure {
        let ends: Intervals?
        switch intervals {
        case .none: ends = nil
        case .credible: ends = try model.calcCredibleIntervals(data, confLevel: confLevel)
        case .prediction: ends = try model.calcPredictionIntervals(data, confLevel: confLevel)
        }
        return try plotYVsYhat(y: y, yHat: try model.predict(data), ends: ends, intervals: intervals, confLevel: confLevel)
    }

    /// The histogram of the draws of sigma^2, with a credible interval (R's `get_sigsqs(plot_hist = TRUE)`). Regression only.
    /// - Parameters:
    ///   - model: a regression model
    ///   - confLevel: the probability of the interval
    ///   - sigma: whether to show sigma instead of sigma^2
    public static func sigsqsHistogram(_ model: BartModel, confLevel: Double = 0.95, sigma: Bool = false) throws -> Figure {
        try build { bart_plot_sigsq_histogram(model.model, confLevel, sigma ? 1 : 0, $0) }
    }

    /// The inclusion proportions of the features, with error bars over the models (R's `investigate_var_importance()`).
    /// - Parameters:
    ///   - importance: the result of ``Bart/investigateVarImportance(_:_:options:numReplicates:numTrees:type:run:)``
    ///   - numVarPlot: the most features to show, the most important ones; 0 for all
    public static func investigateVarImportance(_ importance: VariableImportance, numVarPlot: Int = 0) throws -> Figure {
        let p = importance.featureNames.count
        return try withCStrings(importance.featureNames) { names in
            try build {
                bart_plot_var_importance(names, importance.mean + [0], importance.sd + [0], Int32(p), Int32(importance.inclusion.rowCount),
                                         Int32(clamping: numVarPlot <= 0 ? p : numVarPlot), $0)
            }
        }
    }

    /// The pairs of features that interact most, with error bars over the models (R's `interaction_investigator()`).
    /// - Parameters:
    ///   - interactions: the result of ``Bart/interactionInvestigator(_:_:options:numReplicates:numTrees:run:)``
    ///   - numVarPlot: the most pairs to show; 0 for all
    public static func interactionInvestigator(_ interactions: Interactions, numVarPlot: Int = 0) throws -> Figure {
        let p = interactions.featureNames.count
        return try withCStrings(interactions.featureNames) { names in
            try build {
                bart_plot_interactions(names, interactions.mean.values + [0], interactions.sd.values + [0], Int32(p), Int32(interactions.numReplicates),
                                       Int32(clamping: numVarPlot <= 0 ? p * (p + 1) / 2 : numVarPlot), $0)
            }
        }
    }

    /// The figure of ``BartModel/pdPlot(_:j:values:confLevel:plot:threads:stop:)``.
    /// - Parameters:
    ///   - values: the values of the feature
    ///   - averages: a row per value and a column per draw
    ///   - feature: the name of the feature, for the label
    ///   - classification: whether the model is one for classification, whose averages are on the probit scale
    ///   - confLevel: the probability of the band
    static func partialDependence(values: [Double], averages: Matrix, feature: String, classification: Bool, confLevel: Double = 0.95) throws -> Figure {
        guard averages.rowCount == values.count else { throw BartError.invalidArgument("there must be a row of averages per value") }
        return try build {
            bart_plot_partial_dependence(values + [0], Int32(values.count), averages.values + [0], Int32(averages.columnCount), confLevel, feature,
                                         classification ? 1 : 0, $0)
        }
    }

    /// The figure of ``MulticlassModel/pdPlot(_:j:values:confLevel:plot:threads:stop:)``, a panel per class with one scale.
    /// - Parameters:
    ///   - values: the values of the feature
    ///   - averages: a row per value and a column per draw, class after class
    ///   - numDraws: the number of draws
    ///   - classLabels: the classes
    ///   - feature: the name of the feature, for the label
    ///   - confLevel: the probability of the bands
    static func pdPlotMulticlass(values: [Double], averages: [Double], numDraws: Int, classLabels: [String], feature: String,
                                            confLevel: Double) throws -> Figure {
        try withCStrings(classLabels) { labels in
            try build {
                bart_plot_multiclass_partial_dependence(values + [0], Int32(values.count), averages + [0], Int32(numDraws), labels, Int32(classLabels.count),
                                                        confLevel, feature, $0)
            }
        }
    }

    /// The average inclusion proportions over the forests of a multiclass model (R's `investigate_var_importance()`).
    /// - Parameters:
    ///   - importance: the result of ``MulticlassModel/investigateVarImportance(type:)``
    ///   - numVarPlot: the most features to show, the most important ones; 0 for all
    public static func investigateVarImportance(_ importance: MulticlassImportance, numVarPlot: Int = 0) throws -> Figure {
        let p = importance.featureNames.count
        return try withCStrings(importance.featureNames) { names in
            try build { bart_plot_multiclass_var_importance(names, importance.mean + [0], Int32(p), Int32(clamping: numVarPlot <= 0 ? p : numVarPlot), $0) }
        }
    }

    /// The multiclass Brier scores of the models of permuted data and that of the model itself (R's `cov_importance_test()` of a multiclass model).
    /// - Parameters:
    ///   - test: the result of ``MulticlassModel/covImportanceTest(_:_:options:multiclassOptions:covariates:numPermutations:run:)``
    ///   - title: the title
    public static func covImportanceTestMulticlass(_ test: PermutationTest,
                                                 title: String = "bartMachine omnibus test for covariate importance (multiclass)") throws -> Figure {
        try build { bart_plot_multiclass_permutation_test(test.fit, test.permutedFits + [0], Int32(test.permutedFits.count), test.pValue, title, $0) }
    }

    /// The ranked probability scores of the models of permuted data and that of the model itself (R's `cov_importance_test()` of an ordinal model).
    /// - Parameters:
    ///   - test: the result of ``Bart/covImportanceTest(_:_:labels:options:extendedOptions:covariates:numPermutations:stopAlpha:run:)``
    ///   - title: the title
    public static func covImportanceTestOrdinal(_ test: PermutationTest, title: String = "bartMachine omnibus test for covariate importance") throws -> Figure {
        try build { bart_plot_ordinal_permutation_test(test.fit, test.permutedFits + [0], Int32(test.permutedFits.count), test.pValue, title, $0) }
    }

    /// The error by the number of trees (R's `rmse_by_num_trees()`).
    /// - Parameters:
    ///   - numTrees: the numbers of trees
    ///   - rmses: the result of ``Bart/rmseByNumTrees(_:_:options:numTrees:numReplicates:inSample:holdoutShare:run:)``
    ///   - inSample: whether the errors are those on the training data, for the title
    public static func rmseByNumTrees(numTrees: [Int], rmses: Matrix, inSample: Bool = false) throws -> Figure {
        guard rmses.columnCount == numTrees.count else { throw BartError.invalidArgument("there must be a column of errors per number of trees") }
        return try build {
            bart_plot_rmse_by_num_trees(numTrees.map { Int32(clamping: $0) } + [0], Int32(numTrees.count), rmses.values + [0], Int32(rmses.rowCount),
                                        inSample ? 1 : 0, $0)
        }
    }

    /// The fits of the models of permuted data and that of the model itself (R's `cov_importance_test()` and `linearity_test()`).
    /// - Parameters:
    ///   - test: the result of ``Bart/covImportanceTest(_:_:options:covariates:numPermutations:stopAlpha:run:)``
    ///   - classification: whether the models are for classification
    ///   - rowCount: the number of rows of the data
    ///   - title: the title
    public static func covImportanceTest(_ test: PermutationTest, classification: Bool, rowCount: Int,
                                       title: String = "bartMachine omnibus test for covariate importance") throws -> Figure {
        try build {
            bart_plot_permutation_test(test.fit, test.permutedFits + [0], Int32(test.permutedFits.count), test.pValue, classification ? 1 : 0,
                                       Int32(clamping: rowCount), title, $0)
        }
    }

    /// The inclusion of every feature with the cutoffs of the local and the global rules, in two panels (R's `var_selection_by_permute()`).
    /// - Parameters:
    ///   - selection: the result of ``Bart/varSelectionByPermute(_:_:options:numReplicates:numPermutations:numTrees:alpha:run:)``
    ///   - numVarPlot: the most features to show; 0 for all
    public static func varSelectionByPermute(_ selection: VariableSelection, numVarPlot: Int = 0) throws -> Figure {
        let features = selection.featureNames
        let p = features.count
        // the engine's order of the rules: local, global max, global SE
        let chosen: [Int32] = [selection.local, selection.globalMax, selection.globalSe].flatMap { rule in features.map { rule.contains($0) ? 1 : 0 } }
        return try withCStrings(features) { names in
            try build {
                bart_plot_variable_selection(names, Int32(p), selection.inclusion + [0], chosen + [0], selection.localCutoffs + [0],
                                             selection.globalMaxCutoff, selection.globalSeCutoffs + [0], Int32(clamping: numVarPlot <= 0 ? p : numVarPlot), $0)
            }
        }
    }
}

/// The four figures of ``Plots/plotConvergenceDiagnostics(_:plots:)``, with R's names of them; `nil`: not asked for.
public struct ConvergencePlots: Sendable {
    /// sigma^2 by iteration of every chain, with the burn-in marked; `nil` also for a classification.
    public let sigsqs: Figure?
    /// The share of the trees whose proposal was accepted, by iteration and chain.
    public let mhAcceptance: Figure?
    /// The numbers of nodes of the trees by posterior draw.
    public let numNodes: Figure?
    /// The depths of the trees by posterior draw.
    public let treeDepths: Figure?
}
