namespace BartMachine;

/// <summary>The errors of predictions of a numeric response, as R's summary() and k_fold_cv() show them (computed by the engine, the same bits as R): see
/// <see cref="Bart.RegressionErrors"/>.</summary>
/// <param name="L1">The sum of the absolute errors.</param>
/// <param name="L2">The sum of the squared errors.</param>
/// <param name="Rmse">The root mean squared error.</param>
/// <param name="PseudoRsq">One minus the share of the variance of the response that the predictions leave.</param>
public sealed record RegressionErrors(double L1, double L2, double Rmse, double PseudoRsq);

/// <summary>The errors of the predictions of a quantile (<see cref="BartOptions.Quantile"/>), as R's bart_predict_for_test_data() and k_fold_cv() give them (computed by the engine,
/// the same bits as R).</summary>
/// <param name="CheckLoss">The mean check loss.</param>
/// <param name="PseudoR1">One minus its ratio to that of the sample quantile of the response (Koenker and Machado 1999).</param>
/// <param name="ShareBelow">The share of the responses at most their predictions, about the quantile for a good model.</param>
public sealed record QuantileErrors(double CheckLoss, double PseudoR1, double ShareBelow);

/// <summary>The errors of predicted probabilities of a binary response, as R's summary() and k_fold_cv() show them (computed by the engine, the same bits
/// as R): see <see cref="Bart.ClassificationErrors"/>.</summary>
/// <param name="Counts">[actual, predicted], where 0 is the class whose probability is given and 1 the other.</param>
/// <param name="Misclassified">The share of the rows predicted wrongly.</param>
/// <param name="Brier">The Brier score: the mean squared difference between the probability and the 0/1 outcome.</param>
/// <param name="LogLoss">The mean negative log likelihood of the outcomes.</param>
public sealed record ClassificationErrors(int[,] Counts, double Misclassified, double Brier, double LogLoss);

/// <summary>The ends of an interval per row of the data.</summary>
/// <param name="Lower">The lower ends.</param>
/// <param name="Upper">The upper ends.</param>
public sealed record Intervals(double[] Lower, double[] Upper);

/// <summary>How well the Markov chains mixed, judged by the draws of sigma^2 or, for classification, of the number of leaves.</summary>
/// <param name="Rhat">Split R-hat: near 1 (below 1.01, or 1.05 for a rough look) if the chains agree.</param>
/// <param name="EssBulk">The effective sample size for the middle of the distribution.</param>
/// <param name="EssTail">The effective sample size for its tails.</param>
public sealed record Convergence(double Rhat, double EssBulk, double EssTail);

/// <summary>A column of the data that a model was built with, which new data need too.</summary>
/// <param name="Name">Its name.</param>
/// <param name="Levels">The levels of a factor; empty for a column of numbers.</param>
public sealed record TrainingColumn(string Name, IReadOnlyList<string> Levels)
{
    /// <summary>Whether the column is a factor and not numbers.</summary>
    public bool IsFactor => Levels.Count > 0;
}

/// <summary>The result of <c>Bart.CovImportanceTest</c>.</summary>
/// <param name="Fit">How well the model fits its training data: the pseudo R^2 or, for classification, the share of records misclassified; with three
/// or more classes the multiclass Brier score.</param>
/// <param name="PermutedFits">The same of models of permuted data.</param>
/// <param name="PValue">(b + 1) / (number of permutations + 1), where b of the permuted fits are at least as good as Fit.</param>
public sealed record PermutationTestResult(double Fit, double[] PermutedFits, double PValue);

/// <summary>
/// The result of <c>Bart.VarSelectionByPermute</c>: the features chosen by the three rules of Bleich et al. (2014). A feature is chosen by a rule if its
/// inclusion exceeds the rule's cutoff; the cutoffs are infinite if nothing can be chosen.
/// </summary>
/// <param name="FeatureNames">The features of a model of these data, in its order.</param>
/// <param name="Inclusion">The average share of the splits on each feature.</param>
/// <param name="Local">The features chosen by the local rule, usually the most lenient.</param>
/// <param name="GlobalSe">The features chosen by the global SE rule.</param>
/// <param name="GlobalMax">The features chosen by the global max rule, usually the strictest.</param>
/// <param name="LocalCutoffs">The cutoff of the local rule for each feature.</param>
/// <param name="GlobalSeCutoffs">The cutoff of the global SE rule for each feature.</param>
/// <param name="GlobalMaxCutoff">The cutoff of the global max rule, the same for all features.</param>
public sealed record VariableSelection(
    IReadOnlyList<string> FeatureNames, double[] Inclusion, IReadOnlyList<string> Local, IReadOnlyList<string> GlobalSe, IReadOnlyList<string> GlobalMax,
    double[] LocalCutoffs, double[] GlobalSeCutoffs, double GlobalMaxCutoff);

/// <summary>The result of <c>Bart.InvestigateVarImportance</c>: how much models of the same data use each feature.</summary>
/// <param name="FeatureNames">The features, in the order of the model.</param>
/// <param name="Inclusion">The share of every feature (second index) in every model (first index).</param>
public sealed record VariableImportance(IReadOnlyList<string> FeatureNames, double[,] Inclusion)
{
    private IEnumerable<double> Of(int feature) => Enumerable.Range(0, Inclusion.GetLength(0)).Select(b => Inclusion[b, feature]);

    /// <summary>The average share of every feature over the models.</summary>
    /// <returns>A share per feature.</returns>
    public double[] Mean() => Bart.ColumnMeans(Inclusion);

    /// <summary>The standard deviation of the share of every feature over the models.</summary>
    /// <returns>A standard deviation per feature; NaN with one model.</returns>
    public double[] Sd()
    {
        double[] mean = Mean();
        int n = Inclusion.GetLength(0);
        return mean.Select((m, j) => n < 2 ? double.NaN : Math.Sqrt(Of(j).Sum(v => (v - m) * (v - m)) / (n - 1))).ToArray();
    }
}

/// <summary>The result of <see cref="MulticlassModel.InvestigateVarImportance"/>: how much the forests of a multiclass model use each feature.</summary>
/// <param name="FeatureNames">The features, in the order of the model.</param>
/// <param name="Forests">The class of every forest; of a sequential model followed by " vs later".</param>
/// <param name="ByForest">The share of every feature (second index) in every forest (first index).</param>
/// <param name="Mean">The average share of every feature over the forests, by which R sorts the features.</param>
public sealed record MulticlassImportance(IReadOnlyList<string> FeatureNames, IReadOnlyList<string> Forests, double[,] ByForest, double[] Mean);

/// <summary>
/// The result of <c>Bart.InteractionInvestigator</c>: how often two features interact, that is, how often a tree splits on one below a split on the other.
/// </summary>
/// <param name="FeatureNames">The features, in the order of the model.</param>
/// <param name="Mean">The average count over the models, for features i &lt;= j at [i, j]; NaN below the diagonal.</param>
/// <param name="Sd">Its standard deviation over the models, in the same places.</param>
/// <param name="NumReplicates">The number of models.</param>
public sealed record Interactions(IReadOnlyList<string> FeatureNames, double[,] Mean, double[,] Sd, int NumReplicates);

/// <summary>The Shapiro-Wilk test of normality, as R's shapiro.test().</summary>
/// <param name="W">The statistic.</param>
/// <param name="PValue">Small if the numbers are not from a normal distribution.</param>
public sealed record ShapiroWilk(double W, double PValue);

/// <summary>
/// Settings to compare by cross-validation: every combination of the values given. A setting without values keeps its value in the <see cref="BartOptions"/>. In
/// the order K, Q, Nu, Alpha, NumTrees, the last setting changes fastest.
/// </summary>
public sealed class Grid
{
    /// <summary>Values of <see cref="BartOptions.K"/>.</summary>
    public IReadOnlyList<double>? K { get; init; }

    /// <summary>Values of <see cref="BartOptions.Q"/>.</summary>
    public IReadOnlyList<double>? Q { get; init; }

    /// <summary>Values of <see cref="BartOptions.Nu"/>.</summary>
    public IReadOnlyList<double>? Nu { get; init; }

    /// <summary>Values of <see cref="BartOptions.Alpha"/>.</summary>
    public IReadOnlyList<double>? Alpha { get; init; }

    /// <summary>Values of <see cref="BartOptions.NumTrees"/>.</summary>
    public IReadOnlyList<int>? NumTrees { get; init; }

    private IReadOnlyList<Grid>? parts;

    /// <summary>
    /// The points of several grids, in their order, as one grid. Points that differ only in <see cref="Nu"/> and <see cref="Q"/> share their models when they
    /// are in one grid (as in R's bartMachineCV), so the errors of a point can depend on the other points of its grid: R's default grid for regression, with
    /// the pairs (3, 0.9), (3, 0.99) and (10, 0.75) of nu and q, is three grids made one.
    /// </summary>
    /// <param name="grids">The grids.</param>
    /// <returns>The grid.</returns>
    public static Grid Concat(params Grid[] grids)
    {
        if (grids.Length == 0)
        {
            throw new ArgumentException("there are no grids", nameof(grids));
        }
        return new Grid { parts = grids.ToArray() };
    }

    /// <summary>The number of points.</summary>
    public int Count => parts?.Sum(g => g.Count) ?? (K?.Count ?? 1) * (Q?.Count ?? 1) * (Nu?.Count ?? 1) * (Alpha?.Count ?? 1) * (NumTrees?.Count ?? 1);

    /// <summary>Whether the grid names nu or q, which an ordinal response does not have.</summary>
    internal bool HasNuOrQ => parts?.Any(g => g.HasNuOrQ) ?? (Q != null || Nu != null);

    /// <summary>The options at a point.</summary>
    /// <param name="point">From 0.</param>
    /// <param name="options">The options that the others come from.</param>
    /// <returns>The options with the settings of the point.</returns>
    public BartOptions At(int point, BartOptions options) => Points(options)[point];

    internal List<BartOptions> Points(BartOptions options) => parts != null ? parts.SelectMany(g => g.Points(options)).ToList() : (
        from k in K?.Select(v => (double?)v) ?? [options.K]
        from q in Q ?? [options.Q]
        from nu in Nu ?? [options.Nu]
        from alpha in Alpha ?? [options.Alpha]
        from numTrees in NumTrees ?? [options.NumTrees]
        select options with { K = k, Q = q, Nu = nu, Alpha = alpha, NumTrees = numTrees }).ToList();
}

/// <summary>What is counted of the use of a feature (R's argument type).</summary>
public enum CountType
{
    /// <summary>The splits on it (R's default).</summary>
    Splits = 0,

    /// <summary>The trees that split on it.</summary>
    Trees = 1,
}

/// <summary>The figures of <see cref="Plots.PlotConvergenceDiagnostics"/>, by the names of R's argument plots, null for those not made.</summary>
/// <param name="Sigsqs">sigma^2 by iteration of every chain, with the burn-in marked; null for a classification.</param>
/// <param name="MhAcceptance">The share of the trees whose proposal was accepted, by iteration and chain.</param>
/// <param name="NumNodes">The numbers of nodes of the trees by posterior draw.</param>
/// <param name="TreeDepths">The depths of the trees by posterior draw.</param>
public sealed record ConvergencePlots(Figure? Sigsqs, Figure? MhAcceptance, Figure? NumNodes, Figure? TreeDepths);

/// <summary>What <see cref="BartModel.PdPlot"/> finds.</summary>
/// <param name="Values">The values of the feature.</param>
/// <param name="Averages">An element per value (first index) and posterior draw (second index), on the probit scale for classification; <see cref="Bart.RowMeans"/>
/// of them is the usual curve.</param>
/// <param name="Figure">The curve with its credible band; null with the plot off.</param>
public sealed record PartialDependence(double[] Values, double[,] Averages, Figure? Figure);

/// <summary>What <see cref="MulticlassModel.PdPlot"/> finds.</summary>
/// <param name="Values">The values of the feature.</param>
/// <param name="Averages">The average probabilities: an element per value (first index), posterior draw (second index) and class (third index).</param>
/// <param name="Figure">A panel per class; null with the plot off.</param>
public sealed record MulticlassPartialDependence(double[] Values, double[,,] Averages, Figure? Figure);

/// <summary>What <see cref="ExtendedModel.PdPlot"/> finds of an ordinal model.</summary>
/// <param name="Values">The values of the feature.</param>
/// <param name="Averages">The average probabilities: values x draws x levels.</param>
/// <param name="Latent">The average latent mean, whose larger values mean higher levels: values x draws.</param>
/// <param name="Figure">The probabilities, a panel per level; null without plot.</param>
public sealed record OrdinalPartialDependence(double[] Values, double[,,] Averages, double[,] Latent, Figure? Figure);

/// <summary>The predictions of new data by a <see cref="BartModel"/> and their errors, R's bart_predict_for_test_data().</summary>
/// <param name="YHat">Regression: the predictions; else null.</param>
/// <param name="YHatLabels">Classification: the predicted classes; else null.</param>
/// <param name="PHat">Classification: the probabilities of the positive class; else null.</param>
/// <param name="E">Regression: the response less its prediction, per row; else null.</param>
/// <param name="RegressionErrors">Regression: the errors; else null.</param>
/// <param name="ClassificationErrors">Classification: the errors; else null.</param>
public sealed record TestPredictions(double[]? YHat, string[]? YHatLabels, double[]? PHat, double[]? E, RegressionErrors? RegressionErrors,
    ClassificationErrors? ClassificationErrors);

/// <summary>The predictions of new data by a model of a quantile (<see cref="ExtendedModel.Quantile"/>) and their errors, R's bart_predict_for_test_data().</summary>
/// <param name="YHat">The predicted quantiles.</param>
/// <param name="E">The response less its prediction, per row.</param>
/// <param name="Errors">The errors.</param>
public sealed record QuantileTestPredictions(double[] YHat, double[] E, QuantileErrors Errors);

/// <summary>The predictions of new data by a <see cref="MulticlassModel"/> and their errors, R's bart_predict_for_test_data().</summary>
/// <param name="YHat">The most probable classes.</param>
/// <param name="PHat">The probabilities: an element per row (first index) and class (second index).</param>
/// <param name="Errors">The errors, as <see cref="MulticlassModel.Errors"/> gives them.</param>
public sealed record MulticlassTestPredictions(string[] YHat, double[,] PHat, NamedArrays Errors);
