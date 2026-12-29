namespace BartMachine;

/// <summary>The error that a choice among classification models minimizes (R's <c>loss_function</c>); for regression it is always the RMSE.</summary>
public enum CvLoss
{
    /// <summary>The Brier score (the default).</summary>
    Brier = 0,

    /// <summary>The mean negative log likelihood.</summary>
    Log = 1,

    /// <summary>The share of rows whose class is predicted wrongly.</summary>
    Misclassification = 2,

    /// <summary>Of ordinal responses only, whose default it is: the ranked probability score, the sum over the cutpoints of the Brier scores of P(y &lt;= level).</summary>
    Rps = 3,
}

/// <summary>How <see cref="Bart.BartMachineClassesCV"/> finds the settings.</summary>
public enum CvSearch
{
    /// <summary>Every combination of the values (the default).</summary>
    Grid = 0,

    /// <summary>Random settings between the smallest and the largest of the values.</summary>
    Random = 1,

    /// <summary>Many settings with short chains, of which the best go on with longer ones (successive halving).</summary>
    Halving = 2,

    /// <summary>Settings that a model of the errors so far proposes (Bayesian optimization).</summary>
    Bayesopt = 3,
}

/// <summary>R's <c>confusion_matrix</c> of out-of-fold predictions of two classes.</summary>
/// <param name="Classes">The class whose probability is predicted, then the other: the names of the first two rows (the actual classes) and of the first two
/// columns (the predicted ones).</param>
/// <param name="Values">3 x 3: the counts and, in the last column and the last row, the shares of errors, rounded to 3 decimals as in R.</param>
public sealed record ConfusionMatrix(IReadOnlyList<string> Classes, double[,] Values);

/// <summary>
/// The result of <c>Bart.KFoldCv</c>: the out-of-fold predictions and the errors of R's k_fold_cv() at every point of the grid, computed by the engine.
/// The errors of regression are null for classification, and those of classification for regression.
/// </summary>
public sealed record CrossValidation
{
    internal CrossValidation(NamedArrays r, ClassLabels? labels)
    {
        Predictions = r.Matrix("y_hat");
        Folds = r.Shifted(-1, "folds").Integers("folds");
        L1Err = r.VectorOrNull("L1_err");
        L2Err = r.VectorOrNull("L2_err");
        Rmse = r.VectorOrNull("rmse");
        PseudoRsq = r.VectorOrNull("PseudoRsq");
        QuantileErrors = r.VectorOrNull("check_loss")?.Select((loss, g) => new QuantileErrors(loss, r.Vector("PseudoR1")[g], r.Vector("share_below")[g])).ToArray();
        if (labels != null)
        {
            ConfusionMatrix = r.Vector("confusion_matrix").Chunk(9)
                .Select(m => new ConfusionMatrix([labels.Positive, labels.Negative], Bart.Matrix(3, 3, m))).ToArray();
        }
        MisclassificationError = r.VectorOrNull("misclassification_error");
        BrierScore = r.VectorOrNull("brier_score");
        LogLoss = r.VectorOrNull("log_loss");
        OosError = r.Vector("oos_error");
        double best = r.Scalar("best");
        Best = double.IsNaN(best) ? -1 : (int)best;
    }

    /// <summary>The out-of-fold prediction for every row of the data (first index) at every point of the grid (second index); for classification,
    /// probabilities.</summary>
    public double[,] Predictions { get; }

    /// <summary>The fold of every row, from 0.</summary>
    public int[] Folds { get; }

    /// <summary>Regression: the sum of the absolute errors at every point (R's L1_err).</summary>
    public double[]? L1Err { get; }

    /// <summary>Regression: the sum of the squared errors (L2_err).</summary>
    public double[]? L2Err { get; }

    /// <summary>Regression: the root mean squared error.</summary>
    public double[]? Rmse { get; }

    /// <summary>Regression: the pseudo R^2 (PseudoRsq).</summary>
    public double[]? PseudoRsq { get; }

    /// <summary>Regression of a quantile (<see cref="BartOptions.Quantile"/>), for which the four above are null: the errors at every point.</summary>
    public IReadOnlyList<QuantileErrors>? QuantileErrors { get; }

    /// <summary>Classification: a confusion matrix per point.</summary>
    public IReadOnlyList<ConfusionMatrix>? ConfusionMatrix { get; }

    /// <summary>Classification: the share of rows whose class is predicted wrongly, rounded to 3 decimals as in R.</summary>
    public double[]? MisclassificationError { get; }

    /// <summary>Classification: the Brier score.</summary>
    public double[]? BrierScore { get; }

    /// <summary>Classification: the mean negative log likelihood.</summary>
    public double[]? LogLoss { get; }

    /// <summary>The error that decides at every point: the RMSE, the check loss of a quantile or, for classification, what the <see cref="CvLoss"/> names (the Brier score by default).</summary>
    public double[] OosError { get; }

    /// <summary>The error that decides at every point: <see cref="OosError"/>.</summary>
    public double[] Errors => OosError;

    /// <summary>The point with the smallest <see cref="OosError"/>, from 0; see <see cref="Grid.At"/>. -1 if none is defined.</summary>
    public int Best { get; }
}

/// <summary>The result of <see cref="Bart.KFoldCv(BartData, IReadOnlyList{string}, IReadOnlyList{string}, BartOptions, ExtendedOptions?, Grid, int, int, IProgress{double}?,
/// CancellationToken, CvLoss)"/>: the out-of-fold probabilities of the levels of an ordinal response and R's errors at every point of the grid.</summary>
public sealed record OrdinalCrossValidation
{
    internal OrdinalCrossValidation(NamedArrays r, IReadOnlyList<string> labels)
    {
        double[] phat = r.Vector("phat");
        OosError = r.Vector("oos_error");
        int k = labels.Count, points = OosError.Length, rows = phat.Length / k / points;
        Probabilities = phat.Chunk(rows * k).Select(m => Bart.Matrix(rows, k, m)).ToArray();
        Predicted = r.Matrix("y_hat");
        Folds = r.Shifted(-1, "folds").Integers("folds");
        ConfusionMatrix = r.Vector("confusion_matrix").Chunk((k + 1) * (k + 1)).Select(m => new ConfusionMatrix(labels, Bart.Matrix(k + 1, k + 1, m))).ToArray();
        MisclassificationError = r.Vector("misclassification_error");
        RankedProbabilityScore = r.Vector("ranked_probability_score");
        BrierScore = r.Vector("brier_score");
        LogLoss = r.Vector("log_loss");
        double best = r.Scalar("best");
        Best = double.IsNaN(best) ? -1 : (int)best;
    }

    /// <summary>By point, the out-of-fold probability of every level (columns, from the lowest) for every row (R's phat).</summary>
    public IReadOnlyList<double[,]> Probabilities { get; }

    /// <summary>The most probable level, from 0, for every row (rows) at every point (columns).</summary>
    public double[,] Predicted { get; }

    /// <summary>The fold of every row, from 0.</summary>
    public int[] Folds { get; }

    /// <summary>A confusion matrix per point, with the shares of errors in its last row and column.</summary>
    public IReadOnlyList<ConfusionMatrix> ConfusionMatrix { get; }

    /// <summary>The shares of rows whose level is predicted wrongly, rounded to 3 decimals as in R.</summary>
    public double[] MisclassificationError { get; }

    /// <summary>The ranked probability scores.</summary>
    public double[] RankedProbabilityScore { get; }

    /// <summary>The multiclass Brier scores.</summary>
    public double[] BrierScore { get; }

    /// <summary>The mean negative log likelihoods.</summary>
    public double[] LogLoss { get; }

    /// <summary>The error that decides at every point, which the <see cref="CvLoss"/> names.</summary>
    public double[] OosError { get; }

    /// <summary>The point with the smallest <see cref="OosError"/>, from 0; -1 if none is defined.</summary>
    public int Best { get; }
}

/// <summary>
/// The settings of <see cref="Bart.BartMachineClassesCV"/>, R's arguments of bartMachineCV() besides those of the model. What is not given has the engine's default, which is
/// R's. The engine checks them.
/// </summary>
public sealed unsafe record CvOptions
{
    private Native.CvOptions o;
    private readonly bool lossGiven;

    /// <summary>The engine's defaults.</summary>
    public CvOptions()
    {
        fixed (Native.CvOptions* to = &o)
        {
            Native.bart_cv_options_default(to, (nuint)sizeof(Native.CvOptions));
        }
    }

    /// <summary>The numbers of trees; null: 50 and 200.</summary>
    public IReadOnlyList<int>? NumTreesCvs { get; init; }

    /// <summary>The values of k; null: 2, 3 and 5 for regression and 0.5, 1 and 2 for classification (1, 2 and 3.5 for Logit), or only 2 if k is drawn.</summary>
    public IReadOnlyList<double>? KCvs { get; init; }

    /// <summary>The pairs of nu and q; null: (3, 0.9), (3, 0.99) and (10, 0.75). Regression only.</summary>
    public IReadOnlyList<(double Nu, double Q)>? NuQCvs { get; init; }

    /// <summary>The values of alpha; null: that of the <see cref="BartOptions"/>.</summary>
    public IReadOnlyList<double>? AlphaCvs { get; init; }

    /// <summary>The numbers of split points per feature, 0 for the values of the data (R's NULL); null: that of the <see cref="BartOptions"/>.</summary>
    public IReadOnlyList<int>? NumCutsCvs { get; init; }

    /// <summary>[false, true] compares a k that is drawn with the trees with the fixed values of k: one more setting for each combination of the others; null: that of
    /// the <see cref="BartOptions"/>. Not for multiclass models.</summary>
    public IReadOnlyList<bool>? SampleKCvs { get; init; }

    /// <summary>[true, false] compares models with and without the sparse prior, twice the grid; null: that of the <see cref="BartOptions"/>. Not for multiclass
    /// models.</summary>
    public IReadOnlyList<bool>? SparseCvs { get; init; }

    /// <summary>The number of random folds, which follow from the seed. Ignored with <see cref="FoldsVec"/>.</summary>
    public int KFolds { get => o.NumFolds; init => o.NumFolds = value; }

    /// <summary>The fold of every row, from 0 to the number of folds - 1; null for random ones.</summary>
    public IReadOnlyList<int>? FoldsVec { get; init; }

    /// <summary>The error to minimize, for classification.</summary>
    public CvLoss LossFunction { get => (CvLoss)o.Loss; init => (o.Loss, lossGiven) = ((int)value, true); }

    /// <summary>The probability above which the positive class is predicted, for the misclassification error.</summary>
    public double ProbRuleClass { get => o.ProbRule; init => o.ProbRule = value; }

    /// <summary>All combinations of the values, or a search between the smallest and the largest of them.</summary>
    public CvSearch Search { get => (CvSearch)o.Search; init => o.Search = (int)value; }

    /// <summary>The work of a search, in settings; 0 for the size of the grid that the values make.</summary>
    public int SearchBudget { get => o.SearchBudget; init => o.SearchBudget = value; }

    /// <summary>The share of the burn-in and of the samples that the folds' models have, above 0 and at most 1.</summary>
    public double CvChainShare { get => o.CvChainShare; init => o.CvChainShare = value; }

    /// <summary>Whether settings that differ in nu and q only share their models where that is accurate.</summary>
    public bool ShareModels { get => o.ShareModels != 0; init => o.ShareModels = value ? 1 : 0; }

    internal delegate void Use(Native.CvOptions* options);

    /// <summary>Makes the struct for a call with data of this many rows.</summary>
    // defaultLoss: of a kind of response with another default than the Brier score
    internal void ForCall(int rows, Use use, CvLoss? defaultLoss = null)
    {
        // one more element, so that an empty list has an address too and the engine says that it has no values
        static T[]? With<T>(IEnumerable<T>? values) where T : struct => values?.Append(default).ToArray();
        int[]? numTrees = With(NumTreesCvs), numCuts = With(NumCutsCvs), folds = FoldsVec == null ? null : Bart.FoldsFromOne(FoldsVec, rows);
        double[]? k = With(KCvs), nu = With(NuQCvs?.Select(p => p.Nu)), q = With(NuQCvs?.Select(p => p.Q)), alpha = With(AlphaCvs);
        int[]? drawn = With(SampleKCvs?.Select(v => v ? 1 : 0)), sparse = With(SparseCvs?.Select(v => v ? 1 : 0));
        Native.CvOptions options = o;
        if (!lossGiven && defaultLoss != null)
        {
            options.Loss = (int)defaultLoss;
        }
        fixed (int* trees = numTrees, cuts = numCuts, fold = folds, draws = drawn, sparses = sparse)
        fixed (double* ks = k, nus = nu, qs = q, alphas = alpha)
        {
            (options.NumTreesCvs, options.NumNumTreesCvs) = ((nint)trees, NumTreesCvs?.Count ?? 0);
            (options.KCvs, options.NumKCvs) = ((nint)ks, KCvs?.Count ?? 0);
            (options.NuCvs, options.QCvs, options.NumNuQCvs) = ((nint)nus, (nint)qs, NuQCvs?.Count ?? 0);
            (options.AlphaCvs, options.NumAlphaCvs) = ((nint)alphas, AlphaCvs?.Count ?? 0);
            (options.NumCutsCvs, options.NumNumCutsCvs) = ((nint)cuts, NumCutsCvs?.Count ?? 0);
            (options.SampleKCvs, options.NumSampleKCvs) = ((nint)draws, SampleKCvs?.Count ?? 0);
            (options.SparseCvs, options.NumSparseCvs) = ((nint)sparses, SparseCvs?.Count ?? 0);
            if (folds != null)
            {
                (options.Folds, options.NumFolds) = ((nint)fold, folds.Max());
            }
            use(&options);
        }
    }
}

/// <summary>The result of <see cref="Bart.BartMachineClassesCV"/>, R's bartMachineCV(): the model of all rows with the best setting, and what the cross-validation found.
/// Disposing of it disposes of the model.</summary>
/// <typeparam name="TModel">The kind of model.</typeparam>
/// <param name="Model">The model, one like any other.</param>
/// <param name="CvStats">The settings tried, the chosen one first and the others in the order of their errors (R's cv_stats), an array per column: "k", "nu",
/// "q", "num_trees", "oos_error", "percent_diff" (from the lowest error), "alpha", "num_cuts" (NaN: the values of the data) and "share" (of the length of the
/// chains that the error is from; only settings with 1 are chosen), and with two values of SampleKCvs or SparseCvs also "sample_k" or "sparse" (1 or 0). Of a <see cref="MulticlassModel"/>: "k", "num_trees", "alpha", "brier_score", "log_loss",
/// "misclassification_error", "oos_error", "percent_diff".</param>
/// <param name="Folds">The fold of every row, from 0.</param>
/// <param name="CvTrials">What a search tried, in its order (R's cv_trials): "k", "nu", "q", "alpha", "num_trees", "share", "oos_error", "round" (the first is
/// 1) and "num_cuts"; null for a grid.</param>
public sealed record CvFit<TModel>(TModel Model, NamedArrays CvStats, int[] Folds, NamedArrays? CvTrials) : IDisposable where TModel : ISavedModel
{
    private const string Trial = "trial_";

    internal static CvFit<TModel> Of(TModel model, NamedArrays all)
    {
        NamedArrays trials = all.Renamed(name => name.StartsWith(Trial, StringComparison.Ordinal) ? name[Trial.Length..] : null);
        return new CvFit<TModel>(model, all.Renamed(name => name.StartsWith(Trial, StringComparison.Ordinal) || name == "folds" ? null : name),
            all.Shifted(-1, "folds").Integers("folds"), trials.Count == 0 ? null : trials);
    }

    /// <summary>Disposes of the model.</summary>
    public void Dispose() => Model.Dispose();
}

/// <summary>The rules of <c>Bart.VarSelectionByPermute</c> (Bleich et al. 2014).</summary>
public enum SelectionRule
{
    /// <summary>The local rule: a cutoff per feature.</summary>
    Local = 0,

    /// <summary>The global max rule: one cutoff for all features.</summary>
    GlobalMax = 1,

    /// <summary>The global SE rule.</summary>
    GlobalSe = 2,
}

/// <summary>The result of <c>Bart.VarSelectionByPermuteCv</c>, R's var_selection_by_permute_cv().</summary>
/// <param name="BestMethod">The rule whose features predict best out of fold.</param>
/// <param name="ImportantVars">The features that this rule selects from all rows, in the order of their names (R's important_vars_cv); may be empty.</param>
/// <param name="ErrorByMethod">The error of every fold (first index) by rule (second index, in the order of <see cref="SelectionRule"/>): the sum of the squared
/// errors or, for classification, the number of rows whose class is predicted wrongly.</param>
/// <param name="Folds">The fold of every row, from 0.</param>
/// <param name="FeatureNames">The features of a model of these data, in its order.</param>
/// <param name="Inclusion">The average share of the splits on each feature, of all rows.</param>
/// <param name="Chosen">The features that each rule selects from all rows, in the order of FeatureNames.</param>
public sealed record VariableSelectionCv(SelectionRule BestMethod, IReadOnlyList<string> ImportantVars, double[,] ErrorByMethod, int[] Folds,
    IReadOnlyList<string> FeatureNames, double[] Inclusion, IReadOnlyDictionary<SelectionRule, IReadOnlyList<string>> Chosen);
