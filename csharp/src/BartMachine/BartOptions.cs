namespace BartMachine;

/// <summary>From what the rough estimate of the error variance is computed, on which its prior is based.</summary>
public enum VarianceEstimate
{
    /// <summary>The mean squared residual of a linear regression or, if that leaves fewer than a fifth of the rows as degrees of freedom, the variance of the response.</summary>
    Ols = 0,

    /// <summary>The variance of the response.</summary>
    Variance = 1,

    /// <summary>The squared residuals of a linear regression divided by its degrees of freedom.</summary>
    OlsDf = 2,
}

/// <summary>What a regression models (R's response_transform).</summary>
public enum ResponseTransform
{
    /// <summary>The response as it is.</summary>
    None = 0,

    /// <summary>Its logarithm, for a response above 0; predictions are on the scale of the response.</summary>
    Log = 1,
}

/// <summary>The prior of nonparametric errors (R's error_prior), for <see cref="BartOptions.ErrorPrior"/>. A part that is null is not given and has the value of George et
/// al. (2019). The errors are a Dirichlet-process mixture of normals; <see cref="BartOptions.Nu"/> and <see cref="BartOptions.Q"/> are not used with them.</summary>
public sealed record ErrorPrior
{
    /// <summary>The degrees of freedom of the prior of the variance of a cluster (10); above 2.</summary>
    public double? Nu { get; init; }

    /// <summary>The probability that this variance is below the rough estimate of the error variance (0.95).</summary>
    public double? Q { get; init; }

    /// <summary>The scale of the means of the clusters is the largest residual of the linear regression divided by this (10).</summary>
    public double? MeanScale { get; init; }

    /// <summary>The prior of the concentration reaches up to the value with which about so many clusters are the most likely number (a tenth of the number of rows,
    /// rounded down, at least 2).</summary>
    public int? MaxClusters { get; init; }

    /// <summary>The power of that prior (0.5).</summary>
    public double? Power { get; init; }

    /// <summary>A fixed concentration (not given: it is sampled).</summary>
    public double? Concentration { get; init; }
}

/// <summary>
/// The settings of a model. The defaults are the engine's. The names are those of R's bartMachine(), whose help says more about each. The engine checks them
/// when a model is built.
/// </summary>
public sealed unsafe record BartOptions
{
    private Native.Options o;
    private double[]? covPriorVec;
    private string[][]? interactionConstraints;

    /// <summary>The engine's defaults.</summary>
    public BartOptions()
    {
        fixed (Native.Options* to = &o)
        {
            Native.bart_options_default(to, (nuint)sizeof(Native.Options));
        }
    }

    /// <summary>The defaults of a causal forest.</summary>
    internal static BartOptions OfBcf()
    {
        var options = new BartOptions();
        Native.BcfOptions b;
        fixed (Native.Options* to = &options.o)
        {
            Native.bart_bcf_options_default(to, (nuint)sizeof(Native.Options), &b, (nuint)sizeof(Native.BcfOptions));
        }
        return options;
    }

    /// <summary>The best setting of a cross-validation (the first of its table) in these options.</summary>
    internal BartOptions WithBest(NamedArrays stats, bool regression)
    {
        double First(string name) => stats.Vector(name)[0];
        BartOptions best = this with
        {
            NumTrees = (int)First("num_trees"), K = First("k"), Alpha = First("alpha"), NumCuts = double.IsNaN(First("num_cuts")) ? 0 : (int)First("num_cuts"),
        };
        return regression ? best with { Nu = First("nu"), Q = First("q") } : best;
    }

    /// <summary>The number of trees.</summary>
    public int NumTrees { get => o.NumTrees; init => o.NumTrees = value; }

    /// <summary>The number of iterations of each chain that are thrown away at its start.</summary>
    public int NumBurnIn { get => o.NumBurnIn; init => o.NumBurnIn = value; }

    /// <summary>The number of draws from the posterior distribution, over all chains. 0 (the default): 1500 for binary classification with a sampled k, else 1000.</summary>
    public int NumSamples { get => o.NumSamples; init => o.NumSamples = value; }

    /// <summary>The number of independent Markov chains; 0 for one per thread. Set it for results that do not depend on the number of threads.</summary>
    public int NumChains { get => o.NumChains; init => o.NumChains = value; }

    /// <summary>Every how many iterations after the burn-in a draw is kept.</summary>
    public int Thin { get => o.Thin; init => o.Thin = value; }

    /// <summary>Makes the results reproducible, together with <see cref="NumChains"/>. Null: random.</summary>
    public int? Seed
    {
        get => o.HasSeed == 0 ? null : o.Seed;
        init => (o.HasSeed, o.Seed) = value is int seed ? (1, seed) : (0, 0);
    }

    /// <summary>The probability that the root of a tree is split, in the prior.</summary>
    public double Alpha { get => o.Alpha; init => o.Alpha = value; }

    /// <summary>How fast that probability falls with depth d: alpha (1 + d)^-beta.</summary>
    public double Beta { get => o.Beta; init => o.Beta = value; }

    /// <summary>How strongly the values of the leaves are shrunk; larger is more. Null (the engine's default): 5 with a <see cref="Quantile"/>, else 2.</summary>
    public double? K { get => double.IsNaN(o.K) ? null : o.K; init => o.K = value ?? double.NaN; }

    /// <summary>The quantile of the prior of the error variance at which its rough estimate lies. Regression only.</summary>
    public double Q { get => o.Q; init => o.Q = value; }

    /// <summary>The degrees of freedom of the prior of the error variance. Regression only.</summary>
    public double Nu { get => o.Nu; init => o.Nu = value; }

    /// <summary>The relative probabilities that the sampler proposes to grow, prune and change a tree.</summary>
    public (double Grow, double Prune, double Change) MhProbSteps
    {
        get => (o.GrowStep, o.PruneStep, o.ChangeStep);
        init => (o.GrowStep, o.PruneStep, o.ChangeStep) = value;
    }

    /// <summary>The number of evenly spaced split values of each predictor; 0 for the values in the data.</summary>
    public int NumCuts { get => o.NumCuts; init => o.NumCuts = value; }

    /// <summary>Whether the chains start from trees drawn from the prior instead of from stumps.</summary>
    public bool DispersedStarts { get => o.DispersedStarts != 0; init => o.DispersedStarts = value ? 1 : 0; }

    /// <summary>Whether the change step may pick any split, not only those above two leaves.</summary>
    public bool ChangeAnyNode { get => o.ChangeAnyNode != 0; init => o.ChangeAnyNode = value ? 1 : 0; }

    /// <summary>Whether the shrinkage that <see cref="K"/> sets is sampled too; K is then its start. Null (the engine's default): for classification
    /// only.</summary>
    public bool? SampleK { get => o.SampleK < 0 ? null : o.SampleK != 0; init => o.SampleK = value is bool b ? (b ? 1 : 0) : -1; }

    /// <summary>Whether the probabilities that predictors are chosen have a sparse prior (Linero 2018): for many predictors of which few matter.
    /// Null (the default): that of the model, which is true, but false for causal effects, whose small averages it shrinks.</summary>
    public bool? Sparse { get => o.Sparse < 0 ? null : o.Sparse != 0; init => o.Sparse = value is bool b ? (b ? 1 : 0) : -1; }

    /// <summary>How many of the first burn-in iterations grow every tree anew from its root, which helps with many predictors or strong signals.</summary>
    public int NumWarmStart { get => o.NumWarmStart; init => o.NumWarmStart = value; }

    /// <summary>
    /// With a number such as 30, a factor with more than two levels becomes that many numeric features, each with its levels in a random order, instead of an
    /// indicator per level. Helps when there are many levels. 0: indicators.
    /// </summary>
    public int FactorOrders { get => o.FactorOrders; init => o.FactorOrders = value; }

    /// <summary>Whether the data may have missing values, which then are sent left or right by each split. Otherwise they are an error.</summary>
    public bool UseMissingData { get => o.UseMissingData != 0; init => o.UseMissingData = value ? 1 : 0; }

    /// <summary>Whether indicators of missing values become features as well. Needs <see cref="UseMissingData"/>.</summary>
    public bool MissingIndicators { get => o.MissingIndicators != 0; init => o.MissingIndicators = value ? 1 : 0; }

    /// <summary>Whether the kept trees also hold the average response of the training rows in every leaf, for the <c>y_avg</c> and posterior moments of
    /// <see cref="BartModel.ExtractRawNodeData"/>. It changes no draw, and the model file never holds them. Off by default.</summary>
    public bool KeepLeafYAvg { get => o.KeepLeafYAvg != 0; init => o.KeepLeafYAvg = value ? 1 : 0; }

    /// <summary><see cref="ResponseTransform.Log"/>: a regression of log(y), y &gt; 0, whose predictions, intervals and errors of <c>Bart.KFoldCv</c> are on the scale of
    /// y. For <see cref="Bart.BartMachineExtended"/>, <see cref="Bart.BartMachineExtendedCV"/> and <c>Bart.KFoldCv</c>; everything else refuses it: give it log(y) as the
    /// response.</summary>
    public ResponseTransform ResponseTransform { get => (ResponseTransform)o.ResponseTransform; init => o.ResponseTransform = (int)value; }

    /// <summary>A probability strictly between 0 and 1: a regression of that quantile of the response instead of its mean, such as 0.5 for the median (quantile BART). Null: the
    /// mean. For <see cref="Bart.BartMachineExtended"/>, which then needs none of its parts, and <c>Bart.KFoldCv</c>, whose errors are then
    /// <see cref="CrossValidation.QuantileErrors"/>; everything else refuses it. Not to be confused with <see cref="Q"/>.</summary>
    public double? Quantile
    {
        get => double.IsNaN(o.Quantile) ? null : o.Quantile;
        init => o.Quantile = value is double.NaN ? throw new ArgumentException("quantile must be strictly between 0 and 1.") : value ?? double.NaN; // NaN is C's "none"
    }

    /// <summary>R's nonparametric_errors: the errors of a regression are not assumed normal. Their distribution, the same at every x, is a Dirichlet-process mixture of normals,
    /// estimated with the trees. For <see cref="Bart.BartMachineExtended"/>, with linear covariates or without; everything else refuses it. See
    /// <see cref="ExtendedModel.GetErrorDensity"/>.</summary>
    public bool NonparametricErrors { get => o.NonparametricErrors != 0; init => o.NonparametricErrors = value ? 1 : 0; }

    /// <summary>The prior of nonparametric errors, only with <see cref="NonparametricErrors"/>: those of its parts that are given.</summary>
    public ErrorPrior ErrorPrior
    {
        get => new()
        {
            Nu = Part(o.ErrorPriorNu), Q = Part(o.ErrorPriorQ), MeanScale = Part(o.ErrorPriorMeanScale), MaxClusters = (int?)Part(o.ErrorPriorMaxClusters),
            Power = Part(o.ErrorPriorPower), Concentration = Part(o.ErrorPriorConcentration),
        };
        init => (o.ErrorPriorNu, o.ErrorPriorQ, o.ErrorPriorMeanScale, o.ErrorPriorMaxClusters, o.ErrorPriorPower, o.ErrorPriorConcentration) =
            (Given(value.Nu), Given(value.Q), Given(value.MeanScale), Given(value.MaxClusters), Given(value.Power), Given(value.Concentration));
    }

    private static double? Part(double v) => double.IsNaN(v) ? null : v;

    private static double Given(double? part) =>
        part is not double v ? double.NaN : double.IsFinite(v) ? v : throw new ArgumentException("the parts of the error prior must be finite numbers");

    /// <summary>From what the rough estimate of the error variance is computed. Regression only.</summary>
    public VarianceEstimate VarianceEstimate { get => (VarianceEstimate)o.SSqY; init => o.SSqY = (int)value; }

    /// <summary>The rough estimate of the error variance, on the scale of the response squared. Null: it is computed. Regression only.</summary>
    public double? SigSqEst
    {
        get => double.IsNaN(o.SigSqEst) ? null : o.SigSqEst;
        init => o.SigSqEst = value ?? double.NaN;
    }

    /// <summary>How often the columns of the data are tried for splits, relative to each other: a positive weight per column, in their order. The features of a
    /// factor share its weight. Null: equal weights.</summary>
    public IReadOnlyList<double>? CovPriorVec { get => covPriorVec; init => covPriorVec = value?.ToArray(); }

    /// <summary>Groups of names of columns: columns interact only within groups. A column may be in several. Null: no constraints.
    /// A column that the model adds, such as "time", can be named too; if a covariate has that name, the name is the covariate, and the added column is given by its number
    /// from 0, after the covariates, as text ("5").</summary>
    public IReadOnlyList<IReadOnlyList<string>>? InteractionConstraints
    {
        get => interactionConstraints;
        init => interactionConstraints = value?.Select(g => g.ToArray()).ToArray();
    }

    internal delegate void Use(Native.Options* options);

    /// <summary>Makes the struct for a call about these data.</summary>
    internal void ForCall(BartData data, bool classification, Use use) => ForCall(data, classification, [], use);

    /// <summary>The same for a model built on the fits, whose interaction groups may also name the columns it adds (after those of the data).</summary>
    internal void ForCall(BartData data, bool classification, IReadOnlyList<string> added, Use use)
    {
        if (covPriorVec != null && covPriorVec.Length != data.NumColumns)
        {
            throw new ArgumentException($"CovPriorVec has {covPriorVec.Length} weights, the data {data.NumColumns} columns");
        }
        string[][] groups = interactionConstraints ?? [];
        int Member(string name) => data.Names.Contains(name) ? data.IndexOf(name)
            : added.Contains(name) ? data.NumColumns + added.ToList().IndexOf(name)
            : name.All(char.IsAsciiDigit) && int.TryParse(name, out int at) && at < data.NumColumns + added.Count ? at
            : data.IndexOf(name); // which refuses it
        int[] members = groups.SelectMany(g => g.Select(Member)).Append(0).ToArray(); // never empty, so that there is an address
        int[] starts = new int[groups.Length + 1];
        for (int g = 0; g < groups.Length; g++)
        {
            starts[g + 1] = starts[g] + groups[g].Length;
        }
        Native.Options options = o;
        options.Classification = classification ? 1 : 0;
        fixed (double* weights = covPriorVec)
        fixed (int* columns = members, first = starts)
        {
            options.CovPriorVec = weights;
            options.NumInteractionGroups = groups.Length;
            options.InteractionGroupStarts = first;
            options.InteractionColumns = columns;
            use(&options);
        }
    }
}
