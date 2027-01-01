namespace BartMachine;

/// <summary>How the propensity score of a causal model is used.</summary>
public enum Propensity
{
    /// <summary>Not at all.</summary>
    None = 0,

    /// <summary>Estimated by a BART model of the treatment, and added to the covariates of the outcome model (the default).</summary>
    Estimated = 1,

    /// <summary>Given, one per row (<see cref="WrapperOptions.PropensityScores"/>), and added to the covariates of the outcome model.</summary>
    Given = 2,
}

/// <summary>The rule that flags units without overlap (R's overlap_rule).</summary>
public enum OverlapRule
{
    /// <summary>By the posterior standard deviations ("sd").</summary>
    Sd = 0,

    /// <summary>By a chi-squared test ("chisq").</summary>
    Chisq = 1,
}

/// <summary>The distribution of the counts of <see cref="Bart.BartMachineCount"/> (R's family).</summary>
public enum CountFamily
{
    /// <summary>Poisson ("poisson", the default).</summary>
    Poisson = 0,

    /// <summary>Negative binomial, for counts that vary more: the variance is mean + mean^2 / kappa ("negative_binomial").</summary>
    NegativeBinomial = 1,
}

/// <summary>
/// The settings of a <see cref="WrapperModel"/> besides those of its fits (<see cref="BartOptions"/>). The defaults are the engine's; the engine checks the
/// settings when a model is built. Each setting is for some kinds only and is ignored by the others.
/// </summary>
public sealed unsafe record WrapperOptions
{
    private Native.WrapperOptions o;
    private double[]? addedWeights;
    private double[]? propensityScores;
    private double[]? exposure;

    /// <summary>The engine's defaults.</summary>
    public WrapperOptions()
    {
        fixed (Native.WrapperOptions* to = &o)
        {
            Native.bart_wrapper_options_default(to, (nuint)sizeof(Native.WrapperOptions));
        }
    }

    /// <summary>The probability of the intervals computed when the model is built (R's conf_level); predictions take their own.</summary>
    public double ConfLevel { get => o.ConfLevel; init => o.ConfLevel = value; }

    /// <summary>
    /// Prior weights of the columns that the model adds to the covariates, with <see cref="BartOptions.CovPriorVec"/> for those of the data: causal "treatment"
    /// and, with a propensity score, "propensity_score"; survival and competing risks "time"; recurrent events "time", "num_previous", "time_since"; hurdle none.
    /// Interaction groups may name these columns too. Null: none.
    /// </summary>
    public IReadOnlyList<double>? AddedWeights { get => addedWeights; init => addedWeights = value?.ToArray(); }

    /// <summary>Causal effects: whether the response is 0/1 and the effects are differences of probabilities.</summary>
    public bool Binary { get => o.Binary != 0; init => o.Binary = value ? 1 : 0; }

    /// <summary>Causal effects: how the propensity score is used. Setting <see cref="PropensityScores"/> sets <see cref="Propensity.Given"/>.</summary>
    public Propensity Propensity { get => (Propensity)o.Propensity; init => o.Propensity = (int)value; }

    /// <summary>Causal effects: the propensity score of every row, which also sets <see cref="Propensity.Given"/>. Null: none.</summary>
    public IReadOnlyList<double>? PropensityScores
    {
        get => propensityScores;
        init
        {
            propensityScores = value?.ToArray();
            if (value != null)
            {
                o.Propensity = (int)Propensity.Given;
            }
        }
    }

    /// <summary>Causal effects: the rule that flags units without overlap.</summary>
    public OverlapRule OverlapRule { get => (OverlapRule)o.OverlapChisq; init => o.OverlapChisq = (int)value; }

    /// <summary>Causal effects: the cutoff of the rule; NaN (the default) for that of the rule.</summary>
    public double OverlapCut { get => o.OverlapCut; init => o.OverlapCut = value; }

    /// <summary>Causal effects: whether the flagged units are left out of the average effects.</summary>
    public bool ExcludeFlagged { get => o.ExcludeFlagged != 0; init => o.ExcludeFlagged = value ? 1 : 0; }

    /// <summary>
    /// Causal effects: the sparse prior for the covariates, in both models, but not for the treatment and the propensity score, which have the fixed share 1 / (number of covariates + 2) of the splits each.
    /// For observational studies with a numeric response and many covariates of which few are expected to matter; it cannot be combined with <see cref="BartOptions.Sparse"/> false or <see cref="AddedWeights"/>.
    /// </summary>
    public bool SparseCovariatesOnly { get => o.SparseCovariatesOnly != 0; init => o.SparseCovariatesOnly = value ? 1 : 0; }

    /// <summary>Causal effects: for display, the level of a binary response that is coded 1. Null: none.</summary>
    public string? EventLevel { get; init; }

    /// <summary>Survival, competing risks and recurrent events: the number of points of the grid of times; 0 for every distinct time.</summary>
    public int NumTimePoints { get => o.NumTimePoints; init => o.NumTimePoints = value; }

    /// <summary>Hurdle: whether the positive part is modelled on the log scale.</summary>
    public bool LogTransform { get => o.LogTransform != 0; init => o.LogTransform = value ? 1 : 0; }

    /// <summary>Counts: their distribution.</summary>
    public CountFamily Family { get => (CountFamily)o.NegativeBinomial; init => o.NegativeBinomial = value == CountFamily.NegativeBinomial ? 1 : 0; }

    /// <summary>Counts: the exposure of every row, a positive number, the time or the population that its count is of, which multiplies its mean. Null: 1 each.</summary>
    public IReadOnlyList<double>? Exposure { get => exposure; init => exposure = value?.ToArray(); }

    /// <summary>Counts: the prior standard deviation of the logarithm of the rate; NaN (the default): from the counts and k.</summary>
    public double PriorSd { get => o.PriorSd; init => o.PriorSd = value; }

    /// <summary>Negative binomial counts: the prior of the dispersion, kappa / (1 + kappa) ~ Beta(A, B); (5, 3) by default.</summary>
    public (double A, double B) DispersionPrior
    {
        get => (o.DispersionPriorA, o.DispersionPriorB);
        init => (o.DispersionPriorA, o.DispersionPriorB) = value;
    }

    internal delegate void Use(Native.WrapperOptions* options);

    /// <summary>Makes the struct for a call.</summary>
    internal void ForCall(Use use)
    {
        Native.WrapperOptions options = o;
        byte[]? level = EventLevel == null ? null : System.Text.Encoding.UTF8.GetBytes(EventLevel + "\0");
        double[] none = [0];
        fixed (double* weights = addedWeights?.Length > 0 ? addedWeights : none, scores = propensityScores?.Length > 0 ? propensityScores : none,
            exposures = exposure?.Length > 0 ? exposure : none)
        fixed (byte* text = level)
        {
            options.AddedWeights = addedWeights == null ? null : weights;
            options.NumAddedWeights = addedWeights?.Length ?? 0;
            options.PropensityScores = propensityScores == null ? null : scores;
            options.EventLevel = text;
            options.Exposure = exposure == null ? null : exposures;
            use(&options);
        }
    }
}
