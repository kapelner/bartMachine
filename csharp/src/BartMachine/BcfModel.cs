namespace BartMachine;

/// <summary>The settings of a <see cref="BcfModel"/> besides those of its prognostic forest (<see cref="BcfModel.DefaultOptions"/>). The defaults are the
/// engine's.</summary>
public sealed unsafe record BcfOptions
{
    private Native.BcfOptions b;

    /// <summary>The engine's defaults.</summary>
    public BcfOptions()
    {
        Native.Options options;
        fixed (Native.BcfOptions* to = &b)
        {
            Native.bart_bcf_options_default(&options, (nuint)sizeof(Native.Options), to, (nuint)sizeof(Native.BcfOptions));
        }
    }

    /// <summary>The number of trees of the forest of the effect.</summary>
    public int NumEffectTrees { get => b.NumEffectTrees; init => b.NumEffectTrees = value; }

    /// <summary>The probability that the root of a tree of the effect is split, in the prior.</summary>
    public double EffectAlpha { get => b.EffectAlpha; init => b.EffectAlpha = value; }

    /// <summary>How fast that probability falls with depth.</summary>
    public double EffectBeta { get => b.EffectBeta; init => b.EffectBeta = value; }

    /// <summary>How strongly the values of the leaves of the effect are shrunk.</summary>
    public double EffectK { get => b.EffectK; init => b.EffectK = value; }

    /// <summary>The probability of the treatment per row; null: estimated by a probit BART model of the treatment.</summary>
    public IReadOnlyList<double>? PropensityScores { get; init; }

    /// <summary>The rule that flags units without overlap.</summary>
    public OverlapRule OverlapRule { get => (OverlapRule)b.OverlapChisq; init => b.OverlapChisq = (int)value; }

    /// <summary>The cutoff of the rule; NaN (the default) for that of the rule.</summary>
    public double OverlapCut { get => b.OverlapCut; init => b.OverlapCut = value; }

    /// <summary>Whether the flagged units are left out of the average effects.</summary>
    public bool ExcludeFlagged { get => b.ExcludeFlagged != 0; init => b.ExcludeFlagged = value ? 1 : 0; }

    /// <summary>The probability of the intervals of the average effects.</summary>
    public double ConfLevel { get => b.ConfLevel; init => b.ConfLevel = value; }

    /// <summary>Whether missing values of a covariate are imputed (the default): each covariate that has some is predicted from the other covariates by a
    /// <see cref="BartModel"/> of 250 samples of the rows that have it, a number by its posterior mean and a factor by its most probable level, among its 10 most frequent ones. Never from the treatment or the
    /// response, which would bias the effects. These models also impute new data. The uncertainty of the imputed values is not part of that of the effects.
    /// If false, missing values are an error. The models are not in the file of <see cref="BcfModel.BartMachineSave"/>: a model read from it needs new data without
    /// missing values. (<see cref="Bart.BartMachineCausal"/> can also let the trees use the missing values: <see cref="BartOptions.UseMissingData"/>.)</summary>
    public bool Impute { get => b.Impute != 0; init => b.Impute = value ? 1 : 0; }

    internal delegate void Use(Native.BcfOptions* options);

    /// <summary>Makes the struct for a call with data of this many rows.</summary>
    internal void ForCall(int rows, Use use)
    {
        double[]? scores = BcfModel.Scores(PropensityScores, rows);
        Native.BcfOptions options = b;
        fixed (double* s = scores)
        {
            options.PropensityScores = s;
            use(&options);
        }
    }
}

/// <summary>
/// A Bayesian causal forest (Hahn, Murray and Carvalho 2020), R's bart_machine_bcf() and bart_machine_causal(method = "bcf"): the response is
/// mu(x, propensity) + b(x) treatment + noise, with a forest for mu and one for the effect b. Several threads can use it at once; <see cref="Dispose"/> frees its
/// memory.
/// </summary>
/// <remarks>Results are <see cref="NamedArrays"/>, named as those of a causal <see cref="WrapperModel"/>. The model is saved as version 3 of the model file,
/// which R reads. A number of threads of 0 means one per processor.</remarks>
public sealed unsafe class BcfModel : ISavedModel
{
    internal readonly Native.BcfHandle model;

    private BcfModel(nint handle)
    {
        model = new Native.BcfHandle(handle);
        NumDraws = Native.bart_bcf_num_samples(model);
        NumTrees = Native.bart_bcf_num_trees(model);
        NumEffectTrees = Native.bart_bcf_num_effect_trees(model);
        EstimatedPropensity = Native.bart_bcf_estimated_propensity(model) != 0;
        TrainingColumns = Enumerable.Range(0, Native.bart_bcf_num_columns(model)).Select(j => new TrainingColumn(
            Native.Text(Native.bart_bcf_column_name(model, j))!, Enumerable.Range(0, Native.bart_bcf_column_num_levels(model, j))
                .Select(l => Native.Text(Native.bart_bcf_column_level(model, j, l))!).ToArray())).ToArray();
    }

    /// <summary>The settings of the forest of mu and of the sampler that the engine starts from, R's of bart_machine_bcf() (200 trees, 500 iterations of burn-in,
    /// 1000 samples), which are not those of a new <see cref="BartOptions"/>. Change them by <c>BcfModel.DefaultOptions with { Seed = 1 }</c>.</summary>
    public static BartOptions DefaultOptions => BartOptions.OfBcf();

    /// <summary><see cref="ModelKind.Bcf"/>.</summary>
    public ModelKind Kind => ModelKind.Bcf;

    /// <summary>The number of posterior draws.</summary>
    public int NumDraws { get; }

    /// <summary>The number of trees of the forest of mu.</summary>
    public int NumTrees { get; }

    /// <summary>The number of trees of the forest of the effect.</summary>
    public int NumEffectTrees { get; }

    /// <summary>Whether the model has a model of the propensity, so that new rows need no scores; false if it was given the scores.</summary>
    public bool EstimatedPropensity { get; }

    /// <summary>The columns of the covariates that the model was built with, which new data need too.</summary>
    public IReadOnlyList<TrainingColumn> TrainingColumns { get; }

    /// <summary><see cref="Bart.BartMachineBcf"/>.</summary>
    internal static BcfModel Fit(BartData covariates, IReadOnlyList<double> treatment, IReadOnlyList<double> y, BartOptions? options = null,
        BcfOptions? bcfOptions = null, int numThreads = 0, IProgress<double>? progress = null, CancellationToken cancellationToken = default,
        bool verbose = false) =>
        Fitted(FitOrStart(false, covariates, treatment, y, options, bcfOptions, numThreads, progress, cancellationToken, verbose));

    /// <summary>A model that was fitted here, not loaded: warns of a covariate that has another name in the trees.</summary>
    private static BcfModel Fitted(nint handle)
    {
        var fitted = new BcfModel(handle);
        Native.Warning(true, (buffer, size) => Native.bart_bcf_fit_warning(fitted.model, buffer, size));
        return fitted;
    }

    /// <summary><see cref="Bart.BartMachineBcfNoWait"/>.</summary>
    internal static BartMachineBuild<BcfModel> Start(BartData covariates, IReadOnlyList<double> treatment, IReadOnlyList<double> y, BartOptions? options, BcfOptions? bcfOptions,
        int numThreads, bool verbose) =>
        new(FitOrStart(true, covariates, treatment, y, options, bcfOptions, numThreads, null, default, verbose), verbose,
            done => Fitted(Builds.Take(result => Native.bart_build_bcf(done, result))));

    /// <summary>The engine's model or, with start, its build.</summary>
    private static nint FitOrStart(bool start, BartData covariates, IReadOnlyList<double> treatment, IReadOnlyList<double> y, BartOptions? options, BcfOptions? bcfOptions,
        int numThreads, IProgress<double>? progress, CancellationToken cancellationToken, bool verbose)
    {
        ArgumentNullException.ThrowIfNull(covariates);
        double[] z = treatment.ToArray();
        if (z.Length != y.Count)
        {
            throw new ArgumentException($"the treatment has {z.Length} values, the response {y.Count}");
        }
        nint handle = 0;
        Bart.Call(covariates, Response.Numeric(y), options ?? DefaultOptions, progress, cancellationToken, (table, response, o, run) =>
            (bcfOptions ?? new BcfOptions()).ForCall(covariates.Rows, b =>
            {
                Native.Message(verbose, (buffer, size) => Native.bart_bcf_fit_messages(b, buffer, size));
                run.Make(user =>
                {
                    nint result;
                    fixed (double* zs = z)
                    {
                        int status = start ? Native.bart_fit_bcf_start(table, zs, response, o, b, Bart.Threads(numThreads), &result)
                            : Native.bart_fit_bcf(table, zs, response, o, b, Bart.Threads(numThreads), run.Progress, user, &result);
                        handle = result;
                        return status;
                    }
                });
            }));
        return handle;
    }

    internal static double[]? Scores(IReadOnlyList<double>? scores, int rows) => scores == null || scores.Count == rows ? scores?.ToArray()
        : throw new ArgumentException($"there are {scores.Count} propensity scores, the covariates have {rows} rows");

    /// <summary>Reads a model from the bytes that <see cref="ToBytes"/> gives.</summary>
    /// <param name="bytes">The content of a model file.</param>
    /// <returns>The model.</returns>
    public static BcfModel FromBytes(ReadOnlySpan<byte> bytes)
    {
        nint handle;
        byte none = 0;
        fixed (byte* buffer = bytes)
        {
            Native.Check(Native.bart_bcf_deserialize(buffer == null ? &none : buffer, (nuint)bytes.Length, &handle));
        }
        return new BcfModel(handle);
    }

    /// <summary>Saves the model (version 3 of the model file), which the packages of every language and R read. The training data are not kept.</summary>
    /// <param name="path">The file.</param>
    public void BartMachineSave(string path) => File.WriteAllBytes(path, ToBytes());

    /// <summary>The content of the file that <see cref="BartMachineSave"/> writes.</summary>
    /// <returns>The bytes.</returns>
    public byte[] ToBytes() => Native.BytesOf((buffer, size) => Native.bart_bcf_serialize(model, buffer, size));

    /// <summary>The average effects over the training rows: "num_units", "num_treated", "ate_draws"; of a model that <see cref="Bart.BartMachineBcf"/>
    /// built, but not of one that was loaded, also "att_draws", "atc_draws", "estimates" (3 x 4: ATE, ATT, ATC by mean, sd, lower, upper), "num_averaged"
    /// and "num_flagged".</summary>
    /// <returns>The results.</returns>
    public NamedArrays SummaryValues()
    {
        nint result = 0;
        Native.Check(Native.bart_bcf_results(model, &result));
        return new NamedArrays(result);
    }

    /// <summary>What only fitting gives, at the training rows (none after loading): "cate_draws", "cate_mean", ..., "propensity", "flagged".</summary>
    /// <returns>The results.</returns>
    public NamedArrays FitResults()
    {
        nint result = 0;
        Native.Check(Native.bart_bcf_fit_results(model, &result));
        return new NamedArrays(result);
    }

    /// <summary>R's bcf_effects(): the effects at new rows.</summary>
    /// <param name="covariates">New rows; missing values are imputed as those of the training data were (<see cref="BcfOptions.Impute"/>).</param>
    /// <param name="propensity">The rows' propensity scores, needed if the model was given its scores; else null.</param>
    /// <param name="confLevel">The probability of the intervals.</param>
    /// <param name="numThreads">The most threads the engine uses.</param>
    /// <param name="cancellationToken">Stops the call.</param>
    /// <param name="verbose">Whether to print to the standard error R's warning about columns and levels that the training data did not have.</param>
    /// <returns>"ate_draws" (the mean effect over the rows, per draw), "cate_draws" (rows x draws), "cate_mean", "cate_sd", "cate_lower", "cate_upper", "mu_0", "mu_1",
    /// "sd_0", "sd_1".</returns>
    public NamedArrays BcfEffects(BartData covariates, IReadOnlyList<double>? propensity = null, double confLevel = 0.95, int numThreads = 0,
        CancellationToken cancellationToken = default, bool verbose = false)
    {
        ArgumentNullException.ThrowIfNull(covariates);
        ObjectDisposedException.ThrowIf(model.IsClosed, this);
        double[]? scores = Scores(propensity, covariates.Rows);
        nint result = 0;
        covariates.Use(table =>
        {
            Native.Warning(verbose, (buffer, size) => Native.bart_bcf_new_data_warning(model, table, buffer, size));
            new Native.Run(null, cancellationToken).Make(_ =>
            {
                nint r;
                fixed (double* s = scores)
                {
                    int status = Native.bart_bcf_effects(model, table, s, confLevel, Bart.Threads(numThreads), &r);
                    result = r;
                    return status;
                }
            });
        });
        return new NamedArrays(result);
    }

    /// <summary>The text R's print() shows for the model, line for line. <see cref="ToString"/> stays one line.</summary>
    /// <returns>The text, ending in a newline.</returns>
    public string Summary() => Native.TextOf((buffer, size) => Native.bart_bcf_summary_text(model, buffer, size));

    /// <summary>R's tidy() of a causal model with method = "bcf": the average effects ATE, ATT and ATC with their credible intervals. Only for a model that was
    /// fitted in this program: a file holds the draws of the ATE only (<see cref="SummaryValues"/>).</summary>
    /// <param name="confLevel">The probability of the intervals.</param>
    /// <returns>The three effects.</returns>
    public IReadOnlyList<AverageEffect> Tidy(double confLevel = 0.95) => AverageEffect.Of(SummaryValues(), confLevel);

    /// <summary>R's augment() of a causal model with method = "bcf": what it adds to the covariates, a row per training row. Only for a model that was fitted in
    /// this program.</summary>
    /// <param name="treatment">The treatment that the model was fitted to, which it does not keep.</param>
    /// <returns>The rows.</returns>
    public IReadOnlyList<UnitEffect> Augment(IReadOnlyList<double> treatment) => UnitEffect.Of(FitResults(), treatment);

    /// <summary>Frees the model's memory, after the calls that still use it.</summary>
    public void Dispose() => model.Dispose();

    /// <summary>The size of the model.</summary>
    /// <returns>A short description.</returns>
    public override string ToString() => $"BcfModel[{NumTrees} trees, {NumEffectTrees} effect trees, {NumDraws} draws]";
}
