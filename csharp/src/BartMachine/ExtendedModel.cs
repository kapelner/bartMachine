namespace BartMachine;

/// <summary>The link of an ordinal model.</summary>
public enum OrdinalLink
{
    /// <summary>The cumulative probit (the default).</summary>
    Probit = 0,

    /// <summary>The cumulative complementary log-log.</summary>
    Cloglog = 1,
}

/// <summary>
/// What an <see cref="ExtendedModel"/> has besides its trees, R's arguments linear_covariates, random_intercepts, censored, y_upper, heteroskedastic and
/// ordinal_link of bartMachine(). The parts can be combined, but censoring and heteroskedastic noise need a regression, and the cloglog link takes neither a
/// linear part nor random intercepts. The engine checks them.
/// </summary>
public sealed unsafe record ExtendedOptions
{
    private Native.ExtendedOptions o;

    /// <summary>None of the parts, with the engine's other defaults: enough for an ordinal response.</summary>
    public ExtendedOptions()
    {
        fixed (Native.ExtendedOptions* to = &o)
        {
            Native.bart_extended_options_default(to, (nuint)sizeof(Native.ExtendedOptions));
        }
    }

    /// <summary>The names of columns of numbers that enter linearly; the trees do not split on them. Null: none.</summary>
    public IReadOnlyList<string>? LinearCovariates { get; init; }

    /// <summary>The name of a factor whose levels are groups with random intercepts; the trees do not split on it. Null: none.</summary>
    public string? RandomIntercepts { get; init; }

    /// <summary>A flag per row: whether the response is right censored, only known to be at least the value given. Regression only. Null: none is.</summary>
    public IReadOnlyList<bool>? Censored { get; init; }

    /// <summary>The upper ends of responses known to lie in an interval, whose lower ends are the response: equal to it where it was observed exactly, infinite
    /// where it is right censored. Regression only. Null: all were observed.</summary>
    public IReadOnlyList<double>? YUpper { get; init; }

    /// <summary>Whether the standard deviation of the noise depends on the predictors, by a forest of its own. Regression only.</summary>
    public bool Heteroskedastic { get => o.Heteroskedastic != 0; init => o.Heteroskedastic = value ? 1 : 0; }

    /// <summary>The number of trees of the forest of the variance.</summary>
    public int NumVarianceTrees { get => o.NumVarianceTrees; init => o.NumVarianceTrees = value; }

    /// <summary>How much the standard deviation s(x) of the noise may vary a priori: the prior standard deviation of log s^2(x), from 0.01 to 10, 1.5 by default.
    /// With a probability of about 95% s(x) is a priori within a factor of exp(VariancePriorSd) of the prior estimate of sigma: 4.5 for 1.5, 2.1 for 0.75.
    /// Heteroskedastic models only.</summary>
    public double VariancePriorSd { get => o.VariancePriorSd; init => o.VariancePriorSd = value; }

    /// <summary>The link of an ordinal model.</summary>
    public OrdinalLink OrdinalLink { get => (OrdinalLink)o.OrdinalLink; init => o.OrdinalLink = (int)value; }

    /// <summary>The probability above which the confusion matrix of <see cref="ExtendedModel.Summary"/> predicts the positive class. Classification only.</summary>
    public double ProbRuleClass { get => o.ProbRule; init => o.ProbRule = value; }

    /// <summary>Those of a regression whose only part may be the forest of the variance, with this number of trees and this prior or, if null, the engine's.</summary>
    internal static ExtendedOptions OfNoise(bool heteroskedastic, int? numVarianceTrees, double? variancePriorSd)
    {
        var options = new ExtendedOptions { Heteroskedastic = heteroskedastic };
        options = numVarianceTrees is int trees ? options with { NumVarianceTrees = trees } : options;
        return variancePriorSd is double sd ? options with { VariancePriorSd = sd } : options;
    }

    internal delegate void Use(Native.ExtendedOptions* options);

    /// <summary>Makes the struct for a call with this response, null if it is not one of a regression.</summary>
    internal void ForCall(double[]? y, int rows, Use use)
    {
        if (Censored != null && YUpper != null)
        {
            throw new ArgumentException("give Censored or YUpper, not both");
        }
        double[]? upper = YUpper?.ToArray();
        if (Censored != null)
        {
            if (y == null)
            {
                throw new ArgumentException("censoring needs a regression");
            }
            if (Censored.Count != rows)
            {
                throw new ArgumentException($"Censored has {Censored.Count} values, the data {rows} rows");
            }
            upper = y.Select((v, i) => Censored[i] ? double.PositiveInfinity : v).ToArray();
        }
        if (upper != null && upper.Length != rows)
        {
            throw new ArgumentException($"YUpper has {upper.Length} values, the data {rows} rows");
        }
        Native.WithTexts([.. LinearCovariates ?? [], .. RandomIntercepts == null ? Array.Empty<string>() : [RandomIntercepts]], texts =>
        {
            int count = LinearCovariates?.Count ?? 0;
            Native.ExtendedOptions options = o;
            options.LinearCovariates = count == 0 ? null : texts;
            options.NumLinearCovariates = count;
            options.RandomIntercepts = RandomIntercepts == null ? null : texts[count];
            fixed (double* ends = upper)
            {
                options.YUpper = ends;
                use(&options);
            }
        });
    }
}

/// <summary>
/// A model whose sampler does more than the trees, as R's bartMachine() with linear_covariates, random_intercepts, censored or y_upper, heteroskedastic,
/// nonparametric_errors, or an ordered factor of three or more levels as the response: see <see cref="ExtendedOptions"/>. Several threads can use it at once; <see cref="Dispose"/> frees its
/// memory.
/// </summary>
/// <remarks>Results are <see cref="NamedArrays"/>, listed in bindings/c/bart.h at bart_extended_predict() and the functions after it. The model is saved as
/// version 3 of the model file, which R reads. A number of threads of 0 means one per processor.</remarks>
public sealed unsafe class ExtendedModel : ISavedModel
{
    internal readonly Native.ExtendedHandle model;

    internal ExtendedModel(nint handle)
    {
        model = new Native.ExtendedHandle(handle);
        Kind = (ModelKind)Native.bart_extended_kind(model);
        IsClassification = Native.bart_extended_is_classification(model) != 0;
        IsCensored = Native.bart_extended_is_censored(model) != 0;
        IsHeteroskedastic = Native.bart_extended_is_heteroskedastic(model) != 0;
        IsLogResponse = Native.bart_extended_is_log_response(model) != 0;
        double quantile = Native.bart_extended_quantile(model);
        Quantile = double.IsNaN(quantile) ? null : quantile;
        HasNonparametricErrors = Native.bart_extended_has_nonparametric_errors(model) != 0;
        NumDraws = Native.bart_extended_num_samples(model);
        Labels = Enumerable.Range(0, Native.bart_extended_num_labels(model)).Select(i => Native.Text(Native.bart_extended_label(model, i))!).ToArray();
        LinearCovariates = Enumerable.Range(0, Native.bart_extended_num_linear_covariates(model))
            .Select(i => Native.Text(Native.bart_extended_linear_covariate(model, i))!).ToArray();
        RandomIntercepts = Native.Text(Native.bart_extended_random_intercepts(model));
        Groups = Enumerable.Range(0, Native.bart_extended_num_groups(model)).Select(i => Native.Text(Native.bart_extended_group(model, i))!).ToArray();
    }

    /// <summary>Which kind of model it is, the first that applies of a quantile, a log response, ordinal, with nonparametric errors, heteroskedastic, with random intercepts, with a linear part, censored.</summary>
    public ModelKind Kind { get; }

    /// <summary>Whether the model is one of two classes; false for regression and ordinal models.</summary>
    public bool IsClassification { get; }

    /// <summary>Whether responses were censored.</summary>
    public bool IsCensored { get; }

    /// <summary>Whether the standard deviation of the noise depends on the predictors.</summary>
    public bool IsHeteroskedastic { get; }

    /// <summary>Whether it is a model of log(y) (<see cref="ResponseTransform.Log"/>): "mean", "lower", "upper", "draws" and the prediction interval of
    /// <see cref="Predict"/> are on the scale of y; the standard deviation of the noise, the linear part, <see cref="Trees"/>, <see cref="Summary"/>,
    /// <see cref="FitResults"/> and the check of normality on that of log(y).</summary>
    public bool IsLogResponse { get; }

    /// <summary>The probability of the quantile of the response that the model is of (<see cref="BartOptions.Quantile"/>), or null. "mean", "lower", "upper" and "draws" of
    /// <see cref="Predict"/> are then of that quantile, and the sigma^2 of <see cref="Trees"/> is the variance of the working (asymmetric Laplace) errors, not that of the
    /// noise. There is no prediction interval: for one that contains a new response with probability 0.9, build two models, of the quantiles 0.05 and 0.95, and take the
    /// predictions of both.</summary>
    public double? Quantile { get; }

    /// <summary>Whether the errors are a Dirichlet-process mixture of normals (<see cref="BartOptions.NonparametricErrors"/>). "mean" of <see cref="Predict"/> is then
    /// E(y | x), in every draw f(x) plus the mean of the errors; the prediction intervals are quantiles of the mixture; and the variance of the errors is where sigma^2 is
    /// for normal errors.</summary>
    public bool HasNonparametricErrors { get; }

    /// <summary>The number of posterior draws.</summary>
    public int NumDraws { get; }

    /// <summary>The labels of an ordinal model from the lowest, or of two classes, that whose probability is predicted first; none for regression.</summary>
    public IReadOnlyList<string> Labels { get; }

    /// <summary>The covariates that enter linearly, in the order of the columns of "beta" of <see cref="GetLinearPart"/>.</summary>
    public IReadOnlyList<string> LinearCovariates { get; }

    /// <summary>The column whose levels have random intercepts, or null.</summary>
    public string? RandomIntercepts { get; }

    /// <summary>The groups of the random intercepts, in the order of the columns of "random_intercepts" of <see cref="GetLinearPart"/>.</summary>
    public IReadOnlyList<string> Groups { get; }

    /// <summary><see cref="Bart.BartMachineExtended"/>.</summary>
    internal static ExtendedModel Fit(BartData data, Response response, BartOptions? options, ExtendedOptions extendedOptions, int numThreads = 0,
        IProgress<double>? progress = null, CancellationToken cancellationToken = default, bool verbose = false, bool printTreeIllustrations = false)
    {
        ArgumentNullException.ThrowIfNull(data);
        ArgumentNullException.ThrowIfNull(response);
        ArgumentNullException.ThrowIfNull(extendedOptions);
        nint handle = 0;
        string[] labels = response.Labels == null ? [] : [response.Labels.Positive, response.Labels.Negative];
        Bart.Call(data, response, options, progress, cancellationToken, (table, y, o, run) =>
            extendedOptions.ForCall(response.Labels == null ? response.Values : null, data.Rows, e =>
            {
                Native.Message(verbose, (buffer, size) => Native.bart_extended_fit_messages(table, o, e, 0, response.Labels?.Positive, 0, buffer, size));
                Native.WithTexts(labels, names => run.Make(user =>
                {
                    nint result;
                    int status = Native.bart_fit_extended(table, y, labels.Length == 0 ? null : names, o, e, Bart.Threads(numThreads), run.Progress, user, &result);
                    handle = result;
                    return status;
                }));
            }));
        return new ExtendedModel(handle).Illustrated(printTreeIllustrations, verbose, cancellationToken);
    }

    /// <summary><see cref="Bart.BartMachineExtendedNoWait"/>.</summary>
    internal static BartMachineBuild<ExtendedModel> Start(BartData data, Response response, BartOptions? options, ExtendedOptions extendedOptions, int numThreads, bool verbose,
        bool printTreeIllustrations)
    {
        ArgumentNullException.ThrowIfNull(data);
        ArgumentNullException.ThrowIfNull(response);
        ArgumentNullException.ThrowIfNull(extendedOptions);
        nint build = 0;
        string[] labels = response.Labels == null ? [] : [response.Labels.Positive, response.Labels.Negative];
        Bart.Call(data, response, options, null, default, (table, y, o, run) =>
            extendedOptions.ForCall(response.Labels == null ? response.Values : null, data.Rows, e =>
            {
                Native.Message(verbose, (buffer, size) => Native.bart_extended_fit_messages(table, o, e, 0, response.Labels?.Positive, 0, buffer, size));
                Native.WithTexts(labels, names =>
                {
                    nint result;
                    Native.Check(Native.bart_fit_extended_start(table, y, labels.Length == 0 ? null : names, o, e, Bart.Threads(numThreads), &result));
                    build = result;
                });
            }));
        return Building(build, verbose, printTreeIllustrations);
    }

    internal static ExtendedModel OfBuild(Native.BuildHandle done, bool verbose, bool printTreeIllustrations) =>
        new ExtendedModel(Builds.Take(result => Native.bart_build_extended(done, result))).Illustrated(printTreeIllustrations, verbose, default);

    private static BartMachineBuild<ExtendedModel> Building(nint build, bool verbose, bool printTreeIllustrations) =>
        new(build, verbose, done => OfBuild(done, verbose, printTreeIllustrations));

    private static BartMachineBuild<CvFit<ExtendedModel>> CrossValidating(nint build, bool verbose, bool printTreeIllustrations) => Builds.CrossValidating(build, verbose, done =>
    {
        NamedArrays stats = Builds.Stats(done);
        return CvFit<ExtendedModel>.Of(OfBuild(done, verbose, printTreeIllustrations), stats);
    });

    /// <summary>Whether heteroskedastic models are tried, which the cross-validation of <see cref="BartModel"/> does; an error if a plain model could be chosen.</summary>
    private static bool ChoosesNoise(BartData data, Response response, BartOptions options, CvOptions? cvOptions, string instead)
    {
        ArgumentNullException.ThrowIfNull(data);
        ArgumentNullException.ThrowIfNull(response);
        ArgumentNullException.ThrowIfNull(options);
        if (cvOptions?.NoiseKinds is not { } kinds || !kinds.Contains(true) || response.Labels != null || response.ManyClasses != null)
        {
            return false;
        }
        return options.ResponseTransform == ResponseTransform.Log || !kinds.Contains(false) ? true : throw new ArgumentException("the best model may be a plain one: " + instead);
    }

    /// <summary><see cref="Bart.BartMachineExtendedCVNoWait"/>.</summary>
    internal static BartMachineBuild<CvFit<ExtendedModel>> StartCv(BartData data, Response response, BartOptions options, CvOptions? cvOptions, int numThreads, bool verbose,
        bool printTreeIllustrations)
    {
        if (ChoosesNoise(data, response, options, cvOptions, "use Bart.BartMachineCVNoWait()"))
        {
            return BartModel.StartCv(data, response, options, cvOptions, numThreads, verbose, printTreeIllustrations, fit => fit.OfExtended());
        }
        nint build = 0;
        Bart.Call(data, response, options, null, default, (table, y, o, run) => (cvOptions ?? new CvOptions()).ForCall(data.Rows, cv =>
            build = Builds.Take(result => Native.bart_fit_extended_cv_start(table, y, o, cv, Bart.Threads(numThreads), result))));
        return CrossValidating(build, verbose, printTreeIllustrations);
    }

    /// <summary><c>Bart.BartMachineCVNoWait</c> of an ordinal response.</summary>
    internal static BartMachineBuild<CvFit<ExtendedModel>> StartOrdinalCv(BartData data, IReadOnlyList<string> response, IReadOnlyList<string> labels, BartOptions? options,
        ExtendedOptions? extendedOptions, CvOptions? cvOptions, int numThreads, bool verbose, bool printTreeIllustrations)
    {
        nint build = 0;
        CallOrdinal(data, response, labels, options, extendedOptions, null, default, g => (cvOptions ?? new CvOptions()).ForCall(data.Rows, cv =>
            build = Builds.Take(result => Native.bart_fit_ordinal_cv_start(g.Table, g.Level, g.Labels, g.NumLabels, g.Options, g.ExtendedOptions, cv, Bart.Threads(numThreads), result)),
            CvLoss.Rps));
        return CrossValidating(build, verbose, printTreeIllustrations);
    }

    /// <summary><see cref="Bart.BartMachineOrdinalNoWait"/>.</summary>
    internal static BartMachineBuild<ExtendedModel> StartOrdinal(BartData data, IReadOnlyList<string> response, IReadOnlyList<string> labels, BartOptions? options,
        ExtendedOptions? extendedOptions, int numThreads, bool verbose, bool printTreeIllustrations)
    {
        nint build = 0;
        CallOrdinal(data, response, labels, options, extendedOptions, null, default, g =>
        {
            Native.Message(verbose, (buffer, size) => Native.bart_extended_fit_messages(g.Table, g.Options, g.ExtendedOptions, 1, null, 0, buffer, size));
            nint result;
            Native.Check(Native.bart_fit_ordinal_start(g.Table, g.Level, g.Labels, g.NumLabels, g.Options, g.ExtendedOptions, Bart.Threads(numThreads), &result));
            build = result;
        });
        return Building(build, verbose, printTreeIllustrations);
    }

    /// <summary><see cref="Bart.BartMachineExtendedCV"/>.</summary>
    internal static CvFit<ExtendedModel> FitCv(BartData data, Response response, BartOptions options, CvOptions? cvOptions = null, int numThreads = 0,
        IProgress<double>? progress = null, CancellationToken cancellationToken = default, bool verbose = false, bool printTreeIllustrations = false)
    {
        if (ChoosesNoise(data, response, options, cvOptions, "use Bart.BartMachineCV() or Bart.BartMachineClassesCV()"))
        {
            return BartModel.FitCv(data, response, options, cvOptions, numThreads, progress, cancellationToken, verbose, printTreeIllustrations).OfExtended();
        }
        nint handle = 0, stats = 0;
        CvFit<ExtendedModel>? result = null;
        Bart.Call(data, response, options, progress, cancellationToken, (table, y, o, run) => (cvOptions ?? new CvOptions()).ForCall(data.Rows, cv =>
        {
            Native.Message(verbose, (buffer, size) => Native.bart_cv_messages(o, cv, 0, buffer, size));
            run.Make(user =>
            {
                nint m = 0, s = 0;
                int status = Native.bart_fit_extended_cv(table, y, o, cv, Bart.Threads(numThreads), run.Progress, user, &m, &s);
                (handle, stats) = (m, s);
                return status;
            });
            ExtendedModel? model = null;
            NamedArrays found = NamedArrays.After(stats, () =>
            {
                model = new ExtendedModel(handle);
                Native.Message(verbose, (buffer, size) => Native.bart_cv_messages(o, cv, stats, buffer, size));
            });
            result = CvFit<ExtendedModel>.Of(model!, found);
            if (verbose) // R's order: the settings, the chosen one, the messages of its model
            {
                options.WithBest(result.CvStats, true).ForCall(data, false, best =>
                    Native.Message(true, (buffer, size) => Native.bart_fit_messages(table, best, null, 0, buffer, size)));
            }
        }));
        result!.Model.Illustrated(printTreeIllustrations, verbose, cancellationToken);
        return result;
    }

    /// <summary><see cref="Bart.BartMachineOrdinal"/>.</summary>
    internal static ExtendedModel FitOrdinal(BartData data, IReadOnlyList<string> response, IReadOnlyList<string> labels, BartOptions? options = null,
        ExtendedOptions? extendedOptions = null, int numThreads = 0, IProgress<double>? progress = null, CancellationToken cancellationToken = default,
        bool verbose = false, bool printTreeIllustrations = false)
    {
        nint handle = 0;
        CallOrdinal(data, response, labels, options, extendedOptions, progress, cancellationToken, g =>
        {
            Native.Message(verbose, (buffer, size) => Native.bart_extended_fit_messages(g.Table, g.Options, g.ExtendedOptions, 1, null, 0, buffer, size));
            g.Run.Make(user =>
            {
                nint result;
                int status = Native.bart_fit_ordinal(g.Table, g.Level, g.Labels, g.NumLabels, g.Options, g.ExtendedOptions, Bart.Threads(numThreads), g.Run.Progress, user,
                    &result);
                handle = result;
                return status;
            });
        });
        return new ExtendedModel(handle).Illustrated(printTreeIllustrations, verbose, cancellationToken);
    }

    /// <summary>The arguments that all functions of the engine for an ordinal response share, during one call.</summary>
    internal sealed class OrdinalCall(Native.TableHandle table, int* level, byte** labels, int numLabels, Native.Options* options, Native.ExtendedOptions* extendedOptions,
        Native.Run run)
    {
        internal delegate int ResultsCall(nint user, nint* results);

        internal readonly Native.TableHandle Table = table;
        internal readonly int* Level = level;
        internal readonly byte** Labels = labels;
        internal readonly int NumLabels = numLabels;
        internal readonly Native.Options* Options = options;
        internal readonly Native.ExtendedOptions* ExtendedOptions = extendedOptions;
        internal readonly Native.Run Run = run;

        internal NamedArrays Results(ResultsCall call)
        {
            nint results = 0;
            Run.Make(user =>
            {
                nint r = 0;
                int status = call(user, &r);
                results = r;
                return status;
            });
            return new NamedArrays(results);
        }

        /// <summary>What the trees split on: linear covariates and the random intercepts are no features.</summary>
        internal IReadOnlyList<string> FeatureNames()
        {
            nuint size = 0;
            Native.Check(Native.bart_ordinal_feature_names_of(Table, Options, ExtendedOptions, null, &size));
            byte[] names = new byte[(int)size + 1];
            fixed (byte* to = names)
            {
                Native.Check(Native.bart_ordinal_feature_names_of(Table, Options, ExtendedOptions, to, &size));
            }
            return System.Text.Encoding.UTF8.GetString(names, 0, (int)size).Split('\0', StringSplitOptions.RemoveEmptyEntries);
        }
    }

    /// <summary>Draws the trees to files, if asked.</summary>
    internal ExtendedModel Illustrated(bool printTreeIllustrations, bool verbose, CancellationToken cancellationToken)
    {
        if (printTreeIllustrations)
        {
            using BartModel trees = Trees();
            trees.PrintTreeIllustrations(true, verbose, this, cancellationToken);
        }
        return this;
    }

    internal static void CallOrdinal(BartData data, IReadOnlyList<string> response, IReadOnlyList<string> labels, BartOptions? options, ExtendedOptions? extendedOptions,
        IProgress<double>? progress, CancellationToken cancellationToken, Action<OrdinalCall> work)
    {
        ArgumentNullException.ThrowIfNull(data);
        if (response.Count != data.Rows)
        {
            throw new ArgumentException($"the response has {response.Count} values, the data {data.Rows} rows");
        }
        string[] names = labels.ToArray();
        int[] level = response.Select(v => Array.IndexOf(names, v) is int at and >= 0 ? at : throw new ArgumentException($"\"{v}\" is not one of the labels"))
            .ToArray();
        data.Use(table => (options ?? new BartOptions()).ForCall(data, false, o => (extendedOptions ?? new ExtendedOptions()).ForCall(null, data.Rows, e =>
            Native.WithTexts(names, texts =>
            {
                fixed (int* codes = level)
                {
                    work(new OrdinalCall(table, codes, texts, names.Length, o, e, new Native.Run(progress, cancellationToken)));
                }
            }))));
    }

    /// <summary>Reads a model from the bytes that <see cref="ToBytes"/> gives.</summary>
    /// <param name="bytes">The content of a model file.</param>
    /// <returns>The model.</returns>
    public static ExtendedModel FromBytes(ReadOnlySpan<byte> bytes)
    {
        nint handle;
        byte none = 0;
        fixed (byte* buffer = bytes)
        {
            Native.Check(Native.bart_extended_deserialize(buffer == null ? &none : buffer, (nuint)bytes.Length, &handle));
        }
        return new ExtendedModel(handle);
    }

    /// <summary>Saves the model (version 3 of the model file), which the packages of every language and R read. The training data are not kept.</summary>
    /// <param name="path">The file.</param>
    public void BartMachineSave(string path) => File.WriteAllBytes(path, ToBytes());

    /// <summary>The content of the file that <see cref="BartMachineSave"/> writes.</summary>
    /// <returns>The bytes.</returns>
    public byte[] ToBytes() => Native.BytesOf((buffer, size) => Native.bart_extended_serialize(model, buffer, size));

    private delegate int TableCall(Native.TableHandle table, nint* result);

    private NamedArrays Take(BartData data, bool verbose, CancellationToken cancellationToken, TableCall call)
    {
        ArgumentNullException.ThrowIfNull(data);
        ObjectDisposedException.ThrowIf(model.IsClosed, this);
        nint result = 0;
        data.Use(table =>
        {
            Native.Warning(verbose, (buffer, size) => Native.bart_extended_new_data_warning(model, table, buffer, size));
            new Native.Run(null, cancellationToken).Make(_ =>
            {
                nint r;
                int status = call(table, &r);
                result = r;
                return status;
            });
        });
        return new NamedArrays(result);
    }

    /// <summary>Predictions at rows of data. A group that the training data did not have has the intercept 0 and the variance of the intercepts as further
    /// noise.</summary>
    /// <param name="data">New data with every column of the training data.</param>
    /// <param name="confLevel">The probability of the intervals.</param>
    /// <param name="keepDraws">Whether to return the draws too.</param>
    /// <param name="numThreads">The most threads the engine uses.</param>
    /// <param name="cancellationToken">Stops the call.</param>
    /// <param name="verbose">Whether to print to the standard error R's warnings: about columns and levels that the training data did not have and, of a model of log(y), about means that a
    /// few extreme draws rule.</param>
    /// <param name="summarizePosteriorVia">What "y_hat" is of the posterior draws of a regression: for a model of log(y) whose noise depends on the predictors take the median, as a few
    /// extreme draws can make the mean far too large. Classification and ordinal models take only the mean.</param>
    /// <returns>"mean" (the response, the probability of the positive class, or the latent mean of an ordinal model), "lower" and "upper" (its credible interval);
    /// regression: "y_hat" (the prediction, which is the mean unless summarizePosteriorVia says otherwise) and, of a model of log(y) with the mean, "unreliable_means" (one number: of how many rows
    /// a few extreme draws rule the mean), "prediction_lower", "prediction_upper" (the interval of a new response) and "sd_mean" (the standard deviation of the noise), but not of a <see cref="Quantile"/>; ordinal:
    /// "class_probs" (rows x labels) and "class" (the place of the most probable label in <see cref="Labels"/>, from 0). With keepDraws also "draws" (rows x draws),
    /// "sd_draws", "class_draws" (rows x (draws * labels), label after label).</returns>
    public NamedArrays Predict(BartData data, double confLevel = 0.95, bool keepDraws = false, int numThreads = 0, CancellationToken cancellationToken = default,
        bool verbose = false, SummarizePosteriorVia summarizePosteriorVia = SummarizePosteriorVia.Mean)
    {
        NamedArrays results = Take(data, verbose, cancellationToken,
            (table, result) => Native.bart_extended_predict_via(model, table, confLevel, keepDraws ? 1 : 0, (int)summarizePosteriorVia, Bart.Threads(numThreads), result));
        Bart.WarnOfUnreliableMeans(results, data.Rows, verbose);
        return results;
    }

    /// <summary>R's bart_predict_for_test_data() of a model of a <see cref="Quantile"/>: the predictions for data whose response is known, and their errors. Those of the other models
    /// are in <see cref="SummaryValues"/> with test data.</summary>
    /// <param name="newData">New data.</param>
    /// <param name="newY">The responses, one per row.</param>
    /// <param name="numThreads">The most threads the engine uses.</param>
    /// <param name="cancellationToken">Stops the call.</param>
    /// <param name="verbose">As for <see cref="Predict"/>.</param>
    /// <param name="summarizePosteriorVia">What the predictions are of the posterior draws of the quantile; the errors are those of these predictions.</param>
    /// <returns>The predicted quantiles and their errors.</returns>
    public QuantileTestPredictions BartPredictForTestData(BartData newData, IReadOnlyList<double> newY, int numThreads = 0, CancellationToken cancellationToken = default,
        bool verbose = false, SummarizePosteriorVia summarizePosteriorVia = SummarizePosteriorVia.Mean)
    {
        if (Quantile is not double quantile)
        {
            throw new InvalidOperationException("BartPredictForTestData is for quantile models here: SummaryValues with test data has the errors of the others");
        }
        if (newY.Count != newData.Rows)
        {
            throw new ArgumentException($"there are {newY.Count} responses and {newData.Rows} rows");
        }
        double[] yHat = Predict(newData, 0.95, false, numThreads, cancellationToken, verbose, summarizePosteriorVia).Vector("y_hat");
        return new QuantileTestPredictions(yHat, newY.Zip(yHat, (y, p) => y - p).ToArray(), Bart.QuantileErrors(newY, yHat, quantile));
    }

    /// <summary>R's bart_machine_get_sd_posterior() of a heteroskedastic model: every posterior draw of the standard deviation of the noise at every row. R returns
    /// their mean over the draws as sd_hat too: <see cref="Bart.RowMeans"/>.
    /// This is the noise of such a model, whose sigsq is a constant. The summary prints the smallest,
    /// largest and median posterior mean of it over the training rows.</summary>
    /// <param name="data">New data.</param>
    /// <param name="numThreads">The most threads the engine uses.</param>
    /// <param name="cancellationToken">Stops the call.</param>
    /// <param name="verbose">As for <see cref="Predict"/>.</param>
    /// <returns>An element per row of the data (first index) and draw (second index).</returns>
    public double[,] BartMachineGetSdPosterior(BartData data, int numThreads = 0, CancellationToken cancellationToken = default, bool verbose = false) =>
        IsHeteroskedastic ? Predict(data, 0.95, true, numThreads, cancellationToken, verbose).Matrix("sd_draws")
            : throw new InvalidOperationException("This model was not built with Heteroskedastic = true.");

    /// <summary>The most probable label of every row, of an ordinal model.</summary>
    /// <param name="data">New data.</param>
    /// <param name="numThreads">The most threads the engine uses.</param>
    /// <param name="cancellationToken">Stops the call.</param>
    /// <param name="verbose">As for <see cref="Predict"/>.</param>
    /// <returns>A label per row.</returns>
    public string[] PredictClass(BartData data, int numThreads = 0, CancellationToken cancellationToken = default, bool verbose = false) =>
        Kind == ModelKind.Ordinal
            ? Predict(data, 0.95, false, numThreads, cancellationToken, verbose).Vector("class").Select(c => Labels[(int)c]).ToArray()
            : throw new InvalidOperationException("only an ordinal model gives the most probable label; for two classes compare the mean of Predict() with a cutoff");

    private delegate int ResultsCall(nint* result);

    private static NamedArrays Take(ResultsCall call)
    {
        nint result = 0;
        Native.Check(call(&result));
        return new NamedArrays(result);
    }

    /// <summary>R's <c>bart_machine_convergence_diagnostics()</c> and its <c>print()</c>, as of a <see cref="BartModel"/>, with f(x) of the whole model: the linear
    /// part and the random intercepts are in it, unlike in that of <see cref="Trees"/>. It is the latent mean of an ordinal model, and on the scale of log(y) for
    /// a model of log(y), for which the result "log_response" is 1.
    /// The sigsq of a heteroskedastic model is a constant, so it has no R-hat (not a number), as
    /// the printed line says; look at that of f(x).</summary>
    /// <param name="training">The data the model was fitted to with all their columns (a model does not keep them), to check f(x) at training rows; null not to.</param>
    /// <param name="options">The rows, thresholds and Geweke fractions; null for R's defaults.</param>
    /// <param name="numThreads">The most threads the engine uses; 0 for one per processor.</param>
    /// <returns>The diagnostics and R's text.</returns>
    public ConvergenceDiagnostics BartMachineConvergenceDiagnostics(BartData? training = null, ConvergenceOptions? options = null, int numThreads = 0)
    {
        ObjectDisposedException.ThrowIf(model.IsClosed, this);
        int threads = Bart.Threads(numThreads);
        return BartMachine.ConvergenceDiagnostics.Of(training, options ?? new ConvergenceOptions(), (o, table, numRows, rows, results) =>
            Native.bart_extended_convergence_diagnostics(model, table, numRows, rows, o.RhatThreshold, o.GewekeFrac1, o.GewekeFrac2, o.GewekeZThreshold,
                threads, results),
            (o, results, buffer, size) => Native.bart_convergence_text(results, o.MaxRowsShown, buffer, size));
    }

    /// <summary>R's get_linear_part(): what the model has of "beta" (draws x linear covariates, per unit of each), "random_intercepts" (draws x groups) and "tau_sq"
    /// (their variance, per draw), on the scale of the response (the probit scale of classification and ordinal models).</summary>
    /// <returns>The draws.</returns>
    public NamedArrays GetLinearPart() => Take(result => Native.bart_extended_linear_part(model, result));

    /// <summary>R's pd_plot() of an ordinal model: the probability of every level and the latent mean, averaged over the rows of the data, when a feature has each of the
    /// values in all rows. The figure has a panel per level.</summary>
    /// <param name="data">The data to average over, such as the training data.</param>
    /// <param name="j">A feature of <see cref="Trees"/>, or one of <see cref="LinearCovariates"/>.</param>
    /// <param name="values">The values of the feature.</param>
    /// <param name="confLevel">The probability of the credible bands in the figure.</param>
    /// <param name="plot">Whether the result has the figure.</param>
    /// <param name="numThreads">The most threads the engine uses; 0 for one per processor.</param>
    /// <param name="cancellationToken">Stops the call.</param>
    /// <returns>The averages and, with <paramref name="plot"/>, the figure.</returns>
    public OrdinalPartialDependence PdPlot(BartData data, string j, IReadOnlyList<double> values, double confLevel = 0.95, bool plot = true, int numThreads = 0,
        CancellationToken cancellationToken = default)
    {
        if (Kind != ModelKind.Ordinal)
        {
            throw new InvalidOperationException("PdPlot is for ordinal models here: R has none for the others with additions to the sampler");
        }
        using BartModel trees = Trees();
        List<string> names = [.. trees.FeatureNames, .. LinearCovariates];
        int at = names.IndexOf(j);
        if (at < 0)
        {
            throw new ArgumentException($"the model has no feature \"{j}\"; it has {string.Join(", ", names)}");
        }
        double[] v = [.. values, 0]; // never empty, so that there is an address
        NamedArrays r = Take(data, false, cancellationToken, (table, result) =>
        {
            fixed (double* from = v)
            {
                return Native.bart_ordinal_partial_dependence(model, table, at, from, values.Count, Bart.Threads(numThreads), result);
            }
        });
        double[] given = values.ToArray(), flat = r.Vector("averages");
        int n = given.Length, s = NumDraws, k = Labels.Count;
        double[,,] averages = new double[n, s, k];
        for (int i = 0; i < flat.Length; i++)
        {
            averages[i % n, i / n % s, i / n / s] = flat[i];
        }
        return new OrdinalPartialDependence(given, averages, r.Matrix("latent"), plot ? Plots.PdPlotMulticlass(given, averages, Labels, j, confLevel) : null);
    }

    /// <summary>R's get_cutpoints() of an ordinal model.</summary>
    /// <returns>An element per draw (first index) and cutpoint (second index), one less than labels.</returns>
    public double[,] GetCutpoints() => Take(result => Native.bart_extended_cutpoints(model, result)).Matrix("cutpoints");

    /// <summary>R's get_error_density() of a model with nonparametric errors: the density of the errors y - E(y | x), on the scale of the response.</summary>
    /// <param name="grid">The errors at which the density is wanted. Null: 201 equally spaced points between the 0.001 and the 0.999 quantile of an error.</param>
    /// <param name="confLevel">The probability of the credible intervals of the density.</param>
    /// <param name="numThreads">The most threads the engine uses.</param>
    /// <returns>"grid"; "density" (its posterior mean, the predictive density of an error); "intervals" (points x 2); "density_posterior_samples" (points x draws); and by
    /// draw "num_clusters", the number of clusters of the training rows, and "concentration".</returns>
    public NamedArrays GetErrorDensity(IReadOnlyList<double>? grid = null, double confLevel = 0.95, int numThreads = 0)
    {
        if (grid is { Count: 0 })
        {
            throw new ArgumentException("the grid must have a point");
        }
        double[]? points = grid?.ToArray();
        return Take(result =>
        {
            fixed (double* at = points)
            {
                return Native.bart_extended_error_density(model, at, points?.Length ?? 0, confLevel, Bart.Threads(numThreads), result);
            }
        });
    }

    /// <summary>R's bart_machine_aft_survival(): survival curves of a censored model of a time or of its logarithm (an accelerated failure time model).</summary>
    /// <param name="data">New data.</param>
    /// <param name="times">Increasing times.</param>
    /// <param name="logScale">Whether the response is the logarithm of the time.</param>
    /// <param name="rmstHorizon">The end of the restricted mean survival time; null for the last of the times.</param>
    /// <param name="confLevel">The probability of the intervals.</param>
    /// <param name="keepDraws">Whether to return the draws of the median and of the restricted mean too.</param>
    /// <param name="numThreads">The most threads the engine uses.</param>
    /// <param name="cancellationToken">Stops the call.</param>
    /// <param name="verbose">As for <see cref="Predict"/>.</param>
    /// <returns>The names of <see cref="WrapperModel.PredictSurvival"/>: "survival_mean" (times x rows), "median_estimate", "rmst_mean", ....</returns>
    public NamedArrays BartMachineAftSurvival(BartData data, IReadOnlyList<double> times, bool logScale = true, double? rmstHorizon = null, double confLevel = 0.95,
        bool keepDraws = false, int numThreads = 0, CancellationToken cancellationToken = default, bool verbose = false)
    {
        double[] at = [.. times, 0]; // never empty, so that there is an address
        return Take(data, verbose, cancellationToken, (table, result) =>
        {
            fixed (double* t = at)
            {
                return Native.bart_extended_aft_survival(model, table, t, times.Count, logScale ? 1 : 0, rmstHorizon ?? double.NaN, confLevel, keepDraws ? 1 : 0,
                    Bart.Threads(numThreads), result);
            }
        });
    }

    /// <summary>What only fitting gives (none after loading): "in_sample_mean"; ordinal also "class_probs", "class" (from 0) and
    /// "misclassification_error"; of a quantile "check_loss", "PseudoR1" and "share_below".</summary>
    /// <returns>The results.</returns>
    public NamedArrays FitResults() => Take(result => Native.bart_extended_fit_results(model, result));

    /// <summary>The trees as a model of its own, for what is asked about trees: features, split counts and inclusion proportions, tree shapes, the draws of
    /// sigma^2, the record of the sampler. Its predictions leave the other parts of this model out.</summary>
    /// <returns>The model, to be disposed of on its own.</returns>
    public BartModel Trees()
    {
        nint trees = 0;
        Native.Check(Native.bart_extended_trees(model, &trees));
        return BartModel.Of(trees, IsClassification ? new ClassLabels(Labels[1], Labels[0]) : null);
    }

    /// <summary>The text R's summary() and print() show for the model, line for line. <see cref="ToString"/> stays one line.</summary>
    /// <param name="test">Rows that the model was not fitted to and their responses, for the held-out errors, as R's summary(new_data = , new_y = ); null: none.</param>
    /// <param name="numThreads">The most threads of the predictions of these rows; 0 for one per processor.</param>
    /// <param name="verbose">Whether to print to the standard error R's warning if a few extreme draws rule some of the means of a model of log(y), and so the RMSE.</param>
    /// <returns>The text, ending in a newline.</returns>
    public string Summary(HeldOutData? test = null, int numThreads = 0, bool verbose = false)
    {
        string text = Native.TextOf((buffer, size) => Native.bart_extended_summary(model, buffer, size));
        return test == null ? text : HeldOut(test, text, numThreads, verbose).Text;
    }

    /// <summary>The classes in the order of their codes; null for a regression.</summary>
    internal IReadOnlyList<string>? CodedClasses => Kind == ModelKind.Ordinal ? Labels : IsClassification ? [Labels[1], Labels[0]] : null;

    private (NamedArrays Errors, string Text) HeldOut(HeldOutData test, string text, int numThreads, bool verbose)
    {
        (NamedArrays Errors, string Text) held = test.Of(text, CodedClasses,
            (table, y, _, results) => Native.bart_extended_held_out_errors(model, table, y, Bart.Threads(numThreads), results));
        Bart.WarnOfUnreliableMeans(held.Errors, test.Rows, verbose);
        return held;
    }

    /// <summary>The list that R's summary() returns, unrounded. An ordinal model has "misclassification_error", but no "rhat". With test data a model of log(y) also has
    /// "unreliable_means", as <see cref="Predict"/>.</summary>
    /// <param name="test">Rows that the model was not fitted to and their responses, for the held-out errors, as R's summary(new_data = , new_y = ); null: none.</param>
    /// <param name="numThreads">The most threads of the predictions of these rows; 0 for one per processor.</param>
    /// <param name="verbose">As for <see cref="Summary"/>.</param>
    /// <returns>The numbers behind <see cref="Summary"/>.</returns>
    public SummaryValues SummaryValues(HeldOutData? test = null, int numThreads = 0, bool verbose = false)
    {
        SummaryValues s = BartMachine.SummaryValues.Of(Kind == ModelKind.Ordinal ? "ordinal" : IsClassification ? "classification" : "regression",
            Take(result => Native.bart_extended_summary_values(model, result)));
        return test == null ? s : s with { Values = s.Values.With(HeldOut(test, Summary(), numThreads, verbose).Errors) };
    }

    /// <summary>R's generics::glance(): the size, fit and convergence of the model in one row. (Tidy() is that of the <see cref="Trees"/>.)</summary>
    /// <returns>The row.</returns>
    public Glance Glance() => SummaryValues().Glance();

    /// <summary>R's check_assumption_error_normality(), as <see cref="BartModel.CheckAssumptionErrorNormality"/>. Only for a regression that was fitted in this
    /// program.</summary>
    /// <param name="plot">Whether the result has the figure.</param>
    /// <returns>The tests, the residuals and the figure.</returns>
    public AssumptionChecks CheckAssumptionErrorNormality(bool plot = true)
    {
        using BartModel trees = Trees();
        return trees.CheckAssumptionErrorNormality(plot);
    }

    /// <summary>Frees the model's memory, after the calls that still use it.</summary>
    public void Dispose() => model.Dispose();

    /// <summary>The kind and the parts.</summary>
    /// <returns>A short description.</returns>
    public override string ToString() =>
        $"ExtendedModel[{Bart.KindName(Kind)}{(LinearCovariates.Count > 0 ? ", linear covariates " + string.Join(", ", LinearCovariates) : "")}"
        + $"{(RandomIntercepts != null ? ", random intercepts of " + RandomIntercepts : "")}, {NumDraws} draws]";
}
