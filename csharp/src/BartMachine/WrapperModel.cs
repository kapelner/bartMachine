using System.Runtime.InteropServices;

namespace BartMachine;

/// <summary>The kinds of model that a model file can hold, with the engine's codes. <see cref="Bart.KindName"/> gives R's names.</summary>
public enum ModelKind
{
    /// <summary><see cref="BartModel"/> for a numeric response.</summary>
    Regression = 1,

    /// <summary><see cref="BartModel"/> for two classes.</summary>
    Classification = 2,

    /// <summary><see cref="WrapperModel"/>: causal effects of a binary treatment (R's bart_machine_causal()).</summary>
    Causal = 10,

    /// <summary><see cref="WrapperModel"/>: survival (R's bart_machine_survival()).</summary>
    Survival = 11,

    /// <summary><see cref="WrapperModel"/>: competing risks (R's bart_machine_competing_risks()).</summary>
    CompetingRisks = 12,

    /// <summary><see cref="WrapperModel"/>: recurrent events (R's bart_machine_recurrent()).</summary>
    Recurrent = 13,

    /// <summary><see cref="WrapperModel"/>: a hurdle model of a response with many zeros (R's bart_machine_hurdle()).</summary>
    Hurdle = 14,

    /// <summary><see cref="WrapperModel"/>: Poisson or negative binomial regression of counts (R's bart_machine_count()).</summary>
    Count = 15,

    /// <summary><see cref="MulticlassModel"/>: K - 1 sequential binary probit models.</summary>
    MulticlassSequential = 20,

    /// <summary><see cref="MulticlassModel"/>: the multinomial probit with independent utilities (R's default).</summary>
    MulticlassProbitIndependent = 21,

    /// <summary><see cref="MulticlassModel"/>: the multinomial probit with correlated utilities.</summary>
    MulticlassProbit = 22,

    /// <summary><see cref="MulticlassModel"/>: multinomial logistic regression (Murray 2021).</summary>
    MulticlassLogit = 23,

    /// <summary><see cref="ExtendedModel"/> with covariates that enter linearly.</summary>
    LinearPart = 30,

    /// <summary><see cref="ExtendedModel"/> with random intercepts of groups.</summary>
    RandomIntercepts = 31,

    /// <summary><see cref="ExtendedModel"/> of an ordinal response.</summary>
    Ordinal = 32,

    /// <summary><see cref="ExtendedModel"/> whose noise depends on the predictors.</summary>
    Heteroskedastic = 33,

    /// <summary><see cref="BcfModel"/>: a Bayesian causal forest (R's bart_machine_bcf()).</summary>
    Bcf = 34,

    /// <summary><see cref="ExtendedModel"/> of censored responses.</summary>
    Censored = 35,

    /// <summary><see cref="ExtendedModel"/> of the logarithm of the response (<see cref="ResponseTransform.Log"/>), with any of the parts but censoring, or none.</summary>
    LogResponse = 36,

    /// <summary><see cref="ExtendedModel"/> of a quantile of the response (<see cref="BartOptions.Quantile"/>), with a linear part, random intercepts, both or none.</summary>
    Quantile = 37,

    /// <summary><see cref="ExtendedModel"/> with nonparametric errors (<see cref="BartOptions.NonparametricErrors"/>), with covariates that enter linearly or without.</summary>
    NonparametricErrors = 38,
}

/// <summary>
/// A model that is saved in bartMachine's model file, which the packages of every language and R's bart_machine_load() read: a <see cref="BartModel"/>, a
/// <see cref="WrapperModel"/>, a <see cref="MulticlassModel"/>, an <see cref="ExtendedModel"/> or a <see cref="BcfModel"/>.
/// <see cref="Bart.BartMachineLoad"/> returns the right one for a file.
/// </summary>
public interface ISavedModel : IDisposable
{
    /// <summary>Which kind of model it is.</summary>
    ModelKind Kind { get; }

    /// <summary>The content of the file that <see cref="BartMachineSave"/> writes.</summary>
    /// <returns>The bytes.</returns>
    byte[] ToBytes();

    /// <summary>Saves the model in a file.</summary>
    /// <param name="path">The file.</param>
    void BartMachineSave(string path);
}

/// <summary>
/// A model built on BART fits, as R's bart_machine_causal(), bart_machine_survival(), bart_machine_competing_risks(), bart_machine_recurrent(),
/// bart_machine_hurdle() and bart_machine_count(): one class for the six kinds (<see cref="Kind"/>), whose methods for another kind throw <see cref="ArgumentException"/> with the
/// engine's message. Several threads can use it at once.
/// </summary>
/// <remarks>
/// <para>Results are <see cref="NamedArrays"/>, with R's names. <see cref="SummaryValues"/> is what R's print() and $estimates show, <see cref="FitResults"/> what only
/// fitting gives (none after loading). The model is saved as version 3 of the model file, which R's bart_machine_load() reads; <see cref="Bart.BartMachineLoad"/> reads
/// any file.</para>
/// <para><see cref="Dispose"/> frees its memory, as for <see cref="BartModel"/>. A number of threads of 0 means one per processor; a conf_level of null that
/// of the model (<see cref="ConfLevel"/>).</para>
/// </remarks>
public sealed unsafe class WrapperModel : ISavedModel
{
    internal readonly Native.WrapperHandle model;
    private readonly string[] roles;
    private readonly int[] numTrees;

    private WrapperModel(nint handle)
    {
        model = new Native.WrapperHandle(handle);
        Kind = (ModelKind)Native.bart_wrapper_kind(model);
        UseMissingData = Native.bart_wrapper_use_missing_data(model) != 0;
        NumDraws = Native.bart_wrapper_num_samples(model);
        roles = new string[Native.bart_wrapper_num_roles(model)];
        numTrees = new int[roles.Length];
        for (int r = 0; r < roles.Length; r++)
        {
            roles[r] = Native.Text(Native.bart_wrapper_role(model, r))!;
            numTrees[r] = Native.bart_wrapper_num_trees(model, r);
        }
        string[] features = new string[Native.bart_wrapper_num_features(model)];
        for (int j = 0; j < features.Length; j++)
        {
            features[j] = Native.Text(Native.bart_wrapper_feature_name(model, j))!;
        }
        FeatureNames = features;
        TrainingColumn[] columns = new TrainingColumn[Native.bart_wrapper_num_columns(model)];
        for (int j = 0; j < columns.Length; j++)
        {
            string[] levels = new string[Native.bart_wrapper_column_num_levels(model, j)];
            for (int l = 0; l < levels.Length; l++)
            {
                levels[l] = Native.Text(Native.bart_wrapper_column_level(model, j, l))!;
            }
            columns[j] = new TrainingColumn(Native.Text(Native.bart_wrapper_column_name(model, j))!, levels);
        }
        TrainingColumns = columns;
        EventLevel = Native.Text(Native.bart_wrapper_event_level(model));
        ConfLevel = SummaryValues().Scalar("conf_level");
    }

    /// <summary>Which kind of model it is: one of the kinds from <see cref="ModelKind.Causal"/> on.</summary>
    public ModelKind Kind { get; }

    /// <summary>Whether the fits allow missing values (<see cref="BartOptions.UseMissingData"/>).</summary>
    public bool UseMissingData { get; }

    /// <summary>The number of posterior draws of every fit.</summary>
    public int NumDraws { get; }

    /// <summary>The roles of the forests: "outcome", "propensity"; "event_1", ...; "intensity"; "zero", "positive".</summary>
    public IReadOnlyList<string> Roles => roles;

    /// <summary>The features of the covariates' model matrix, as <see cref="BartModel.FeatureNames"/>.</summary>
    public IReadOnlyList<string> FeatureNames { get; }

    /// <summary>The columns of the covariates that the model was built with, which new data need too.</summary>
    public IReadOnlyList<TrainingColumn> TrainingColumns { get; }

    /// <summary>The level of a binary response coded 1, if it was given (<see cref="WrapperOptions.EventLevel"/>); else null.</summary>
    public string? EventLevel { get; }

    /// <summary>The probability of the intervals computed when the model was built, and the default of its predictions (R's conf_level).</summary>
    public double ConfLevel { get; }

    /// <summary>The number of trees of the forest of a role.</summary>
    /// <param name="role">One of <see cref="Roles"/>.</param>
    /// <returns>The number of trees.</returns>
    public int NumTrees(string role)
    {
        int at = Array.IndexOf(roles, role);
        return at >= 0 ? numTrees[at] : throw new ArgumentException($"the model has no forest \"{role}\"; it has {string.Join(", ", roles)}", nameof(role));
    }

    /// <summary>A call of a function of the engine that fits a model or, in the background, starts a build of it: result gets either.</summary>
    private delegate int FitCall(Native.TableHandle table, Native.Options* options, Native.WrapperOptions* wrapperOptions,
        delegate* unmanaged[Cdecl]<double, nint, int> progress, nint user, nint* result);

    private static BartMachineBuild<WrapperModel> Building(nint build, bool verbose) =>
        new(build, verbose, done => Fitted(Builds.Take(result => Native.bart_build_wrapper(done, result))));

    /// <summary>A model that was fitted here, not loaded: warns of a covariate that has another name in the trees.</summary>
    private static WrapperModel Fitted(nint handle)
    {
        var fitted = new WrapperModel(handle);
        Native.Warning(true, (buffer, size) => Native.bart_wrapper_fit_warning(fitted.model, buffer, size));
        return fitted;
    }

    /// <summary>The engine's model or its build.</summary>
    private static nint Make(BartData covariates, int numValues, BartOptions? options, WrapperOptions? wrapperOptions, IProgress<double>? progress,
        CancellationToken cancellationToken, IReadOnlyList<string> added, FitCall call)
    {
        ArgumentNullException.ThrowIfNull(covariates);
        if (numValues != covariates.Rows)
        {
            throw new ArgumentException($"the response has {numValues} values, the covariates {covariates.Rows} rows");
        }
        nint handle = 0;
        covariates.Use(table => (options ?? new BartOptions()).ForCall(covariates, false, added, o => (wrapperOptions ?? new WrapperOptions()).ForCall(w =>
        {
            var run = new Native.Run(progress, cancellationToken);
            run.Make(user =>
            {
                nint result;
                int status = call(table, o, w, run.Progress, user, &result);
                handle = result;
                return status;
            });
        })));
        return handle;
    }

    /// <summary><see cref="Bart.BartMachineCausal"/>.</summary>
    internal static WrapperModel FitCausal(BartData covariates, IReadOnlyList<double> treatment, IReadOnlyList<double> y, BartOptions? options = null,
        WrapperOptions? wrapperOptions = null, int numThreads = 0, IProgress<double>? progress = null, CancellationToken cancellationToken = default, bool verbose = false) =>
        Fitted(MakeCausal(false, covariates, treatment, y, options, wrapperOptions, numThreads, progress, cancellationToken));

    /// <summary><see cref="Bart.BartMachineCausalNoWait"/>.</summary>
    internal static BartMachineBuild<WrapperModel> StartCausal(BartData covariates, IReadOnlyList<double> treatment, IReadOnlyList<double> y,
        BartOptions? options, WrapperOptions? wrapperOptions, int numThreads, bool verbose) =>
        Building(MakeCausal(true, covariates, treatment, y, options, wrapperOptions, numThreads, null, default), verbose);

    private static nint MakeCausal(bool start, BartData covariates, IReadOnlyList<double> treatment, IReadOnlyList<double> y,
        BartOptions? options, WrapperOptions? wrapperOptions, int numThreads, IProgress<double>? progress, CancellationToken cancellationToken)
    {
        double[] z = treatment.ToArray(), response = y.ToArray();
        if (z.Length != response.Length)
        {
            throw new ArgumentException($"the treatment has {z.Length} values, the response {response.Length}");
        }
        string[] added = (wrapperOptions ?? new WrapperOptions()).Propensity == Propensity.None ? ["treatment"] : ["treatment", "propensity_score"];
        return Make(covariates, response.Length, options, wrapperOptions, progress, cancellationToken, added, (table, o, w, p, user, result) =>
        {
            fixed (double* zs = z, ys = response)
            {
                return start ? Native.bart_fit_causal_start(table, zs, ys, o, w, Bart.Threads(numThreads), result)
                    : Native.bart_fit_causal(table, zs, ys, o, w, Bart.Threads(numThreads), p, user, result);
            }
        });
    }

    /// <summary><see cref="Bart.BartMachineSurvival"/>.</summary>
    internal static WrapperModel FitSurvival(BartData covariates, IReadOnlyList<double> time, IReadOnlyList<int> events, BartOptions? options = null,
        WrapperOptions? wrapperOptions = null, int numThreads = 0, IProgress<double>? progress = null, CancellationToken cancellationToken = default, bool verbose = false) =>
        Fitted(MakeSurvival(false, covariates, time, events, options, wrapperOptions, numThreads, progress, cancellationToken));

    /// <summary><see cref="Bart.BartMachineSurvivalNoWait"/>.</summary>
    internal static BartMachineBuild<WrapperModel> StartSurvival(BartData covariates, IReadOnlyList<double> time, IReadOnlyList<int> events,
        BartOptions? options, WrapperOptions? wrapperOptions, int numThreads, bool verbose) =>
        Building(MakeSurvival(true, covariates, time, events, options, wrapperOptions, numThreads, null, default), verbose);

    private static nint MakeSurvival(bool start, BartData covariates, IReadOnlyList<double> time, IReadOnlyList<int> events,
        BartOptions? options, WrapperOptions? wrapperOptions, int numThreads, IProgress<double>? progress, CancellationToken cancellationToken)
    {
        if (events.Any(e => e is not (0 or 1)))
        {
            throw new ArgumentException("the events of survival are 0 (censored) or 1; use BartMachineCompetingRisks() for more types", nameof(events));
        }
        return MakeEvents(start, covariates, time, events, options, wrapperOptions, numThreads, progress, cancellationToken);
    }

    /// <summary><see cref="Bart.BartMachineCompetingRisks"/>.</summary>
    internal static WrapperModel FitCompetingRisks(BartData covariates, IReadOnlyList<double> time, IReadOnlyList<int> events, BartOptions? options = null,
        WrapperOptions? wrapperOptions = null, int numThreads = 0, IProgress<double>? progress = null, CancellationToken cancellationToken = default, bool verbose = false) =>
        Fitted(MakeCompetingRisks(false, covariates, time, events, options, wrapperOptions, numThreads, progress, cancellationToken));

    /// <summary><see cref="Bart.BartMachineCompetingRisksNoWait"/>.</summary>
    internal static BartMachineBuild<WrapperModel> StartCompetingRisks(BartData covariates, IReadOnlyList<double> time, IReadOnlyList<int> events,
        BartOptions? options, WrapperOptions? wrapperOptions, int numThreads, bool verbose) =>
        Building(MakeCompetingRisks(true, covariates, time, events, options, wrapperOptions, numThreads, null, default), verbose);

    private static nint MakeCompetingRisks(bool start, BartData covariates, IReadOnlyList<double> time, IReadOnlyList<int> events,
        BartOptions? options, WrapperOptions? wrapperOptions, int numThreads, IProgress<double>? progress, CancellationToken cancellationToken)
    {
        if (events.Count == 0 || events.Max() < 2)
        {
            throw new ArgumentException("competing risks need at least two types of event (codes 1, 2, ...); use BartMachineSurvival() for one", nameof(events));
        }
        return MakeEvents(start, covariates, time, events, options, wrapperOptions, numThreads, progress, cancellationToken);
    }

    private static nint MakeEvents(bool start, BartData covariates, IReadOnlyList<double> time, IReadOnlyList<int> events, BartOptions? options,
        WrapperOptions? wrapperOptions, int numThreads, IProgress<double>? progress, CancellationToken cancellationToken)
    {
        double[] t = time.ToArray();
        int[] e = events.ToArray();
        if (t.Length != e.Length)
        {
            throw new ArgumentException($"the times have {t.Length} values, the events {e.Length}");
        }
        return Make(covariates, t.Length, options, wrapperOptions, progress, cancellationToken, ["time"], (table, o, w, p, user, result) =>
        {
            fixed (double* ts = t)
            fixed (int* es = e)
            {
                return start ? Native.bart_fit_events_start(table, ts, es, o, w, Bart.Threads(numThreads), result)
                    : Native.bart_fit_events(table, ts, es, o, w, Bart.Threads(numThreads), p, user, result);
            }
        });
    }

    /// <summary><see cref="Bart.BartMachineRecurrent"/>.</summary>
    internal static WrapperModel FitRecurrent(BartData covariates, IReadOnlyList<IReadOnlyList<double>> eventTimes, IReadOnlyList<double> endTime,
        BartOptions? options = null, WrapperOptions? wrapperOptions = null, int numThreads = 0, IProgress<double>? progress = null,
        CancellationToken cancellationToken = default, bool verbose = false) =>
        Fitted(MakeRecurrent(false, covariates, eventTimes, endTime, options, wrapperOptions, numThreads, progress, cancellationToken));

    /// <summary><see cref="Bart.BartMachineRecurrentNoWait"/>.</summary>
    internal static BartMachineBuild<WrapperModel> StartRecurrent(BartData covariates, IReadOnlyList<IReadOnlyList<double>> eventTimes, IReadOnlyList<double> endTime,
        BartOptions? options, WrapperOptions? wrapperOptions, int numThreads, bool verbose) =>
        Building(MakeRecurrent(true, covariates, eventTimes, endTime, options, wrapperOptions, numThreads, null, default), verbose);

    private static nint MakeRecurrent(bool start, BartData covariates, IReadOnlyList<IReadOnlyList<double>> eventTimes, IReadOnlyList<double> endTime,
        BartOptions? options, WrapperOptions? wrapperOptions, int numThreads, IProgress<double>? progress, CancellationToken cancellationToken)
    {
        (int[] offsets, double[] flat) = Histories(eventTimes);
        double[] end = endTime.ToArray();
        if (end.Length != eventTimes.Count)
        {
            throw new ArgumentException($"there are {eventTimes.Count} histories and {end.Length} end times");
        }
        return Make(covariates, end.Length, options, wrapperOptions, progress, cancellationToken, ["time", "num_previous", "time_since"],
            (table, o, w, p, user, result) =>
            {
                fixed (int* first = offsets)
                fixed (double* times = flat, ends = end)
                {
                    return start ? Native.bart_fit_recurrent_start(table, first, times, ends, o, w, Bart.Threads(numThreads), result)
                        : Native.bart_fit_recurrent(table, first, times, ends, o, w, Bart.Threads(numThreads), p, user, result);
                }
            });
    }

    /// <summary><see cref="Bart.BartMachineHurdle"/>.</summary>
    internal static WrapperModel FitHurdle(BartData covariates, IReadOnlyList<double> y, BartOptions? options = null, WrapperOptions? wrapperOptions = null,
        int numThreads = 0, IProgress<double>? progress = null, CancellationToken cancellationToken = default, bool verbose = false) =>
        Fitted(MakeHurdle(false, covariates, y, options, wrapperOptions, numThreads, progress, cancellationToken));

    /// <summary><see cref="Bart.BartMachineHurdleNoWait"/>.</summary>
    internal static BartMachineBuild<WrapperModel> StartHurdle(BartData covariates, IReadOnlyList<double> y,
        BartOptions? options, WrapperOptions? wrapperOptions, int numThreads, bool verbose) =>
        Building(MakeHurdle(true, covariates, y, options, wrapperOptions, numThreads, null, default), verbose);

    private static nint MakeHurdle(bool start, BartData covariates, IReadOnlyList<double> y,
        BartOptions? options, WrapperOptions? wrapperOptions, int numThreads, IProgress<double>? progress, CancellationToken cancellationToken)
    {
        double[] response = y.ToArray();
        return Make(covariates, response.Length, options, wrapperOptions, progress, cancellationToken, [], (table, o, w, p, user, result) =>
        {
            fixed (double* ys = response)
            {
                return start ? Native.bart_fit_hurdle_start(table, ys, o, w, Bart.Threads(numThreads), result)
                    : Native.bart_fit_hurdle(table, ys, o, w, Bart.Threads(numThreads), p, user, result);
            }
        });
    }

    /// <summary><see cref="Bart.BartMachineCount"/>.</summary>
    internal static WrapperModel FitCount(BartData covariates, IReadOnlyList<double> y, BartOptions? options = null, WrapperOptions? wrapperOptions = null,
        int numThreads = 0, IProgress<double>? progress = null, CancellationToken cancellationToken = default) =>
        Fitted(MakeCount(false, covariates, y, options, wrapperOptions, numThreads, progress, cancellationToken));

    /// <summary><see cref="Bart.BartMachineCountNoWait"/>.</summary>
    internal static BartMachineBuild<WrapperModel> StartCount(BartData covariates, IReadOnlyList<double> y,
        BartOptions? options, WrapperOptions? wrapperOptions, int numThreads, bool verbose) =>
        Building(MakeCount(true, covariates, y, options, wrapperOptions, numThreads, null, default), verbose);

    private static nint MakeCount(bool start, BartData covariates, IReadOnlyList<double> y,
        BartOptions? options, WrapperOptions? wrapperOptions, int numThreads, IProgress<double>? progress, CancellationToken cancellationToken)
    {
        double[] response = y.ToArray();
        if (wrapperOptions?.Exposure is { } exposure && exposure.Count != response.Length)
        {
            throw new ArgumentException($"the exposure has {exposure.Count} values, the response {response.Length}");
        }
        return Make(covariates, response.Length, options, wrapperOptions, progress, cancellationToken, [], (table, o, w, p, user, result) =>
        {
            fixed (double* ys = response)
            {
                return start ? Native.bart_fit_count_start(table, ys, o, w, Bart.Threads(numThreads), result)
                    : Native.bart_fit_count(table, ys, o, w, Bart.Threads(numThreads), p, user, result);
            }
        });
    }

    /// <summary>Builds a model of any kind on a thread of its own, as the fit functions do.</summary>
    /// <param name="fit">A call of one of the fit functions.</param>
    /// <param name="cancellationToken">Stops the call; give it to the fit function too.</param>
    /// <returns>The model.</returns>
    public static Task<WrapperModel> FitAsync(Func<WrapperModel> fit, CancellationToken cancellationToken = default) =>
        Task.Factory.StartNew(fit, cancellationToken, TaskCreationOptions.LongRunning | TaskCreationOptions.DenyChildAttach, TaskScheduler.Default);

    /// <summary>Offsets from 0 and the times of every subject in one array, as the engine wants them.</summary>
    private static (int[] Offsets, double[] Flat) Histories(IReadOnlyList<IReadOnlyList<double>> eventTimes)
    {
        int[] offsets = new int[eventTimes.Count + 1];
        for (int i = 0; i < eventTimes.Count; i++)
        {
            offsets[i + 1] = checked(offsets[i] + eventTimes[i].Count);
        }
        double[] flat = eventTimes.SelectMany(h => h).Append(0).ToArray(); // never empty, so that there is an address
        return (offsets, flat);
    }

    /// <summary>Reads a model from the bytes that <see cref="ToBytes"/> gives.</summary>
    /// <param name="bytes">The content of a model file.</param>
    /// <returns>The model.</returns>
    public static WrapperModel FromBytes(ReadOnlySpan<byte> bytes)
    {
        nint handle;
        byte none = 0;
        fixed (byte* buffer = bytes)
        {
            Native.Check(Native.bart_wrapper_deserialize(buffer == null ? &none : buffer, (nuint)bytes.Length, &handle));
        }
        return new WrapperModel(handle);
    }

    /// <summary>Saves the model (version 3 of the model file), which the packages of every language and R read. The training data are not kept.</summary>
    /// <param name="path">The file.</param>
    public void BartMachineSave(string path) => File.WriteAllBytes(path, ToBytes());

    /// <summary>The content of the file that <see cref="BartMachineSave"/> writes.</summary>
    /// <returns>The bytes.</returns>
    public byte[] ToBytes()
    {
        nuint size = 0;
        Native.Check(Native.bart_wrapper_serialize(model, null, &size));
        byte[] bytes = new byte[size];
        fixed (byte* buffer = bytes)
        {
            Native.Check(Native.bart_wrapper_serialize(model, buffer, &size));
        }
        return bytes;
    }

    private delegate int ResultsCall(nint* result);

    private static NamedArrays Take(ResultsCall call)
    {
        nint result = 0;
        Native.Check(call(&result));
        return new NamedArrays(result).Shifted(-1, "record_time"); // the C interface's position in the grid is from 1; C#'s indexes from 0
    }

    private delegate int TableCall(Native.TableHandle table, nint* result);

    private void Warn(BartData covariates, bool verbose)
    {
        ArgumentNullException.ThrowIfNull(covariates);
        ObjectDisposedException.ThrowIf(model.IsClosed, this);
        if (verbose)
        {
            covariates.Use(table => Native.Warning(true, (buffer, size) => Native.bart_wrapper_new_data_warning(model, table, buffer, size)));
        }
    }

    private NamedArrays Take(BartData covariates, bool verbose, CancellationToken cancellationToken, TableCall call)
    {
        Warn(covariates, verbose);
        nint result = 0;
        covariates.Use(table => new Native.Run(null, cancellationToken).Make(_ =>
        {
            nint r;
            int status = call(table, &r);
            result = r;
            return status;
        }));
        return new NamedArrays(result).Shifted(-1, "record_time"); // the C interface's position in the grid is from 1; C#'s indexes from 0
    }

    /// <summary>
    /// What the model holds besides its forests: what R's print() and $estimates show. Causal effects: "estimates" (3 x 4: ATE, ATT, ATC by mean, sd, lower,
    /// upper), "ate_draws", "att_draws", "atc_draws", the counts and the settings; survival, competing risks and recurrent events: "times", the counts; hurdle:
    /// the counts and the settings; counts: "base_rate" (the overall rate), "prior_sd" (as used), "negative_binomial" (0 or 1), "dispersion" (the draws of kappa, none for
    /// Poisson) and, negative binomial, "dispersion_mean", "dispersion_lower", "dispersion_upper". Every kind has "conf_level".
    /// </summary>
    /// <returns>The results.</returns>
    public NamedArrays SummaryValues() => Take(result => Native.bart_wrapper_summary(model, result));

    /// <summary>The text R's <c>print()</c> shows for the model (and <c>summary()</c> for a causal one), line for line. <see cref="SummaryValues"/> gives the
    /// numbers and <see cref="ToString"/> one line.</summary>
    /// <returns>The text, ending in a newline.</returns>
    public string Summary()
    {
        return Native.TextOf((buffer, size) => Native.bart_wrapper_summary_text(model, buffer, size));
    }

    /// <summary>
    /// What only fitting gives, at the training rows: causal "cate_draws", "cate_mean", ... and "flagged"; survival and the others the person-time records
    /// ("record_subject", from 0, "record_time", the position in the grid of times, from 0, "record_y", ...). None after loading, and none for a
    /// hurdle model. Negative binomial counts: "dispersion_trace", kappa in every iteration of every chain.
    /// </summary>
    /// <returns>The results.</returns>
    public NamedArrays FitResults() => Take(result => Native.bart_wrapper_fit_results(model, result));

    /// <summary>R's tidy() of a causal model: the average effects ATE, ATT and ATC with their credible intervals.</summary>
    /// <param name="confLevel">The probability of the intervals; null for <see cref="ConfLevel"/>.</param>
    /// <returns>The three effects.</returns>
    public IReadOnlyList<AverageEffect> Tidy(double? confLevel = null)
    {
        RequireCausal();
        return AverageEffect.Of(SummaryValues(), confLevel ?? ConfLevel);
    }

    /// <summary>R's augment() of a causal model: what it adds to the covariates, a row per training row. Only for a model that was fitted in this program.</summary>
    /// <param name="treatment">The treatment that the model was fitted to, which it does not keep.</param>
    /// <returns>The rows.</returns>
    public IReadOnlyList<UnitEffect> Augment(IReadOnlyList<double> treatment)
    {
        ArgumentNullException.ThrowIfNull(treatment);
        RequireCausal();
        return UnitEffect.Of(FitResults(), treatment);
    }

    private void RequireCausal()
    {
        if (Kind != ModelKind.Causal)
        {
            throw new ArgumentException($"only a causal model has average effects; this one is of kind {Bart.KindName(Kind)}");
        }
    }

    /// <summary>Causal effects at new rows: "cate_draws" (rows x draws), "cate_mean", "cate_sd", "cate_lower", "cate_upper", "mu_0", "mu_1", "sd_0", "sd_1".</summary>
    /// <param name="covariates">New rows.</param>
    /// <param name="newPropensity">Their propensity scores if the model was given scores, else null.</param>
    /// <param name="confLevel">The probability of the intervals; null for <see cref="ConfLevel"/>.</param>
    /// <param name="numThreads">The most threads the engine uses.</param>
    /// <param name="cancellationToken">Stops the call.</param>
    /// <param name="verbose">Whether to print to the standard error R's warning about columns and levels that the training data did not have.</param>
    /// <returns>The results.</returns>
    public NamedArrays PredictCausal(BartData covariates, IReadOnlyList<double>? newPropensity = null, double? confLevel = null, int numThreads = 0,
        CancellationToken cancellationToken = default, bool verbose = false)
    {
        double[]? scores = newPropensity?.ToArray();
        return Take(covariates, verbose, cancellationToken, (table, result) =>
        {
            fixed (double* s = scores)
            {
                return Native.bart_wrapper_causal_effects(model, table, s, confLevel ?? ConfLevel, Bart.Threads(numThreads), result);
            }
        });
    }

    /// <summary>
    /// Survival and competing risks: the curves at new rows on the grid of times, the restricted mean survival time (RMST) and the median survival time (infinite
    /// where the curve does not reach 1/2), and their averages over the rows, as R's predict(): "times", "survival_mean" (times x rows), ..., "rmst_mean", ...
    /// (names in bart.h).
    /// </summary>
    /// <param name="covariates">New rows.</param>
    /// <param name="rmstHorizon">The end of the RMST; null for the last time of the grid.</param>
    /// <param name="confLevel">The probability of the intervals; null for <see cref="ConfLevel"/>.</param>
    /// <param name="numThreads">The most threads the engine uses.</param>
    /// <param name="cancellationToken">Stops the call.</param>
    /// <param name="verbose">Whether to print to the standard error R's warning about columns and levels that the training data did not have.</param>
    /// <returns>The results.</returns>
    public NamedArrays PredictSurvival(BartData covariates, double? rmstHorizon = null, double? confLevel = null, int numThreads = 0,
        CancellationToken cancellationToken = default, bool verbose = false) =>
        Take(covariates, verbose, cancellationToken, (table, result) =>
            Native.bart_wrapper_event_curves(model, table, rmstHorizon ?? double.NaN, confLevel ?? ConfLevel, Bart.Threads(numThreads), result));

    /// <summary>
    /// Survival and competing risks: the ratio of the average hazards of an event over two sets of rows at every time of the grid, and of their sums (last):
    /// "mean", "median", "lower", "upper" (R's bart_machine_hazard_ratio()).
    /// </summary>
    /// <param name="newData1">The rows of the numerator.</param>
    /// <param name="newData0">The rows of the denominator.</param>
    /// <param name="eventType">The type of event, from 1.</param>
    /// <param name="confLevel">The probability of the intervals; null for <see cref="ConfLevel"/>.</param>
    /// <param name="numThreads">The most threads the engine uses.</param>
    /// <param name="cancellationToken">Stops the call.</param>
    /// <param name="verbose">Whether to print to the standard error R's warning about columns and levels that the training data did not have.</param>
    /// <returns>The results.</returns>
    public NamedArrays BartMachineHazardRatio(BartData newData1, BartData newData0, int eventType = 1, double? confLevel = null, int numThreads = 0,
        CancellationToken cancellationToken = default, bool verbose = false)
    {
        Warn(newData0, verbose);
        return Take(newData1, verbose, cancellationToken, (first, result) =>
        {
            int status = 0;
            newData0.Use(second => status = Native.bart_wrapper_hazard_ratio(model, first, second, eventType, confLevel ?? ConfLevel, Bart.Threads(numThreads), result));
            return status;
        });
    }

    /// <summary>
    /// Recurrent events: the intensity and the expected number of events of new subjects with their histories: the records ("record_*"; "record_subject"
    /// and "record_time", the position in the grid of times, from 0), "intensity_mean", ...,
    /// "cumulative_mean", ... per record, "expected_draws" (subjects x draws), "expected_mean", ... per subject.
    /// </summary>
    /// <param name="covariates">A row per subject.</param>
    /// <param name="eventTimes">The times of the events of every subject, as for fitting.</param>
    /// <param name="endTime">The end of the observation of every subject.</param>
    /// <param name="confLevel">The probability of the intervals; null for <see cref="ConfLevel"/>.</param>
    /// <param name="numThreads">The most threads the engine uses.</param>
    /// <param name="cancellationToken">Stops the call.</param>
    /// <param name="verbose">Whether to print to the standard error R's warning about columns and levels that the training data did not have.</param>
    /// <returns>The results.</returns>
    public NamedArrays PredictRecurrent(BartData covariates, IReadOnlyList<IReadOnlyList<double>> eventTimes, IReadOnlyList<double> endTime, double? confLevel = null,
        int numThreads = 0, CancellationToken cancellationToken = default, bool verbose = false)
    {
        ArgumentNullException.ThrowIfNull(covariates);
        (int[] offsets, double[] flat) = Histories(eventTimes);
        double[] end = endTime.ToArray();
        if (eventTimes.Count != covariates.Rows || end.Length != covariates.Rows)
        {
            throw new ArgumentException("there must be a history and an end time per row of the covariates");
        }
        return Take(covariates, verbose, cancellationToken, (table, result) =>
        {
            fixed (int* first = offsets)
            fixed (double* times = flat, ends = end)
            {
                return Native.bart_wrapper_recurrent(model, table, first, times, ends, confLevel ?? ConfLevel, Bart.Threads(numThreads), result);
            }
        });
    }

    /// <summary>
    /// Hurdle: the expected response at new rows ("mean", "sd", "lower", "upper"), the predictive interval ("pi_lower", "pi_upper"), "prob_zero",
    /// "positive_mean", and with <paramref name="keepDraws"/> "mean_draws" and "predictive_draws" (rows x draws).
    /// </summary>
    /// <param name="covariates">New rows.</param>
    /// <param name="confLevel">The probability of the intervals; null for <see cref="ConfLevel"/>.</param>
    /// <param name="seed">The seed of the predictive draws; null for the model's (a fresh one if it has none).</param>
    /// <param name="keepDraws">Whether to return the draws.</param>
    /// <param name="numThreads">The most threads the engine uses.</param>
    /// <param name="cancellationToken">Stops the call.</param>
    /// <param name="verbose">Whether to print to the standard error R's warning about columns and levels that the training data did not have.</param>
    /// <returns>The results.</returns>
    public NamedArrays PredictHurdle(BartData covariates, double? confLevel = null, int? seed = null, bool keepDraws = false, int numThreads = 0,
        CancellationToken cancellationToken = default, bool verbose = false) =>
        Take(covariates, verbose, cancellationToken, (table, result) =>
        {
            int given = seed ?? 0;
            return Native.bart_wrapper_hurdle(model, table, confLevel ?? ConfLevel, seed == null ? null : &given, keepDraws ? 1 : 0, Bart.Threads(numThreads),
                result);
        });

    /// <summary>
    /// Counts: the expected count at new rows ("mean", "sd", "lower", "upper"), the prediction interval of a new count ("pi_lower", "pi_upper": whole numbers, from its
    /// exact predictive distribution, so it covers at least <paramref name="confLevel"/>), the probability that it is 0 ("prob_zero"), and with
    /// <paramref name="keepDraws"/> "mean_draws" (rows x draws).
    /// </summary>
    /// <param name="covariates">New rows.</param>
    /// <param name="exposure">A positive number per row, or a list of one for all; null for 1 each: the expected count is then the rate.</param>
    /// <param name="confLevel">The probability of the intervals; null for <see cref="ConfLevel"/>.</param>
    /// <param name="keepDraws">Whether to return the draws.</param>
    /// <param name="numThreads">The most threads the engine uses.</param>
    /// <param name="cancellationToken">Stops the call.</param>
    /// <param name="verbose">Whether to print to the standard error R's warning about columns and levels that the training data did not have.</param>
    /// <returns>The results.</returns>
    public NamedArrays PredictCount(BartData covariates, IReadOnlyList<double>? exposure = null, double? confLevel = null, bool keepDraws = false, int numThreads = 0,
        CancellationToken cancellationToken = default, bool verbose = false)
    {
        double[]? each = exposure?.Count == 1 ? Enumerable.Repeat(exposure[0], covariates.Rows).ToArray() : exposure?.ToArray();
        if (each != null && each.Length != covariates.Rows)
        {
            throw new ArgumentException($"the exposure has {each.Length} values, the data {covariates.Rows} rows");
        }
        return Take(covariates, verbose, cancellationToken, (table, result) =>
        {
            fixed (double* given = each)
            {
                return Native.bart_wrapper_count(model, table, given, confLevel ?? ConfLevel, keepDraws ? 1 : 0, Bart.Threads(numThreads), result);
            }
        });
    }

    /// <summary>Frees the model's memory, after the calls that still use it.</summary>
    public void Dispose() => model.Dispose();

    /// <summary>The kind, the forests and the size.</summary>
    /// <returns>A short description.</returns>
    public override string ToString() =>
        $"WrapperModel[{Bart.KindName(Kind)}, forests {string.Join(", ", roles)}, {NumDraws} draws, {FeatureNames.Count} features]";
}
