using System.Runtime.InteropServices;

namespace BartMachine;

/// <summary>The response at new rows, for the checks of fitted models: an array of numbers, or of the names of classes or levels as the model has them. Both convert to it by themselves.</summary>
public sealed class NewResponse
{
    private readonly double[]? numbers;
    private readonly string[]? labels;

    private NewResponse(double[]? numbers, string[]? labels) => (this.numbers, this.labels) = (numbers, labels);

    /// <summary>The responses of a regression or of counts.</summary>
    /// <param name="values">One per row.</param>
    public static implicit operator NewResponse(double[] values) => new((double[])values.Clone(), null);

    /// <summary>The responses of a classification or of a multiclass or ordinal model.</summary>
    /// <param name="values">One per row.</param>
    public static implicit operator NewResponse(string[] values) => new(null, (string[])values.Clone());

    /// <summary>What the engine takes. classes: the place of each is its code; null: the response is of numbers.</summary>
    internal double[] Codes(IReadOnlyList<string>? classes)
    {
        if ((classes == null) != (labels == null))
        {
            throw new ArgumentException($"the response of this model is an array of {(classes == null ? "numbers" : "labels")}");
        }
        if (classes == null)
        {
            return numbers!;
        }
        BartModel.CheckClasses(labels!, classes);
        return Array.ConvertAll(labels!, label => (double)classes.ToList().IndexOf(label));
    }
}

/// <summary>A statistic of the responses, for <see cref="ModelChecks.CheckPosteriorPredictive"/>: one of R's ("mean", "variance", "skewness", "min", "max", "share_zeros"; a text converts to it by itself) or
/// a function of your own.</summary>
public sealed class Statistic
{
    /// <summary>One of R's statistics under another name.</summary>
    /// <param name="name">The name in the results; null for that of the statistic.</param>
    /// <param name="statistic">R's name of it.</param>
    public Statistic(string? name, string statistic)
    {
        ArgumentNullException.ThrowIfNull(statistic);
        (Name, BuiltIn) = (name, statistic);
    }

    /// <summary>A statistic of your own.</summary>
    /// <param name="name">The name in the results; null for R's.</param>
    /// <param name="statistic">A function of the responses, in the order of the training rows. It is called on the thread of the check, once with the data's and once with each simulated
    /// set of them.</param>
    public Statistic(string? name, Func<double[], double> statistic)
    {
        ArgumentNullException.ThrowIfNull(statistic);
        (Name, Function) = (name, statistic);
    }

    internal string? Name { get; }

    internal string? BuiltIn { get; }

    internal Func<double[], double>? Function { get; }

    /// <summary>One of R's statistics.</summary>
    /// <param name="statistic">R's name of it.</param>
    public static implicit operator Statistic(string statistic) => new(null, statistic);
}

/// <summary>The propensity scores for <see cref="ModelChecks.CheckCausalAssumptions"/>: a probability of treatment per training row, or the text "model" for those of the model itself. Both convert to it by
/// themselves.</summary>
public sealed class CheckPropensity
{
    private CheckPropensity(double[]? scores) => Scores = scores;

    /// <summary>Null for those of the model.</summary>
    internal double[]? Scores { get; }

    /// <summary>Given scores.</summary>
    /// <param name="scores">One per training row.</param>
    public static implicit operator CheckPropensity(double[] scores) => new((double[])scores.Clone());

    /// <summary>The scores of the model.</summary>
    /// <param name="scores">"model".</param>
    public static implicit operator CheckPropensity(string scores) => scores == "model" ? new((double[]?)null)
        : throw new ArgumentException($"Propensity must be \"model\" or a score per training row, not \"{scores}\"");
}

/// <summary>The settings of the checks of fitted models (<see cref="ModelChecks"/>): R's arguments of these functions. Null is R's default. Each check has some of the settings, named at each of them, and
/// refuses the others, as R does.</summary>
public sealed record CheckOptions
{
    /// <summary>Data that the model was not fitted to (this is not checked), with <see cref="NewY"/> or, of survival, <see cref="NewTime"/> and <see cref="NewEvent"/>. Without them each fold of the
    /// training data is predicted by a model of the others. Of <c>CheckCalibration</c>, <c>LogPredictiveDensity</c>, <c>CheckSurvivalPredictions</c> and
    /// <c>CheckSystematicErrorRegions</c>.</summary>
    public BartData? NewData { get; init; }

    /// <summary>The responses of the rows of <see cref="NewData"/>, an array of numbers or of names. Of <c>CheckCalibration</c>, <c>LogPredictiveDensity</c> and
    /// <c>CheckSystematicErrorRegions</c>.</summary>
    public NewResponse? NewY { get; init; }

    /// <summary>Counts: the exposures of the rows of <see cref="NewData"/>, or one for all. Of the same checks as <see cref="NewY"/>.</summary>
    public IReadOnlyList<double>? NewExposure { get; init; }

    /// <summary>Models with censored responses: the upper ends of the responses, whose lower ends are <see cref="NewY"/>; infinite for a right-censored one. Null: all are observed. Of
    /// <c>CheckCalibration</c> and <c>LogPredictiveDensity</c>.</summary>
    public IReadOnlyList<double>? NewYUpper { get; init; }

    /// <summary>Of <c>CheckSurvivalPredictions</c>: the times of the rows of <see cref="NewData"/>, of an event or of the end of the observation.</summary>
    public IReadOnlyList<double>? NewTime { get; init; }

    /// <summary>Of <c>CheckSurvivalPredictions</c>: per row of <see cref="NewData"/> 1 for an event, 0 for a censored time.</summary>
    public IReadOnlyList<int>? NewEvent { get; init; }

    /// <summary>The number of random folds of the training data, at least 2; null: 5, infinite: leave-one-out. Of all checks but <c>CheckExtrapolation</c>.</summary>
    public double? KFolds { get; init; }

    /// <summary>The fold of each training row, any numbers, in the place of random folds. Of all checks but <c>CheckExtrapolation</c>.</summary>
    public IReadOnlyList<int>? FoldsVec { get; init; }

    /// <summary>The probability of the intervals; null: 0.95 or, of <c>CheckCausalAssumptions</c>, that of the model. Of all checks but <c>LogPredictiveDensity</c> and
    /// <c>CheckExtrapolation</c>.</summary>
    public double? ConfLevel { get; init; }

    /// <summary>The seed of the folds, of their models and of the simulated numbers; null: a fresh one. Of all checks but <c>CheckExtrapolation</c>.</summary>
    public int? Seed { get; init; }

    /// <summary>Whether the result has R's figures; null: it has. Of all checks but <c>LogPredictiveDensity</c>, which has none.</summary>
    public bool? Plot { get; init; }

    /// <summary>Of <c>CheckCalibration</c>: the number of bins of the histogram or of the predicted probabilities, at least 2; null: 10.</summary>
    public int? NumBins { get; init; }

    /// <summary>Of <c>CheckCalibration</c>: the level of the prediction intervals whose coverage is given by the size of the prediction; null: 0.9.</summary>
    public double? CoverageLevel { get; init; }

    /// <summary>Of <c>CheckPosteriorPredictive</c>: the statistics of the responses, by R's names or as functions of your own; null: R's choice for the model. For example
    /// <c>["mean", new Statistic("range", y => y.Max() - y.Min())]</c>.</summary>
    public IReadOnlyList<Statistic>? Statistics { get; init; }

    /// <summary>Of <c>CheckPosteriorPredictive</c>: "in_sample", the model itself simulates the responses, or "out_of_fold", for each fold a model of the others; null: "in_sample".</summary>
    public string? Predictions { get; init; }

    /// <summary>Of <c>CheckPosteriorPredictive</c>: the number of simulated sets of responses; null: 1000.</summary>
    public int? NumDraws { get; init; }

    /// <summary>Of <c>CheckSurvivalPredictions</c>: the times at which the predictions are compared, increasing; null: chosen from the data.</summary>
    public IReadOnlyList<double>? Times { get; init; }

    /// <summary>Of <c>CheckSurvivalPredictions</c>: the number of groups of predicted risk; null: 3. Of <c>CheckCalibration</c>: the number of groups by the size of the prediction; null: 4.</summary>
    public int? NumGroups { get; init; }

    /// <summary>Of <c>CheckSurvivalPredictions</c>, for a regression with censored responses: whether it is one of the logarithm of the time; null: it is.</summary>
    public bool? LogScale { get; init; }

    /// <summary>Of <c>CheckCausalAssumptions</c>: the average effect that the weights are for, "ATE", "ATT" or "ATC"; null: "ATE".</summary>
    public string? Estimand { get; init; }

    /// <summary>Of <c>CheckCausalAssumptions</c>: the propensity scores, an array with one per training row, or "model" for those of the model; null: those given to the model, or estimated out of fold.</summary>
    public CheckPropensity? Propensity { get; init; }

    /// <summary>Of <c>CheckSystematicErrorRegions</c>: other columns to search for regions in than those of the model, with a row per record.</summary>
    public BartData? SearchIn { get; init; }

    /// <summary>Of <c>CheckSystematicErrorRegions</c>: the most conditions of a region; null: 2.</summary>
    public int? MaxDepth { get; init; }

    /// <summary>Of <c>CheckSystematicErrorRegions</c>: the fewest records of a region; null: the larger of 10 and 5% of the records.</summary>
    public int? MinSize { get; init; }

    /// <summary>Of <c>CheckSystematicErrorRegions</c>: the number of random changes of the errors' signs behind the p-values; null: 199.</summary>
    public int? NumSignFlips { get; init; }

    /// <summary>Refuses settings that the check does not have.</summary>
    internal void Require(string check, params string[] has)
    {
        (string Name, object? Value)[] all =
        [
            (nameof(NewData), NewData), (nameof(NewY), NewY), (nameof(NewExposure), NewExposure), (nameof(NewYUpper), NewYUpper), (nameof(NewTime), NewTime), (nameof(NewEvent), NewEvent),
            (nameof(KFolds), KFolds), (nameof(FoldsVec), FoldsVec), (nameof(ConfLevel), ConfLevel), (nameof(Seed), Seed), (nameof(Plot), Plot), (nameof(NumBins), NumBins),
            (nameof(Statistics), Statistics), (nameof(Predictions), Predictions), (nameof(NumDraws), NumDraws), (nameof(Times), Times), (nameof(NumGroups), NumGroups),
            (nameof(LogScale), LogScale), (nameof(Estimand), Estimand), (nameof(Propensity), Propensity), (nameof(SearchIn), SearchIn), (nameof(MaxDepth), MaxDepth),
            (nameof(MinSize), MinSize), (nameof(NumSignFlips), NumSignFlips), (nameof(CoverageLevel), CoverageLevel),
        ];
        foreach ((string name, object? value) in all)
        {
            if (value != null && !has.Contains(name))
            {
                throw new ArgumentException($"{check}() has no {name}");
            }
        }
    }

    internal unsafe delegate void Call(Native.CheckOptions* options);

    /// <summary>Makes the engine's options for the time of a call. classes: the place of each is its code; null: the response is of numbers.</summary>
    internal unsafe void Use(IReadOnlyList<string>? classes, Call call) => UseTable(NewData, newData => UseTable(SearchIn, searchIn =>
    {
        var pinned = new List<GCHandle>();
        string?[] statistics = Statistics?.Select(s => s.BuiltIn).ToArray() ?? [], names = Statistics?.Select(s => s.Name).ToArray() ?? [];
        nint Pin<T>(T[]? values)
        {
            if (values == null || values.Length == 0)
            {
                return 0;
            }
            var handle = GCHandle.Alloc(values, GCHandleType.Pinned);
            pinned.Add(handle);
            return handle.AddrOfPinnedObject();
        }
        try
        {
            double[]? y = NewY?.Codes(classes), exposure = NewExposure?.ToArray(), upper = NewYUpper?.ToArray(), time = NewTime?.ToArray(), times = Times?.ToArray();
            int[]? events = NewEvent?.ToArray(), folds = FoldsVec?.ToArray();
            Native.CheckOptions o = Defaults();
            (o.NewData, o.SearchIn) = (newData, searchIn);
            (o.NewY, o.NumNewY) = (Pin(y), y?.Length ?? 0);
            (o.NewExposure, o.NumNewExposure) = (Pin(exposure), exposure?.Length ?? 0);
            (o.NewYUpper, o.NumNewYUpper) = (Pin(upper), upper?.Length ?? 0);
            (o.NewTime, o.NumNewTime) = (Pin(time), time?.Length ?? 0);
            (o.NewEvent, o.NumNewEvent) = (Pin(events), events?.Length ?? 0);
            (o.FoldsVec, o.NumFoldsVec) = (Pin(folds), folds?.Length ?? 0);
            (o.Times, o.NumTimes) = (Pin(times), times?.Length ?? 0);
            (o.Propensity, o.NumPropensity) = (Pin(Propensity?.Scores), Propensity?.Scores?.Length ?? 0);
            o.ModelPropensity = Propensity is { Scores: null } ? 1 : 0;
            (o.HasSeed, o.Seed) = (Seed == null ? 0 : 1, Seed ?? 0);
            o.KFolds = KFolds ?? o.KFolds;
            o.ConfLevel = ConfLevel ?? o.ConfLevel;
            o.NumBins = NumBins ?? o.NumBins;
            o.NumDraws = NumDraws ?? o.NumDraws;
            o.NumGroups = NumGroups ?? o.NumGroups;
            o.CoverageLevel = CoverageLevel ?? o.CoverageLevel;
            o.LogScale = LogScale is bool log ? (log ? 1 : 0) : o.LogScale;
            o.MaxDepth = MaxDepth ?? o.MaxDepth;
            o.MinSize = MinSize ?? o.MinSize;
            o.NumSignFlips = NumSignFlips ?? o.NumSignFlips;
            o.Estimand = Place(nameof(Estimand), Estimand, "ATE", "ATT", "ATC");
            o.OutOfFold = Place(nameof(Predictions), Predictions, "in_sample", "out_of_fold");
            o.NumStatistics = statistics.Length;
            Native.WithTexts(statistics, builtIn => Native.WithTexts(names, given =>
            {
                Native.CheckOptions all = o;
                (all.Statistics, all.StatisticNames) = statistics.Length == 0 ? (0, 0) : ((nint)builtIn, (nint)given);
                call(&all);
            }));
        }
        finally
        {
            pinned.ForEach(handle => handle.Free());
        }
    }));

    private static unsafe Native.CheckOptions Defaults()
    {
        Native.CheckOptions o;
        Native.bart_check_options_default(&o, (nuint)sizeof(Native.CheckOptions));
        return o;
    }

    /// <summary>A table that may be missing: address 0 then.</summary>
    internal static void UseTable(BartData? data, Action<nint> use)
    {
        if (data == null)
        {
            use(0);
        }
        else
        {
            data.Use(table => use(table.DangerousGetHandle())); // which the table outlives
        }
    }

    private static int Place(string what, string? given, params string[] names) => given == null ? 0 : Array.IndexOf(names, given) is int at and >= 0 ? at
        : throw new ArgumentException($"{what} must be \"{string.Join("\" or \"", names)}\", not \"{given}\"");
}
