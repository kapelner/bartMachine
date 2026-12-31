using System.Globalization;

namespace BartMachine.Tests;

/// <summary>The models built on the fits against bindings/reference/wrappers: the same bytes and every number, exactly.</summary>
public class WrapperTests
{
    private static readonly string Folder = Path.Combine(Reference.Root(), "wrappers");
    private static readonly Dictionary<string, string[]> Data = Csv("data.csv");
    private static readonly string[] Levels = Data["g"].Distinct().Order(StringComparer.Ordinal).ToArray();
    private static readonly (BartOptions Options, int NumTimePoints) Settings = ReadOptions();
    private static readonly double[][] Histories = ReadHistories();
    private static int Rows => Data["x1"].Length;

    private static Dictionary<string, string[]> Csv(string file)
    {
        string[] lines = File.ReadAllLines(Path.Combine(Folder, file));
        string[] names = lines[0].Split(',');
        string[][] rows = lines.Skip(1).Select(l => l.Split(',')).ToArray();
        return names.Select((name, j) => (name, rows.Select(r => r[j]).ToArray())).ToDictionary(c => c.name, c => c.Item2);
    }

    private static (BartOptions, int) ReadOptions()
    {
        var o = new BartOptions();
        int numTimePoints = 0;
        foreach (string line in File.ReadAllLines(Path.Combine(Folder, "options.txt")))
        {
            string[] setting = line.Split('=', ' ');
            int value = int.Parse(setting[1], CultureInfo.InvariantCulture);
            o = setting[0] switch
            {
                "num_trees" => o with { NumTrees = value },
                "num_burn_in" => o with { NumBurnIn = value },
                "num_samples" => o with { NumSamples = value },
                "num_chains" => o with { NumChains = value },
                "seed" => o with { Seed = value },
                "sparse" => o with { Sparse = value != 0 },
                "sample_k" => o with { SampleK = value < 0 ? null : value != 0 },
                "num_time_points" => o,
                _ => throw new InvalidDataException(line),
            };
            if (setting[0] == "num_time_points")
            {
                numTimePoints = value;
            }
        }
        return (o, numTimePoints);
    }

    private static double[][] ReadHistories()
    {
        Dictionary<string, string[]> events = Csv("event_times.csv");
        var times = Enumerable.Range(0, Rows).Select(_ => new List<double>()).ToArray();
        for (int k = 0; k < events["subject"].Length; k++)
        {
            times[int.Parse(events["subject"][k], CultureInfo.InvariantCulture) - 1].Add(double.Parse(events["time"][k], CultureInfo.InvariantCulture));
        }
        return times.Select(t => t.ToArray()).ToArray();
    }

    private static double[] Numbers(string name, int from, int to) =>
        Data[name][from..to].Select(v => double.Parse(v, CultureInfo.InvariantCulture)).ToArray();

    private static int[] Codes(string name) => Data[name].Select(v => int.Parse(v, CultureInfo.InvariantCulture)).ToArray();

    private static BartData Table(int from, int to)
    {
        var data = new BartData { { "x1", Numbers("x1", from, to) }, { "x2", Numbers("x2", from, to) } };
        data.Add("g", Data["g"][from..to], Levels);
        return data;
    }

    private static double Parse(string v) => v switch
    {
        "inf" => double.PositiveInfinity,
        "-inf" => double.NegativeInfinity,
        "nan" => double.NaN,
        _ => double.Parse(v, CultureInfo.InvariantCulture),
    };

    private static WrapperOptions OptionsOf(string kind) =>
        kind is "survival" or "competing_risks" ? new WrapperOptions { NumTimePoints = Settings.NumTimePoints } : new WrapperOptions();

    private static WrapperModel Fit(string kind, BartOptions options, WrapperOptions w, int numThreads, IProgress<double>? progress = null)
    {
        int n = Rows;
        BartData x = Table(0, n);
        return kind switch
        {
            "causal" => Bart.BartMachineCausal(x, Numbers("treatment", 0, n), Numbers("y", 0, n), options, w, numThreads, progress),
            "survival" => Bart.BartMachineSurvival(x, Numbers("time", 0, n), Codes("event"), options, w, numThreads, progress),
            "competing_risks" => Bart.BartMachineCompetingRisks(x, Numbers("time", 0, n), Codes("cause"), options, w, numThreads, progress),
            "recurrent" => Bart.BartMachineRecurrent(x, Histories, Numbers("end_time", 0, n), options, w, numThreads, progress),
            "hurdle" => Bart.BartMachineHurdle(x, Numbers("y_hurdle", 0, n), options, w, numThreads, progress),
            _ => throw new ArgumentException(kind),
        };
    }

    private static List<(string Label, NamedArrays Results)> Predict(WrapperModel model, int numThreads)
    {
        BartData first = Table(0, 10);
        return model.Kind switch
        {
            ModelKind.Causal => [("effects", model.PredictCausal(first, null, 0.95, numThreads))],
            ModelKind.Survival or ModelKind.CompetingRisks =>
                [("curves", model.PredictSurvival(first, null, 0.95, numThreads)), ("hazard_ratio", model.BartMachineHazardRatio(first, Table(10, 20), 1, 0.95, numThreads))],
            ModelKind.Recurrent => [("recurrent", model.PredictRecurrent(first, Histories[..10], Numbers("end_time", 0, 10), 0.95, numThreads))],
            ModelKind.Hurdle => [("hurdle", model.PredictHurdle(first, 0.95, null, false, numThreads))],
            _ => throw new ArgumentException(model.Kind.ToString()),
        };
    }

    private static void CheckPredictions(string kind, WrapperModel model, int numThreads)
    {
        var expected = File.ReadAllLines(Path.Combine(Folder, $"{kind}_predictions.txt")).Select(l => l.Split(' '))
            // the reference files hold record_time as the C interface gives it, from 1; the package gives it from 0
            .ToDictionary(f => f[0], f => f[1..].Select(Parse).Select(v => f[0].EndsWith(".record_time") ? v - 1 : v).ToArray());
        var seen = new List<string>();
        foreach ((string label, NamedArrays results) in Predict(model, numThreads))
        {
            foreach ((string name, NamedArray array) in results)
            {
                Assert.True(expected.ContainsKey($"{label}.{name}"), $"{label}.{name} is not in the file");
                Assert.Equal(expected[$"{label}.{name}"], array.Values); // exact
                seen.Add($"{label}.{name}");
            }
        }
        Assert.Equal(expected.Keys, seen);
    }

    private sealed class Counter : IProgress<double>
    {
        public int Calls;

        public void Report(double value) => Interlocked.Increment(ref Calls);
    }

    [Theory]
    [InlineData("causal", false)]
    [InlineData("hurdle", true)]
    public void SparseIsOffByDefaultForCausalEffectsOnly(string kind, bool byDefault)
    {
        Assert.Null(new BartOptions().Sparse);
        byte[] Bytes(bool? sparse)
        {
            using WrapperModel model = Fit(kind, Settings.Options with { Sparse = sparse }, OptionsOf(kind), 1);
            return model.ToBytes();
        }
        Assert.Equal(File.ReadAllBytes(Path.Combine(Folder, $"{kind}.bart")), Bytes(true));
        Assert.Equal(Bytes(byDefault), Bytes(null));
        Assert.NotEqual(Bytes(!byDefault), Bytes(null));
    }

    [Fact]
    public void TheSparsePriorForTheCovariatesOnly()
    {
        Assert.False(new WrapperOptions().SparseCovariatesOnly);
        var only = new WrapperOptions { SparseCovariatesOnly = true };
        string file = Path.Combine(Folder, "causal_sparse_covariates_only.bart");
        byte[] expected = File.ReadAllBytes(file);
        foreach (int threads in new[] { 1, 4 })
        {
            using WrapperModel model = Fit("causal", Settings.Options, only, threads);
            Assert.Equal(expected, model.ToBytes());
        }
        using (WrapperModel loaded = (WrapperModel)Bart.BartMachineLoad(file))
        {
            CheckPredictions("causal_sparse_covariates_only", loaded, 1);
        }
        using (WrapperModel unset = Fit("causal", Settings.Options with { Sparse = null }, only, 1))
        {
            Assert.Equal(expected, unset.ToBytes()); // Sparse need not be given
        }
        Assert.Contains("cannot be combined with sparse = FALSE",
            Assert.Throws<ArgumentException>(() => Fit("causal", Settings.Options with { Sparse = false }, only, 1)).Message);
        Assert.Contains("of the covariates only", Assert.Throws<ArgumentException>(() => Fit("causal", Settings.Options with { CovPriorVec = [1, 1, 1] },
            new WrapperOptions { SparseCovariatesOnly = true, AddedWeights = [1, 1] }, 1)).Message);
    }

    [Theory]
    [InlineData("causal", 1)]
    [InlineData("causal", 4)]
    [InlineData("survival", 1)]
    [InlineData("survival", 4)]
    [InlineData("competing_risks", 1)]
    [InlineData("competing_risks", 4)]
    [InlineData("recurrent", 1)]
    [InlineData("recurrent", 4)]
    [InlineData("hurdle", 1)]
    [InlineData("hurdle", 4)]
    public void AFitIsTheReference(string kind, int numThreads)
    {
        var counter = new Counter();
        using WrapperModel model = Fit(kind, Settings.Options, OptionsOf(kind), numThreads, counter);
        Assert.True(counter.Calls > 0);
        Assert.Equal(kind, Bart.KindName(model.Kind));
        byte[] expected = File.ReadAllBytes(Path.Combine(Folder, $"{kind}.bart"));
        Assert.Equal(expected, model.ToBytes());
        string file = Path.Combine(Path.GetTempPath(), $"mod\u00e8le-{Guid.NewGuid()}.bart");
        try
        {
            model.BartMachineSave(file);
            Assert.Equal(expected, File.ReadAllBytes(file));
        }
        finally
        {
            File.Delete(file);
        }
        Assert.Equal(File.ReadAllText(Path.Combine(Folder, $"summary_{kind}_fit.txt")), model.Summary());
        NamedArrays fitted = model.FitResults();
        Assert.Equal(kind == "hurdle", fitted.Count == 0);
        if (kind == "causal")
        {
            Assert.Equal([Rows, 100L], fitted["cate_draws"].Dims);
            Assert.Equal(Rows, fitted.Matrix("cate_draws").GetLength(0));
        }
        else if (kind != "hurdle")
        {
            Assert.True(fitted.ContainsKey("record_subject"));
            Assert.Equal(0.0, fitted.Vector("record_time")[0]); // the first record of the first subject is at times[0]
        }
    }

    [Theory]
    [InlineData("causal")]
    [InlineData("survival")]
    [InlineData("competing_risks")]
    [InlineData("recurrent")]
    [InlineData("hurdle")]
    public void TheFileOfTheReferenceGivesEveryNumber(string kind)
    {
        string file = Path.Combine(Folder, $"{kind}.bart");
        Assert.Equal(kind, Bart.KindName(Bart.KindOf(File.ReadAllBytes(file))));
        using ISavedModel saved = Bart.BartMachineLoad(file);
        WrapperModel model = Assert.IsType<WrapperModel>(saved);
        CheckPredictions(kind, model, 1);
        CheckPredictions(kind, model, 4);
        Assert.Equal(File.ReadAllBytes(file), model.ToBytes());
        Assert.Empty(model.FitResults());
        Assert.Equal(File.ReadAllText(Path.Combine(Folder, $"summary_{kind}_loaded.txt")), model.Summary());
        Assert.Equal(0.95, model.SummaryValues().Scalar("conf_level"));
        Assert.Equal(0.95, model.ConfLevel);
        Assert.Equal(["x1", "x2", "g"], model.TrainingColumns.Select(c => c.Name));
        Assert.Equal(Levels, model.TrainingColumns[2].Levels);
        Assert.Equal(["x1", "x2", "g_a", "g_b", "g_c"], model.FeatureNames);
        Assert.Equal(100, model.NumDraws);
        Assert.False(model.UseMissingData);
        Assert.Equal(10, model.NumTrees(model.Roles[0]));
        Assert.Null(model.EventLevel);
        Assert.Contains(kind, model.ToString());
        // the defaults of a prediction: the model's conf_level, the last time of the grid
        if (kind is "survival" or "competing_risks")
        {
            Assert.Equal(model.PredictSurvival(Table(0, 10), null, 0.95, 1)["rmst_mean"].Values, model.PredictSurvival(Table(0, 10))["rmst_mean"].Values);
        }
    }

    [Fact]
    public void TheSummaryOfACausalModel()
    {
        using WrapperModel model = (WrapperModel)Bart.BartMachineLoad(Path.Combine(Folder, "causal.bart"));
        NamedArrays summary = model.SummaryValues();
        Assert.Equal(["outcome", "propensity"], model.Roles);
        Assert.Equal(3, summary.Matrix("estimates").GetLength(0));
        Assert.Equal(4, summary.Matrix("estimates").GetLength(1));
        Assert.Equal(100, summary.Vector("ate_draws").Length);
        Assert.Throws<KeyNotFoundException>(() => summary["nothing"]);
        Assert.Throws<InvalidOperationException>(() => summary.Scalar("ate_draws"));
        Assert.Throws<ArgumentException>(() => model.NumTrees("nothing"));
        Assert.Equal(summary.Keys, summary.Select(p => p.Key));
    }

    [Fact]
    public void Refusals()
    {
        int n = Rows;
        WrapperModel causal = (WrapperModel)Bart.BartMachineLoad(Path.Combine(Folder, "causal.bart"));
        Assert.Throws<ArgumentException>(() => causal.PredictHurdle(Table(0, 10), 0.95));
        Assert.Throws<ArgumentException>(() => causal.PredictSurvival(Table(0, 10)));
        var without = new BartData { { "x1", Numbers("x1", 0, 10) }, { "x2", Numbers("x2", 0, 10) } };
        Assert.Throws<ArgumentException>(() => causal.PredictCausal(without));
        causal.Dispose();
        Assert.Throws<ObjectDisposedException>(() => causal.SummaryValues());
        Assert.Throws<ObjectDisposedException>(() => causal.Summary());
        Assert.Throws<ObjectDisposedException>(() => causal.PredictCausal(Table(0, 10)));
        causal.Dispose();
        using (WrapperModel survival = (WrapperModel)Bart.BartMachineLoad(Path.Combine(Folder, "survival.bart")))
        {
            Assert.Throws<ArgumentException>(() => survival.BartMachineHazardRatio(Table(0, 10), Table(10, 20), 3));
        }
        byte[] regression = File.ReadAllBytes(Path.Combine(Reference.Root(), "regression", "model.bart"));
        Assert.Throws<ArgumentException>(() => WrapperModel.FromBytes(regression));
        Assert.Throws<ArgumentException>(() => BartModel.FromBytes(File.ReadAllBytes(Path.Combine(Folder, "hurdle.bart"))));
        using (ISavedModel plain = Bart.FromBytes(regression))
        {
            Assert.IsType<BartModel>(plain);
            Assert.Equal(ModelKind.Regression, plain.Kind);
        }
        byte[] hurdle = File.ReadAllBytes(Path.Combine(Folder, "hurdle.bart"));
        Assert.Throws<ArgumentException>(() => WrapperModel.FromBytes(hurdle.AsSpan(0, hurdle.Length - 1)));
        // a missing value without UseMissingData
        double[] x1 = Numbers("x1", 0, n);
        x1[3] = double.NaN;
        var missing = new BartData { { "x1", x1 }, { "x2", Numbers("x2", 0, n) } };
        missing.Add("g", Data["g"], Levels);
        Assert.Throws<ArgumentException>(() => Bart.BartMachineHurdle(missing, Numbers("y_hurdle", 0, n), Settings.Options, null, 1));
        // bad options
        Assert.Throws<ArgumentException>(() => Fit("survival", Settings.Options, new WrapperOptions { NumTimePoints = 1 }, 1));
        Assert.Throws<ArgumentException>(() => Fit("causal", Settings.Options, new WrapperOptions { ConfLevel = 2 }, 1));
        Assert.Throws<ArgumentException>(() => Fit("causal", Settings.Options, new WrapperOptions { Propensity = (Propensity)7 }, 1));
        Assert.Throws<ArgumentException>(() => Fit("hurdle", Settings.Options with { NumTrees = 0 }, new WrapperOptions(), 1));
        // event codes, as R checks them
        Assert.Throws<ArgumentException>(() => Bart.BartMachineSurvival(Table(0, n), Numbers("time", 0, n), Codes("cause"), Settings.Options));
        Assert.Throws<ArgumentException>(() => Bart.BartMachineCompetingRisks(Table(0, n), Numbers("time", 0, n), Codes("event"), Settings.Options));
        Assert.Throws<ArgumentException>(() => Bart.BartMachineHurdle(Table(0, n), Numbers("y_hurdle", 0, 10), Settings.Options));
    }

    [Fact]
    public async Task ATokenStopsAFit()
    {
        using var cancel = new CancellationTokenSource();
        cancel.Cancel();
        Assert.Throws<OperationCanceledException>(() =>
            Bart.BartMachineHurdle(Table(0, Rows), Numbers("y_hurdle", 0, Rows), Settings.Options, null, 1, null, cancel.Token));
        var stopping = new Progress(cancel: new CancellationTokenSource());
        Assert.Throws<OperationCanceledException>(() =>
            Bart.BartMachineHurdle(Table(0, Rows), Numbers("y_hurdle", 0, Rows), Settings.Options, null, 1, stopping, stopping.Token));
        using WrapperModel model = await WrapperModel.FitAsync(() => Fit("hurdle", Settings.Options, new WrapperOptions(), 2));
        Assert.Equal(File.ReadAllBytes(Path.Combine(Folder, "hurdle.bart")), model.ToBytes());
    }

    /// <summary>Cancels its token at the first report.</summary>
    private sealed class Progress(CancellationTokenSource cancel) : IProgress<double>
    {
        public CancellationToken Token => cancel.Token;

        public void Report(double value) => cancel.Cancel();
    }

    [Fact]
    public void TheOptionsReachTheEngine()
    {
        byte[] reference;
        using (WrapperModel model = Fit("causal", Settings.Options, new WrapperOptions(), 1))
        {
            reference = model.ToBytes();
        }
        int n = Rows;
        double[] scores = Enumerable.Repeat(0.5, n).ToArray();
        WrapperOptions[] variants =
        [
            new() { Propensity = Propensity.None },
            new() { PropensityScores = scores },
            new() { OverlapRule = OverlapRule.Chisq, OverlapCut = 0.1, ExcludeFlagged = true },
            new() { ConfLevel = 0.9 },
        ];
        foreach (WrapperOptions w in variants)
        {
            using WrapperModel model = Fit("causal", Settings.Options, w, 1);
            Assert.NotEqual(reference, model.ToBytes());
        }
        BartOptions weighted = Settings.Options with { CovPriorVec = [1, 1, 1] };
        using (WrapperModel equal = Fit("causal", weighted, new WrapperOptions(), 1))
        using (WrapperModel model = Fit("causal", weighted, new WrapperOptions { AddedWeights = [5, 1] }, 1))
        {
            Assert.NotEqual(equal.ToBytes(), model.ToBytes());
        }
        using (WrapperModel model = Fit("causal", Settings.Options, new WrapperOptions { PropensityScores = scores }, 1))
        {
            Assert.Equal(["outcome"], model.Roles);
            Assert.Equal(10, model.PredictCausal(Table(0, 10), scores[..10])["cate_mean"].Values.Length);
            Assert.Equal(0.95, model.ConfLevel);
        }
        using (WrapperModel model = Fit("causal", Settings.Options with { InteractionConstraints = [["x1", "treatment"], ["x2", "g"]] }, new WrapperOptions(), 1))
        {
            Assert.NotEqual(reference, model.ToBytes());
        }
        double[] binary = Numbers("y", 0, n).Select(v => v > 1 ? 1.0 : 0.0).ToArray();
        using (WrapperModel model = Bart.BartMachineCausal(Table(0, n), Numbers("treatment", 0, n), binary, Settings.Options,
            new WrapperOptions { Binary = true, EventLevel = "high" }, 1))
        {
            Assert.Equal("high", model.EventLevel);
        }
        using (WrapperModel plain = Fit("hurdle", Settings.Options, new WrapperOptions(), 1))
        using (WrapperModel model = Fit("hurdle", Settings.Options, new WrapperOptions { LogTransform = false }, 1))
        {
            Assert.NotEqual(plain.ToBytes(), model.ToBytes());
            NamedArrays draws = model.PredictHurdle(Table(0, 10), 0.9, 3, true, 1);
            Assert.Equal([10L, 100L], draws["predictive_draws"].Dims);
            Assert.Equal(draws["predictive_draws"].Values, model.PredictHurdle(Table(0, 10), 0.9, 3, true, 4)["predictive_draws"].Values);
        }
        using (WrapperModel model = Fit("survival", Settings.Options, new WrapperOptions { NumTimePoints = 5 }, 1))
        {
            Assert.Equal(5, model.SummaryValues()["times"].Values.Length);
        }
    }
}
