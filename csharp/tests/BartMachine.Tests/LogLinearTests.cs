using System.Globalization;
using System.Text.RegularExpressions;

namespace BartMachine.Tests;

/// <summary>
/// The log-linear models (Murray 2021), counts and <see cref="MulticlassMethod.Logit"/>, against what R gives (bindings/reference/log_linear,
/// make_log_linear_reference.R): the bytes of the files, every number exactly and R's texts.
/// </summary>
[Collection(nameof(Console))]
public class LogLinearTests
{
    private const int Threads = 2;
    private static readonly string Folder = Path.Combine(Reference.Root(), "log_linear");
    private static readonly Dictionary<string, string[]> Data = Csv();
    private static readonly Dictionary<string, string[]> Texts = StudiesTests.TextsOf(Path.Combine(Folder, "messages.txt"));
    private static readonly BartOptions Settings = new() { NumTrees = 10, NumBurnIn = 50, NumSamples = 100, NumChains = 2, Seed = 7 };

    private static Dictionary<string, string[]> Csv()
    {
        string[] lines = File.ReadAllLines(Path.Combine(Folder, "data.csv"));
        string[][] rows = lines.Skip(1).Select(l => l.Split(',')).ToArray();
        return lines[0].Split(',').Select((name, j) => (name, rows.Select(r => r[j]).ToArray())).ToDictionary(c => c.name, c => c.Item2);
    }

    private static double Parse(string v) => v == "nan" ? double.NaN : double.Parse(v, CultureInfo.InvariantCulture);

    private static double[] Column(string name) => Data[name].Select(Parse).ToArray();

    /// <summary>The covariates; with holes, x2 is missing in the rows 0, 3, 6, ...</summary>
    private static BartData Table(int rows, bool holes = false)
    {
        var data = new BartData { { "x1", Column("x1")[..rows] }, { "x2", Column("x2")[..rows].Select((v, i) => holes && i % 3 == 0 ? double.NaN : v).ToArray() } };
        data.Add("g", Data["g"][..rows], ["a", "b", "c"]);
        return data;
    }

    private static Dictionary<string, double[]> Numbers(string name) => File.ReadAllLines(Path.Combine(Folder, name + ".txt"))
        .Select(l => l.Split(' ')).ToDictionary(f => f[0], f => f[1..].Select(Parse).ToArray());

    private static void SameText(string name, string text) => Assert.Equal(string.Join('\n', Texts[name]).TrimEnd('\n'),
        Regex.Replace(text, "built in [0-9.]+ secs", "built in <time> secs").TrimEnd('\n'));

    /// <summary>Every result "prefix + what" of the reference is that of the function.</summary>
    private static void Same(Dictionary<string, double[]> want, string prefix, Func<string, double[]> got)
    {
        string[] names = want.Keys.Where(k => k.StartsWith(prefix, StringComparison.Ordinal)).ToArray();
        Assert.NotEmpty(names);
        foreach (string name in names)
        {
            Assert.Equal(want[name], got(name[prefix.Length..]));
        }
    }

    private static void Refused(string part, Action action) => Assert.Contains(part, Assert.ThrowsAny<ArgumentException>(action).Message);

    [Theory]
    [InlineData("poisson")]
    [InlineData("negative_binomial")]
    [InlineData("poisson_missing")]
    public void CountsAreRs(string name)
    {
        bool negativeBinomial = name == "negative_binomial", holes = name == "poisson_missing";
        Dictionary<string, double[]> want = Numbers(name);
        string path = Path.Combine(Folder, name + ".bart");
        BartOptions options = holes ? Settings with
        {
            UseMissingData = true, MissingIndicators = true, K = 3, CovPriorVec = [1, 2, 1], InteractionConstraints = [["x1"], ["x2", "g"]],
        } : Settings;
        WrapperOptions own = negativeBinomial
            ? new WrapperOptions { Family = CountFamily.NegativeBinomial, Exposure = Column("exposure"), PriorSd = 0.7, DispersionPrior = (4, 2), ConfLevel = 0.9 }
            : new WrapperOptions { Exposure = holes ? null : Column("exposure") };
        double[] y = Column(negativeBinomial ? "y_nb" : "y_poisson");
        using WrapperModel one = Bart.BartMachineCount(Table(80, holes), y, options, own, 1), four = Bart.BartMachineCount(Table(80, holes), y, options, own, 4);
        using WrapperModel loaded = Assert.IsType<WrapperModel>(Bart.BartMachineLoad(path));
        SameText(name + ".loaded", loaded.Summary());
        Assert.Empty(loaded.FitResults());
        foreach (WrapperModel model in new[] { one, four })
        {
            SameText(name + ".fit", model.Summary());
            NamedArrays fitted = model.FitResults();
            Assert.Equal(negativeBinomial ? ["dispersion_trace"] : Array.Empty<string>(), fitted.Keys);
            if (negativeBinomial)
            {
                Assert.Equal(want["dispersion_trace"], fitted.Vector("dispersion_trace"));
                Assert.Equal(101, fitted.Matrix("dispersion_trace").GetLength(0));
            }
        }
        foreach (WrapperModel model in new[] { one, four, loaded })
        {
            Assert.Equal(ModelKind.Count, model.Kind);
            Assert.Equal(File.ReadAllBytes(path), model.ToBytes());
            Same(want, "expected.", model.PredictCount(Table(10, holes), holes ? null : Column("exposure")[..10], keepDraws: true, numThreads: Threads).Vector);
            NamedArrays rates = model.PredictCount(Table(10, holes), confLevel: 0.8);
            Assert.False(rates.ContainsKey("mean_draws"));
            Same(want, "rates.", rates.Vector);
            NamedArrays summary = model.SummaryValues();
            Same(want, "summary.", what => summary.Vector(what == "n" ? "num_rows" : what));
            Assert.Equal(negativeBinomial ? 1 : 0, summary.Scalar("negative_binomial"));
            Assert.Equal(want.GetValueOrDefault("dispersion", []), summary.Vector("dispersion"));
        }
    }

    [Fact]
    public void OneExposureStandsForAllRowsAndRefusals()
    {
        using var model = (WrapperModel)Bart.BartMachineLoad(Path.Combine(Folder, "poisson.bart"));
        Assert.Equal(model.PredictCount(Table(10), Enumerable.Repeat(10.0, 10).ToArray()).Vector("pi_upper"), model.PredictCount(Table(10), [10]).Vector("pi_upper"));
        Refused("exposure must be positive", () => model.PredictCount(Table(10), [0]));
        Refused("rows", () => model.PredictCount(Table(10), [1, 2]));
        Refused("another kind", () => model.PredictHurdle(Table(10)));
        double[] y = Column("y_poisson"), exposure = Column("exposure");
        void Fit(double[]? counts = null, BartOptions? options = null, WrapperOptions? own = null, BartData? data = null) =>
            Bart.BartMachineCount(data ?? Table(80), counts ?? y, options ?? Settings, own, Threads).Dispose();
        Refused("whole numbers", () => Fit(y.Select(v => v + 0.5).ToArray()));
        Refused("not negative", () => Fit(y.Select(v => -v).ToArray()));
        Refused("All counts are 0", () => Fit(new double[80]));
        Refused("rows", () => Fit(y[1..]));
        Refused("missing", () => Fit(data: Table(80, true)));
        Refused("exposure must be positive", () => Fit(own: new WrapperOptions { Exposure = exposure.Select(v => -v).ToArray() }));
        Refused("the exposure has 79 values", () => Fit(own: new WrapperOptions { Exposure = exposure[1..] }));
        Refused("prior_sd", () => Fit(own: new WrapperOptions { PriorSd = 0 }));
        Refused("dispersion_prior", () => Fit(own: new WrapperOptions { DispersionPrior = (0, 3) }));
        Refused("does not support sample_k", () => Fit(options: Settings with { SampleK = true }));
        Refused("does not support num_warm_start", () => Fit(options: Settings with { NumWarmStart = 5 }));
        Refused("does not support dispersed_starts", () => Fit(options: Settings with { DispersedStarts = true }));
        Refused("q is for the error variance", () => Fit(options: Settings with { Q = 0.99 }));
        Assert.ThrowsAny<OperationCanceledException>(() => Bart.BartMachineCount(Table(80), y, Settings, cancellationToken: new CancellationToken(true)));
    }

    [Fact]
    public void LogitIsRs()
    {
        Dictionary<string, double[]> want = Numbers("logit");
        string path = Path.Combine(Folder, "logit.bart");
        BartData data = MulticlassTests.Table(0, MulticlassTests.Rows), first = MulticlassTests.Table(0, 10);
        string[] labels = MulticlassTests.Data["y"];
        Response response = Response.Classes(labels);
        var logit = new MulticlassOptions { MulticlassMethod = MulticlassMethod.Logit };
        SameText("logit.messages", StudiesTests.Printed(() => Bart.BartMachineMulticlass(data, response, Settings, logit, Threads, verbose: true).Dispose()).Out);
        using MulticlassModel one = Bart.BartMachineMulticlass(data, response, Settings, logit, 1), four = Bart.BartMachineMulticlass(data, response, Settings, logit, 4);
        using MulticlassModel loaded = Assert.IsType<MulticlassModel>(Bart.BartMachineLoad(path));
        SameText("logit.loaded", loaded.Summary());
        foreach (MulticlassModel model in new[] { one, four })
        {
            SameText("logit.fit", model.Summary());
            Same(want, "fit.", model.FitResults().Vector);
            ConvergenceDiagnostics d = model.BartMachineConvergenceDiagnostics(data, new ConvergenceOptions { NumRows = 5 }, Threads);
            SameText("logit.convergence", d.Text);
            Same(want, "convergence.", d.Values.Vector);
        }
        foreach (MulticlassModel model in new[] { one, four, loaded })
        {
            Assert.Equal((MulticlassMethod.Logit, "logit"), (model.Method, model.SummaryValues().MulticlassMethod));
            Assert.Equal(File.ReadAllBytes(path), model.ToBytes());
            Assert.Equal(want["probabilities.mean"], Bart.ColumnMajor(model.Predict(first, Threads)));
            Assert.Equal(want["probabilities.draws"], Flat(model.BartMachineGetPosterior(first, Threads)));
            Assert.Equal(want["credible_intervals"], model.CalcCredibleIntervals(first, 0.95, Threads).Values.SelectMany(i => i.Lower.Concat(i.Upper)));
            foreach ((string prefix, CountType type) in new[] { ("importance.", CountType.Splits), ("importance_trees.", CountType.Trees) })
            {
                MulticlassImportance importance = model.InvestigateVarImportance(type);
                Assert.Equal(want[prefix + "by_forest"], Bart.ColumnMajor(importance.ByForest));
                Assert.Equal(want[prefix + "mean"], importance.Mean);
                Assert.Equal(["hi", "lo", "mid"], importance.Forests);
            }
            Assert.Equal(want["pd.draws"], Flat(model.PdPlot(data, "x1", want["pd.values"], 0.95, false, Threads).Averages));
            Same(want, "errors.", model.SummaryValues(new HeldOutData(data, labels.Reverse().ToArray()), Threads).Values.Vector);
        }
        PermutationTestResult t = MulticlassModel.CovImportanceTest(data, response, Settings, logit, ["g"], 7, Threads);
        Assert.Equal(want["test_g.fit"], (double[])[t.Fit]);
        Assert.Equal(want["test_g.permuted_fits"], t.PermutedFits);
        Assert.Equal(want["test_g.p_value"], (double[])[t.PValue]);
    }

    /// <summary>Column-major: the first index fastest.</summary>
    private static double[] Flat(double[,,] a)
    {
        (int n, int s) = (a.GetLength(0), a.GetLength(1));
        return Enumerable.Range(0, a.Length).Select(i => a[i % n, i / n % s, i / n / s]).ToArray();
    }

    [Fact]
    public void CrossValidationOfLogitIsRs()
    {
        Dictionary<string, double[]> want = Numbers("logit");
        BartData data = MulticlassTests.Table(0, MulticlassTests.Rows);
        Response response = Response.Classes(MulticlassTests.Data["y"]);
        var logit = new MulticlassOptions { MulticlassMethod = MulticlassMethod.Logit };
        var cv = new CvOptions { NumTreesCvs = [5, 10], KFolds = 3, FoldsVec = want["cv.folds"].Select(f => (int)f - 1).ToArray() };
        string said = StudiesTests.Printed(() => Bart.BartMachineMulticlassCV(data, response, Settings, logit, cv, Threads, verbose: true).Dispose()).Out;
        Assert.StartsWith(string.Join('\n', Texts["logit.cv"]), said);
        using CvFit<MulticlassModel> fit = Bart.BartMachineMulticlassCV(data, response, Settings, logit, cv, Threads);
        Assert.Equal(MulticlassMethod.Logit, fit.Model.Method);
        Assert.Equal([1, 2, 3.5], fit.CvStats.Vector("k").Distinct().Order());
        double[] mean = Bart.ColumnMajor(fit.Model.Predict(MulticlassTests.Table(0, 10), Threads));
        Same(want, "cv.", what => what switch
        {
            "folds" => fit.Folds.Select(f => f + 1.0).ToArray(),
            "mean" => mean,
            _ => fit.CvStats.Vector(what),
        });
        foreach ((string part, BartOptions bad) in new[]
        {
            ("does not support sample_k", Settings with { SampleK = true }), ("does not support num_warm_start", Settings with { NumWarmStart = 5 }),
            ("does not support dispersed_starts", Settings with { DispersedStarts = true }),
        })
        {
            Refused(part, () => Bart.BartMachineMulticlass(data, response, bad, logit, Threads));
            Refused(part, () => Bart.BartMachineMulticlassCV(data, response, bad, logit, cv, Threads));
        }
        Refused("only", () => Bart.BartMachineMulticlass(data, response, Settings, logit with { ReferenceClass = "lo" }, Threads));
        Refused("only", () => Bart.BartMachineMulticlass(data, response, Settings, logit with { ClassOrder = ["lo", "hi"] }, Threads));
    }
}
