namespace BartMachine.Tests;

/// <summary>summarize_posterior_via against what R gives (bindings/reference/posterior_summary, make_posterior_summary_reference.R).</summary>
[Collection(nameof(Console))]
public class PosteriorSummaryTests
{
    private const string No = "is for regression: the predictions of this model are the posterior means of class probabilities";
    private static readonly string Folder = Path.Combine(Reference.Root(), "posterior_summary");
    private static readonly Dictionary<string, double[]> Want = new(NodesTests.NumbersOf(Path.Combine(Folder, "numbers.txt")));
    private static readonly string[] Warnings = File.ReadAllLines(Path.Combine(Folder, "warnings.txt"));
    private static readonly double[] Y = ExtendedTests.Numbers("y"), Time = ExtendedTests.Numbers("time");

    private static string Name(SummarizePosteriorVia via) => via.ToString().ToLowerInvariant();

    private static double[] Reversed(double[] v) => v.AsEnumerable().Reverse().ToArray();

    private static double[] Flat(double[,] m) => (from j in Enumerable.Range(0, m.GetLength(1)) from i in Enumerable.Range(0, m.GetLength(0)) select m[i, j]).ToArray();

    private static T Load<T>(params string[] file) => Assert.IsType<T>(Bart.FromBytes(File.ReadAllBytes(Path.Combine([Reference.Root(), .. file]))));

    [Fact]
    public void APlainModel()
    {
        var r = new Reference("regression");
        using BartModel m = Load<BartModel>("regression", "model.bart");
        foreach (SummarizePosteriorVia via in Enum.GetValues<SummarizePosteriorVia>())
        {
            string of = Name(via);
            Assert.Equal(Want["regression." + of], m.Predict(r.Data, 2, summarizePosteriorVia: via));
            TestPredictions test = m.BartPredictForTestData(r.Data, Reversed(r.Column("data.csv", "y")), 2, summarizePosteriorVia: via);
            RegressionErrors e = test.RegressionErrors!;
            Assert.Equal((Want[$"test.{of}.L1_err"][0], Want[$"test.{of}.L2_err"][0], Want[$"test.{of}.rmse"][0]), (e.L1, e.L2, e.Rmse));
        }
    }

    [Theory]
    [InlineData("upper", "quantile/upper.bart")]
    [InlineData("heteroskedastic", "extended/heteroskedastic.bart")]
    [InlineData("of_log", "extended/of_log.bart")]
    [InlineData("unreliable", "posterior_summary/unreliable.bart")]
    public void ModelsWithAdditions(string name, string file)
    {
        using ExtendedModel m = Load<ExtendedModel>(file.Split('/'));
        foreach (SummarizePosteriorVia via in Enum.GetValues<SummarizePosteriorVia>())
        {
            NamedArrays? p = null;
            string said = StudiesTests.Printed(() => p = m.Predict(ExtendedTests.All(), verbose: true, summarizePosteriorVia: via)).Error;
            bool bad = name == "unreliable" && via == SummarizePosteriorVia.Mean;
            Assert.Equal(bad ? $"Warning: {Warnings[0]}\n" : "", said);
            Assert.Equal(Want[$"{name}.{Name(via)}"], p!.Vector("y_hat"));
            Assert.Equal(Want[name + ".mean"], p.Vector("mean"));
            if (bad)
            {
                Assert.Equal(Want["unreliable_means"], p.Vector("unreliable_means"));
            }
            if (name == "upper")
            {
                string of = $"test_upper.{Name(via)}.";
                Assert.Equal(new QuantileErrors(Want[of + "check_loss"][0], Want[of + "PseudoR1"][0], Want[of + "share_below"][0]),
                    m.BartPredictForTestData(ExtendedTests.All(), Reversed(Y), summarizePosteriorVia: via).Errors);
            }
        }
        if (m.IsLogResponse)
        {
            HeldOutData test = new(ExtendedTests.All(), Time);
            string warning = name == "unreliable" ? $"Warning: {Warnings[0]}\n" : "";
            SummaryValues? s = null;
            Assert.Equal(warning, StudiesTests.Printed(() => s = m.SummaryValues(test, verbose: true)).Error);
            Assert.Equal(name == "unreliable" ? Want["unreliable_means"][0] : 0, s!.Values.Scalar("unreliable_means"));
            Assert.Equal(warning, StudiesTests.Printed(() => m.Summary(test, verbose: true)).Error);
            Assert.Equal("", StudiesTests.Printed(() => m.Summary(test)).Error);
        }
    }

    [Fact]
    public void CrossValidation()
    {
        int[] folds = Enumerable.Range(0, Y.Length).Select(i => i % 3).ToArray();
        var options = new BartOptions { NumTrees = 10, NumBurnIn = 50, NumSamples = 100, NumChains = 2, Seed = 7 };
        BartOptions ofLog = options with { ResponseTransform = ResponseTransform.Log };
        foreach ((string name, double[] y, BartOptions o, bool noise, double? sd) in new[] { ("cv", Y, options, false, (double?)null), ("cv_hetero", Y, options, true, null),
            ("cv_log", Time, ofLog, false, null), ("cv_unreliable", Time, ofLog, true, 10) })
        {
            foreach (SummarizePosteriorVia via in Enum.GetValues<SummarizePosteriorVia>())
            {
                CrossValidation? cv = null;
                string said = StudiesTests.Printed(() => cv = Bart.KFoldCv(ExtendedTests.All(), y, o, new Grid(), folds, 2, heteroskedastic: noise, numVarianceTrees: noise ? 5 : null,
                    variancePriorSd: sd, summarizePosteriorVia: via, verbose: true)).Error;
                Assert.Equal(name == "cv_unreliable" && via == SummarizePosteriorVia.Mean ? $"Warning: {Warnings[1]}\n" : "", said);
                string of = $"{name}.{Name(via)}.";
                Assert.Equal(Want[of + "y_hat"], Flat(cv!.Predictions));
                Assert.Equal(Want[of + "L1_err"], cv.L1Err);
                Assert.Equal(Want[of + "L2_err"], cv.L2Err);
                Assert.Equal(Want[of + "rmse"], cv.Rmse);
                Assert.Equal(Want[of + "PseudoRsq"], cv.PseudoRsq);
            }
        }
        Response classes = Response.Classes(Y.Select((_, i) => i % 2 == 0 ? "a" : "b").ToArray());
        Assert.Contains(No, Assert.ThrowsAny<ArgumentException>(() => Bart.KFoldCv(ExtendedTests.All(), classes, options, new Grid(), 3, summarizePosteriorVia: SummarizePosteriorVia.Median)).Message);
        using ExtendedModel ordinal = Load<ExtendedModel>("extended", "ordinal.bart");
        Assert.Contains(No, Assert.ThrowsAny<ArgumentException>(() => ordinal.Predict(ExtendedTests.All(), summarizePosteriorVia: SummarizePosteriorVia.Mode)).Message);
    }
}
