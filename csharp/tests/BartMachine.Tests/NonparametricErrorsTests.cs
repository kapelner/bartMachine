using System.Text.RegularExpressions;

namespace BartMachine.Tests;

/// <summary>Models with nonparametric errors against bindings/reference/dpm (make_dpm_reference.R): the same files, numbers and texts.</summary>
public class NonparametricErrorsTests
{
    private static readonly string Folder = Path.Combine(Reference.Root(), "dpm");
    private static readonly Dictionary<string, string[]> Texts = StudiesTests.TextsOf(Path.Combine(Folder, "messages.txt"));
    private static readonly BartOptions Options = new() { NumTrees = 10, NumBurnIn = 50, NumSamples = 100, NumChains = 2, Seed = 7, NonparametricErrors = true };
    private static readonly double[] Y = ExtendedTests.Numbers("y");

    /// <summary>The first rows; x2 is missing in every seventh row, if asked for.</summary>
    private static BartData Table(int rows, bool missing) => new()
    {
        { "x1", ExtendedTests.Numbers("x1")[..rows] },
        { "x2", ExtendedTests.Numbers("x2")[..rows].Select((v, i) => missing && i % 7 == 2 ? double.NaN : v) },
        { "g", File.ReadAllLines(Path.Combine(Reference.Root(), "wrappers", "data.csv")).Skip(1).Take(rows).Select(GroupOf).ToArray() },
    };

    private static string GroupOf(string line) => line.Split(',').First(field => field is "a" or "b" or "c");

    private static ExtendedModel Fit(string name, int threads)
    {
        (BartOptions options, ExtendedOptions parts) = name switch
        {
            "linear" => (Options with { ErrorPrior = new() { Nu = 5, Q = 0.9, MeanScale = 5, Concentration = 0.7 } }, new ExtendedOptions { LinearCovariates = ["x2"] }),
            "missing" => (Options with { UseMissingData = true, ErrorPrior = new() { MaxClusters = 20, Power = 0 } }, new()),
            "mean" => (Options with { VarianceEstimate = VarianceEstimate.Variance }, new()),
            _ => (Options, new()),
        };
        return Bart.BartMachineExtended(Table(Y.Length, name == "missing"), Y, options, parts, threads);
    }

    private static void SameText(string name, string text) =>
        Assert.Equal(string.Join('\n', Texts[name]).TrimEnd('\n'), Regex.Replace(text, "built in [0-9.e-]+ secs on [0-9]+ cores?,", "built in <time> secs on 2 cores,").TrimEnd('\n'));

    [Theory]
    [InlineData("plain")]
    [InlineData("linear")]
    [InlineData("missing")]
    [InlineData("mean")]
    public void TheModelsAreRs(string name)
    {
        var want = NodesTests.NumbersOf(Path.Combine(Folder, name + ".txt"));
        byte[] file = File.ReadAllBytes(Path.Combine(Folder, name + ".bart"));
        using (ExtendedModel one = Fit(name, 1))
        {
            Assert.Equal(file, one.ToBytes());
        }
        BartData all = Table(Y.Length, name == "missing"), rows = Table(9, name == "missing");
        var test = new HeldOutData(all, Y.AsEnumerable().Reverse().ToArray());
        using ExtendedModel fitted = Fit(name, 2), loaded = Assert.IsType<ExtendedModel>(Bart.FromBytes(file));
        foreach (ExtendedModel m in new[] { fitted, loaded })
        {
            Assert.Equal(file, m.ToBytes());
            Assert.Equal((ModelKind.NonparametricErrors, true, false), (m.Kind, m.HasNonparametricErrors, m.IsHeteroskedastic));
            NamedArrays got = m.Predict(rows, 0.95, true, 2);
            Assert.All(new[] { "mean", "lower", "upper", "draws", "prediction_lower", "prediction_upper" }, key => Assert.Equal(want[key], got.Vector(key)));
            got = m.Predict(rows, 0.8);
            Assert.Equal(want["prediction_80_lower"], got.Vector("prediction_lower"));
            Assert.Equal(want["prediction_80_upper"], got.Vector("prediction_upper"));
            NamedArrays density = m.GetErrorDensity();
            Assert.Equal(new[] { "grid", "density", "intervals", "density_posterior_samples", "num_clusters", "concentration" }.Order(), density.Keys.Order());
            Assert.Equal((201, 100), (density.Matrix("density_posterior_samples").GetLength(0), density.Matrix("density_posterior_samples").GetLength(1)));
            Assert.All(new[] { "grid", "density", "intervals", "num_clusters", "concentration" }, key => Assert.Equal(want["density." + key], density.Vector(key)));
            density = m.GetErrorDensity([-1, -0.5, 0, 0.5, 1], 0.8, 1);
            Assert.All(new[] { "density", "intervals", "density_posterior_samples" }, key => Assert.Equal(want["density_at." + key], density.Vector(key)));
            if (want.TryGetValue("beta", out double[]? beta))
            {
                Assert.Equal(beta, m.GetLinearPart().Vector("beta"));
            }
            using BartModel trees = m.Trees();
            Assert.Equal(want["sigsqs"], trees.GetSigsqs());
            SameText(name + (m == fitted ? ".fit" : ".loaded"), m.Summary());
            NamedArrays errors = m.SummaryValues(test).Values;
            Assert.All(new[] { "held_out_n", "held_out_rmse", "held_out_coverage" }, key => Assert.Equal(want["errors." + key], errors.Vector(key)));
        }
        if (name == "plain")
        {
            SameText("plain.held_out", fitted.Summary(test));
        }
        NamedArrays values = fitted.SummaryValues().Values;
        Assert.False(values.ContainsKey("normality_p_val"));
        Assert.All(new[] { "sigsq_mean", "num_clusters_mean", "rmse", "rhat" }, key => Assert.Equal(want["summary." + key], values.Vector(key)));
        Assert.Equal(want["summary.zero_mean_p_val"][0], values.Vector("zero_mean_p_val")[0], 1e-9);  // R's own t-test
        SameText(name + ".convergence", fitted.BartMachineConvergenceDiagnostics(all).Text);
        Refused("does not assume normal errors", () => fitted.CheckAssumptionErrorNormality(plot: false));
    }

    private static void Refused(string part, Action action) => Assert.Contains(part, Assert.ThrowsAny<ArgumentException>(action).Message);

    [Fact]
    public void TheOptions()
    {
        Assert.False(new BartOptions().NonparametricErrors);
        Assert.Equal(new ErrorPrior(), new BartOptions().ErrorPrior);
        var prior = new ErrorPrior { Nu = 3, Q = 0.9, MeanScale = 5, MaxClusters = 20, Power = 1, Concentration = 0.5 };
        Assert.Equal(prior, (Options with { ErrorPrior = prior }).ErrorPrior);
    }

    [Fact]
    public void WhatIsRefused()
    {
        BartData data = Table(Y.Length, false);
        void Refuses(string part, BartOptions options, ExtendedOptions? parts = null, Response? response = null) =>
            Refused(part, () => Bart.BartMachineExtended(data, response ?? Y, options, parts ?? new(), 2));
        Refuses("heteroskedastic", Options, new() { Heteroskedastic = true });
        Refuses("random_intercepts", Options, new() { RandomIntercepts = "g" });
        Refuses("censored", Options, new() { YUpper = Y });
        Refuses("response_transform", Options with { ResponseTransform = ResponseTransform.Log }, response: Y.Select(Math.Exp).ToArray());
        Refuses("num_warm_start", Options with { NumWarmStart = 2 });
        Refuses("numeric response", Options, response: Response.Classes(Y.Select(v => v > 1 ? "a" : "b").ToArray()));
        Refuses("above 2", Options with { ErrorPrior = new() { Nu = 2 } });
        Refused("finite", () => _ = Options with { ErrorPrior = new() { Q = double.NaN } });
        Refused("only used with", () => Bart.BartMachine(data, Y, Options with { NonparametricErrors = false, ErrorPrior = new() { Nu = 5 } }));
        Refused("nonparametric_errors", () => Bart.BartMachine(data, Y, Options));
        Refused("nonparametric_errors", () => Bart.KFoldCv(data, Y, Options, new Grid(), 3));
        using var other = (ExtendedModel)Bart.FromBytes(File.ReadAllBytes(Path.Combine(Reference.Root(), "extended", "heteroskedastic.bart")));
        using var model = (ExtendedModel)Bart.FromBytes(File.ReadAllBytes(Path.Combine(Folder, "plain.bart")));
        Assert.False(other.HasNonparametricErrors);
        Refused("not built with nonparametric_errors", () => other.GetErrorDensity());
        Refused("grid", () => model.GetErrorDensity([]));
        Refused("conf_level", () => model.GetErrorDensity(confLevel: 1));
    }
}
