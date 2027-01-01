using System.Text.RegularExpressions;

namespace BartMachine.Tests;

/// <summary>The models of a quantile against bindings/reference/quantile (what R gives: make_quantile_reference.R): the same files, numbers and texts, fitted and
/// loaded.</summary>
public class QuantileTests
{
    private static readonly string Folder = Path.Combine(Reference.Root(), "quantile");
    private static readonly Dictionary<string, string[]> Texts = StudiesTests.TextsOf(Path.Combine(Folder, "messages.txt"));
    private static readonly BartOptions Options = new() { NumTrees = 10, NumBurnIn = 50, NumSamples = 100, NumChains = 2, Seed = 7 };
    private static readonly double[] Y = ExtendedTests.Numbers("y");

    private static double[] Flat(double[,] m) => (from j in Enumerable.Range(0, m.GetLength(1)) from i in Enumerable.Range(0, m.GetLength(0)) select m[i, j]).ToArray();

    private static void Refused(string part, Action action) => Assert.Contains(part, Assert.ThrowsAny<ArgumentException>(action).Message);

    /// <summary>The first 9 rows, and one like the first, of a group that the training data did not have if last is one.</summary>
    private static BartData NewRows(string last)
    {
        int[] rows = [0, 1, 2, 3, 4, 5, 6, 7, 8, 0];
        string[] groups = File.ReadAllLines(Path.Combine(Reference.Root(), "wrappers", "data.csv")).Select(l => l.Split(',')).ToArray() is { } lines
            ? rows.Select(i => lines[i + 1][Array.IndexOf(lines[0], "g")]).ToArray() : [];
        groups[^1] = last == "" ? groups[^1] : last;
        return new BartData { { "x1", rows.Select(i => ExtendedTests.Numbers("x1")[i]) }, { "x2", rows.Select(i => ExtendedTests.Numbers("x2")[i]) }, { "g", groups } };
    }

    [Theory]
    [InlineData("upper", 0.8, null)]
    [InlineData("upper_k2", 0.8, 2.0)]
    [InlineData("mixed", 0.3, null)]
    public void TheModelsAreRs(string name, double quantile, double? k)
    {
        var want = NodesTests.NumbersOf(Path.Combine(Folder, name + ".txt"));
        byte[] file = File.ReadAllBytes(Path.Combine(Folder, name + ".bart"));
        BartOptions options = Options with { Quantile = quantile, K = k };
        ExtendedOptions parts = name == "mixed" ? new() { LinearCovariates = ["x2"], RandomIntercepts = "g" } : new();
        BartData all = ExtendedTests.All();
        using ExtendedModel one = Bart.BartMachineExtended(all, Y, options, parts, 1), fitted = Bart.BartMachineExtended(all, Y, options, parts, 2);
        using ExtendedModel loaded = Assert.IsType<ExtendedModel>(Bart.FromBytes(file));
        Assert.Equal(file, one.ToBytes());
        foreach (ExtendedModel m in new[] { fitted, loaded })
        {
            string state = m == fitted ? "fit" : "loaded";
            Assert.Equal(file, m.ToBytes());
            Assert.Equal((ModelKind.Quantile, quantile), (m.Kind, m.Quantile!.Value));
            NamedArrays p = m.Predict(NewRows(name == "mixed" ? "d" : ""), keepDraws: true, numThreads: 2);
            Assert.Equal(["draws", "lower", "mean", "upper", "y_hat"], p.Keys.Order());
            Assert.All(p.Keys, key => Assert.Equal(want[key == "y_hat" ? "mean" : key], p[key].Values));
            if (name == "mixed")
            {
                NamedArrays part = m.GetLinearPart();
                Assert.All(part.Keys, key => Assert.Equal(want[key], part[key].Values));
            }
            Assert.Equal(Texts[$"{name}.{state}"], Regex.Replace(Regex.Replace(m.Summary(), "built in [0-9.e-]+ secs on [0-9]+ cores?,", "built in <time> secs on 2 cores,"), "\n\\z", "").Split('\n'));
            QuantileTestPredictions test = m.BartPredictForTestData(all, Y.AsEnumerable().Reverse().ToArray(), 2);
            Assert.Equal(want["test.y_hat"], test.YHat);
            Assert.Equal(want["test.e"], test.E);
            Assert.Equal(new QuantileErrors(want["test.check_loss"][0], want["test.PseudoR1"][0], want["test.share_below"][0]), test.Errors);
            NamedArrays values = m.SummaryValues().Values;
            Glance glance = m.Glance();
            string[] inSample = state == "fit" ? ["check_loss", "PseudoR1", "share_below", "rhat", "sig_sq_est"] : [];
            Assert.All(["quantile", "prior_k", "sigsq_mean", .. inSample], key => Assert.Equal(want["summary." + key], values[key].Values));
            Assert.False(values.ContainsKey("rmse"));
            Assert.Equal((null, null, null, quantile), (glance.Sigma, glance.Rmse, glance.RSquared, glance.Quantile!.Value));
            Assert.Equal(state == "fit" ? want["glance.check_loss"][0] : null, glance.CheckLoss);
            Assert.Equal(state == "fit" ? want["glance.pseudo.r1"][0] : null, glance.PseudoR1);
            string no = FormattableString.Invariant($"does not support quantile models (this one was built with quantile = {quantile})");
            using BartModel trees = m.Trees();
            Assert.Equal(want["sigsqs"], trees.GetSigsqs());
            Refused(no, () => trees.CalcPredictionIntervals(all));
            Refused(no, () => m.CheckAssumptionErrorNormality(false));
            Refused(no, () => m.Summary(new HeldOutData(all, Y)));
        }
        Assert.Equal(want["summary.check_loss"], fitted.FitResults().Vector("check_loss"));
    }

    [Fact]
    public void TheCrossValidationGivesTheCheckLoss()
    {
        var want = NodesTests.NumbersOf(Path.Combine(Folder, "cv.txt"));
        int[] folds = Enumerable.Range(0, Y.Length).Select(i => i % 3).ToArray();
        foreach ((string name, double? k) in new (string, double?)[] { ("upper", null), ("upper_k2", 2) })
        {
            CrossValidation cv = Bart.KFoldCv(ExtendedTests.All(), Y, Options with { Quantile = 0.8, K = k }, new Grid(), folds, 2);
            Assert.Equal(want[name + ".y_hat"], Flat(cv.Predictions));
            Assert.Equal([new QuantileErrors(want[name + ".check_loss"][0], want[name + ".PseudoR1"][0], want[name + ".share_below"][0])], cv.QuantileErrors!);
            Assert.Equal(want[name + ".check_loss"], cv.OosError);
            Assert.Null(cv.Rmse);
        }
    }

    [Fact]
    public void TheDefaultOfKIsFiveWithAQuantileOnly()
    {
        byte[] FileOf(BartOptions options)
        {
            using ExtendedModel m = Bart.BartMachineExtended(ExtendedTests.All(), Y, options, new(), 2);
            return m.ToBytes();
        }
        byte[] PlainOf(BartOptions options)
        {
            using BartModel m = Bart.BartMachine(ExtendedTests.All(), Y, options, 2);
            return m.ToBytes();
        }
        BartOptions upper = Options with { Quantile = 0.8 };
        Assert.Equal(FileOf(upper with { K = 5 }), FileOf(upper));
        Assert.NotEqual(FileOf(upper with { K = 2 }), FileOf(upper));
        Assert.Equal(PlainOf(Options with { K = 2 }), PlainOf(Options));
    }

    [Fact]
    public void WhatAQuantileModelCannotDoIsRefused()
    {
        BartData all = ExtendedTests.All();
        BartOptions half = Options with { Quantile = 0.5 };
        foreach (double bad in new[] { 0, 1, -0.1, 1.1 })
        {
            Refused("strictly between 0 and 1", () => Bart.BartMachineExtended(all, Y, Options with { Quantile = bad }, new()));
        }
        Refused("strictly between 0 and 1", () => _ = Options with { Quantile = double.NaN });
        Refused("k must be positive", () => Bart.BartMachineExtended(all, Y, half with { K = 0 }, new()));
        Refused("censored", () => Bart.BartMachineExtended(all, Y, half, new() { Censored = new bool[Y.Length] }));
        Refused("heteroskedastic", () => Bart.BartMachineExtended(all, Y, half, new() { Heteroskedastic = true }));
        Refused("exp() of the predictions", () => Bart.BartMachineExtended(all, Y, half with { ResponseTransform = ResponseTransform.Log }, new()));
        Refused("num_warm_start", () => Bart.BartMachineExtended(all, Y, half with { NumWarmStart = 2 }, new()));
        Refused("must be numeric", () => Bart.BartMachineExtended(all, Response.Classes(Y.Select(v => v > 1 ? "a" : "b").ToArray()), half, new()));
        Refused("bart_machine_extended", () => Bart.BartMachine(all, Y, half));
        Refused("check loss", () => Bart.BartMachineCV(all, Y, half));
        using ExtendedModel plain = Bart.BartMachineExtended(all, Y, Options, new() { LinearCovariates = ["x2"] }, 2);
        Assert.Null(plain.Quantile);
        Assert.Contains("for quantile models", Assert.Throws<InvalidOperationException>(() => plain.BartPredictForTestData(all, Y)).Message);
    }
}
