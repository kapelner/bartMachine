using System.Security.Cryptography;
using System.Text.RegularExpressions;

namespace BartMachine.Tests;

/// <summary>The models whose sampler does more than the trees and the causal forests against bindings/reference/extended (make_extended_reference.R): the
/// same files, numbers and texts, as cpp_tests/test_extended.py checks through the C interface.</summary>
[Collection(nameof(Console))]
public class ExtendedTests
{
    private static readonly string Folder = Path.Combine(Reference.Root(), "extended");
    private static readonly Dictionary<string, string[]> Texts = StudiesTests.TextsOf(Path.Combine(Folder, "messages.txt"));
    private static readonly BartOptions Options = new() { NumTrees = 10, NumBurnIn = 50, NumSamples = 100, NumChains = 2, Seed = 7 };
    private static readonly string[] Labels = ["low", "mid", "high"];
    private static readonly Dictionary<string, string[]> Columns = ReadColumns();
    private static readonly double[] Y = Numbers("y");
    private static readonly int N = Y.Length;

    private static Dictionary<string, string[]> ReadColumns()
    {
        string[][] lines = File.ReadAllLines(Path.Combine(Reference.Root(), "wrappers", "data.csv")).Select(l => l.Split(',')).ToArray();
        return lines[0].Select((name, j) => (name, lines[1..].Select(f => f[j]).ToArray())).ToDictionary(c => c.name, c => c.Item2);
    }

    internal static double[] Numbers(string name) => Columns[name].Select(v => double.Parse(v, System.Globalization.CultureInfo.InvariantCulture)).ToArray();

    /// <summary>The rows given; the last one in the group given, if any, which the training data may not have.</summary>
    private static BartData Table(int[] rows, string? lastGroup = null)
    {
        double[] x1 = Numbers("x1"), x2 = Numbers("x2");
        string[] g = rows.Select(i => Columns["g"][i]).ToArray();
        g[^1] = lastGroup ?? g[^1];
        return new BartData { { "x1", rows.Select(i => x1[i]) }, { "x2", rows.Select(i => x2[i]) }, { "g", g } };
    }

    internal static BartData All() => FirstRows(N);

    internal static BartData FirstRows(int n) => Table(Enumerable.Range(0, n).ToArray());

    private static BartData Extra() => new() { { "x1", new[] { 0.5 } }, { "x2", new[] { 0.5 } }, { "g", new[] { "a" } }, { "extra", new double[1] } };

    private static void SameText(string name, string text) => Assert.Equal(Texts[name],
        Regex.Replace(Regex.Replace(text, "built in [0-9.e-]+ secs on [0-9]+ cores?,", "built in <time> secs on 2 cores,"), "\n\\z", "").Split('\n'));

    private static double[] Flat(double[,] m) => (from j in Enumerable.Range(0, m.GetLength(1)) from i in Enumerable.Range(0, m.GetLength(0)) select m[i, j]).ToArray();

    internal static ExtendedModel Fit(string name, int threads, IProgress<double>? progress = null, bool verbose = false)
    {
        string[] levels = Y.Select(v => v <= 0.8 ? "low" : v <= 1.6 ? "mid" : "high").ToArray();
        ExtendedModel Of(Response response, ExtendedOptions e, ResponseTransform transform = ResponseTransform.None) =>
            Bart.BartMachineExtended(All(), response, Options with { ResponseTransform = transform }, e, threads, progress, verbose: verbose);
        ExtendedModel Ordinal(ExtendedOptions e) => Bart.BartMachineOrdinal(All(), levels, Labels, Options, e, threads, progress, verbose: verbose);
        return name switch
        {
            "mixed" => Of(Y, new() { LinearCovariates = ["x2"], RandomIntercepts = "g" }),
            "mixed_class" => Of(Response.Classes(Columns["event"]), new() { RandomIntercepts = "g" }),
            "censored" => Of(NodesTests.NumbersOf(Path.Combine(Folder, "censored_response.txt"))["log_time"], new() { Censored = Numbers("event").Select(e => e == 0).ToArray() }),
            "interval" => Of(Y, new() { LinearCovariates = ["x2"], YUpper = Y.Select((v, i) => v + (i % 3 == 0 ? 0.5 : 0)).ToArray() }),
            "ordinal" => Ordinal(new() { LinearCovariates = ["x2"] }),
            "ordinal_cloglog" => Ordinal(new() { OrdinalLink = OrdinalLink.Cloglog }),
            "heteroskedastic" => Of(Y, new() { Heteroskedastic = true, NumVarianceTrees = 5 }),
            "heteroskedastic_prior" => Of(Y, new() { Heteroskedastic = true, NumVarianceTrees = 5, VariancePriorSd = 0.5 }),
            "of_log" => Of(Numbers("time"), new(), ResponseTransform.Log),
            "of_log_mixed" => Of(Numbers("time"), new() { LinearCovariates = ["x2"], RandomIntercepts = "g", Heteroskedastic = true, NumVarianceTrees = 5 }, ResponseTransform.Log),
            _ => throw new ArgumentException(name),
        };
    }

    private static void SameDiagnostics(string name, ConvergenceDiagnostics d)
    {
        ConvergenceTests.SameValues(NodesTests.NumbersOf(Path.Combine(Folder, "convergence.txt")).Where(e => e.Key.StartsWith(name + ".", StringComparison.Ordinal))
            .ToDictionary(e => e.Key[(name.Length + 1)..], e => e.Value), d);
        Assert.Equal(string.Join('\n', StudiesTests.TextsOf(Path.Combine(Folder, "convergence_messages.txt"))[name]) + "\n", d.Text);
    }

    [Theory]
    [InlineData("mixed")]
    [InlineData("mixed_class")]
    [InlineData("censored")]
    [InlineData("interval")]
    [InlineData("ordinal")]
    [InlineData("ordinal_cloglog")]
    [InlineData("heteroskedastic")]
    [InlineData("heteroskedastic_prior")]
    [InlineData("of_log")]
    [InlineData("of_log_mixed")]
    public void TheConvergenceDiagnosticsAreOfTheWholeModel(string name)
    {
        using ExtendedModel model = Fit(name, 2);
        SameDiagnostics(name, model.BartMachineConvergenceDiagnostics(All()));
        if (name == "mixed")
        {
            SameDiagnostics("mixed_rows", model.BartMachineConvergenceDiagnostics(All(), new ConvergenceOptions
            {
                Rows = [4, 0, 59, 21, 36], RhatThreshold = 1.05, GewekeFrac1 = 0.2, GewekeFrac2 = 0.4, GewekeZThreshold = 1, MaxRowsShown = 1,
            }, 1));
            Refused("x2", () => model.BartMachineConvergenceDiagnostics(new BartData { { "x1", Numbers("x1") }, { "g", Columns["g"] } }));
        }
        if (name is "mixed" or "ordinal" or "of_log")
        {
            using ExtendedModel loaded = (ExtendedModel)Bart.FromBytes(File.ReadAllBytes(Path.Combine(Folder, name + ".bart")));
            SameDiagnostics(name + "_loaded", loaded.BartMachineConvergenceDiagnostics());
        }
    }

    [Theory]
    [InlineData("mixed", ModelKind.RandomIntercepts)]
    [InlineData("mixed_class", ModelKind.RandomIntercepts)]
    [InlineData("censored", ModelKind.Censored)]
    [InlineData("interval", ModelKind.LinearPart)]
    [InlineData("ordinal", ModelKind.Ordinal)]
    [InlineData("ordinal_cloglog", ModelKind.Ordinal)]
    [InlineData("heteroskedastic", ModelKind.Heteroskedastic)]
    [InlineData("heteroskedastic_prior", ModelKind.Heteroskedastic)]
    [InlineData("of_log", ModelKind.LogResponse)]
    [InlineData("of_log_mixed", ModelKind.LogResponse)]
    public void TheExtendedModelsAreRs(string name, ModelKind kind)
    {
        var want = NodesTests.NumbersOf(Path.Combine(Folder, name + ".txt"));
        byte[] file = File.ReadAllBytes(Path.Combine(Folder, name + ".bart"));
        var shares = new StudiesTests.Shares();
        using (ExtendedModel one = Fit(name, 1, shares))
        {
            Assert.Equal(file, one.ToBytes());
            Assert.NotEmpty(shares.All);
            Assert.All(shares.All, s => Assert.InRange(s, 0, 1));
        }
        bool mixed = name.Contains("mixed", StringComparison.Ordinal);
        BartData at = Table([0, 1, 2, 3, 4, 5, 6, 7, 8, 0], mixed ? "d" : null);
        using ExtendedModel fitted = Fit(name, 2), loaded = Assert.IsType<ExtendedModel>(Bart.FromBytes(file));
        foreach (ExtendedModel m in new[] { fitted, loaded })
        {
            Assert.Equal(file, m.ToBytes());
            Assert.Equal((kind, 100, name == "mixed_class"), (m.Kind, m.NumDraws, m.IsClassification));
            Assert.Equal(name is "censored" or "interval", m.IsCensored);
            Assert.Equal(name is "heteroskedastic" or "heteroskedastic_prior" or "of_log_mixed", m.IsHeteroskedastic);
            Assert.Equal(kind == ModelKind.LogResponse, m.IsLogResponse);
            Assert.Equal(kind == ModelKind.Ordinal ? Labels : m.IsClassification ? ["1", "0"] : [], m.Labels);
            Assert.Equal(mixed ? "g" : null, m.RandomIntercepts);
            Assert.Equal(mixed ? ["a", "b", "c"] : [], m.Groups);
            Assert.Equal(want.ContainsKey("beta") ? ["x2"] : [], m.LinearCovariates);
            NamedArrays got = m.Predict(at, 0.95, true, 2);
            foreach (string key in new[] { "mean", "lower", "upper", "draws", "prediction_lower", "prediction_upper", "sd_mean", "sd_draws", "class_probs", "class" })
            {
                Assert.Equal(want.ContainsKey(key), got.ContainsKey(key));
                if (want.TryGetValue(key, out double[]? numbers))
                {
                    Assert.Equal(numbers, got.Vector(key));
                }
            }
            Assert.False(m.Predict(at, numThreads: 1).ContainsKey("draws"));
            if (m.IsHeteroskedastic)
            {
                double[,] sd = m.BartMachineGetSdPosterior(at, 2);
                Assert.Equal(want["sd_draws"], Bart.ColumnMajor(sd));
                Assert.All(want["sd_mean"].Zip(Bart.RowMeans(sd)), pair => Assert.Equal(pair.First, pair.Second, 1e-12));
            }
            else
            {
                Assert.Contains("This model was not built with Heteroskedastic", Assert.Throws<InvalidOperationException>(() => m.BartMachineGetSdPosterior(at)).Message);
            }
            if (want.ContainsKey("beta") || want.ContainsKey("tau_sq"))
            {
                NamedArrays part = m.GetLinearPart();
                Assert.Equal(new[] { "beta", "random_intercepts", "tau_sq" }.Where(want.ContainsKey).Order(), part.Keys.Order());
                Assert.All(part.Keys, key => Assert.Equal(want[key], part.Vector(key)));
            }
            else
            {
                Refused("neither", () => m.GetLinearPart());
            }
            if (kind == ModelKind.Ordinal)
            {
                Assert.Equal(want["cutpoints"], Flat(m.GetCutpoints()));
                Assert.Equal(want["class"].Select(c => Labels[(int)c]), m.PredictClass(at, 2));
            }
            else
            {
                Refused("ordinal", () => m.GetCutpoints());
                Assert.Throws<InvalidOperationException>(() => m.PredictClass(at));
            }
            if (name == "censored")
            {
                NamedArrays aft = m.BartMachineAftSurvival(at, [0.5, 1, 2], logScale: true, keepDraws: true, numThreads: 2);
                string[] keys = want.Keys.Where(k => k.StartsWith("aft.", StringComparison.Ordinal)).ToArray();
                Assert.NotEmpty(keys);
                Assert.All(keys, k => Assert.Equal(want[k], aft.Vector(k[4..])));
            }
            else if (!m.IsCensored)
            {
                Assert.Throws<ArgumentException>(() => m.BartMachineAftSurvival(at, [1.0]));
            }
            SameText(name + (m == fitted ? ".fit" : ".loaded"), m.Summary());
            Assert.Contains(Bart.KindName(kind), m.ToString());
            using BartModel trees = m.Trees();
            Assert.Equal(3 - m.LinearCovariates.Count - (m.RandomIntercepts == null ? 0 : 1), trees.TrainingColumns.Count);
            Assert.True(trees.GetVarCountsOverChain().Cast<int>().Sum() > 0);
        }
        double[] inSample = fitted.FitResults().Vector("in_sample_mean"), again = fitted.Predict(All(), numThreads: 2).Vector("mean");
        if (kind == ModelKind.LogResponse) // that of the fit is on the scale of log(y), and the mean of y is above exp() of it
        {
            Assert.All(inSample.Zip(again), p => Assert.True(p.Second > Math.Exp(p.First)));
        }
        else
        {
            Assert.All(inSample.Zip(again), p => Assert.Equal(p.First, p.Second, 1e-11));
        }
        Assert.Empty(loaded.FitResults());
        Assert.Contains("    extra", StudiesTests.Printed(() => fitted.Predict(Extra(), verbose: true)).Error);
        Assert.Equal(("", ""), StudiesTests.Printed(() => fitted.Predict(Extra())));
        var (said, warned) = StudiesTests.Printed(() => fitted.Predict(All(), verbose: true));
        Assert.Equal("", said);
        if (name == "of_log_mixed")
        {
            Assert.Contains("The predictions of 2 of the 80 rows are posterior means that a few extreme draws rule", warned); // of two rows
        }
        else
        {
            Assert.Equal("", warned);
        }
    }

    [Fact]
    public void TheCrossValidationOfALogResponseIsRs()
    {
        var want = NodesTests.NumbersOf(Path.Combine(Folder, "of_log_cv.txt"));
        double[] time = Numbers("time");
        int[] folds = Enumerable.Range(0, N).Select(i => i % 3).ToArray();
        Assert.Equal(ResponseTransform.None, Options.ResponseTransform);
        BartOptions options = Options with { ResponseTransform = ResponseTransform.Log };
        foreach (int threads in new[] { 1, 3 })
        {
            CrossValidation cv = Bart.KFoldCv(All(), time, options, new Grid(), folds, threads);
            Assert.Equal(want["cv.y_hat"], Flat(cv.Predictions));
            Assert.Equal(want["cv.L1_err"], cv.L1Err);
            Assert.Equal(want["cv.L2_err"], cv.L2Err);
            Assert.Equal(want["cv.rmse"], cv.Rmse);
            Assert.Equal(want["cv.PseudoRsq"], cv.PseudoRsq);
        }
        var grid = new CvOptions { NumTreesCvs = [5, 10], KCvs = [2, 3], NuQCvs = [(3, 0.9)], FoldsVec = folds };
        using CvFit<ExtendedModel> tuned = Bart.BartMachineExtendedCV(All(), time, options, grid, 2);
        Assert.Equal(want["tuned.stats"], new[] { "k", "nu", "q", "num_trees", "oos_error", "alpha" }.SelectMany(tuned.CvStats.Vector));
        Assert.Equal(want["tuned.mean"], tuned.Model.Predict(Table(Enumerable.Range(0, 9).ToArray())).Vector("mean"));
        Assert.True(tuned.Model.IsLogResponse);
        Assert.Equal(folds, tuned.Folds);

        CrossValidation hetero = Bart.KFoldCv(All(), time, options, new Grid(), folds, 2, lossFunction: CvLoss.LogDensity, heteroskedastic: true, numVarianceTrees: 5);
        Assert.Equal(want["cv_hetero.y_hat"], Flat(hetero.Predictions));
        Assert.Equal(want["cv_hetero.L1_err"], hetero.L1Err);
        Assert.Equal(want["cv_hetero.L2_err"], hetero.L2Err);
        Assert.Equal(want["cv_hetero.rmse"], hetero.Rmse);
        Assert.Equal(want["cv_hetero.PseudoRsq"], hetero.PseudoRsq);
        Assert.Equal(want["cv_hetero.log_density"], hetero.LogDensity);
        Assert.Equal(want["cv_hetero.pointwise_log_density"], Flat(hetero.PointwiseLogDensity!));
        CvOptions noise = grid with { HeteroskedasticCvs = [false, true], NumVarianceTrees = 5 };
        using CvFit<ExtendedModel> best = Bart.BartMachineExtendedCV(All(), time, options, noise, 2);
        Assert.Equal(want["tuned_hetero.stats"],
            new[] { "k", "nu", "q", "num_trees", "oos_error", "alpha", "heteroskedastic" }.SelectMany(best.CvStats.Vector));
        Assert.Equal(want["tuned_hetero.mean"], best.Model.Predict(Table(Enumerable.Range(0, 9).ToArray())).Vector("mean"));
        Assert.True(best.Model.IsLogResponse);
        Assert.Equal(best.CvStats.Vector("heteroskedastic")[0] == 1, best.Model.IsHeteroskedastic);
        using CvFit<BartModel> same = Bart.BartMachineCV(All(), time, options, noise, 2);
        Assert.True(same.Model is null && same.Extended!.IsLogResponse);
    }

    [Fact]
    public void ThePriorOfTheVarianceForest()
    {
        ExtendedModel Of(double sd) => Bart.BartMachineExtended(All(), Y, Options, new() { Heteroskedastic = true, NumVarianceTrees = 5, VariancePriorSd = sd }, 2);
        Assert.Equal(1.5, new ExtendedOptions().VariancePriorSd);
        using (ExtendedModel same = Of(1.5), other = Fit("heteroskedastic_prior", 2))
        {
            Assert.Equal(File.ReadAllBytes(Path.Combine(Folder, "heteroskedastic.bart")), same.ToBytes());
            Assert.False(same.SummaryValues().Values.ContainsKey("variance_prior_sd"));
            Assert.Equal([0.5], other.SummaryValues().Values.Vector("variance_prior_sd"));
            NamedArrays values = same.SummaryValues().Values; // the numbers are checked against R's with the summaries
            Glance glance = same.Glance();
            Assert.True(double.IsNaN(values.Scalar("sigsq_mean")) && glance.Sigma is null);
            double[] sds = same.Predict(All()).Vector("sd_mean");
            Assert.Equal((sds.Min(), sds.Max()), (values.Scalar("noise_sd_min"), values.Scalar("noise_sd_max")));
            Assert.Equal((values.Scalar("noise_sd_min"), values.Scalar("noise_sd_median"), values.Scalar("noise_sd_max")), (glance.NoiseSdMin, glance.NoiseSdMedian, glance.NoiseSdMax));
            using ExtendedModel loaded = ExtendedModel.FromBytes(same.ToBytes());
            Assert.Null(loaded.Glance().NoiseSdMax);
        }
        foreach (double wrong in new[] { 0, 0.001, 11, double.NaN })
        {
            Refused("between 0.01 and 10", () => Of(wrong));
        }
        Refused("needs heteroskedastic", () => Bart.BartMachineExtended(All(), Y, Options, new() { RandomIntercepts = "g", VariancePriorSd = 0.5 }));
        Refused("needs heteroskedastic", () => Bart.KFoldCv(All(), Y, Options, new Grid(), 3, variancePriorSd: 0.5));
        Refused("needs heteroskedastic", () => Bart.BartMachineCV(All(), Y, Options, new() { VariancePriorSd = 0.5 }));
    }

    [Fact]
    public void WhatALogResponseCannotDo()
    {
        BartOptions options = Options with { ResponseTransform = ResponseTransform.Log };
        double[] time = Numbers("time");
        Refused("needs y > 0", () => Bart.BartMachineExtended(All(), time.Select((v, i) => i == 0 ? 0 : v).ToArray(), options, new()));
        Refused("for regression", () => Bart.BartMachineExtended(All(), Response.Classes(Columns["event"]), options, new()));
        Refused("does not support censored", () => Bart.BartMachineExtended(All(), time, options, new() { Censored = new bool[N] }));
        Refused("bart_machine_extended", () => Bart.BartMachine(All(), time, options));
        Refused("bart_machine_extended", () => Bart.BartMachineCV(All(), time, options));
        Refused("response_transform", () => Bart.BartMachineExtendedCV(All(), time, Options));
        Refused("response_transform", () => Bart.BartMachineExtended(All(), time, Options with { ResponseTransform = (ResponseTransform)7 }, new()));
    }

    [Theory]
    [InlineData("bcf")]
    [InlineData("bcf_given")]
    public void TheCausalForestsAreRs(string name)
    {
        var want = NodesTests.NumbersOf(Path.Combine(Folder, name + ".txt"));
        BartOptions defaults = BcfModel.DefaultOptions;
        Assert.Equal((200, 500, 1000, 50), (defaults.NumTrees, defaults.NumBurnIn, defaults.NumSamples, new BcfOptions().NumEffectTrees));
        BartOptions options = defaults with { NumTrees = 10, NumBurnIn = 50, NumSamples = 100, NumChains = 2, Seed = 7 };
        double[]? scores = name == "bcf" ? null : Numbers("x1").Select(v => 0.3 + 0.4 * v).ToArray();
        var bcfOptions = new BcfOptions { NumEffectTrees = 5, PropensityScores = scores };
        double[] z = Numbers("treatment");
        BartData nine = Table(Enumerable.Range(0, 9).ToArray());
        byte[] file;
        using (BcfModel one = Bart.BartMachineBcf(All(), z, Y, options, bcfOptions, 1))
        {
            file = one.ToBytes();
        }
        if (scores == null) // R's file is too large to keep: its MD5 sum
        {
            Assert.Equal(Texts["bcf.md5"][0], Convert.ToHexString(MD5.HashData(file)).ToLowerInvariant());
        }
        else
        {
            Assert.Equal(File.ReadAllBytes(Path.Combine(Folder, name + ".bart")), file);
        }
        using BcfModel fitted = Bart.BartMachineBcf(All(), z, Y, options, bcfOptions, 2), loaded = Assert.IsType<BcfModel>(Bart.FromBytes(file));
        foreach (BcfModel m in new[] { fitted, loaded })
        {
            Assert.Equal(file, m.ToBytes());
            Assert.Equal((ModelKind.Bcf, 100, 10, 5, scores == null), (m.Kind, m.NumDraws, m.NumTrees, m.NumEffectTrees, m.EstimatedPropensity));
            Assert.Equal(["x1", "x2", "g"], m.TrainingColumns.Select(c => c.Name));
            Assert.Equal(["a", "b", "c"], m.TrainingColumns[2].Levels);
            NamedArrays got = m.BcfEffects(nine, scores?[..9], 0.95, 2);
            foreach (string key in new[] { "ate_draws", "cate_mean", "cate_draws", "cate_lower", "cate_upper", "mu_0", "mu_1" })
            {
                Assert.Equal(want[key], got.Vector(key));
            }
            Assert.Equal(want["ate_draws_training"], m.SummaryValues().Vector("ate_draws"));
            Assert.Equal((N, z.Sum()), (m.SummaryValues().Scalar("num_units"), m.SummaryValues().Scalar("num_treated")));
            SameText(name + (m == fitted ? ".fit" : ".loaded"), m.Summary());
        }
        NamedArrays results = fitted.SummaryValues(), fit = fitted.FitResults();
        foreach (string key in want.Keys.Where(k => k.StartsWith("causal.", StringComparison.Ordinal)))
        {
            Assert.Equal(want[key], (results.ContainsKey(key[7..]) ? results : fit).Vector(key[7..]));
        }
        Assert.Equal(want["propensity"], fit.Vector("propensity"));
        IReadOnlyList<AverageEffect> effects = fitted.Tidy(); // R's estimates, column by column
        Assert.Equal(want["causal.estimates"], new Func<AverageEffect, double>[] { e => e.Estimate, e => e.StdError, e => e.ConfLow, e => e.ConfHigh }
            .SelectMany(column => effects.Select(column)));
        Assert.Equal(want["causal.num_averaged"], effects.Select(e => (double)e.N));
        IReadOnlyList<UnitEffect> units = fitted.Augment(z);
        Assert.Equal(fit.Vector("cate_mean"), units.Select(u => u.Cate));
        Assert.Equal(z.Select((t, i) => fit.Vector(t == 1 ? "mu_1" : "mu_0")[i]), units.Select(u => u.Fitted));
        Refused("fitted in this program", () => loaded.Tidy());
        Refused("training rows", () => loaded.Augment(z));
        Assert.Empty(loaded.FitResults());
        if (scores != null)
        {
            Refused("propensity scores", () => fitted.BcfEffects(nine));
            Refused("1 propensity scores", () => fitted.BcfEffects(nine, [0.5]));
        }
        double[]? half = scores == null ? null : [0.5];
        Assert.Contains("    extra", StudiesTests.Printed(() => loaded.BcfEffects(Extra(), half, verbose: true)).Error);
        Assert.Equal(("", ""), StudiesTests.Printed(() => loaded.BcfEffects(Extra(), half)));
    }

    [Fact]
    public void FilesOfEveryKind()
    {
        string path = Path.Combine(Path.GetTempPath(), Guid.NewGuid() + ".bart");
        byte[] bcf = File.ReadAllBytes(Path.Combine(Folder, "bcf_given.bart")), mixed = File.ReadAllBytes(Path.Combine(Folder, "mixed.bart"));
        try
        {
            using (ExtendedModel model = (ExtendedModel)Bart.BartMachineLoad(Path.Combine(Folder, "mixed.bart")))
            {
                model.BartMachineSave(path);
            }
            Assert.Equal(mixed, File.ReadAllBytes(path));
            using (BcfModel model = (BcfModel)Bart.BartMachineLoad(Path.Combine(Folder, "bcf_given.bart")))
            {
                model.BartMachineSave(path);
            }
            using ISavedModel any = Bart.BartMachineLoad(path);
            Assert.Equal("bcf", Bart.KindName(any.Kind));
        }
        finally
        {
            File.Delete(path);
        }
        Assert.Throws<ArgumentException>(() => ExtendedModel.FromBytes(bcf));
        Assert.Throws<ArgumentException>(() => BcfModel.FromBytes(mixed));
        Assert.Throws<ArgumentException>(() => WrapperModel.FromBytes(bcf));
        Assert.Throws<ArgumentException>(() => BartModel.FromBytes(mixed));
        Assert.Throws<ArgumentException>(() => ExtendedModel.FromBytes(mixed[..^1]));
        ExtendedModel closed = ExtendedModel.FromBytes(mixed);
        closed.Dispose();
        Assert.Throws<ObjectDisposedException>(() => closed.Summary());
        BcfModel closedToo = BcfModel.FromBytes(bcf);
        closedToo.Dispose();
        Assert.Throws<ObjectDisposedException>(() => closedToo.SummaryValues());
    }

    [Fact]
    public void RefusalsAndStopping()
    {
        void Extended(ExtendedOptions e) => Bart.BartMachineExtended(All(), Y, Options, e, 2).Dispose();
        bool[] censored = Numbers("event").Select(e => e == 0).ToArray();
        Refused("none of the parts", () => Extended(new()));
        Refused("x9", () => Extended(new() { LinearCovariates = ["x9"] }));
        Refused("numbers", () => Extended(new() { LinearCovariates = ["g"] }));
        Refused("twice", () => Extended(new() { LinearCovariates = ["x1", "x1"] }));
        Refused("factor", () => Extended(new() { RandomIntercepts = "x1" }));
        Refused("below y", () => Extended(new() { YUpper = Y.Select(v => v - 1).ToArray() }));
        Refused("at least one predictor", () => Extended(new() { LinearCovariates = ["x1", "x2"], RandomIntercepts = "g" }));
        Refused("not both", () => Extended(new() { YUpper = Y, Censored = censored }));
        Refused("1 values", () => Extended(new() { YUpper = [1.0] }));
        Refused("1 values", () => Extended(new() { Censored = [true] }));
        string[] two = Enumerable.Range(0, N).Select(i => i % 2 == 0 ? "a" : "b").ToArray();
        Refused("every level", () => Bart.BartMachineOrdinal(All(), two, ["a", "b", "c"], Options));
        Refused("not one of the labels", () => Bart.BartMachineOrdinal(All(), two, ["a", "c", "d"], Options));
        Refused("needs a regression", () => Bart.BartMachineOrdinal(All(), two, ["a", "b", "c"], Options, new() { Censored = censored }));
        double[] z = Numbers("treatment");
        Refused("both values", () => Bart.BartMachineBcf(All(), Enumerable.Repeat(1.0, N).ToArray(), Y));
        Refused("2 propensity scores", () => Bart.BartMachineBcf(All(), z, Y, null, new() { PropensityScores = [0.5, 0.5] }));
        var stop = new StudiesTests.Shares(0);
        Assert.Throws<OperationCanceledException>(() => Bart.BartMachineExtended(All(), Y, Options, new() { Heteroskedastic = true }, 2, stop, stop.Stop.Token));
        var stopToo = new StudiesTests.Shares(0);
        Assert.Throws<OperationCanceledException>(() => Bart.BartMachineBcf(All(), z, Y, null, null, 2, stopToo, stopToo.Stop.Token));
        Assert.Equal(("", ""), StudiesTests.Printed(() => Fit("mixed", 2).Dispose()));
        var stopVerbose = new StudiesTests.Shares(0);
        string estimating = string.Join('\n', StudiesTests.TextsOf(Path.Combine(Reference.Root(), "checks", "messages.txt"))["bcf"]) + "\n";
        Assert.Equal((estimating, ""), StudiesTests.Printed(() => // a stopped fit prints first too
            Assert.Throws<OperationCanceledException>(() => Bart.BartMachineBcf(All(), z, Y, null, null, 2, stopVerbose, stopVerbose.Stop.Token, verbose: true))));
        var stopQuiet = new StudiesTests.Shares(0);
        Assert.Equal(("", ""), StudiesTests.Printed(() =>
            Assert.Throws<OperationCanceledException>(() => Bart.BartMachineBcf(All(), z, Y, null, null, 2, stopQuiet, stopQuiet.Stop.Token))));
        var stopGiven = new StudiesTests.Shares(0);
        Assert.Equal(("", ""), StudiesTests.Printed(() => Assert.Throws<OperationCanceledException>(() =>
            Bart.BartMachineBcf(All(), z, Y, null, new() { PropensityScores = new double[N] }, 2, stopGiven, stopGiven.Stop.Token, verbose: true))));
        Assert.Equal(("", ""), StudiesTests.Printed(() => Bart.BartMachineCausal(All(), z, Y, Options, numThreads: 2, verbose: true).Dispose()));
    }

    /// <summary>Tidy() where flagged units are left out of the averages, against bindings/reference/checks/causal.txt</summary>
    [Fact]
    public void TheTidyEffectsWithoutFlaggedUnitsAreRs()
    {
        var want = NodesTests.NumbersOf(Path.Combine(Reference.Root(), "checks", "causal.txt"));
        var b = new BcfOptions { NumEffectTrees = 5, PropensityScores = Numbers("x1").Select(v => 0.3 + 0.4 * v).ToArray(), OverlapCut = 0.1, ExcludeFlagged = true };
        BartOptions options = BcfModel.DefaultOptions with { NumTrees = 10, NumBurnIn = 50, NumSamples = 100, NumChains = 2, Seed = 7 };
        using BcfModel model = Bart.BartMachineBcf(All(), Numbers("treatment"), Y, options, b, 2);
        foreach ((string name, double level) in new[] { ("forest", 0.95), ("forest_80", 0.8) })
        {
            IReadOnlyList<AverageEffect> t = model.Tidy(level);
            Assert.Equal(want[name + ".estimate"], t.Select(e => e.Estimate));
            Assert.Equal(want[name + ".std.error"], t.Select(e => e.StdError));
            Assert.Equal(want[name + ".conf.low"], t.Select(e => e.ConfLow));
            Assert.Equal(want[name + ".conf.high"], t.Select(e => e.ConfHigh));
            Assert.Equal(want[name + ".n"], t.Select(e => (double)e.N));
        }
    }

    [Fact]
    public void TheOtherSettingsReachTheEngine()
    {
        BartOptions small = BcfModel.DefaultOptions with { NumTrees = 5, NumBurnIn = 20, NumSamples = 40, NumChains = 1, Seed = 1 };
        var changed = new BcfOptions
        {
            NumEffectTrees = 4, EffectAlpha = 0.5, EffectBeta = 2, EffectK = 1, OverlapRule = OverlapRule.Chisq, OverlapCut = 0.5, ExcludeFlagged = true, ConfLevel = 0.5,
        };
        using BcfModel plain = Bart.BartMachineBcf(All(), Numbers("treatment"), Y, small, new BcfOptions { NumEffectTrees = 4 }, 2);
        using BcfModel half = Bart.BartMachineBcf(All(), Numbers("treatment"), Y, small, new BcfOptions { NumEffectTrees = 4, ConfLevel = 0.5 }, 2);
        Assert.Equal(plain.SummaryValues().Vector("ate_draws"), half.SummaryValues().Vector("ate_draws"));
        using BcfModel other = Bart.BartMachineBcf(All(), Numbers("treatment"), Y, small, changed, 2);
        Assert.NotEqual(plain.SummaryValues().Vector("ate_draws"), other.SummaryValues().Vector("ate_draws"));
        Assert.True(other.SummaryValues().Vector("num_flagged")[0] > 0); // the ATE is then without them, and so are its draws
        foreach (BcfModel m in new[] { plain, half, other })
        {
            Assert.Equal(m.SummaryValues().Vector("estimates"), new Func<AverageEffect, double>[] { e => e.Estimate, e => e.StdError, e => e.ConfLow, e => e.ConfHigh }
                .SelectMany(column => m.Tidy(m == plain ? 0.95 : 0.5).Select(column)));
        }
        double[,] a = plain.SummaryValues().Matrix("estimates"), b = half.SummaryValues().Matrix("estimates");
        Assert.True(b[0, 3] - b[0, 2] < a[0, 3] - a[0, 2]); // the 50% interval of the ATE is shorter
    }

    private static void Refused(string part, Action action) => Assert.Contains(part, Assert.ThrowsAny<ArgumentException>(action).Message);
}
