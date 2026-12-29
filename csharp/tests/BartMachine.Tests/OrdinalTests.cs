namespace BartMachine.Tests;

/// <summary>What is done with many ordinal models, and their partial dependence, against bindings/reference/ordinal (make_ordinal_reference.R): every number exactly, as
/// cpp_tests/test_ordinal.py checks through the C interface.</summary>
[Collection(nameof(Console))]
public class OrdinalTests
{
    private static readonly string Folder = Path.Combine(Reference.Root(), "ordinal");
    private static readonly Dictionary<string, string[]> Texts = StudiesTests.TextsOf(Path.Combine(Folder, "messages.txt"));
    private static readonly BartOptions Options = new() { NumTrees = 10, NumBurnIn = 50, NumSamples = 100, NumChains = 2, Seed = 7 };
    private static readonly string[] Labels = ["low", "mid", "high"];
    private static readonly string[] Y = ExtendedTests.Numbers("y").Select(v => v <= 0.8 ? "low" : v <= 1.6 ? "mid" : "high").ToArray();

    private static ExtendedOptions PartsOf(string name) => name switch
    {
        "mixed" => new() { LinearCovariates = ["x2"], RandomIntercepts = "g" },
        "cloglog" => new() { OrdinalLink = OrdinalLink.Cloglog },
        _ => new(),
    };

    private static Dictionary<string, double[]> Expected(string name) => File.ReadLines(Path.Combine(Folder, name + ".txt")).Select(line => line.Split(' '))
        .ToDictionary(f => f[0], f => f[1..].Select(v => v == "nan" ? double.NaN : double.Parse(v, System.Globalization.CultureInfo.InvariantCulture)).ToArray());

    private static double[] Flat(double[,] m) => (from j in Enumerable.Range(0, m.GetLength(1)) from i in Enumerable.Range(0, m.GetLength(0)) select m[i, j]).ToArray();

    private static double[] Flat(double[,,] a) => (from k in Enumerable.Range(0, a.GetLength(2)) from j in Enumerable.Range(0, a.GetLength(1))
        from i in Enumerable.Range(0, a.GetLength(0)) select a[i, j, k]).ToArray();

    private static double[] FromOne(int[] folds) => folds.Select(f => f + 1.0).ToArray();

    [Theory]
    [InlineData("plain")]
    [InlineData("mixed")]
    [InlineData("cloglog")]
    public void CrossValidationIsRs(string name)
    {
        var want = Expected(name);
        foreach (int threads in new[] { 1, 2 })
        {
            OrdinalCrossValidation cv = Bart.KFoldCv(ExtendedTests.All(), Y, Labels, Options, PartsOf(name), new Grid(), 3, threads);
            Assert.Equal(want["k_fold.phat"], Flat(cv.Probabilities[0]));
            Assert.Equal(want["k_fold.y_hat"], Flat(cv.Predicted));
            Assert.Equal(want["k_fold.folds"], FromOne(cv.Folds));
            Assert.Equal(want["k_fold.confusion_matrix"], Flat(cv.ConfusionMatrix[0].Values));
            Assert.Equal(want["k_fold.misclassification_error"], cv.MisclassificationError);
            Assert.Equal(want["k_fold.ranked_probability_score"], cv.RankedProbabilityScore);
            Assert.Equal(want["k_fold.brier_score"], cv.BrierScore);
            Assert.Equal(want["k_fold.log_loss"], cv.LogLoss);
            Assert.Equal(cv.RankedProbabilityScore, cv.OosError);
            Assert.Equal(0, cv.Best);
        }
        OrdinalCrossValidation given = Bart.KFoldCv(ExtendedTests.All(), Y, Labels, Options, PartsOf(name), new Grid { NumTrees = [5, 10] },
            want["k_fold.folds"].Select(f => (int)f - 1).ToArray(), 2, lossFunction: CvLoss.Log);
        Assert.Equal(want["k_fold.phat"], Flat(given.Probabilities[1]));
        Assert.Equal(given.LogLoss, given.OosError);
    }

    private static CvOptions GridOf(string name) => new() { NumTreesCvs = [5, 10], KCvs = name == "cloglog" ? null : [1, 2], KFolds = 3 };

    [Theory]
    [InlineData("plain")]
    [InlineData("mixed")]
    [InlineData("cloglog")]
    public void TheSearchForTheSettingsIsRs(string name)
    {
        var want = Expected(name);
        BartData nine = ExtendedTests.FirstRows(9);
        var cases = new Dictionary<string, CvOptions>
        {
            ["cv"] = GridOf(name),
            ["cv_more"] = GridOf(name) with { AlphaCvs = [0.95, 0.5], NumCutsCvs = [0, 20], CvChainShare = 0.5, LossFunction = CvLoss.Log },
            ["random"] = GridOf(name) with { Search = CvSearch.Random, SearchBudget = 4 },
            ["halving"] = GridOf(name) with { Search = CvSearch.Halving, SearchBudget = 4 },
            ["bayesopt"] = GridOf(name) with { Search = CvSearch.Bayesopt, SearchBudget = 4 },
            ["cv_flags"] = GridOf(name) with { SparseCvs = [true, false], SampleKCvs = name == "cloglog" ? null : [false, true] },
        };
        foreach ((string what, CvOptions options) in cases)
        {
            using CvFit<ExtendedModel> fit = Bart.BartMachineCV(ExtendedTests.All(), Y, Labels, Options, PartsOf(name), options, 2);
            Assert.Equal(ModelKind.Ordinal, fit.Model.Kind);
            Assert.Equal(want[what + ".prediction"], fit.Model.Predict(nine, numThreads: 2).Vector("class_probs"));
            Assert.Equal(want[what + ".folds"], FromOne(fit.Folds));
            foreach (string column in new[] { "k", "num_trees", "alpha", "oos_error", "percent_diff" })
            {
                Assert.Equal(want[$"{what}.{column}"], fit.CvStats.Vector(column));
                if (fit.CvTrials != null && column != "percent_diff")
                {
                    Assert.Equal(want[$"{what}.trial_{column}"], fit.CvTrials.Vector(column));
                }
            }
            Assert.Equal(what.StartsWith("cv"), fit.CvTrials == null);
        }
        foreach (string what in new[] { "cv", "cv_random", "cv_flags" })
        {
            CvOptions options = what != "cv_random" ? cases[what]
                : GridOf(name) with { AlphaCvs = [0.95, 0.5], NumCutsCvs = [0, 20], Search = CvSearch.Random, SearchBudget = 3 };
            string said = StudiesTests.Printed(() => Bart.BartMachineCV(ExtendedTests.All(), Y, Labels, Options, PartsOf(name), options, 2, verbose: true).Dispose()).Out;
            Assert.Equal(Texts[$"{name}.{what}"], said.Split('\n').Where(l => l.StartsWith("  bartMachine CV")).ToArray());
        }
    }

    [Theory]
    [InlineData("plain")]
    [InlineData("mixed")]
    [InlineData("cloglog")]
    public void TheCovariateTestIsRs(string name)
    {
        var want = Expected(name);
        var tests = new Dictionary<string, string[]> { ["x1"] = ["x1"], ["all"] = [], ["stop"] = name == "mixed" ? ["x1"] : ["x1", "x2"] };
        if (name == "mixed")
        {
            (tests["linear"], tests["groups"]) = (["x2"], ["g"]);
        }
        foreach ((string what, string[] covariates) in tests)
        {
            foreach (int threads in new[] { 1, 2 })
            {
                PermutationTestResult test = Bart.CovImportanceTest(ExtendedTests.All(), Y, Labels, Options, PartsOf(name), covariates, what == "stop" ? 19 : 5, threads,
                    stopAlpha: what == "stop" ? 0.15 : double.NaN);
                Assert.Equal(want[$"test_{what}.fit"][0], test.Fit);
                Assert.Equal(want[$"test_{what}.permuted_fits"], test.PermutedFits);
                Assert.Equal(want[$"test_{what}.p_value"][0], test.PValue);
                using Figure figure = Plots.CovImportanceTestOrdinal(test);
                Assert.Contains("Null Samples of Ranked Probability Scores", figure.Json());
            }
        }
    }

    [Theory]
    [InlineData("plain")]
    [InlineData("mixed")]
    [InlineData("cloglog")]
    public void PartialDependenceIsRs(string name)
    {
        var want = Expected(name);
        using ExtendedModel model = Bart.BartMachineOrdinal(ExtendedTests.All(), Y, Labels, Options, PartsOf(name), 2);
        foreach ((string what, string j) in name == "mixed" ? new[] { ("pd", "x1"), ("pd_linear", "x2") } : [("pd", "x1")])
        {
            OrdinalPartialDependence pd = model.PdPlot(ExtendedTests.All(), j, want[what + ".values"], numThreads: 2);
            Assert.Equal(want[what + ".averages"], Flat(pd.Averages));
            Assert.Equal(want[what + ".latent"], Flat(pd.Latent));
            pd.Figure!.Dispose();
            Assert.Null(model.PdPlot(ExtendedTests.All(), j, [0.5], plot: false).Figure);
        }
        Assert.Throws<ArgumentException>(() => model.PdPlot(ExtendedTests.All(), "g", [0.5]));
    }

    [Theory]
    [InlineData("plain")]
    [InlineData("mixed")]
    [InlineData("cloglog")]
    public void ImportanceAndSelectionAreRs(string name)
    {
        var want = Expected(name);
        string[] features = name == "mixed" ? ["x1"] : ["x1", "x2", "g_a", "g_b", "g_c"];
        foreach (CountType type in Enum.GetValues<CountType>())
        {
            VariableImportance r = Bart.InvestigateVarImportance(ExtendedTests.All(), Y, Labels, Options, PartsOf(name), 3, 5, type, 2);
            Assert.Equal(features, r.FeatureNames);
            Assert.Equal(want[type == CountType.Splits ? "inclusion" : "inclusion_trees"], Flat(r.Inclusion));
        }
        Interactions pairs = Bart.InteractionInvestigator(ExtendedTests.All(), Y, Labels, Options, PartsOf(name), 3, 5, 2);
        Assert.Equal(want["interactions.mean"], Flat(pairs.Mean));
        Assert.Equal(want["interactions.sd"], Flat(pairs.Sd));
        VariableSelection s = Bart.VarSelectionByPermute(ExtendedTests.All(), Y, Labels, Options, PartsOf(name), 2, 19, 5, 0.05, 2);
        Assert.Equal(want["select.inclusion"], s.Inclusion);
        Assert.Equal(want["select.chosen"], new[] { s.Local, s.GlobalMax, s.GlobalSe }.SelectMany(rule => features.Select(f => rule.Contains(f) ? 1.0 : 0)).ToArray());
        VariableSelectionCv cv = Bart.VarSelectionByPermuteCv(ExtendedTests.All(), Y, Labels, Options, PartsOf(name), 3, null, 2, 19, 5, 0.05, 10, 2);
        Assert.Equal(want["selection.error_by_method"], Flat(cv.ErrorByMethod));
        Assert.Equal(want["selection.best_method"][0], (double)(int)cv.BestMethod);
        Assert.Equal(want["selection.important_vars_cv"], cv.ImportantVars.Select(f => (double)Array.IndexOf(features, f)).ToArray());
    }

    [Fact]
    public void Errors()
    {
        BartData data = ExtendedTests.All();
        Assert.Throws<ArgumentException>(() => Bart.KFoldCv(data, Y, Labels, Options, null, new Grid { Nu = [3] }, 3));
        Assert.Throws<ArgumentException>(() => Bart.KFoldCv(data, Y, ["low", "mid", "top"], Options, null, new Grid(), 3));
        Assert.Throws<ArgumentException>(() => Bart.BartMachineCV(data, Y, Labels, Options, PartsOf("cloglog"), new CvOptions { KCvs = [1, 2] }));
        Assert.Throws<ArgumentException>(() => Bart.KFoldCv(data, ExtendedTests.Numbers("y"), Options, new Grid(), 3, lossFunction: CvLoss.Rps));
        using ExtendedModel other = Bart.BartMachineExtended(data, ExtendedTests.Numbers("y"), Options, new ExtendedOptions { LinearCovariates = ["x2"] }, 2);
        Assert.Throws<InvalidOperationException>(() => other.PdPlot(data, "x1", [0.5]));
    }
}
