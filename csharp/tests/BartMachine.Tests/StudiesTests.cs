using System.Globalization;
using System.Text.RegularExpressions;

namespace BartMachine.Tests;

/// <summary>The tests that read what is printed: no others run meanwhile, as the console belongs to the process.</summary>
[CollectionDefinition(nameof(Console), DisableParallelization = true)]
public class ConsoleCollection;

/// <summary>Messages, cross-validation, the search for the settings, counts of trees, split probabilities and the multiclass diagnostics against
/// bindings/reference/studies (make_studies_reference.R), as cpp_tests/test_studies.py checks through the C interface.</summary>
[Collection(nameof(Console))]
public class StudiesTests
{
    private const int Threads = 2;
    private static readonly string Folder = Path.Combine(Reference.Root(), "studies");
    private static readonly Dictionary<string, string[]> Texts = TextsOf(Path.Combine(Folder, "messages.txt"));

    /// <summary>The lines after every "== name" of a file of texts.</summary>
    internal static Dictionary<string, string[]> TextsOf(string file)
    {
        var texts = new Dictionary<string, List<string>>();
        List<string> lines = [];
        foreach (string line in File.ReadAllLines(file))
        {
            if (line.StartsWith("== ", StringComparison.Ordinal))
            {
                texts[line[3..]] = lines = [];
            }
            else
            {
                lines.Add(line);
            }
        }
        return texts.ToDictionary(t => t.Key, t => t.Value.ToArray());
    }

    /// <summary>The numbers of one file, and which of them were not compared yet.</summary>
    private sealed class Expected(string kind)
    {
        public Dictionary<string, double[]> Numbers { get; } = Read(Path.Combine(Folder, kind + ".txt"));

        public HashSet<string> Left { get; } = [.. Read(Path.Combine(Folder, kind + ".txt")).Keys];

        // an empty array is a name alone
        private static Dictionary<string, double[]> Read(string file) => File.ReadAllLines(file)
            .Select(l => l.Split(' ', StringSplitOptions.RemoveEmptyEntries))
            .ToDictionary(f => f[0], f => f.Skip(1).Select(v => v == "nan" ? double.NaN : double.Parse(v, CultureInfo.InvariantCulture)).ToArray());

        public void Same(string name, IEnumerable<double> values)
        {
            Assert.True(Numbers.ContainsKey(name), name);
            Assert.Equal(Numbers[name], values.ToArray());
            Left.Remove(name);
        }

        /// <summary>Every number whose name starts with the prefix.</summary>
        public void All(string prefix, Func<string, IEnumerable<double>> values)
        {
            string[] names = Numbers.Keys.Where(n => n.StartsWith(prefix, StringComparison.Ordinal)).ToArray();
            Assert.NotEmpty(names);
            foreach (string name in names)
            {
                Same(name, values(name[prefix.Length..]));
            }
        }
    }

    private static void SameText(string name, string text) => Assert.Equal(Texts[name], Regex.Replace(text, "^Warning: ", "").TrimEnd('\n').Split('\n'));

    /// <summary>What the action prints to the standard output and to the standard error.</summary>
    internal static (string Out, string Error) Printed(Action action)
    {
        (TextWriter output, TextWriter error) = (Console.Out, Console.Error);
        using StringWriter toOut = new() { NewLine = "\n" }, toError = new() { NewLine = "\n" };
        Console.SetOut(toOut);
        Console.SetError(toError);
        try
        {
            action();
        }
        finally
        {
            Console.SetOut(output);
            Console.SetError(error);
        }
        return (toOut.ToString(), toError.ToString());
    }

    private static void Refused(string part, Action action) => Assert.Contains(part, Assert.ThrowsAny<ArgumentException>(action).Message);

    private static double[] Flat<T>(T[,] m, Func<T, double> number) =>
        (from j in Enumerable.Range(0, m.GetLength(1)) from i in Enumerable.Range(0, m.GetLength(0)) select number(m[i, j])).ToArray();

    private static double[] Flat(double[,] m) => Flat(m, v => v);

    private static IEnumerable<double> FromOne(int[] folds) => folds.Select(f => f + 1.0);

    private static BartData First(Reference r, int n) => new()
    {
        { "x1", r.Column("data.csv", "x1")[..n] }, { "x2", r.Column("data.csv", "x2")[..n] }, { "group", r.Factor("group")[..n] },
    };

    private static IEnumerable<double> KFold(CrossValidation cv, string name) => name switch
    {
        "y_hat" => Flat(cv.Predictions),
        "folds" => FromOne(cv.Folds),
        "L1_err" => cv.L1Err!,
        "L2_err" => cv.L2Err!,
        "rmse" => cv.Rmse!,
        "PseudoRsq" => cv.PseudoRsq!,
        "confusion_matrix" => Flat(cv.ConfusionMatrix![0].Values),
        "misclassification_error" => cv.MisclassificationError!,
        "brier_score" => cv.BrierScore!,
        "log_loss" => cv.LogLoss!,
        "log_density" => cv.LogDensity!,
        "pointwise_log_density" => Flat(cv.PointwiseLogDensity!),
        _ => throw new ArgumentException(name),
    };

    private static IEnumerable<double> OfFit<T>(CvFit<T> fit, double[] prediction, string name) where T : ISavedModel => name switch
    {
        "prediction" => prediction,
        "folds" => FromOne(fit.Folds),
        _ => name.StartsWith("trial_", StringComparison.Ordinal) ? fit.CvTrials!.Vector(name[6..]) : fit.CvStats.Vector(name),
    };

    private static CvOptions Grid(bool regression) =>
        new() { NumTreesCvs = [5, 10], KCvs = [2, 3], NuQCvs = regression ? [(3, 0.9), (10, 0.75)] : null, KFolds = 3 };

    private static CvOptions More(bool regression) => Grid(regression) with { AlphaCvs = [0.95, 0.5], NumCutsCvs = [0, 20] };

    /// <summary>The cross-validations by the log density and of heteroskedastic models, whose chosen model is of one of two kinds.</summary>
    private static void NoiseCases(Reference r, BartData first, Expected expected)
    {
        CvOptions noise = Grid(true) with { HeteroskedasticCvs = [false, true], NumVarianceTrees = 5 };
        var cases = new Dictionary<string, CvOptions>
        {
            ["cv_density"] = Grid(true) with { LossFunction = CvLoss.LogDensity },
            ["density_bayesopt"] = Grid(true) with { LossFunction = CvLoss.LogDensity, Search = CvSearch.Bayesopt, SearchBudget = 6 },
            ["cv_hetero"] = noise,
            ["hetero_random"] = noise with { Search = CvSearch.Random, SearchBudget = 2, LossFunction = CvLoss.Rmse },
            ["cv_hetero_prior"] = noise with { VariancePriorSd = 0.5 },
            ["cv_all_hetero"] = Grid(true) with { Heteroskedastic = true, NumVarianceTrees = 5 },
        };
        foreach (var (name, options) in cases)
        {
            using CvFit<BartModel> fit = Bart.BartMachineCV(r.Data, r.Response, r.Options, options, Threads);
            bool heteroskedastic = name == "cv_all_hetero" || (fit.CvStats.ContainsKey("heteroskedastic") && fit.CvStats.Vector("heteroskedastic")[0] == 1);
            Assert.Equal(heteroskedastic, fit.Model is null);
            Assert.Equal(!heteroskedastic, fit.Extended is null);
            double[] prediction = heteroskedastic ? fit.Extended!.Predict(first).Vector("mean") : fit.Model!.Predict(first, Threads);
            expected.All(name + ".", n => OfFit(fit, prediction, n));
            using CvFit<ISavedModel> either = Bart.BartMachineClassesCV(r.Data, r.Response, r.Options, options, Threads);
            Assert.Equal(heteroskedastic, either.Model is ExtendedModel);
            Assert.Null(either.Extended);
        }
        using CvFit<ExtendedModel> all = Bart.BartMachineExtendedCV(r.Data, r.Response, r.Options, cases["cv_all_hetero"], Threads);
        Assert.Equal(expected.Numbers["cv_all_hetero.prediction"], all.Model.Predict(first).Vector("mean"));
        Refused("plain one", () => Bart.BartMachineExtendedCV(r.Data, r.Response, r.Options, noise, Threads));
    }

    [Theory]
    [InlineData("regression")]
    [InlineData("classification")]
    public void TheStudiesAreRs(string kind)
    {
        var r = new Reference(kind);
        var expected = new Expected(kind);
        bool regression = kind == "regression";
        BartData first = First(r, 9);
        var one = new Grid { K = [2] };

        foreach (int threads in new[] { 1, 3 })
        {
            CrossValidation cv = Bart.KFoldCv(r.Data, r.Response, r.Options, one, 5, threads);
            expected.All("k_fold.", name => KFold(cv, name));
            Assert.Equal(0, cv.Best);
            Assert.Equal(regression ? cv.Rmse : cv.BrierScore, cv.OosError);
            Assert.Same(cv.OosError, cv.Errors);
            Assert.Equal(regression, cv.ConfusionMatrix == null);
            Assert.Equal(!regression, cv.L1Err == null && cv.Rmse == null);
        }
        CrossValidation oneChain = Bart.KFoldCv(r.Data, r.Response, r.Options with { NumChains = 0 }, one, 5, Threads);
        expected.All("k_fold_one_chain.", name => KFold(oneChain, name));
        CrossValidation given = Bart.KFoldCv(r.Data, r.Response, r.Options, one, oneChain.Folds, Threads, lossFunction: CvLoss.Misclassification);
        Assert.Equal(expected.Numbers["k_fold.y_hat"], Flat(given.Predictions));
        if (!regression)
        {
            Assert.Equal(given.MisclassificationError![0], given.OosError[0], 5e-4);
            Assert.Equal(["1", "0"], given.ConfusionMatrix![0].Classes);
            CrossValidation log = Bart.KFoldCv(r.Data, r.Response, r.Options, new Grid { K = [1, 2, 5] }, 5, Threads, lossFunction: CvLoss.Log, probRuleClass: 0.7);
            Assert.Equal(log.LogLoss, log.OosError);
            Assert.Equal(3, log.ConfusionMatrix!.Count);
            Assert.Equal(log.LogLoss!.Min(), log.LogLoss![log.Best]);
        }

        Assert.True(oneChain.LogDensity == null && oneChain.PointwiseLogDensity == null);
        if (regression)
        {
            CrossValidation density = Bart.KFoldCv(r.Data, r.Response, r.Options, one, 5, Threads, lossFunction: CvLoss.LogDensity);
            expected.All("k_fold_density.", name => KFold(density, name));
            CrossValidation hetero = Bart.KFoldCv(r.Data, r.Response, r.Options, one, 5, Threads, lossFunction: CvLoss.LogDensity, heteroskedastic: true, numVarianceTrees: 5);
            expected.All("k_fold_hetero.", name => KFold(hetero, name));
            CrossValidation prior = Bart.KFoldCv(r.Data, r.Response, r.Options, one, 5, Threads, lossFunction: CvLoss.LogDensity, heteroskedastic: true, numVarianceTrees: 5,
                variancePriorSd: 0.5);
            expected.All("k_fold_hetero_prior.", name => KFold(prior, name));
            Assert.Equal(-hetero.LogDensity![0], hetero.OosError[0]);
            NoiseCases(r, first, expected);
        }

        var cases = new Dictionary<string, CvOptions>
        {
            ["cv"] = Grid(regression),
            ["cv_more"] = More(regression) with { CvChainShare = 0.5, LossFunction = regression ? CvLoss.Brier : CvLoss.Log },
            ["random"] = Grid(regression) with { Search = CvSearch.Random, SearchBudget = 6 },
            ["halving"] = Grid(regression) with { Search = CvSearch.Halving, SearchBudget = 6 },
            ["bayesopt"] = Grid(regression) with { Search = CvSearch.Bayesopt, SearchBudget = 6 },
            ["cv_flags"] = Grid(regression) with { SampleKCvs = [false, true], SparseCvs = [true, false] },
            ["flags_random"] = Grid(regression) with { SampleKCvs = [false, true], SparseCvs = [true, false], Search = CvSearch.Random, SearchBudget = 2 },
        };
        foreach (var (name, options) in cases)
        {
            var shares = new Shares();
            using CvFit<BartModel> fit = Bart.BartMachineCV(r.Data, r.Response, r.Options, options, Threads, shares);
            double[] prediction = fit.Model.Predict(first, Threads);
            expected.All(name + ".", n => OfFit(fit, prediction, n));
            Assert.Equal(name.StartsWith("cv", StringComparison.Ordinal), fit.CvTrials == null);
            Assert.Equal(r.Response.Labels, fit.Model.Labels);
            Assert.NotEmpty(shares.All);
            Assert.Equal(shares.All.Order(), shares.All);
            Assert.True(shares.All[0] >= 0 && shares.All[^1] <= 1);
        }

        VariableSelection plain = Bart.VarSelectionByPermute(r.Data, r.Response, r.Options, 2, 39, 10, 0.05, Threads);
        expected.Same("select.inclusion", plain.Inclusion);
        expected.Same("select.chosen", new[] { plain.Local, plain.GlobalMax, plain.GlobalSe }.SelectMany(rule => plain.FeatureNames.Select(f => rule.Contains(f) ? 1.0 : 0)));
        expected.Same("select.local_cutoffs", plain.LocalCutoffs);
        expected.Same("select.global_max_cutoff", [plain.GlobalMaxCutoff]);
        expected.Same("select.global_se_cutoffs", plain.GlobalSeCutoffs);
        VariableSelectionCv selection = Bart.VarSelectionByPermuteCv(r.Data, r.Response, r.Options, 3, null, 2, 39, 10, 0.05, 10, 0.5, Threads);
        expected.Same("selection.error_by_method", Flat(selection.ErrorByMethod));
        expected.Same("selection.best_method", [(double)(int)selection.BestMethod]);
        expected.Same("selection.important_vars_cv", selection.ImportantVars.Select(v => (double)selection.FeatureNames.ToList().IndexOf(v)));
        Assert.Equal(selection.Chosen[selection.BestMethod].Order(), selection.ImportantVars.Order());
        Assert.Equal(selection.FeatureNames.Count, selection.Inclusion.Length);
        VariableSelectionCv again = Bart.VarSelectionByPermuteCv(r.Data, r.Response, r.Options, foldsVec: selection.Folds, numReplicates: 2, numPermutations: 39,
            numTrees: 10, numTreesFinal: 10, numThreads: Threads);
        Assert.Equal(selection.ErrorByMethod, again.ErrorByMethod);

        using BartModel model = r.Fit(Threads);
        expected.Same("tree_counts", Flat(model.GetVarCountsOverChain(CountType.Trees), v => v));
        expected.Same("tree_shares", model.GetVarPropsOverChain(CountType.Trees));
        expected.Same("split_shares", model.GetVarPropsOverChain());
        expected.Same("split_probs", model.SplitProbabilities());
        expected.Same("split_concentrations", Flat(model.SplitConcentrations()));
        if (regression)
        {
            double[] weights = Flat(model.GetProjectionWeights(r.Data, r.Response.Values, first, Threads));
            Assert.Equal(expected.Numbers["scaled_weights"].Length, weights.Length);
            Assert.All(expected.Numbers["scaled_weights"].Zip(weights), p => Assert.True(Math.Abs(p.First - p.Second) <= 1e-10 * Math.Abs(p.First), $"{p}"));
            expected.Left.Remove("scaled_weights");
            Assert.Equal(r.Data.Rows, model.GetProjectionWeights(r.Data, r.Response.Values).GetLength(0));
            Refused("3 values", () => model.GetProjectionWeights(r.Data, new double[3], first));
        }
        else
        {
            Refused("regression", () => model.GetProjectionWeights(r.Data, r.Response.Values, first));
        }

        var three = new BartData
        {
            { "x1", r.Column("data.csv", "x1")[..3] }, { "x2", r.Column("data.csv", "x2")[..3] }, { "extra", new double[] { 1, 2, 3 } },
            { "group", new[] { "violet", "blue", "red" } },
        };
        var calls = new List<Action>
        {
            () => model.Predict(three, Threads, verbose: true), () => model.BartMachineGetPosterior(three, Threads, verbose: true),
            () => model.CalcCredibleIntervals(three, 0.95, Threads, verbose: true),
            regression ? () => model.CalcPredictionIntervals(three, 0.95, 0, Threads, verbose: true) : () => model.PredictClass(three, 0.5, Threads, verbose: true),
        };
        foreach (Action call in calls)
        {
            (string output, string error) = Printed(call);
            Assert.Empty(output);
            Assert.StartsWith("Warning: ", error);
            SameText(kind + ".new_data", error);
        }
        Assert.Equal(("", ""), Printed(() => model.Predict(three, Threads)));
        Assert.Equal(("", ""), Printed(() => model.Predict(first, Threads, verbose: true)));

        using BartModel loaded = BartModel.FromBytes(model.ToBytes());
        Refused("loaded", () => loaded.SplitProbabilities());
        Refused("loaded", () => loaded.SplitConcentrations());
        Assert.Equal(model.GetVarCountsOverChain(CountType.Trees), loaded.GetVarCountsOverChain(CountType.Trees));
        using BartModel uniform = Bart.BartMachine(r.Data, r.Response, r.Options with { Sparse = false }, Threads);
        Refused("sparse", () => uniform.SplitProbabilities());
        Assert.Empty(expected.Left);
    }

    internal sealed class Shares(double stopAt = 2) : IProgress<double>
    {
        public List<double> All { get; } = [];

        public CancellationTokenSource Stop { get; } = new();

        public void Report(double value)
        {
            All.Add(value);
            if (value >= stopAt)
            {
                Stop.Cancel();
            }
        }
    }

    [Theory]
    [InlineData("regression")]
    [InlineData("classification")]
    public void TheMessagesAreRs(string kind)
    {
        var r = new Reference(kind);
        bool regression = kind == "regression";
        (string output, string error) = Printed(() => Bart.BartMachine(r.Data, r.Response, r.Options, Threads, verbose: true).Dispose());
        SameText(kind + ".fit", output);
        Assert.Empty(error);
        BartOptions all = r.Options with { NumTrees = 7, DispersedStarts = true, Thin = 2, NumCuts = 20, SigSqEst = regression ? 2 : null };
        SameText(kind + ".fit_all", Printed(() => Bart.BartMachineClasses(r.Data, r.Response, all, Threads, verbose: true).Dispose()).Out);
        CvText(r, Grid(regression), kind + ".cv");
        CvOptions random = More(regression) with { Search = CvSearch.Random, SearchBudget = 3 };
        CvText(r, random, kind + ".cv_random");
        if (regression)
        {
            CvOptions noise = Grid(true) with { HeteroskedasticCvs = [false, true], NumVarianceTrees = 5 };
            CvText(r, noise, kind + ".cv_hetero");
            CvText(r, noise with { NumCutsCvs = [0, 20], Search = CvSearch.Random, LossFunction = CvLoss.Rmse }, kind + ".hetero_random");
        }
        Assert.Equal(("", ""), Printed(() =>
        {
            Bart.BartMachine(r.Data, r.Response, r.Options, Threads).Dispose();
            Bart.BartMachineCV(r.Data, r.Response, r.Options, Grid(regression), Threads).Dispose();
        }));
        if (regression)
        {
            SameText("few_rows.fit", Printed(() =>
                Bart.BartMachine(First(r, 4), r.Response.Values[..4], r.Options with { NumTrees = 5 }, Threads, verbose: true).Dispose()).Out);
            SameText("permutations.10_0.05", Printed(() => Bart.VarSelectionByPermute(r.Data, r.Response, r.Options, 1, 10, 5, 0.05, Threads, verbose: true)).Error);
            SameText("permutations.100_0.001", Printed(() => Bart.VarSelectionByPermute(r.Data, r.Response, r.Options, 1, 100, 5, 0.001, Threads, verbose: true)).Error);
            SameText("permutations.5_0", Printed(() => Bart.VarSelectionByPermuteCv(r.Data, r.Response, r.Options, kFolds: 2, numReplicates: 1, numPermutations: 5,
                numTrees: 5, alpha: 0, numTreesFinal: 5, numThreads: Threads, verbose: true)).Error);
            Assert.Equal(("", ""), Printed(() => Bart.VarSelectionByPermute(r.Data, r.Response, r.Options, 1, 10, 5, 0.05, Threads)));
            Assert.Equal(("", ""), Printed(() => Bart.VarSelectionByPermute(r.Data, r.Response, r.Options, 1, 19, 5, 0.05, Threads, verbose: true)));
        }
        else
        {
            Response named = Response.Classes(r.Response.Values.Select(v => v == 1 ? "yes" : "no"));
            Assert.Contains("where \"yes\" is considered the target level", Printed(() => Bart.BartMachine(r.Data, named, r.Options, Threads, verbose: true).Dispose()).Out);
        }
    }

    /// <summary>The settings, the chosen one and then the messages of a fit with it.</summary>
    private static void CvText(Reference r, CvOptions cv, string name)
    {
        BartOptions best = r.Options;
        string text = Printed(() =>
        {
            using CvFit<ISavedModel> fit = Bart.BartMachineClassesCV(r.Data, r.Response, r.Options, cv, Threads, verbose: true);
            double First(string column) => fit.CvStats.Vector(column)[0];
            best = best with { NumTrees = (int)First("num_trees"), K = First("k"), Alpha = First("alpha"), NumCuts = double.IsNaN(First("num_cuts")) ? 0 : (int)First("num_cuts") };
            best = r.Response.Labels == null ? best with { Nu = First("nu"), Q = First("q") } : best;
        }).Out;
        string chosen = Printed(() => Bart.BartMachine(r.Data, r.Response, best, Threads, verbose: true).Dispose()).Out;
        Assert.EndsWith(chosen, text);
        SameText(name, text[..^chosen.Length]);
    }

    [Fact]
    public void TheMulticlassStudiesAreRs()
    {
        var expected = new Expected("multiclass");
        BartData data = MulticlassTests.Table(0, MulticlassTests.Rows), first = MulticlassTests.Table(0, 9);
        Response y = Response.Classes(MulticlassTests.Data["y"]);
        BartOptions options = MulticlassTests.Options;
        foreach (string method in new[] { "sequential", "probit_independent", "probit" })
        {
            using MulticlassModel model = Bart.BartMachineMulticlass(data, y, options, MulticlassTests.OptionsOf(method), Threads);
            ConvergenceDiagnostics d = model.BartMachineConvergenceDiagnostics(data, new ConvergenceOptions { NumRows = 4 }, Threads);
            expected.All($"convergence_{method}.", name => name == "row" ? d.Values.Vector(name).Select(v => v + 1) : d.Values.Vector(name));
            SameText("multiclass.convergence_" + method, d.Text);
            Assert.Equal(d.Values.Vector("rhat").Length, d.Values.Vector("class").Length);
            Assert.Equal(2, d.Values.Vector("class")[^1]);
            Assert.Equal(50 * 3, model.BartMachineConvergenceDiagnostics(data).Values.Vector("quantity").Count(q => q == 4));
            Assert.DoesNotContain(4.0, model.BartMachineConvergenceDiagnostics().Values.Vector("quantity"));
            Assert.Equal(("", ""), Printed(() => model.Predict(data, Threads, verbose: true)));
            using MulticlassModel loaded = MulticlassModel.FromBytes(model.ToBytes());
            Refused("no record", () => loaded.BartMachineConvergenceDiagnostics(data));
        }
        var cv = new CvOptions { NumTreesCvs = [5, 10], KCvs = [1, 2], KFolds = 3 };
        foreach (int threads in new[] { 1, 3 })
        {
            using CvFit<ISavedModel> fit = Bart.BartMachineClassesCV(data, y, options, cv, threads);
            MulticlassModel model = Assert.IsType<MulticlassModel>(fit.Model);
            double[] prediction = Flat(model.Predict(first, 1));
            expected.All("cv.", name => OfFit(fit, prediction, name));
            Assert.Null(fit.CvTrials);
        }
        Assert.Empty(expected.Left);
        string chosen = Printed(() => Bart.BartMachineClasses(data, y, options, Threads, verbose: true).Dispose()).Out;
        SameText("multiclass.fit", chosen);
        string text = Printed(() => Bart.BartMachineMulticlassCV(data, y, options, null, cv, Threads, verbose: true).Dispose()).Out;
        Assert.EndsWith(chosen, text);
        SameText("multiclass.cv", text[..^chosen.Length]);
        var extra = new BartData { { "x1", new double[1] }, { "x2", new double[1] }, { "g", new[] { "zebra" } }, { "extra", new double[1] } };
        using (MulticlassModel model = Bart.BartMachineMulticlass(data, y, options, null, Threads))
        {
            foreach (Action call in new Action[]
            {
                () => model.Predict(extra, Threads, verbose: true), () => model.BartMachineGetPosterior(extra, Threads, verbose: true),
                () => model.CalcCredibleIntervals(extra, 0.95, Threads, verbose: true), () => model.PredictClass(extra, Threads, verbose: true),
            })
            {
                Assert.Contains("extra, g_zebra", Printed(call).Error);
            }
        }
        Refused("grid", () => Bart.BartMachineClassesCV(data, y, options, new CvOptions { Search = CvSearch.Random }, Threads));
        Refused("3 classes", () => Bart.BartMachineCV(data, y, options, cv, Threads));
        Refused("3 classes", () => Bart.KFoldCv(data, y, options, new Grid { K = [2] }, 3, Threads));
    }

    [Fact]
    public void WrappersWarnOfNewData()
    {
        var extra = new BartData { { "x1", new double[1] }, { "x2", new double[1] }, { "g", new[] { "zebra" } }, { "extra", new double[1] } };
        WrapperModel Of(string kind) => (WrapperModel)Bart.BartMachineLoad(Path.Combine(Reference.Root(), "wrappers", kind + ".bart"));
        using WrapperModel hurdle = Of("hurdle"), survival = Of("survival"), causal = Of("causal"), recurrent = Of("recurrent");
        foreach (Action call in new Action[]
        {
            () => hurdle.PredictHurdle(extra, seed: 1, verbose: true), () => survival.PredictSurvival(extra, verbose: true),
            () => causal.PredictCausal(extra, verbose: true), () => recurrent.PredictRecurrent(extra, [[]], [1.0], verbose: true),
        })
        {
            Assert.Contains("extra, g_zebra", Printed(call).Error);
        }
        Assert.Equal(2, Regex.Count(Printed(() => survival.BartMachineHazardRatio(extra, extra, verbose: true)).Error, "Warning: "));
        Assert.Equal(("", ""), Printed(() => hurdle.PredictHurdle(extra, seed: 1)));
    }

    [Fact]
    public void RefusalsAndStopping()
    {
        Reference r = new("regression"), c = new("classification");
        Refused("search_budget", () => Bart.BartMachineClassesCV(r.Data, r.Response, r.Options, new CvOptions { SearchBudget = 3 }));
        Refused("num_folds", () => Bart.BartMachineClassesCV(r.Data, r.Response, r.Options, new CvOptions { KFolds = 1 }));
        Refused("k_cvs", () => Bart.BartMachineClassesCV(r.Data, r.Response, r.Options, new CvOptions { KCvs = [] }));
        Refused("regression only", () => Bart.BartMachineClassesCV(c.Data, c.Response, c.Options, new CvOptions { NuQCvs = [(3, 0.9)] }));
        Refused("one fold per row", () => Bart.BartMachineClassesCV(r.Data, r.Response, r.Options, new CvOptions { FoldsVec = [0, 1] }));
        Refused("num_folds", () => Bart.VarSelectionByPermuteCv(r.Data, r.Response, r.Options, kFolds: 1));
        foreach (CvLoss loss in new[] { CvLoss.Rmse, CvLoss.LogDensity })
        {
            Refused("for regression", () => Bart.BartMachineCV(c.Data, c.Response, c.Options, new CvOptions { LossFunction = loss }));
            Refused("for regression", () => Bart.KFoldCv(c.Data, c.Response, c.Options, new Grid(), 3, lossFunction: loss));
        }
        Refused("for regression", () => Bart.BartMachineCV(c.Data, c.Response, c.Options, new CvOptions { HeteroskedasticCvs = [false, true] }));
        Refused("for regression", () => Bart.BartMachineCV(c.Data, c.Response, c.Options, new CvOptions { Heteroskedastic = true }));
        Refused("numeric response", () => Bart.KFoldCv(c.Data, c.Response, c.Options, new Grid(), 3, heteroskedastic: true));
        Refused("not both", () => Bart.BartMachineCV(r.Data, r.Response, r.Options, new CvOptions { HeteroskedasticCvs = [false, true], Heteroskedastic = true }));
        CvOptions small = Grid(true);
        var stopping = new Shares(0.3);
        Assert.Throws<OperationCanceledException>(() => Bart.BartMachineClassesCV(r.Data, r.Response, r.Options, small, 1, stopping, stopping.Stop.Token));
        Assert.True(stopping.All.Count >= 1 && stopping.All[^1] < 1);
        var atOnce = new Shares(0);
        Assert.Throws<OperationCanceledException>(() => Bart.VarSelectionByPermuteCv(r.Data, r.Response, r.Options, progress: atOnce, cancellationToken: atOnce.Stop.Token));
        var multiclass = new Shares(0);
        Assert.Throws<OperationCanceledException>(() => Bart.BartMachineClassesCV(MulticlassTests.Table(0, MulticlassTests.Rows), Response.Classes(MulticlassTests.Data["y"]),
            MulticlassTests.Options, null, Threads, multiclass, multiclass.Stop.Token));
        // the folds that a cross-validation drew, given
        using CvFit<BartModel> drawn = Bart.BartMachineCV(r.Data, r.Response, r.Options, small, Threads);
        using CvFit<BartModel> given = Bart.BartMachineCV(r.Data, r.Response, r.Options, small with { FoldsVec = drawn.Folds }, Threads);
        Assert.Equal(drawn.Folds, given.Folds);
        Assert.Equal(drawn.CvStats.Vector("oos_error"), given.CvStats.Vector("oos_error"));
        BartModel closed = r.Fit(1);
        closed.Dispose();
        Assert.Throws<ObjectDisposedException>(() => closed.SplitProbabilities());
        Assert.Throws<ObjectDisposedException>(() => closed.Predict(r.Data, verbose: true));
    }
}
