using System.Diagnostics;

namespace BartMachine.Tests;

public sealed class Models : IDisposable
{
    public Reference Regression { get; } = new("regression");
    public Reference Classification { get; } = new("classification");
    public BartModel Model { get; }
    public BartModel Classifier { get; }

    public Models()
    {
        Model = Regression.Fit(1);
        Classifier = Classification.Fit(1);
    }

    public void Dispose()
    {
        Model.Dispose();
        Classifier.Dispose();
    }
}

/// <summary>A progress function that is called on the thread of the call, unlike Progress&lt;T&gt;</summary>
internal sealed class Direct(Action<double> report) : IProgress<double>
{
    public void Report(double value) => report(value);
}

public class BartModelTests(Models models) : IClassFixture<Models>
{
    private static readonly BartOptions Small = new() { NumTrees = 10, NumBurnIn = 50, NumSamples = 100, NumChains = 2, Seed = 1 };
    private static readonly BartOptions LongFit = Small with { NumTrees = 50, NumBurnIn = 300_000 }; // about 20 seconds

    private readonly Reference regression = models.Regression, classification = models.Classification;
    private readonly BartModel model = models.Model, classifier = models.Classifier;

    private double[] X1 => regression.Column("data.csv", "x1");
    private double[] X2 => regression.Column("data.csv", "x2");

    [Fact]
    public void TheEngineHasAVersion() => Assert.Matches(@"^\d+\.\d+\.\d+", Bart.EngineVersion);

    [Fact]
    public void TheDefaultsAreTheEngines()
    {
        var o = new BartOptions();
        Assert.Equal(50, o.NumTrees);
        Assert.Equal(0.95, o.Alpha);
        Assert.Null(o.K);
        Assert.Null(o.Quantile);
        Assert.Null(o.Seed);
        Assert.Null(o.SigSqEst);
        Assert.Null(o.CovPriorVec);
        Assert.Equal(o with { }, o);
    }

    /// <summary>Every option reaches its place in the struct: each is read back, and changes the model.</summary>
    [Fact]
    public void EveryOptionReachesTheEngine()
    {
        var all = new BartOptions
        {
            NumTrees = 1, NumBurnIn = 2, NumSamples = 3, Alpha = 0.4, Beta = 5, K = 6, Q = 0.7, Nu = 8, MhProbSteps = (1, 2, 3), NumChains = 9, Thin = 10,
            NumCuts = 11, DispersedStarts = true, ChangeAnyNode = true, SampleK = true, Sparse = false, NumWarmStart = 12, FactorOrders = 13,
            UseMissingData = true, MissingIndicators = true, VarianceEstimate = VarianceEstimate.Variance, SigSqEst = 14, Seed = -15,
            CovPriorVec = [16, 17], InteractionConstraints = [["a"]],
        } with { };
        Assert.Equal([1, 2, 3, 9, 10, 11, 12, 13], [all.NumTrees, all.NumBurnIn, all.NumSamples, all.NumChains, all.Thin, all.NumCuts, all.NumWarmStart, all.FactorOrders]);
        Assert.Equal([0.4, 5, 6, 0.7, 8], [all.Alpha, all.Beta, all.K!.Value, all.Q, all.Nu]);
        Assert.Equal((1, 2, 3), all.MhProbSteps);
        Assert.True(all.DispersedStarts && all.ChangeAnyNode && all.SampleK == true && all.Sparse == false && all.UseMissingData && all.MissingIndicators);
        Assert.Equal(VarianceEstimate.Variance, all.VarianceEstimate);
        Assert.Equal(14, all.SigSqEst);
        Assert.Equal(-15, all.Seed);
        Assert.Equal([16, 17], all.CovPriorVec!);
        Assert.Equal("a", all.InteractionConstraints![0][0]);

        byte[] before = model.ToBytes();
        BartOptions o = regression.Options;
        BartOptions[] changed =
        [
            o with { Alpha = 0.5 }, o with { Beta = 1 }, o with { K = 5 }, o with { Q = 0.5 }, o with { Nu = 10 }, o with { MhProbSteps = (1, 1, 5) },
            o with { Thin = 2 }, o with { NumCuts = 5 }, o with { DispersedStarts = true }, o with { ChangeAnyNode = true }, o with { SampleK = true },
            o with { Sparse = false }, o with { NumWarmStart = 3 }, o with { FactorOrders = 4 }, o with { VarianceEstimate = VarianceEstimate.Variance }, o with { VarianceEstimate = VarianceEstimate.OlsDf },
            o with { SigSqEst = 9 }, o with { Seed = 3 }, o with { CovPriorVec = [1, 1, 50] }, o with { InteractionConstraints = [["x1"], ["x2", "group"]] },
        ];
        foreach (BartOptions other in changed)
        {
            using BartModel m = Bart.BartMachine(regression.Data, regression.Response, other, 1);
            Assert.NotEqual(before, m.ToBytes());
        }
    }

    [Fact]
    public void ConstraintsHold()
    {
        using BartModel m = Bart.BartMachine(regression.Data, regression.Response, regression.Options with { InteractionConstraints = [["x1"], ["group", "x2"]] }, 1);
        int[,] pairs = m.InteractionCounts();
        for (int j = 1; j < 5; j++)
        {
            Assert.Equal(0, pairs[0, j]);
        }
        Assert.True(pairs[1, 2] + pairs[1, 3] + pairs[1, 4] > 0);
        var e = Assert.Throws<ArgumentException>(() => Bart.BartMachine(regression.Data, regression.Response, Small with { InteractionConstraints = [["x9"]] }));
        Assert.Contains("no column \"x9\"", e.Message);
    }

    [Fact]
    public void WhatIsInAModel()
    {
        Assert.Equal(10, model.NumTrees);
        Assert.Equal(100, model.NumDraws);
        Assert.False(model.IsClassification);
        Assert.Null(model.Labels);
        double[] share = model.GetVarPropsOverChain();
        Assert.Equal(1, share.Sum(), 12);
        int[,] counts = model.GetVarCountsOverChain();
        double first = Enumerable.Range(0, 100).Sum(g => counts[g, 0]);
        Assert.Equal(first / counts.Cast<int>().Sum(), share[0]);
        int[,] pairs = model.InteractionCounts();
        Assert.True(pairs[0, 1] > 0);
        Assert.Equal(0, pairs[1, 0]);
        Convergence c = model.Convergence();
        Assert.True(c.Rhat > 0.9 && c.EssBulk > 0 && c.EssTail > 0, c.ToString());
        Assert.True(classifier.Convergence().EssBulk > 0);
        Assert.Contains("no sigma^2", Assert.Throws<ArgumentException>(() => classifier.GetSigsqs()).Message);
        Assert.Equal("BartModel[regression, 10 trees, 100 draws, 5 features]", model.ToString());
    }

    [Fact]
    public void IntervalsAndDraws()
    {
        double[,] draws = model.BartMachineGetPosterior(regression.Data);
        Assert.Equal((60, 100), (draws.GetLength(0), draws.GetLength(1)));
        double[] mean = model.Predict(regression.Data);
        Intervals narrow = model.CalcCredibleIntervals(regression.Data);
        Intervals wide = model.CalcPredictionIntervals(regression.Data);
        Intervals simulated = model.CalcPredictionIntervals(regression.Data, 0.95, 2000, 1);
        for (int i = 0; i < 60; i++)
        {
            Assert.Equal(mean[i], Enumerable.Range(0, 100).Average(g => draws[i, g]), 12);
            Assert.True(narrow.Lower[i] < mean[i] && mean[i] < narrow.Upper[i]);
            Assert.True(wide.Lower[i] < mean[i] && mean[i] < wide.Upper[i]);
            // a new response has noise on top of what is not known of its mean
            Assert.True(wide.Upper[i] - wide.Lower[i] > narrow.Upper[i] - narrow.Lower[i]);
            Assert.Equal(wide.Lower[i], simulated.Lower[i], 0.5);
            Assert.Equal(wide.Upper[i], simulated.Upper[i], 0.5);
        }
        Assert.Contains("conf_level", Assert.Throws<ArgumentException>(() => model.CalcCredibleIntervals(regression.Data, 2)).Message);
        Assert.Throws<ArgumentException>(() => classifier.CalcPredictionIntervals(classification.Data));
    }

    [Fact]
    public void PartialDependence()
    {
        double[] values = [0.1, 0.5, 0.9];
        PartialDependence plotted = model.PdPlot(regression.Data, "x1", values);
        Assert.Equal(values, plotted.Values);
        double[,] pd = plotted.Averages;
        Assert.Equal((3, 100), (pd.GetLength(0), pd.GetLength(1)));
        for (int v = 0; v < 3; v++)
        {
            var changed = new BartData { { "x1", Enumerable.Repeat(values[v], 60) }, { "x2", X2 }, { "group", regression.Factor("group") } };
            Assert.Equal(model.Predict(changed).Average(), Enumerable.Range(0, 100).Average(g => pd[v, g]), 10);
        }
        Assert.Contains("no feature \"group\"", Assert.Throws<ArgumentException>(() => model.PdPlot(regression.Data, "group", values)).Message);
        Assert.Throws<ArgumentException>(() => model.PdPlot(regression.Data, "x1", []));
    }

    [Fact]
    public void ColumnsAreFoundByName()
    {
        var shuffled = new BartData { { "group", regression.Factor("group") }, { "other", X1 }, { "x2", X2 }, { "x1", X1 } };
        Assert.Equal(model.Predict(regression.Data), model.Predict(shuffled));
        Assert.Contains("no column \"group\"", Assert.Throws<ArgumentException>(() => model.Predict(new BartData { { "x1", X1 }, { "x2", X2 } })).Message);
        Assert.Contains("must be a factor",
            Assert.Throws<ArgumentException>(() => model.Predict(new BartData { { "x1", X1 }, { "x2", X2 }, { "group", X2 } })).Message);
    }

    private static BartData Row(string? group, params string[] levels) =>
        new() { { "x1", [0.5] }, { "x2", [0.6] }, { "group", [group], levels } };

    [Fact]
    public void TheListedLevelsDoNotMatter()
    {
        double missing = classifier.Predict(Row(null, "blue", "green", "red"))[0];
        BartData[] others = [Row(null), Row(null, "red"), Row(null, "zzz"), Row(null, "zzz", "green"), new() { { "x1", [0.5] }, { "x2", [0.6] }, { "group", new string?[] { null } } }];
        Assert.All(others, other => Assert.Equal(missing, classifier.Predict(other)[0]));
        Assert.Equal(classifier.Predict(Row("red", "red"))[0], classifier.Predict(Row("red", "blue", "green", "red"))[0]);
        // a new level is none of the known ones, which is not the same as missing
        double unseen = classifier.Predict(Row("zzz", "zzz"))[0];
        Assert.Equal(unseen, classifier.Predict(Row("zzz", "blue", "green", "red", "zzz"))[0]);
        Assert.NotEqual(missing, unseen);
        var first = new BartData { { "x1", [double.NaN] }, { "x2", [0.8868] }, { "group", new string?[] { null } } };
        Assert.Equal(classifier.Predict(classification.Data)[0], classifier.Predict(first)[0]);
    }

    [Fact]
    public void Classes()
    {
        Assert.Equal(new ClassLabels("0", "1"), classifier.Labels);
        double[] p = classifier.Predict(classification.Data);
        string[] classes = classifier.PredictClass(classification.Data);
        Assert.Equal(p.Select(v => v > 0.5 ? "1" : "0"), classes);
        double[] y = classification.Column("data.csv", "y");
        string[] text = y.Select(v => v == 1 ? "yes" : "no").ToArray();
        Response[] same = [Response.Classes(text), Response.Classes(y.Select(v => v == 1 ? 10 : 9)), Response.Classes(y.Select(v => v == 1)), Response.Classes(text, "yes")];
        Assert.All(same, r => Assert.Equal(y, r.Values));
        Response reversed = Response.Classes(text, "no");
        Assert.Equal(new ClassLabels("yes", "no"), reversed.Labels);
        Assert.Equal(1 - y[5], reversed.Values[5]);
        Assert.Contains("two classes, not 1", Assert.Throws<ArgumentException>(() => Response.Classes([1, 1])).Message);
        Assert.Contains("not a class", Assert.Throws<ArgumentException>(() => Response.Classes(text, "maybe")).Message);
        Assert.Throws<ArgumentException>(() => Response.Classes(["a", null!, "b"]));
        Assert.Throws<InvalidOperationException>(() => model.PredictClass(regression.Data));

        // the file has the names; others, or these in the other order, are an error
        byte[] saved = classifier.ToBytes();
        using (BartModel own = BartModel.FromBytes(saved))
        {
            Assert.Equal(classifier.Labels, own.Labels);
            Assert.Equal(classes, own.PredictClass(classification.Data));
            Assert.Equal(saved, own.ToBytes());
        }
        BartModel.FromBytes(saved, new ClassLabels("0", "1")).Dispose();
        Assert.Contains("in the other order", Assert.Throws<ArgumentException>(() => BartModel.FromBytes(saved, new ClassLabels("1", "0"))).Message);
        Assert.Contains("the classes of the model are \"1\"", Assert.Throws<ArgumentException>(() => BartModel.FromBytes(saved, new ClassLabels("no", "yes"))).Message);
        // names of any text, and the first in sorted order as the class whose probability is predicted
        string tree = "\u662f \ud83c\udf33";
        Response odd = Response.Classes(y.Select(v => v == 1 ? "" : tree), "");
        using (BartModel m = Bart.BartMachine(classification.Data, odd, Small with { UseMissingData = true }, 1))
        using (BartModel own = BartModel.FromBytes(m.ToBytes()))
        {
            Assert.Equal(new ClassLabels(tree, ""), own.Labels);
        }
        // damaged names: "1" and "0" end the file
        byte[] WithLabels(params byte[][] labels) =>
            [.. saved[..^26], .. BitConverter.GetBytes((long)labels.Length), .. labels.SelectMany(l => (byte[])[.. BitConverter.GetBytes((long)l.Length), .. l])];
        using (BartModel swapped = BartModel.FromBytes(WithLabels([98], [97])))
        {
            Assert.Equal(new ClassLabels("a", "b"), swapped.Labels);
        }
        foreach (byte[][] labels in (byte[][][])[[], [[97]], [[97], [98], [99]], [[97], [97]], [[97, 0, 98], [97]], [[97], [255]]])
        {
            Assert.Contains("label", Assert.Throws<ArgumentException>(() => BartModel.FromBytes(WithLabels(labels))).Message);
        }

        // a file of version 1 or 2 does not hold the names, and says so
        byte[] bytes = classifier.ToBytes(2);
        using BartModel loaded = BartModel.FromBytes(bytes);
        Assert.Null(loaded.Labels);
        Assert.Equal(bytes, loaded.ToBytes());
        Assert.Contains("Load()", Assert.Throws<InvalidOperationException>(() => loaded.PredictClass(classification.Data)).Message);
        Assert.Equal(p, loaded.Predict(classification.Data));
        using BartModel named = BartModel.FromBytes(bytes, classifier.Labels);
        Assert.Equal(classes, named.PredictClass(classification.Data));
        Assert.Equal(saved, named.ToBytes());
        Assert.Throws<ArgumentException>(() => BartModel.FromBytes(model.ToBytes(), classifier.Labels));
    }

    [Fact]
    public void LevelsAreSortedByTheirBytes()
    {
        // UTF-16 would put the emoji, a pair of surrogates, before U+FF5E; a culture would put "a" before "Z"
        string emoji = "\ud83d\ude00";
        var t = new BartData { { "f\u00fc", [emoji, "\uff5e", "z", "Z", "\u00e4", null, "10", "9"] }, { "x", new double?[] { 1, 2.5, null, 4, 5, 6, 7, 8 } } };
        using BartModel m = Bart.BartMachine(t, new double[] { 1, 2, 3, 4, 5, 6, 7, 8 }, Small with { UseMissingData = true }, 1);
        Assert.Equal(["10", "9", "Z", "z", "\u00e4", "\uff5e", emoji], m.TrainingColumns[0].Levels);
        Assert.Contains("f\u00fc_" + emoji, m.FeatureNames);
    }

    [Fact]
    public void CrossValidation()
    {
        var grid = new Grid { K = [2, 5], NumTrees = [5, 10] };
        Assert.Equal(4, grid.Count);
        Assert.Equal((5, 5, 50), (grid.At(2, Small).K!.Value, grid.At(2, Small).NumTrees, grid.At(2, Small).NumBurnIn));
        CrossValidation cv = Bart.KFoldCv(regression.Data, regression.Response, Small, grid, 4, 1);
        Assert.Equal((60, 4), (cv.Predictions.GetLength(0), cv.Predictions.GetLength(1)));
        Assert.Equal(cv.Errors.Min(), cv.Errors[cv.Best]);
        double[] y = regression.Column("data.csv", "y");
        Assert.Equal(Math.Sqrt(Enumerable.Range(0, 60).Average(i => Math.Pow(cv.Predictions[i, 1] - y[i], 2))), cv.Errors[1], 12);
        CrossValidation again = Bart.KFoldCv(regression.Data, regression.Response, Small, grid, 4, 1);
        Assert.Equal(cv.Predictions, again.Predictions);

        int[] folds = Enumerable.Range(0, 60).Select(i => i % 3).ToArray(); // folds from 0
        CrossValidation given = Bart.KFoldCv(classification.Data, classification.Response, classification.Options,
            new Grid { Q = [0.9], Nu = [3], Alpha = [0.9, 0.95] }, folds, 1);
        Assert.All(given.Errors, e => Assert.True(e < 0.5));
        Assert.Throws<ArgumentException>(() => Bart.KFoldCv(regression.Data, regression.Response, Small, grid, [1, 2]));
        Assert.Throws<ArgumentException>(() => Bart.KFoldCv(regression.Data, regression.Response, Small, grid,
            Enumerable.Range(0, 60).Select(i => i % 3 - 1).ToArray())); // -1 is no fold
        Assert.Throws<ArgumentException>(() => Bart.KFoldCv(regression.Data, regression.Response, Small, grid, 1));
        Assert.Throws<ArgumentException>(() => Bart.KFoldCv(regression.Data, regression.Response, Small, new Grid { K = [] }, 3));
    }

    [Fact]
    public void ConcatenatedGrids()
    {
        // the points of grids made one are those of one grid with the same points, in their order, with the same predictions
        var one = new Grid { Nu = [3], Q = [0.9, 0.99], NumTrees = [5] };
        Grid two = Grid.Concat(new Grid { Nu = [3], Q = [0.9], NumTrees = [5] }, new Grid { Nu = [3], Q = [0.99], NumTrees = [5] });
        Assert.Equal(2, two.Count);
        Assert.Equal(0.99, two.At(1, Small).Q);
        CrossValidation a = Bart.KFoldCv(regression.Data, regression.Response, Small, one, 4, 1);
        CrossValidation b = Bart.KFoldCv(regression.Data, regression.Response, Small, two, 4, 1);
        Assert.Equal(a.Predictions, b.Predictions);
        // pairs that no product of values has
        Grid pairs = Grid.Concat(new Grid { Nu = [3], Q = [0.9] }, new Grid { Nu = [10], Q = [0.75] });
        Assert.Equal((10.0, 0.75), (pairs.At(1, Small).Nu, pairs.At(1, Small).Q));
        Assert.Throws<ArgumentException>(() => Grid.Concat());
    }

    [Fact]
    public void PermutationTest()
    {
        PermutationTestResult useful = Bart.CovImportanceTest(regression.Data, regression.Response, Small, ["x1", "x2"], 19, 1);
        Assert.Equal(1.0 / 20, useful.PValue, 12);
        Assert.Equal(19, useful.PermutedFits.Length);
        Assert.True(useful.Fit > 0.8);
        Assert.All(useful.PermutedFits, f => Assert.True(f < useful.Fit));
        PermutationTestResult all = Bart.CovImportanceTest(regression.Data, regression.Response, Small, [], 4, 1);
        Assert.Equal(0.2, all.PValue, 12);
        Assert.Throws<ArgumentException>(() => Bart.CovImportanceTest(regression.Data, regression.Response, Small, ["x9"], 4));
        Assert.Throws<ArgumentException>(() => Bart.CovImportanceTest(regression.Data, regression.Response, Small, [], 0));
    }

    [Fact]
    public void VariableSelection()
    {
        // one predictor that matters and one that does not, as in the test of the C interface
        var random = new Random(1);
        double[] signal = Enumerable.Range(0, 200).Select(_ => random.NextDouble()).ToArray();
        double[] noise = Enumerable.Range(0, 200).Select(_ => random.NextDouble()).ToArray();
        double[] y = signal.Select(v => 5 * v + 0.2 * (random.NextDouble() - 0.5)).ToArray();
        var data = new BartData { { "noise", noise }, { "signal", signal } };
        VariableSelection s = Bart.VarSelectionByPermute(data, y, Small, 2, 19, 10, 0.05, 1);
        Assert.Equal(["noise", "signal"], s.FeatureNames);
        Assert.Equal(1, s.Inclusion.Sum(), 12);
        Assert.True(s.Inclusion[1] > s.Inclusion[0]);
        Assert.Equal(["signal"], s.Local);
        Assert.Subset(s.Local.ToHashSet(), s.GlobalMax.ToHashSet());
        Assert.Equal(s.Inclusion, Bart.VarSelectionByPermute(data, y, Small, 2, 19, 10, 0.05, 1).Inclusion);
        Assert.Equal(model.FeatureNames, Bart.VarSelectionByPermute(regression.Data, regression.Response, Small, 1, 2, 5, 0.05, 1).FeatureNames);
        Assert.Throws<ArgumentException>(() => Bart.VarSelectionByPermute(regression.Data, regression.Response, Small, 2, 19, 10, 2));
    }

    [Fact]
    public void WrongArguments()
    {
        Assert.Contains("num_trees", Assert.Throws<ArgumentException>(() => Bart.BartMachine(regression.Data, regression.Response, Small with { NumTrees = 0 })).Message);
        Assert.Contains("use_missing_data", Assert.Throws<ArgumentException>(() => Bart.BartMachine(classification.Data, classification.Response, Small)).Message);
        Assert.Contains("without use_missing_data", Assert.Throws<ArgumentException>(() => model.Predict(classification.Data)).Message);
        Assert.Contains("3 values, the data 60 rows", Assert.Throws<ArgumentException>(() => Bart.BartMachine(regression.Data, new double[] { 1, 2, 3 }, Small)).Message);
        Assert.Contains("missing or infinite", Assert.Throws<ArgumentException>(
            () => Bart.BartMachine(BartData.FromMatrix(new double[,] { { 1 }, { 2 } }), new[] { 1, double.NaN }, Small)).Message);
        Assert.Contains("2 weights", Assert.Throws<ArgumentException>(() => Bart.BartMachine(regression.Data, regression.Response, Small with { CovPriorVec = [1, 2] })).Message);
        Assert.Contains("has no levels", Assert.Throws<ArgumentException>(
            () => Bart.BartMachine(new BartData { { "f", new string?[] { null, null } } }, new double[] { 1, 2 }, Small)).Message);
        Assert.Throws<ArgumentOutOfRangeException>(() => model.Predict(regression.Data, -1));
        Assert.Throws<ArgumentException>(() => model.Predict(new BartData()));
        Assert.Throws<ArgumentException>(() => new BartData { { "a", new double[2] }, { "b", new double[3] } });
        Assert.Throws<ArgumentException>(() => new BartData { { "a", new double[2] }, { "a", new double[2] } });
        Assert.Throws<ArgumentException>(() => new BartData { { "a\0b", new double[2] } });
        Assert.Throws<ArgumentException>(() => new BartData { { "a", ["x"], ["y"] } });
        Assert.Throws<ArgumentException>(() => new BartData { { "a", Array.Empty<double>() } });
        Assert.Equal(["x1", "x2"], BartData.FromMatrix(new double[,] { { 1, 2 }, { 3, 4 } }));
    }

    [Fact]
    public void DamagedAndMissingFiles()
    {
        byte[] bytes = model.ToBytes();
        Assert.Throws<ArgumentException>(() => BartModel.FromBytes(bytes.AsSpan(0, bytes.Length - 1)));
        Assert.Contains("not a file of a bartMachine model", Assert.Throws<ArgumentException>(() => BartModel.FromBytes([])).Message);
        string none = Path.Combine(Path.GetTempPath(), Guid.NewGuid().ToString(), "model.bart");
        Assert.ThrowsAny<IOException>(() => (BartModel)Bart.BartMachineLoad(none));
        Assert.ThrowsAny<IOException>(() => model.BartMachineSave(none));
    }

    [Fact]
    public void ProgressIsTold()
    {
        var shares = new List<double>();
        int caller = Environment.CurrentManagedThreadId;
        Bart.BartMachine(regression.Data, regression.Response, Small, 1, new Direct(share =>
        {
            Assert.Equal(caller, Environment.CurrentManagedThreadId);
            shares.Add(share);
        })).Dispose();
        Assert.NotEmpty(shares);
        Assert.All(shares, s => Assert.InRange(s, 0, 1));
        // an exception does not end the process but comes out
        var mine = new InvalidOperationException("mine");
        Assert.Same(mine, Assert.Throws<InvalidOperationException>(() => Bart.BartMachine(regression.Data, regression.Response, LongFit, 1, new Direct(_ => throw mine))));
        // the engine can be used from a progress function, and the outer call can still be stopped afterwards
        using var stop = new CancellationTokenSource();
        int calls = 0;
        var e = Assert.Throws<OperationCanceledException>(() => Bart.BartMachine(regression.Data, regression.Response, LongFit, 1, new Direct(_ =>
        {
            Assert.Equal(60, model.Predict(regression.Data).Length);
            if (++calls == 3)
            {
                stop.CancelAfter(200);
            }
        }), stop.Token));
        Assert.Equal(stop.Token, e.CancellationToken);
    }

    [Fact]
    public async Task ATokenStopsAnyCall()
    {
        using var stop = new CancellationTokenSource();
        var watch = Stopwatch.StartNew();
        Task<BartModel> fit = Bart.BartMachineAsync(regression.Data, regression.Response, LongFit, 1, null, stop.Token);
        await Task.Delay(300);
        Assert.False(fit.IsCompleted);
        stop.Cancel();
        await Assert.ThrowsAnyAsync<OperationCanceledException>(() => fit);
        Assert.True(fit.IsCanceled);
        Assert.True(watch.Elapsed < TimeSpan.FromSeconds(10));

        Assert.Throws<OperationCanceledException>(() => model.Predict(regression.Data, 1, stop.Token));
        Assert.Throws<OperationCanceledException>(() => Bart.KFoldCv(regression.Data, regression.Response, Small, new Grid { K = [1, 2] }, 3, 1, null, stop.Token));
        Assert.Equal(60, model.Predict(regression.Data).Length);

        using var soon = new CancellationTokenSource(300);
        Assert.Throws<OperationCanceledException>(() => Bart.CovImportanceTest(regression.Data, regression.Response, LongFit, [], 5, 1, null, soon.Token));
    }

    [Fact]
    public async Task AsyncFitWithProgress()
    {
        var shares = new System.Collections.Concurrent.ConcurrentQueue<double>();
        using BartModel m = await Bart.BartMachineAsync(regression.Data, regression.Response, regression.Options, 1, new Direct(shares.Enqueue));
        Assert.NotEmpty(shares);
        Assert.Equal(model.ToBytes(), m.ToBytes());
    }

    [Fact]
    public void ADisposedModelIsRefused()
    {
        BartModel m = BartModel.FromBytes(model.ToBytes());
        m.Dispose();
        m.Dispose();
        Assert.Throws<ObjectDisposedException>(() => m.Predict(regression.Data));
        Assert.Throws<ObjectDisposedException>(() => m.ToBytes());
        Assert.Throws<ObjectDisposedException>(() => m.GetSigsqs());
        Assert.Throws<ObjectDisposedException>(() => m.PdPlot(regression.Data, "x1", [1]));
        Assert.Equal(100, m.NumDraws);
    }

    [Fact]
    public void DisposingWhileOthersPredictIsSafe()
    {
        double[] expected = model.Predict(regression.Data);
        for (int round = 0; round < 20; round++)
        {
            BartModel m = BartModel.FromBytes(model.ToBytes());
            var wrong = new System.Collections.Concurrent.ConcurrentQueue<Exception>();
            Thread[] threads = Enumerable.Range(0, 4).Select(_ => new Thread(() =>
            {
                try
                {
                    while (true)
                    {
                        Assert.Equal(expected, m.Predict(regression.Data, 1));
                    }
                }
                catch (ObjectDisposedException)
                {
                }
                catch (Exception e)
                {
                    wrong.Enqueue(e);
                }
            })).ToArray();
            Array.ForEach(threads, t => t.Start());
            Thread.Sleep(5);
            m.Dispose();
            Array.ForEach(threads, t => t.Join());
            Assert.Empty(wrong);
        }
    }

    /// <summary>Models that nobody disposes of are freed: their memory would be about 5 GB.</summary>
    [Fact]
    public void TheGarbageCollectorFreesModels()
    {
        var random = new Random(1);
        double[] x = Enumerable.Range(0, 200).Select(_ => random.NextDouble()).ToArray();
        byte[] bytes;
        long copies, most = 0;
        using (BartModel m = Bart.BartMachine(new BartData { { "x", x } }, x, Small with { NumTrees = 50, NumSamples = 1000, NumBurnIn = 10 }, 1))
        {
            bytes = m.ToBytes();
            copies = 5_000_000_000L / m.ToBytes(1).Length; // a file of version 1 is about as large as the model in memory; version 2 is a third
        }
        for (long i = 0; i < copies; i++)
        {
            BartModel.FromBytes(bytes);
            if (i % 50 == 0)
            {
                GC.Collect();
                GC.WaitForPendingFinalizers();
                using var process = Process.GetCurrentProcess();
                most = Math.Max(most, process.WorkingSet64);
            }
        }
        Assert.True(most < 3_000_000_000L, $"{most} bytes");
    }
}
