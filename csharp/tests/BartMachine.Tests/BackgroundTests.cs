using System.Diagnostics;

namespace BartMachine.Tests;

/// <summary>Models that are built in the background: the methods with NoWait and <see cref="BartMachineBuild{TModel}"/>.</summary>
public class BackgroundTests
{
    /// <summary>Far more samples than any test waits for.</summary>
    private const int Long = 2_000_000;
    private const int N = 120;
    private static readonly double[] A = Parts(0.6180339887), B = Parts(0.7548776662), Noise = Parts(0.5698402910);
    private static readonly double[] Y = Enumerable.Range(0, N).Select(i => 1 + 5 * A[i] + Noise[i]).ToArray();
    private static readonly string[] Ordinal = Y.Select(v => v < 3 ? "low" : v < 5 ? "mid" : "high").ToArray();
    private static readonly string[] Levels = ["low", "mid", "high"];
    private static readonly BartOptions Options = new() { NumTrees = 10, NumBurnIn = 20, NumSamples = 40, NumChains = 2, Seed = 3 };

    private static double[] Parts(double by) => Enumerable.Range(1, N).Select(i => i * by % 1).ToArray();

    private static BartData X() => new() { { "a", A }, { "b", B } };

    private static BuildProgress UntilSamples<T>(BartMachineBuild<T> build) where T : class, ISavedModel
    {
        var time = Stopwatch.StartNew();
        BuildProgress now = build.BartMachineProgress(convergence: false);
        while (now.NumSamplesCompleted < 5 && time.Elapsed.TotalSeconds < 60)
        {
            Thread.Sleep(10);
            now = build.BartMachineProgress(convergence: false);
        }
        return now;
    }

    [Fact]
    public void TheModelIsThatOfAFitThatWaits()
    {
        foreach (BartOptions o in new[] { Options, Options with { Thin = 2 } })
        {
            using var build = Bart.BartMachineNoWait(X(), Y, o, 2);
            using BartModel model = build.BartMachineWait(), waited = Bart.BartMachine(X(), Y, o, 2);
            Assert.Equal(waited.ToBytes(), model.ToBytes());
            Assert.Same(model, build.BartMachineWait());
            BuildProgress now = build.BartMachineProgress();
            Assert.True(now.Done && !now.Stopped && !now.Failed && now.TimeRemainingEstimate == null);
            Assert.Equal((1.0, 40), (now.Progress, now.NumSamplesCompleted));
        }
        Response classes = Response.Classes(Y.Select(v => v > 4 ? "high" : "low"));
        using (var build = Bart.BartMachineNoWait(X(), classes, Options, 2))
        {
            using BartModel model = build.BartMachineWait(), waited = Bart.BartMachine(X(), classes, Options, 2);
            Assert.Equal(waited.ToBytes(), model.ToBytes());
        }
        foreach ((BartOptions o, ExtendedOptions e) in new (BartOptions, ExtendedOptions)[]
        {
            (Options, new() { Heteroskedastic = true }), (Options, new() { LinearCovariates = ["b"] }), (Options, new() { Censored = Y.Select(v => v > 5).ToArray() }),
            (Options with { Quantile = 0.8 }, new()), (Options with { NonparametricErrors = true }, new()), (Options with { ResponseTransform = ResponseTransform.Log }, new()),
        })
        {
            using var build = Bart.BartMachineExtendedNoWait(X(), Y, o, e, 2);
            using ExtendedModel model = build.BartMachineWait(), waited = Bart.BartMachineExtended(X(), Y, o, e, 2);
            Assert.Equal(waited.ToBytes(), model.ToBytes());
        }
        using (var build = Bart.BartMachineOrdinalNoWait(X(), Ordinal, Levels, Options, numThreads: 2))
        {
            using ExtendedModel model = build.BartMachineWait(), waited = Bart.BartMachineOrdinal(X(), Ordinal, Levels, Options, numThreads: 2);
            Assert.Equal(waited.ToBytes(), model.ToBytes());
        }
    }

    [Theory]
    [InlineData(1)]
    [InlineData(3)]
    public void AStoppedModelIsThatOfAShorterRun(int thin)
    {
        BartOptions one = Options with { Thin = thin, NumChains = 1 };
        using var build = Bart.BartMachineNoWait(X(), Y, one with { NumSamples = Long }, 2);
        BuildProgress now = UntilSamples(build);
        Assert.True(!now.Done && !now.Stopped && now.Progress is > 0 and < 1 && now.TimeRemainingEstimate > 0);
        Assert.Equal((1, Long), (now.Iterations.Length, now.NumSamples));
        Assert.True(now.NumIterations > Long);
        Assert.Contains("draws after the burn-in", build.ToString());
        Assert.Same(build, build.BartMachineStop());
        using BartModel model = build.BartMachineWait();
        Assert.InRange(model.NumDraws, 5, Long - 1);
        using BartModel shorter = Bart.BartMachine(X(), Y, one with { NumSamples = model.NumDraws }, 2);
        Assert.Equal(shorter.ToBytes(), model.ToBytes());
        Assert.True(build.BartMachineProgress().Stopped);
    }

    [Fact]
    public void StoppedInTheBurnInThereIsNoModel()
    {
        using var build = Bart.BartMachineNoWait(X(), Y, Options with { NumBurnIn = Long }, 2);
        build.BartMachineStop();
        Assert.Contains("burn-in", Assert.Throws<BartException>(() => build.BartMachineWait()).Message);
    }

    [Fact]
    public void WaitingDisposingAndRefusals()
    {
        BartOptions many = Options with { NumSamples = Long };
        var build = Bart.BartMachineNoWait(X(), Y, many, 2);
        using (var soon = new CancellationTokenSource(50))
        {
            Assert.ThrowsAny<OperationCanceledException>(() => build.BartMachineWait(soon.Token));
        }
        Assert.False(build.BartMachineProgress().Done);
        BartModel? model = null;
        var waiting = new Thread(() => model = build.BartMachineWait());
        waiting.Start();
        UntilSamples(build);
        build.BartMachineStop();
        waiting.Join();
        build.Dispose();
        Assert.True(model!.NumDraws >= 1); // it stays
        model.Dispose();
        Assert.Throws<ObjectDisposedException>(() => build.BartMachineProgress());
        for (int i = 0; i < 5; i++)
        {
            Bart.BartMachineNoWait(X(), Y, many, 2); // nothing refers to it
        }
        GC.Collect();
        GC.WaitForPendingFinalizers();
        Assert.ThrowsAny<ArgumentException>(() => Bart.BartMachineNoWait(X(), Response.Classes(Ordinal), Options));
        Assert.ThrowsAny<ArgumentException>(() => Bart.BartMachineNoWait(X(), Y, Options with { Quantile = 0.5 }));
        Assert.ThrowsAny<ArgumentException>(() => Bart.BartMachineNoWait(X(), Y, Options with { NumTrees = 0 }));
    }

    private static void Watched<T>(BartMachineBuild<T> build, Func<T> fit, bool ofSigsq) where T : class, ISavedModel
    {
        using (build)
        {
            var seen = new List<BuildProgress>();
            BuildProgress last = build.BartMachineWatch(0.1, now => { seen.Add(now); return true; }); // the build may have ended before the first look
            Assert.True(last.Done && !last.Failed);
            Assert.Equal(300, last.NumSamplesCompleted);
            Assert.Same(last, seen[^1]);
            BuildDraws draws = last.Draws!;
            Assert.Equal(2 * (last.NumIterations + 1), draws.Chain.Length);
            Assert.Equal(ofSigsq, draws.Sigsq != null);
            Assert.Equal((1, 0, 2, last.NumIterations), (draws.Chain[0], draws.Iteration[0], draws.Chain[^1], draws.Iteration[^1]));
            Assert.All(seen, now => Assert.Contains(ofSigsq ? "\"Sigsq by MCMC Iteration\"" : "\"Number of Leaves by MCMC Iteration\"", now.Figure!.Json()));
            Assert.Equal((byte)'P', last.Figure!.Png(400, 300)[1]);
            using (T model = build.BartMachineWait(), waited = fit())
            {
                Assert.Equal(waited.ToBytes(), model.ToBytes());
            }
            Assert.True(build.BartMachineWatch().Done); // after the end: one look, whatever the delay
        }
    }

    [Fact]
    public void ABuildThatIsWatchedIsThatOfAFit()
    {
        BartOptions o = Options with { NumSamples = 300 };
        Response classes = Response.Classes(Y.Select(v => v > 4 ? "high" : "low"));
        ExtendedOptions noise = new() { Heteroskedastic = true };
        Watched(Bart.BartMachineNoWait(X(), Y, o, 2), () => Bart.BartMachine(X(), Y, o, 2), true);
        Watched(Bart.BartMachineNoWait(X(), classes, o, 2), () => Bart.BartMachine(X(), classes, o, 2), false);
        Watched(Bart.BartMachineExtendedNoWait(X(), Y, o, noise, 2), () => Bart.BartMachineExtended(X(), Y, o, noise, 2), false);
        Watched(Bart.BartMachineOrdinalNoWait(X(), Ordinal, Levels, o, numThreads: 2), () => Bart.BartMachineOrdinal(X(), Ordinal, Levels, o, numThreads: 2), false);
    }

    [Fact]
    public void WatchingABuildThatRuns()
    {
        using var build = Bart.BartMachineNoWait(X(), Y, Options with { NumSamples = Long }, 2);
        UntilSamples(build);
        int calls = 0;
        BuildProgress once = build.BartMachineWatch(null, _ => ++calls > 0);
        Assert.Equal(1, calls);
        Assert.True(!once.Done && once.Convergence != null && once.Draws!.Chain.Length > 20);
        Assert.True(build.BartMachineProgress() is { Draws: null, Figure: null });
        build.BartMachineWatch(0.1, _ => ++calls < 4); // false ends the watching
        Assert.Equal(4, calls);
        Assert.Throws<InvalidOperationException>(() => build.BartMachineWatch(onPlot: _ => throw new InvalidOperationException("enough")));
        using (var soon = new CancellationTokenSource(200))
        {
            Assert.ThrowsAny<OperationCanceledException>(() => build.BartMachineWatch(60, cancellationToken: soon.Token));
        }
        Assert.True(build.BartMachineProgress() is { Done: false, Stopped: false }); // and not the build
        foreach (double wrong in new[] { 0, 0.05, -1, double.NaN, double.PositiveInfinity })
        {
            Assert.Throws<ArgumentOutOfRangeException>(() => build.BartMachineWatch(wrong));
        }
        // not the long one: after a stop the convergence is that of all its draws, which takes long
        using var small = Bart.BartMachineNoWait(X(), Y, Options, 2);
        using (BartModel model = small.BartMachineWait())
        {
            double[,] record = model.SigsqRecord();
            double[] sigsq = small.BartMachineWatch(null).Draws!.Sigsq!;
            Assert.Equal(record.Length, sigsq.Length);
            Assert.Equal((record[0, 0], record[7, 0], record[record.GetLength(0) - 1, record.GetLength(1) - 1]), (sigsq[0], sigsq[7], sigsq[^1]));
        }
        using var several = Bart.BartMachineMulticlassNoWait(X(), Response.Classes(Ordinal), Options, numThreads: 2);
        Assert.StartsWith("There is nothing to plot: this kind of model does not show its draws while it is built.",
            Assert.ThrowsAny<ArgumentException>(() => several.BartMachineWatch(null)).Message);
    }
}
