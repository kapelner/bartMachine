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
}
