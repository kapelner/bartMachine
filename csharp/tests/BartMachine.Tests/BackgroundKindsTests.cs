using System.Diagnostics;

namespace BartMachine.Tests;

/// <summary>The methods with NoWait of the models that have several forests or fits and of cross-validations, and the convergence of a build (<see cref="BackgroundTests"/> has the
/// others).</summary>
[Collection(nameof(Console))]
public class BackgroundKindsTests
{
    /// <summary>Far more samples than any test waits for.</summary>
    private const int Long = 400_000;
    private const int N = 120;
    private static readonly Random Rng = new(1);
    private static readonly double[] A = Rows(_ => Rng.NextDouble()), B = Rows(_ => Rng.NextDouble()), C = Rows(_ => Rng.NextDouble()), Noise = Rows(_ => Normal());
    private static readonly double[] Y = Rows(i => 5 * A[i] + 0.3 * Noise[i]), Varying = Rows(i => 5 * A[i] + Noise[i] * (B[i] > 0.5 ? 3 : 0.1));
    private static readonly string[] Levels = ["a", "b", "c"];
    private static readonly string[] Classes = Rows(i => Y[i] + Normal()).Select(v => v < 1.5 ? "a" : v < 3.5 ? "b" : "c").ToArray();
    private static readonly string[] Two = Y.Select(v => v > 2.5 ? "high" : "low").ToArray();
    private static readonly double[] Treatment = Rows(i => Rng.NextDouble() < 0.3 + 0.4 * B[i] ? 1 : 0), Times = Rows(_ => Rng.Next(1, 5));
    private static readonly int[] Events = Rows(_ => Rng.NextDouble() < 0.7 ? 1 : 0).Select(v => (int)v).ToArray(), EventTypes = Rows(_ => Rng.Next(3)).Select(v => (int)v).ToArray();
    private static readonly double[][] Histories = Times.Select(t => t > 2 ? new double[] { 1, 2 } : []).ToArray();
    private static readonly double[] WithZeros = Rows(i => Classes[i] == "a" ? 0 : Math.Abs(Y[i]) + 0.1), Counts = Rows(i => Math.Floor(-2 * Math.Exp(A[i]) * Math.Log(1 - Rng.NextDouble())));

    private static double[] Rows(Func<int, double> value) => Enumerable.Range(0, N).Select(value).ToArray();

    private static double Normal() => Math.Sqrt(-2 * Math.Log(1 - Rng.NextDouble())) * Math.Cos(2 * Math.PI * Rng.NextDouble());

    private static BartData X() => new() { { "a", A }, { "b", B }, { "c", C } };

    /// <summary>A build of any type of model.</summary>
    private sealed record Started(Func<bool, BuildProgress> Progress, Action Stop, Func<ISavedModel> Wait, Func<string> Text, Action Dispose) : IDisposable
    {
        internal static Started Of<T>(BartMachineBuild<T> build) where T : class, ISavedModel =>
            new(convergence => build.BartMachineProgress(convergence), () => build.BartMachineStop(), () => build.BartMachineWait(), build.ToString, build.Dispose);

        void IDisposable.Dispose() => Dispose();
    }

    private sealed record Kind(BartOptions Defaults, Func<BartOptions, ISavedModel> Fit, Func<BartOptions, bool, Started> Start)
    {
        internal BartOptions Options(int numBurnIn, int numSamples, int numChains) =>
            Defaults with { NumTrees = 8, NumBurnIn = numBurnIn, NumSamples = numSamples, NumChains = numChains, Seed = 3 };
    }

    private static Kind Causal(WrapperOptions? w) => new(new BartOptions(), o => Bart.BartMachineCausal(X(), Treatment, Y, o, w, 2),
        (o, verbose) => Started.Of(Bart.BartMachineCausalNoWait(X(), Treatment, Y, o, w, 2, verbose)));

    private static Kind Bcf(double[]? scores)
    {
        var b = new BcfOptions { NumEffectTrees = 5, PropensityScores = scores };
        return new(BcfModel.DefaultOptions, o => Bart.BartMachineBcf(X(), Treatment, Y, o, b, 2), (o, verbose) => Started.Of(Bart.BartMachineBcfNoWait(X(), Treatment, Y, o, b, 2, verbose)));
    }

    private static Kind Multiclass(MulticlassMethod method)
    {
        var m = new MulticlassOptions { MulticlassMethod = method };
        return new(new BartOptions(), o => Bart.BartMachineMulticlass(X(), Response.Classes(Classes), o, m, 2),
            (o, verbose) => Started.Of(Bart.BartMachineMulticlassNoWait(X(), Response.Classes(Classes), o, m, 2, verbose)));
    }

    private static Kind Of(string name) => name switch
    {
        "causal" => Causal(null),
        "causal without scores" => Causal(new WrapperOptions { Propensity = Propensity.None }),
        "bcf" => Bcf(null),
        "survival" => new(new BartOptions(), o => Bart.BartMachineSurvival(X(), Times, Events, o, null, 2),
            (o, verbose) => Started.Of(Bart.BartMachineSurvivalNoWait(X(), Times, Events, o, null, 2, verbose))),
        "competing risks" => new(new BartOptions(), o => Bart.BartMachineCompetingRisks(X(), Times, EventTypes, o, null, 2),
            (o, verbose) => Started.Of(Bart.BartMachineCompetingRisksNoWait(X(), Times, EventTypes, o, null, 2, verbose))),
        "recurrent" => new(new BartOptions(), o => Bart.BartMachineRecurrent(X(), Histories, Times, o, null, 2),
            (o, verbose) => Started.Of(Bart.BartMachineRecurrentNoWait(X(), Histories, Times, o, null, 2, verbose))),
        "hurdle" => new(new BartOptions(), o => Bart.BartMachineHurdle(X(), WithZeros, o, null, 2),
            (o, verbose) => Started.Of(Bart.BartMachineHurdleNoWait(X(), WithZeros, o, null, 2, verbose))),
        "count" => new(new BartOptions(), o => Bart.BartMachineCount(X(), Counts, o, new() { Family = CountFamily.NegativeBinomial }, 2),
            (o, verbose) => Started.Of(Bart.BartMachineCountNoWait(X(), Counts, o, new() { Family = CountFamily.NegativeBinomial }, 2, verbose))),
        _ => Multiclass(Enum.Parse<MulticlassMethod>(name)),
    };

    private static readonly string[] Shown = ["Sequential", "ProbitIndependent", "Probit", "Logit", "survival", "competing risks", "recurrent", "hurdle", "count", "causal without scores"];
    private static readonly string[] WithScores = ["causal", "bcf"];

    public static TheoryData<string, int> Kinds()
    {
        var data = new TheoryData<string, int>();
        foreach (string name in Shown)
        {
            data.Add(name, 1);
            data.Add(name, 2);
        }
        return data;
    }

    public static TheoryData<string, int> AllKinds()
    {
        TheoryData<string, int> data = Kinds();
        foreach (string name in WithScores)
        {
            data.Add(name, 1);
            data.Add(name, 2);
        }
        return data;
    }

    private static void Until(Func<bool, BuildProgress> progress, Func<BuildProgress, bool> reached)
    {
        var time = Stopwatch.StartNew();
        while (!reached(progress(false)) && time.Elapsed.TotalSeconds < 60)
        {
            Thread.Sleep(10);
        }
    }

    private static ISavedModel StopAfterSamples(Started build)
    {
        Until(build.Progress, now => now.NumSamplesCompleted >= 5);
        build.Stop();
        return build.Wait();
    }

    private static NamedArrays FitResults(ISavedModel model) => model switch
    {
        WrapperModel m => m.FitResults(),
        MulticlassModel m => m.FitResults(),
        BcfModel m => m.FitResults(),
        _ => throw new ArgumentException(model.Kind.ToString()),
    };

    private static int NumDraws(ISavedModel model) => model switch
    {
        WrapperModel m => m.NumDraws,
        MulticlassModel m => m.NumDraws,
        BcfModel m => m.NumDraws,
        BartModel m => m.NumDraws,
        ExtendedModel m => m.NumDraws,
        _ => throw new ArgumentException(model.Kind.ToString()),
    };

    private static void SameResults(NamedArrays expected, NamedArrays actual)
    {
        Assert.Equal(expected.Keys, actual.Keys);
        foreach (string name in expected.Keys)
        {
            Assert.Equal(expected[name].Values, actual[name].Values);
        }
    }

    private static string Printed(Action run)
    {
        TextWriter before = Console.Out;
        using var text = new StringWriter();
        Console.SetOut(text);
        try
        {
            run();
        }
        finally
        {
            Console.SetOut(before);
        }
        return text.ToString();
    }

    [Theory]
    [MemberData(nameof(AllKinds))]
    public void TheModelIsThatOfAFitThatWaits(string name, int numChains)
    {
        Kind kind = Of(name);
        using Started build = kind.Start(kind.Options(20, 31, numChains), false);
        using ISavedModel model = build.Wait(), waited = kind.Fit(kind.Options(20, 31, numChains));
        Assert.Same(model, build.Wait());
        Assert.Equal(waited.ToBytes(), model.ToBytes());
        SameResults(FitResults(waited), FitResults(model));
        BuildProgress now = build.Progress(true);
        Assert.True(now.Done && !now.Stopped && !now.Failed);
        Assert.Equal((1.0, 31), (now.Progress, now.NumSamplesCompleted));
        Assert.True(now.Convergence == null && now.SamplingError == null && now.CrossValidated == null);
    }

    [Theory]
    [MemberData(nameof(Kinds))]
    public void AStoppedModelIsThatOfAShorterRun(string name, int numChains)
    {
        Kind kind = Of(name);
        using Started build = kind.Start(kind.Options(20, Long, numChains), false);
        using ISavedModel model = StopAfterSamples(build);
        Assert.InRange(NumDraws(model), 2, Long - 1);
        // a chain that had not begun is left out where the forests are updated in turn; the file has no number of chains to ask for, so both are tried
        bool same = false;
        for (int chains = 1; chains <= numChains && !same; chains++)
        {
            using ISavedModel shorter = kind.Fit(kind.Options(20, NumDraws(model), chains));
            same = shorter.ToBytes().AsSpan().SequenceEqual(model.ToBytes());
            if (same)
            {
                SameResults(FitResults(shorter), FitResults(model));
            }
        }
        Assert.True(same);
        Assert.True(build.Progress(true).Stopped);
    }

    [Fact]
    public void AStoppedCausalModelHasAllOfItsPropensityScores()
    {
        // its propensity model is as long as its outcome model, that of a Bayesian causal forest is short
        Kind kind = Of("causal");
        using (Started build = kind.Start(kind.Options(20, 20_000, 1), false))
        {
            using var model = (WrapperModel)StopAfterSamples(build);
            double[] scores = model.FitResults()["propensity"].Values;
            Assert.True(model.NumDraws >= 5);
            using var shorter = (WrapperModel)Causal(new WrapperOptions { PropensityScores = scores }).Fit(kind.Options(20, model.NumDraws, 1));
            SameResults(shorter.FitResults(), model.FitResults());
            Assert.Equal(shorter.PredictCausal(X(), scores)["cate_mean"].Values, model.PredictCausal(X())["cate_mean"].Values);
        }
        kind = Of("bcf");
        using (Started build = kind.Start(kind.Options(20, Long, 1), false))
        {
            using var model = (BcfModel)StopAfterSamples(build);
            Assert.True(model.NumDraws >= 5);
            using var shorter = (BcfModel)Bcf(model.FitResults()["propensity"].Values).Fit(kind.Options(20, model.NumDraws, 1));
            SameResults(shorter.FitResults(), model.FitResults());
        }
    }

    private static void NoModel(string expected, Started build)
    {
        build.Stop();
        Assert.Contains(expected, Assert.Throws<BartException>(() => build.Wait()).Message);
        Assert.False(build.Progress(true).Failed);
        build.Dispose();
    }

    [Fact]
    public void StoppedBeforeThereIsAModelIsAnError()
    {
        foreach (string name in Shown)
        {
            NoModel("burn-in", Of(name).Start(Of(name).Options(Long, 10, 2), false));
        }
        NoModel("propensity scores", Of("causal").Start(Of("causal").Options(Long, Long, 1), false));
        NoModel("The build was stopped", Of("bcf").Start(Of("bcf").Options(Long, Long, 1), false)); // the scores of a Bayesian causal forest are there soon: it can be in its burn-in already
        Started build = Of("bcf").Start(Of("bcf").Options(Long, 10, 1), false); // the scores are there, but the outcome model is in its burn-in
        Until(build.Progress, now => now.IterationsByModel[0, 1] > 0);
        NoModel("burn-in", build);
    }

    [Fact]
    public void TheProgressOfSeveralForests()
    {
        using (Started build = Of("competing risks").Start(Of("competing risks").Options(20, Long, 2), true))
        {
            BuildProgress? now = null;
            string text = Printed(() =>
            {
                Until(build.Progress, p => p.NumSamplesCompleted > 0);
                now = build.Progress(true);
            });
            Assert.Contains("% of the work", text);
            Assert.Equal(["event_1", "event_2"], now!.Models!);
            Assert.Equal((4, 2, 2, 2), (now.Iterations.Length, now.IterationsByModel.GetLength(0), now.IterationsByModel.GetLength(1), now.NumIterationsByModel.Length));
            Assert.Equal(now.Iterations[2], now.IterationsByModel[0, 1]);
            Assert.Equal(now.NumIterationsByModel[0] + now.NumIterationsByModel[1], now.NumIterations);
            Assert.True(now.NumIterations >= Long / 2 && now.Progress is > 0 and < 1 && now.TimeRemainingEstimate > 0);
            Assert.Contains("background", build.Text());
        }
        using (Started build = Of("causal").Start(Of("causal").Options(20, Long, 1), false))
        {
            Until(build.Progress, p => p.Iterations[0] > 100);
            BuildProgress now = build.Progress(true);
            Assert.Equal(["propensity", "outcome"], now.Models!);
            Assert.True(now.NumSamplesCompleted == 0 && now.Progress is > 0 and < 0.5);
        }
        using (Started build = Of("Sequential").Start(Of("Sequential").Options(20, 10, 1), false))
        {
            Assert.Equal(["a vs later", "b vs later"], build.Progress(true).Models!);
        }
        using (Started build = Of("hurdle").Start(Of("hurdle").Options(20, 10, 1), false))
        {
            Assert.Equal(["zero", "positive"], build.Progress(true).Models!);
        }
        using (Started build = Of("Probit").Start(Of("Probit").Options(20, 10, 2), false))
        {
            BuildProgress now = build.Progress(true);
            Assert.Null(now.Models);
            Assert.Equal((2, 1, 1), (now.Iterations.Length, now.IterationsByModel.GetLength(1), now.NumIterationsByModel.Length));
        }
    }

    [System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.NoInlining)]
    private static void Drop()
    {
        foreach (string name in Shown.Concat(WithScores))
        {
            Of(name).Start(Of(name).Options(20, Long, 2), false); // nothing refers to it
        }
    }

    [Fact]
    public void BuildsThatNothingRefersTo()
    {
        var time = Stopwatch.StartNew();
        Drop();
        GC.Collect(); // the finalizers free the builds while they run
        GC.WaitForPendingFinalizers();
        foreach (string name in Shown.Concat(WithScores))
        {
            Of(name).Start(Of(name).Options(20, Long, 2), false).Dispose();
        }
        Cv(Y, new CvOptions(), Long).Dispose();
        Assert.True(time.Elapsed.TotalSeconds < 60);
        using ISavedModel model = Of("hurdle").Fit(Of("hurdle").Options(20, 5, 1)); // the engine is as it was
        Assert.Equal(5, NumDraws(model));
    }

    [Fact]
    public void MistakesAreFoundAtTheStart()
    {
        double[] few = Rows(i => i < 2 ? i + 1 : 0);
        Assert.Contains("at least 5 positive", Assert.ThrowsAny<ArgumentException>(() => Bart.BartMachineHurdleNoWait(X(), few)).Message); // which the engine finds
        foreach (string name in Shown.Concat(WithScores))
        {
            Assert.ThrowsAny<ArgumentException>(() => Of(name).Start(Of(name).Options(20, 10, 1) with { NumTrees = 0 }, false));
        }
    }

    // ---- the convergence of the builds that show their draws

    [Fact]
    public void TheConvergenceSoFar()
    {
        var options = new BartOptions { NumTrees = 10, NumBurnIn = 20, NumSamples = 60, NumChains = 2, Seed = 3 };
        BartMachineBuild<BartModel>? regression = null;
        Printed(() => regression = Bart.BartMachineNoWait(X(), Y, options, 2, verbose: true));
        using (regression)
        {
            using BartModel model = regression!.BartMachineWait();
            BuildProgress? now = null;
            string text = Printed(() => now = regression.BartMachineProgress());
            BuildConvergence seen = now!.Convergence!;
            Assert.Equal(["f(x)", "sigma^2"], seen.Diagnostics.Select(d => d.Quantity));
            Assert.Null(seen.Reason);
            Assert.Equal((50, 2, 30, 1), (seen.NumRows, seen.NumChains, seen.NumDrawsPerChain, seen.Every));
            Assert.Equal(model.SummaryValues().Values.Scalar("rhat"), seen.Diagnostics[0].Rhat);
            Assert.True(now.SamplingError > 0);
            Assert.Contains("Split R-hat (ESS): f(x) ", text);
            Assert.Contains("; 2 chains of 30 draws.\n", text);
            Assert.Contains("Sampling error of the mean prediction: 0.", text);
            Assert.Contains(" of the variance of y (2 chains).\n", text);
            Printed(() => now = regression.BartMachineProgress(convergence: false));
            Assert.True(now.Convergence == null && now.SamplingError == null);
        }
        using (var build = Bart.BartMachineNoWait(X(), Y, options with { NumBurnIn = Long }, 2))
        {
            BuildProgress now = build.BartMachineProgress();
            Assert.Equal("too few draws after the burn-in", now.Convergence!.Reason);
            Assert.Null(now.SamplingError);
            Assert.Contains("Split R-hat: not known (too few draws after the burn-in).", build.ToString());
        }
        using (var build = Bart.BartMachineOrdinalNoWait(X(), Classes, Levels, options, numThreads: 2))
        {
            build.BartMachineWait().Dispose();
            BuildProgress now = build.BartMachineProgress();
            Assert.Equal(["f(x)"], now.Convergence!.Diagnostics.Select(d => d.Quantity));
            Assert.Null(now.SamplingError);
            Assert.DoesNotContain("Sampling error", build.ToString());
        }
    }

    // ---- cross-validations

    private static readonly BartOptions Short = new() { NumBurnIn = 20, NumSamples = 30, NumChains = 1, Seed = 3 };

    private static CvOptions Small(CvOptions tries) => tries with { NumTreesCvs = tries.NumTreesCvs ?? [4, 8], KCvs = tries.KCvs ?? [1, 2], KFolds = 2 };

    private static BartMachineBuild<CvFit<BartModel>> Cv(double[] y, CvOptions tries, int numSamples, bool verbose = false) =>
        Bart.BartMachineCVNoWait(X(), y, Short with { NumSamples = numSamples }, Small(tries), 2, verbose);

    private static void SameCv<T>(BartMachineBuild<CvFit<T>> start, CvFit<T> fit) where T : class, ISavedModel
    {
        using var build = start;
        using CvFit<T> found = build.BartMachineWait(), waited = fit;
        Assert.Same(found, build.BartMachineWait());
        SameResults(waited.CvStats, found.CvStats);
        Assert.Equal(waited.Folds, found.Folds);
        Assert.Equal(waited.CvTrials == null, found.CvTrials == null);
        if (waited.CvTrials != null)
        {
            SameResults(waited.CvTrials, found.CvTrials!);
        }
        Assert.Equal((waited.Model == null, waited.Extended == null), (found.Model == null, found.Extended == null));
        ISavedModel expected = (ISavedModel?)waited.Model ?? waited.Extended!, model = (ISavedModel?)found.Model ?? found.Extended!;
        Assert.Equal(expected.ToBytes(), model.ToBytes());
        BuildProgress now = build.BartMachineProgress();
        Assert.Equal((1.0, 1.0, NumDraws(model)), (now.Progress, now.CrossValidated, now.NumSamplesCompleted));
        Assert.Null(now.Convergence);
    }

    private static void SamePlainCv(Response y, BartOptions options, CvOptions tries) =>
        SameCv(Bart.BartMachineCVNoWait(X(), y, options, Small(tries), 2), Bart.BartMachineCV(X(), y, options, Small(tries), 2));

    [Fact]
    public void ACrossValidationGivesWhatOneThatWaitsGives()
    {
        SamePlainCv(Y, Short, new());
        SamePlainCv(Y, Short, new() { ShareModels = false, SparseCvs = [true, false] });
        SamePlainCv(Y, Short with { NumChains = 2 }, new() { SampleKCvs = [false, true] });
        SamePlainCv(Y, Short, new() { Search = CvSearch.Random, SearchBudget = 3, AlphaCvs = [0.5, 0.95] });
        SamePlainCv(Y, Short, new() { Search = CvSearch.Halving, SearchBudget = 3 });
        SamePlainCv(Y, Short, new() { Search = CvSearch.Bayesopt, SearchBudget = 4 });
        SamePlainCv(Y, Short, new() { LossFunction = CvLoss.LogDensity });
        SamePlainCv(Response.Classes(Two), Short, new() { LossFunction = CvLoss.Misclassification });
        // the number of draws of the last model can depend on the choice: by default it is 1500 if k is drawn, else 1000
        SamePlainCv(Response.Classes(Two), new() { NumBurnIn = 20, NumChains = 1, Seed = 3 }, new() { NumTreesCvs = [4], KCvs = [2], SampleKCvs = [true, false] });
        // either kind is chosen
        SamePlainCv(Varying, Short, new() { HeteroskedasticCvs = [false, true] });
        SamePlainCv(Y, Short, new() { HeteroskedasticCvs = [false, true] });
        SamePlainCv(Varying, Short, new() { Heteroskedastic = true, VariancePriorSd = 0.4 });
    }

    [Fact]
    public void ACrossValidationOfTheOtherKindsGivesWhatOneThatWaitsGives()
    {
        BartOptions log = Short with { ResponseTransform = ResponseTransform.Log };
        double[] positive = Varying.Select(v => Math.Exp(v / 5)).ToArray();
        foreach (CvOptions c in new[] { Small(new()), Small(new() { HeteroskedasticCvs = [false, true] }) })
        {
            SameCv(Bart.BartMachineExtendedCVNoWait(X(), positive, log, c, 2), Bart.BartMachineExtendedCV(X(), positive, log, c, 2));
        }
        foreach (CvOptions c in new[] { Small(new()), Small(new() { Search = CvSearch.Random, SearchBudget = 3 }) })
        {
            SameCv(Bart.BartMachineCVNoWait(X(), Classes, Levels, Short, null, c, 2), Bart.BartMachineCV(X(), Classes, Levels, Short, null, c, 2));
        }
        foreach (MulticlassMethod method in new[] { MulticlassMethod.ProbitIndependent, MulticlassMethod.Sequential })
        {
            var m = new MulticlassOptions { MulticlassMethod = method };
            SameCv(Bart.BartMachineMulticlassCVNoWait(X(), Response.Classes(Classes), Short, m, Small(new()), 2),
                Bart.BartMachineMulticlassCV(X(), Response.Classes(Classes), Short, m, Small(new()), 2));
        }
    }

    [Fact]
    public void AStoppedCrossValidation()
    {
        BartMachineBuild<CvFit<BartModel>>? first = null;
        Assert.Equal("bartMachine cross-validates in the background...\n", Printed(() => first = Cv(Y, new(), Long, verbose: true)));
        Printed(() =>
        {
            BuildProgress now = first!.BartMachineProgress();
            Assert.True(now.CrossValidated < 1 && now.NumSamplesCompleted == 0);
        });
        // with the second, neither kind of model was chosen yet
        foreach (BartMachineBuild<CvFit<BartModel>> build in new[] { first!, Cv(Varying, new() { HeteroskedasticCvs = [false, true] }, Long) })
        {
            Printed(() => build.BartMachineStop());
            Assert.Contains("during the cross-validation", Assert.Throws<BartException>(() => build.BartMachineWait()).Message);
            build.Dispose();
        }
        // few and short chains in the folds, so that the last model is the long one
        using (var build = Cv(Y, new() { CvChainShare = 0.0001 }, Long))
        {
            Until(convergence => build.BartMachineProgress(convergence), now => now.NumSamplesCompleted >= 5);
            using CvFit<BartModel> fit = build.BartMachineStop().BartMachineWait();
            Assert.InRange(fit.Model.NumDraws, 5, Long - 1);
            Assert.Equal(12, fit.CvStats["k"].Values.Length);
            using BartModel shorter = Bart.BartMachine(X(), Y, Best(fit, fit.Model.NumDraws), 2);
            Assert.Equal(shorter.ToBytes(), fit.Model.ToBytes());
        }
        using (var build = Cv(Varying, new() { CvChainShare = 0.0001, Heteroskedastic = true, NumVarianceTrees = 5 }, Long))
        {
            Until(convergence => build.BartMachineProgress(convergence), now => now.NumSamplesCompleted >= 5);
            using CvFit<BartModel> fit = build.BartMachineStop().BartMachineWait();
            Assert.Null(fit.Model);
            Assert.InRange(fit.Extended!.NumDraws, 5, Long - 1);
            using ExtendedModel shorter = Bart.BartMachineExtended(X(), Varying, Best(fit, fit.Extended.NumDraws), new() { Heteroskedastic = true, NumVarianceTrees = 5 }, 2);
            Assert.Equal(shorter.ToBytes(), fit.Extended.ToBytes());
        }
    }

    private static BartOptions Best(CvFit<BartModel> fit, int numSamples)
    {
        double First(string name) => fit.CvStats[name].Values[0];
        return Short with { NumSamples = numSamples, NumTrees = (int)First("num_trees"), K = First("k"), Nu = First("nu"), Q = First("q"), Alpha = First("alpha") };
    }

    [Fact]
    public void MistakesInACrossValidationAreFoundAtTheStart()
    {
        Assert.ThrowsAny<ArgumentException>(() => Cv(Y, new() { KCvs = [-1] }, 30));
        Assert.ThrowsAny<ArgumentException>(() => Bart.BartMachineCVNoWait(X(), Response.Classes(Classes), Short, Small(new())));
        Assert.ThrowsAny<ArgumentException>(() => Bart.BartMachineCVNoWait(X(), Response.Classes(Two), Short, Small(new() { LossFunction = CvLoss.LogDensity })));
        Assert.ThrowsAny<ArgumentException>(() => Bart.BartMachineMulticlassCVNoWait(X(), Response.Classes(Classes), Short, null, Small(new() { Search = CvSearch.Random })));
        Assert.ThrowsAny<ArgumentException>(() => Bart.BartMachineExtendedCVNoWait(X(), Y, Short, Small(new() { HeteroskedasticCvs = [false, true] })));
    }
}
