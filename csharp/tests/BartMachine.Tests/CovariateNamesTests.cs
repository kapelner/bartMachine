namespace BartMachine.Tests;

/// <summary>Covariates with the name of a column that the model adds, and the imputation of the covariates of causal forests.</summary>
[Collection(nameof(Console))]
public class CovariateNamesTests
{
    private const int N = 60;
    private static readonly BartOptions Options = new() { NumTrees = 5, NumBurnIn = 10, NumSamples = 20, NumChains = 1, Seed = 3 };
    private static readonly BartOptions Forest = BcfModel.DefaultOptions with { NumTrees = 5, NumBurnIn = 10, NumSamples = 20, NumChains = 1, Seed = 3 };
    private static readonly double[] X1 = Each(i => i * 37 % N / 60.0), X2 = Each(i => i * 23 % N / 60.0), Z = Each(i => i % 2), Time = Each(i => 1 + i % 4);
    private static readonly double[] Y = Each(i => X1[i] + Z[i] + 0.1 * (i % 3));

    private static double[] Each(Func<int, double> f) => Enumerable.Range(0, N).Select(f).ToArray();

    private static int[] Codes(int k) => Enumerable.Range(0, N).Select(i => i % k).ToArray();

    private static BartData Named(string name, int rows) => new() { { name, X1[..rows] }, { "x2", X2[..rows] } };

    private static double[][] Histories(int rows) => Time[..rows].Select(t => t > 2 ? new[] { 1.0 } : []).ToArray();

    private static ISavedModel Start(string kind, BartData x) => kind switch
    {
        "survival" => Bart.BartMachineSurvivalNoWait(x, Time, Codes(2), Options, null, 1).BartMachineWait(),
        "competing_risks" => Bart.BartMachineCompetingRisksNoWait(x, Time, Codes(3), Options, null, 1).BartMachineWait(),
        "recurrent" => Bart.BartMachineRecurrentNoWait(x, Histories(N), Time, Options, null, 1).BartMachineWait(),
        "causal" => Bart.BartMachineCausalNoWait(x, Z, Y, Options, null, 1).BartMachineWait(),
        _ => Bart.BartMachineBcfNoWait(x, Z, Y, Forest, null, 1).BartMachineWait(),
    };

    private static ISavedModel Fit(string kind, BartData x, BartOptions? options = null) => kind switch
    {
        "survival" => Bart.BartMachineSurvival(x, Time, Codes(2), options ?? Options, null, 1),
        "competing_risks" => Bart.BartMachineCompetingRisks(x, Time, Codes(3), Options, null, 1),
        "recurrent" => Bart.BartMachineRecurrent(x, Histories(N), Time, Options, null, 1),
        "causal" => Bart.BartMachineCausal(x, Z, Y, Options, null, 1),
        _ => Bart.BartMachineBcf(x, Z, Y, Forest, null, 1),
    };

    private static double[] Predicted(ISavedModel model, BartData x) => model switch
    {
        BcfModel m => m.BcfEffects(x).Vector("cate_mean"),
        WrapperModel { Kind: ModelKind.Causal } m => m.PredictCausal(x).Vector("cate_mean"),
        WrapperModel { Kind: ModelKind.Recurrent } m => m.PredictRecurrent(x, Histories(x.Rows), Time[..x.Rows]).Vector("expected_mean"),
        WrapperModel m => m.PredictSurvival(x).Vector("survival_mean"),
        _ => throw new ArgumentException("not a model of these tests"),
    };

    [Theory]
    [InlineData("survival", "time")]
    [InlineData("competing_risks", "time")]
    [InlineData("recurrent", "num_previous")]
    [InlineData("causal", "treatment")]
    [InlineData("causal", "propensity_score")]
    [InlineData("bcf", "propensity")]
    public void ACovariateNamedAsAnAddedColumnIsRenamedInTheTrees(string kind, string name)
    {
        var models = new ISavedModel[3];
        foreach ((string text, string error) in new[] { StudiesTests.Printed(() => models[0] = Fit(kind, Named(name, N))), StudiesTests.Printed(() => models[1] = Start(kind, Named(name, N))) })
        {
            Assert.Equal("", text);
            Assert.StartsWith("Warning: ", error);
            Assert.Contains($"\"{name}\" is called \"x_{name}\"", error);
        }
        byte[] file = models[0].ToBytes();
        Assert.Equal(file, models[1].ToBytes());
        Assert.Equal(("", ""), StudiesTests.Printed(() => models[2] = Bart.FromBytes(file)));
        using ISavedModel plain = Fit(kind, Named("x1", N)); // the name changes nothing but the name
        foreach (ISavedModel model in models)
        {
            Assert.Equal(Predicted(plain, Named("x1", 5)), Predicted(model, Named(name, 5)));
            model.Dispose();
        }
    }

    [Fact]
    public void InInteractionConstraintsTheNameIsTheCovariate()
    {
        using ISavedModel named = Fit("survival", Named("time", N), Options with { InteractionConstraints = [["time", "x2"], ["2"]] });
        using ISavedModel plain = Fit("survival", Named("x1", N), Options with { InteractionConstraints = [["x1", "x2"], ["time"]] });
        Assert.Equal(Predicted(plain, Named("x1", 5)), Predicted(named, Named("time", 5)));
        Assert.Throws<ArgumentException>(() => Fit("survival", Named("x1", N), Options with { InteractionConstraints = [["3"]] }));
    }

    /// <summary>x3 misses every 7th value and g every 9th.</summary>
    private static BartData Missing(int rows)
    {
        var x = new BartData { { "x1", X1[..rows] }, { "x3", X1[..rows].Select((v, i) => i % 7 == 0 ? double.NaN : v) } };
        x.Add("g", X1[..rows].Select((v, i) => i % 9 == 0 ? null : v > 0.66 ? "c" : v > 0.33 ? "b" : "a"), ["a", "b", "c"]);
        return x;
    }

    [Fact]
    public void CausalForestsImputeTheirCovariates()
    {
        using BcfModel m = Bart.BartMachineBcf(Missing(N), Z, Y, Forest, null, 1), loaded = BcfModel.FromBytes(m.ToBytes());
        Assert.Contains("missing values imputed: 9 of x3, 7 of g\n", m.Summary());
        double[] scores = Each(_ => 0.5); // given, as scores that are estimated anew can differ in the last bit and then fall on the other side of a split
        using BcfModel given = Bart.BartMachineBcf(Missing(N), Z, Y, Forest, new BcfOptions { PropensityScores = scores }, 1);
        double[] fitted = given.FitResults().Vector("cate_mean"), again = given.BcfEffects(Missing(N), scores).Vector("cate_mean");
        Assert.All(fitted.Zip(again), pair => Assert.Equal(pair.First, pair.Second, 1e-12));
        var complete = new BartData { { "x1", new[] { 0.2 } }, { "x3", new[] { 0.2 } }, { "g", new[] { "a" } } };
        Assert.Equal(m.BcfEffects(complete).Vector("cate_mean"), loaded.BcfEffects(complete).Vector("cate_mean"));
        Assert.Contains("no models to impute", Assert.Throws<ArgumentException>(() => loaded.BcfEffects(Missing(3))).Message);
        m.CheckCausalAssumptions(Missing(N), new CheckOptions { Plot = false }, 1).Dispose();
        Assert.Contains("missing values", Assert.Throws<ArgumentException>(() => Bart.BartMachineBcf(Missing(N), Z, Y, Forest, new BcfOptions { Impute = false }, 1)).Message);
    }
}
