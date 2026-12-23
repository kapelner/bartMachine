using System.Globalization;

namespace BartMachine.Tests;

/// <summary>Multiclass models against bindings/reference/multiclass: the same bytes and every number, exactly.</summary>
public class MulticlassTests
{
    private static readonly string Folder = Path.Combine(Reference.Root(), "multiclass");
    internal static readonly Dictionary<string, string[]> Data = Csv();
    private static readonly string[] Levels = Data["g"].Distinct().Order(StringComparer.Ordinal).ToArray();
    internal static readonly BartOptions Options = ReadOptions();
    internal static int Rows => Data["y"].Length;

    private static Dictionary<string, string[]> Csv()
    {
        string[] lines = File.ReadAllLines(Path.Combine(Folder, "data.csv"));
        string[] names = lines[0].Split(',');
        string[][] rows = lines.Skip(1).Select(l => l.Split(',')).ToArray();
        return names.Select((name, j) => (name, rows.Select(r => r[j]).ToArray())).ToDictionary(c => c.name, c => c.Item2);
    }

    private static BartOptions ReadOptions()
    {
        var o = new BartOptions();
        foreach (string line in File.ReadAllLines(Path.Combine(Folder, "options.txt")).Where(l => l.Contains('=')))
        {
            string[] setting = line.Split('=');
            int value = int.Parse(setting[1], CultureInfo.InvariantCulture);
            o = setting[0] switch
            {
                "num_trees" => o with { NumTrees = value },
                "num_burn_in" => o with { NumBurnIn = value },
                "num_samples" => o with { NumSamples = value },
                "num_chains" => o with { NumChains = value },
                "seed" => o with { Seed = value },
                "sparse" => o with { Sparse = value != 0 },
                "sample_k" => o with { SampleK = value < 0 ? null : value != 0 },
                _ => throw new InvalidDataException(line),
            };
        }
        return o;
    }

    private static double[] Numbers(string name, int from, int to) =>
        Data[name][from..to].Select(v => double.Parse(v, CultureInfo.InvariantCulture)).ToArray();

    internal static BartData Table(int from, int to)
    {
        var data = new BartData { { "x1", Numbers("x1", from, to) }, { "x2", Numbers("x2", from, to) } };
        data.Add("g", Data["g"][from..to], Levels);
        return data;
    }

    internal static MulticlassOptions OptionsOf(string method) => method switch
    {
        "sequential" => new MulticlassOptions { MulticlassMethod = MulticlassMethod.Sequential, ClassOrder = ["lo", "mid", "hi"] },
        "probit" => new MulticlassOptions { MulticlassMethod = MulticlassMethod.Probit, ReferenceClass = "lo" },
        _ => new MulticlassOptions { MulticlassMethod = MulticlassMethod.ProbitIndependent },
    };

    private static Dictionary<string, double[]> Expected(string method) =>
        File.ReadAllLines(Path.Combine(Folder, $"{method}_predictions.txt")).Select(l => l.Split(' '))
            .ToDictionary(f => f[0], f => f[1..].Select(v => double.Parse(v, CultureInfo.InvariantCulture)).ToArray());

    [Theory]
    [InlineData("sequential", 1)]
    [InlineData("sequential", 4)]
    [InlineData("probit_independent", 1)]
    [InlineData("probit_independent", 4)]
    [InlineData("probit", 1)]
    [InlineData("probit", 4)]
    public void AFitIsTheReference(string method, int numThreads)
    {
        int calls = 0;
        using MulticlassModel model = Bart.BartMachineMulticlass(Table(0, Rows), Response.Classes(Data["y"]), Options, OptionsOf(method), numThreads,
            new SyncProgress(() => calls++));
        Assert.True(calls > 0);
        Assert.Equal(File.ReadAllBytes(Path.Combine(Folder, $"{method}.bart")), model.ToBytes());
        Dictionary<string, double[]> expected = Expected(method);
        Assert.Equal(ReferenceTests.Masked(File.ReadAllText(Path.Combine(Folder, $"summary_{method}_fit.txt"))), ReferenceTests.Masked(model.Summary()));
        NamedArrays fit = model.FitResults();
        foreach (string name in new[] { "p_hat_train", "counts", "misclassified", "brier", "log_loss" })
        {
            Assert.Equal(expected[$"fit.{name}"], fit[name].Values);
        }
        NamedArrays errors = MulticlassModel.Errors(Data["y"], fit.Matrix("p_hat_train"), model.ClassLabels);
        Assert.Equal(expected["fit.brier"], errors["brier"].Values);
        Assert.Equal(expected["fit.counts"], errors["counts"].Values);
        MulticlassTestPredictions test = model.BartPredictForTestData(Table(0, Rows), Data["y"], numThreads);
        Assert.Equal(expected["fit.counts"], test.Errors["counts"].Values);
        Assert.Equal(expected["fit.misclassified"], test.Errors["misclassified"].Values);
        Assert.Equal(expected["fit.brier"][0], test.Errors.Scalar("brier"), 1e-12);
        Assert.All(expected["fit.p_hat_train"].Select((p, i) => p - test.PHat[i % Rows, i / Rows]), d => Assert.InRange(d, -1e-12, 1e-12));
        Assert.Equal(model.PredictClass(Table(0, Rows), numThreads), test.YHat);
        Assert.Contains("new_y has levels the model was not trained on: zebra",
            Assert.Throws<ArgumentException>(() => model.BartPredictForTestData(Table(0, Rows), Data["y"].Select((v, i) => i == 3 ? "zebra" : v).ToArray())).Message);
    }

    private sealed class SyncProgress(Action report) : IProgress<double>
    {
        public void Report(double value) => report();
    }

    [Theory]
    [InlineData("sequential")]
    [InlineData("probit_independent")]
    [InlineData("probit")]
    public void TheFileOfTheReferenceGivesEveryNumber(string method)
    {
        string file = Path.Combine(Folder, $"{method}.bart");
        Assert.Equal($"multiclass_{method}", Bart.KindName(Bart.KindOf(File.ReadAllBytes(file))));
        using ISavedModel saved = Bart.BartMachineLoad(file);
        MulticlassModel model = Assert.IsType<MulticlassModel>(saved);
        Assert.Equal(["hi", "lo", "mid"], model.ClassLabels);
        Assert.Equal(File.ReadAllText(Path.Combine(Folder, $"summary_{method}_loaded.txt")), model.Summary());
        Dictionary<string, double[]> expected = Expected(method);
        BartData first = Table(0, 10);
        foreach (int threads in new[] { 1, 4 })
        {
            Assert.Equal(expected["probabilities.mean"], Bart.ColumnMajor(model.Predict(first, threads)));
            double[,,] draws = model.BartMachineGetPosterior(first, threads);
            var flat = new List<double>();
            for (int k = 0; k < 3; k++)
            {
                for (int s = 0; s < model.NumDraws; s++)
                {
                    for (int i = 0; i < 10; i++)
                    {
                        flat.Add(draws[i, s, k]);
                    }
                }
            }
            Assert.Equal(expected["probabilities.draws"], flat);
            Assert.Equal(expected["credible_intervals"], model.CalcCredibleIntervals(first, 0.95, threads).Values.SelectMany(i => i.Lower.Concat(i.Upper)));
        }
        Assert.Empty(model.FitResults());
        Assert.Equal(100, model.NumDraws);
        Assert.Equal(10, model.NumTrees);
        Assert.Equal(["x1", "x2", "g"], model.TrainingColumns.Select(c => c.Name));
        Assert.Equal(["x1", "x2", "g_a", "g_b", "g_c"], model.FeatureNames);
        if (method == "sequential")
        {
            Assert.Equal(["lo", "mid", "hi"], model.ClassOrder);
        }
        if (method == "probit")
        {
            Assert.Equal("lo", model.ReferenceClass);
            Assert.Equal(100, model.Covariances().GetLength(2));
        }
        else
        {
            Assert.Null(model.ReferenceClass);
            Assert.Throws<InvalidOperationException>(() => model.Covariances());
        }
        Assert.Equal(10, model.PredictClass(first).Length);
        Assert.Contains(method, model.ToString());
    }

    [Fact]
    public void PlainFitsOfMoreClassesAreMulticlass()
    {
        Assert.Equal(MulticlassMethod.ProbitIndependent, new MulticlassOptions().MulticlassMethod);
        using (ISavedModel model = Bart.BartMachineClasses(Table(0, Rows), Response.Classes(Data["y"]), Options, 1))
        {
            Assert.IsType<MulticlassModel>(model);
            Assert.Equal(File.ReadAllBytes(Path.Combine(Folder, "probit_independent.bart")), model.ToBytes());
        }
        Assert.Equal(["hi", "lo", "mid"], Response.Classes(Data["y"]).AllClasses!);
        Assert.Contains("Bart.BartMachineMulticlass()", Assert.Throws<ArgumentException>(() => Bart.BartMachine(Table(0, Rows), Response.Classes(Data["y"]), Options, 1)).Message);
    }

    [Fact]
    public void Refusals()
    {
        int n = Rows;
        string[] two = Data["y"].Select(v => v == "hi" ? "a" : "b").ToArray();
        Assert.Throws<ArgumentException>(() => Bart.BartMachineMulticlass(Table(0, n), Response.Classes(two), Options, null, 1));
        Assert.Throws<ArgumentException>(() => Bart.BartMachineMulticlass(Table(0, 10), Response.Classes(Data["y"]), Options, null, 1));
        Assert.Throws<ArgumentException>(() => Bart.BartMachineMulticlass(Table(0, n), Response.Classes(Data["y"]), Options, new MulticlassOptions { ReferenceClass = "none" }, 1));
        Assert.Throws<ArgumentException>(() => Bart.BartMachineMulticlass(Table(0, n), Response.Classes(Data["y"]), Options with { NumTrees = 0 }, null, 1));
        Assert.Throws<ArgumentException>(() => Bart.BartMachineMulticlass(Table(0, n), Response.Classes(Data["y"]), Options, new MulticlassOptions { MulticlassMethod = (MulticlassMethod)9 }, 1));
        using var cancel = new CancellationTokenSource();
        cancel.Cancel();
        Assert.Throws<OperationCanceledException>(() => Bart.BartMachineMulticlass(Table(0, n), Response.Classes(Data["y"]), Options, null, 1, null, cancel.Token));
        Assert.Throws<ArgumentException>(() => Response.Classes(Data["y"], "hi"));
        byte[] regression = File.ReadAllBytes(Path.Combine(Reference.Root(), "regression", "model.bart"));
        Assert.Throws<ArgumentException>(() => MulticlassModel.FromBytes(regression));
        Assert.Throws<ArgumentException>(() => BartModel.FromBytes(File.ReadAllBytes(Path.Combine(Folder, "probit.bart"))));
        MulticlassModel model = (MulticlassModel)Bart.BartMachineLoad(Path.Combine(Folder, "sequential.bart"));
        model.Dispose();
        Assert.Throws<ObjectDisposedException>(() => model.Predict(Table(0, 10)));
        Assert.Throws<ObjectDisposedException>(() => model.Summary());
    }
}
