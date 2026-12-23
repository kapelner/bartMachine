using System.Globalization;

namespace BartMachine.Tests;

/// <summary>The node functions, the model matrix, the linearity test and the early stop of permutation tests against bindings/reference/nodes
/// (make_nodes_reference.R): every number equal, as cpp_tests/test_c_nodes.c checks in C.</summary>
public class NodesTests
{
    private const int K = 9;

    /// <summary>The lines "name numbers..." of a reference file.</summary>
    public static Dictionary<string, double[]> NumbersOf(string file) => File.ReadAllLines(file).Select(l => l.Split(' '))
        .ToDictionary(f => f[0], f => f.Skip(1).Select(v => v == "nan" ? double.NaN : double.Parse(v, CultureInfo.InvariantCulture)).ToArray());

    private static void Same(Dictionary<string, double[]> reference, string name, IEnumerable<double> values)
    {
        Assert.True(reference.ContainsKey(name), name);
        Assert.Equal(reference[name], values.ToArray());
    }

    private static IEnumerable<double> ColumnMajor(double[,] m)
    {
        for (int j = 0; j < m.GetLength(1); j++)
        {
            for (int i = 0; i < m.GetLength(0); i++)
            {
                yield return m[i, j];
            }
        }
    }

    [Theory]
    [InlineData("regression")]
    [InlineData("classification")]
    public void TheNodesAreRs(string name)
    {
        var r = new Reference(name);
        var reference = NumbersOf(Path.Combine(Reference.Root(), "nodes", name + ".txt"));
        Same(reference, "ols_residuals", Bart.OlsResiduals(r.Data, r.Response.Values));
        Same(reference, "model_matrix", ColumnMajor(Bart.DummifyData(r.Data)));
        BartOptions options = r.Options with { KeepLeafYAvg = true };
        Assert.True(options.KeepLeafYAvg);
        int n = r.Data.Rows;
        using BartModel model = Bart.BartMachine(r.Data, r.Response, options, 1);
        int g = model.NumDraws, m = model.NumTrees;
        var first = new BartData
        {
            { "x1", r.Column("data.csv", "x1")[..K] }, { "x2", r.Column("data.csv", "x2")[..K] }, { "group", r.Factor("group")[..K] },
        };
        double[,] weights = model.GetProjectionWeights(r.Data, newData: first, numThreads: 1);
        Same(reference, "projection_weights", ColumnMajor(weights));
        double[,] all = model.GetProjectionWeights(r.Data, numThreads: 3);
        for (int i = 0; i < n; i++)
        {
            for (int s = 0; s < K; s++)
            {
                Assert.Equal(weights[s, i], all[s, i]);
            }
        }
        bool[,,,] same = model.NodePredictionTrainingDataIndices(r.Data, first);
        double[] counts = new double[K * g * m], firstTwo = new double[K * 2 * m * n];
        int[,,] leaf = model.Leaves(r.Data), leafStar = model.Leaves(first);
        for (int i = 0; i < n; i++)
        {
            for (int t = 0; t < m; t++)
            {
                for (int d = 0; d < g; d++)
                {
                    for (int s = 0; s < K; s++)
                    {
                        int v = same[s, d, t, i] ? 1 : 0;
                        counts[s + K * (d + g * t)] += v;
                        if (d < 2)
                        {
                            firstTwo[s + K * (d + 2 * (t + m * i))] = v;
                        }
                        Assert.Equal(same[s, d, t, i], leafStar[s, d, t] == leaf[i, d, t]);
                    }
                }
            }
        }
        Same(reference, "same_leaf_counts", counts);
        Same(reference, "same_leaf_samples_1_2", firstTwo);
        foreach (int sample in new[] { 0, 39 })
        {
            NamedArrays nodes = model.ExtractRawNodeData(r.Data, sample);
            Assert.Equal(13, nodes.Count);
            foreach (string column in nodes.Keys)
            {
                Same(reference, $"nodes_{sample + 1}.{column}", nodes.Vector(column));
            }
            NamedArrays without = model.ExtractRawNodeData(null, sample);
            Assert.All(without.Vector("num_records"), v => Assert.True(double.IsNaN(v)));
            Assert.Equal(nodes.Vector("leaf_value"), without.Vector("leaf_value"));
        }
        Assert.Throws<ArgumentException>(() => model.ExtractRawNodeData(first, 0));
        Assert.Throws<ArgumentException>(() => model.ExtractRawNodeData(r.Data, g));
        using (BartModel loaded = BartModel.FromBytes(model.ToBytes()))
        {
            NamedArrays nodes = loaded.ExtractRawNodeData(r.Data, 39);
            Same(reference, "nodes_40.num_records", nodes.Vector("num_records"));
            Assert.All(nodes.Vector("y_avg"), v => Assert.True(double.IsNaN(v)));
            Same(reference, "projection_weights", ColumnMajor(loaded.GetProjectionWeights(r.Data, newData: first, numThreads: 2)));
        }
        if (reference.ContainsKey("permutation.fit"))
        {
            Same(reference, "permutation.stop_after", [Bart.PermutationStopAfter(0.2, 19)]);
            foreach (int threads in new[] { 1, 3 })
            {
                PermutationTestResult test = Bart.CovImportanceTest(r.Data, r.Response, options, ["x2"], 19, threads, stopAlpha: 0.2);
                Same(reference, "permutation.fit", [test.Fit]);
                Same(reference, "permutation.permuted_fits", test.PermutedFits);
                Same(reference, "permutation.p_value", [test.PValue]);
            }
            Assert.Equal(0, Bart.PermutationStopAfter(double.NaN, 19));
            Assert.Equal(5, Bart.PermutationStopAfter(0.05, 99));
            Assert.Throws<ArgumentException>(() => Bart.PermutationStopAfter(1.5, 19));
        }
    }

    [Fact]
    public void TheLinearityTestIsRs()
    {
        string[] lines = File.ReadAllLines(Path.Combine(Reference.Root(), "wrappers", "data.csv"));
        string[] header = lines[0].Split(',');
        string[][] rows = lines.Skip(1).Select(l => l.Split(',')).ToArray();
        double[] Numbers(string column) => rows.Select(f => double.Parse(f[Array.IndexOf(header, column)], CultureInfo.InvariantCulture)).ToArray();
        var data = new BartData { { "x1", Numbers("x1") }, { "x2", Numbers("x2") }, { "g", rows.Select(f => (string?)f[Array.IndexOf(header, "g")]).ToArray() } };
        double[] endTime = Numbers("end_time");
        var reference = NumbersOf(Path.Combine(Reference.Root(), "nodes", "linearity.txt"));
        Same(reference, "ols_residuals", Bart.OlsResiduals(data, endTime));
        var options = new BartOptions { NumTrees = 10, NumBurnIn = 50, NumSamples = 100, NumChains = 2, Seed = 11 };
        foreach (int threads in new[] { 1, 4 })
        {
            PermutationTestResult test = Bart.LinearityTest(data, endTime, options, 19, 0.2, threads);
            Assert.True(test.PermutedFits.Length < 19);
            Same(reference, "permutation.fit", [test.Fit]);
            Same(reference, "permutation.permuted_fits", test.PermutedFits);
            Same(reference, "permutation.p_value", [test.PValue]);
        }
    }
}
