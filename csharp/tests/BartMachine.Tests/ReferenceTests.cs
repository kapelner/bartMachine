using System.Globalization;
using System.Text.RegularExpressions;

namespace BartMachine.Tests;

/// <summary>The same numbers, to the last bit, as every other language has. Assert.Equal on doubles is exact.</summary>
public class ReferenceTests
{
    private static void Check(Reference r, BartModel model, int numThreads)
    {
        Assert.Equal(r.Column("predictions.csv", "mean"), model.Predict(r.Data, numThreads));
        Intervals credible = model.CalcCredibleIntervals(r.Data, 0.95, numThreads);
        Assert.Equal(r.Column("predictions.csv", "credible_lower"), credible.Lower);
        Assert.Equal(r.Column("predictions.csv", "credible_upper"), credible.Upper);
        double[,] draws = model.BartMachineGetPosterior(r.Data, numThreads);
        Assert.Equal(r.Column("posterior_row1.csv", "draw"), Enumerable.Range(0, 100).Select(g => draws[0, g]));
        Assert.Equal(r.Response.Labels != null, model.IsClassification);
        if (!model.IsClassification)
        {
            Intervals future = model.CalcPredictionIntervals(r.Data, 0.95, 0, numThreads);
            Assert.Equal(r.Column("predictions.csv", "prediction_lower"), future.Lower);
            Assert.Equal(r.Column("predictions.csv", "prediction_upper"), future.Upper);
            Assert.Equal(r.Column("sigsqs.csv", "sigsq"), model.GetSigsqs());
        }
        string[] features = r.Header("split_counts.csv");
        Assert.Equal(features, model.FeatureNames);
        Dictionary<string, string[]> expected = r.Csv("split_counts.csv");
        int[,] counts = model.GetVarCountsOverChain();
        Assert.Equal(100, counts.GetLength(0));
        for (int j = 0; j < features.Length; j++)
        {
            Assert.Equal(expected[features[j]].Select(v => int.Parse(v, CultureInfo.InvariantCulture)), Enumerable.Range(0, 100).Select(g => counts[g, j]));
        }
    }

    [Theory]
    [InlineData("regression", 1)]
    [InlineData("regression", 4)]
    [InlineData("classification", 1)]
    [InlineData("classification", 4)]
    public void AFitIsTheReference(string name, int numThreads)
    {
        var r = new Reference(name);
        using BartModel model = r.Fit(numThreads);
        Check(r, model, numThreads);
        byte[] expected = File.ReadAllBytes(Path.Combine(r.Folder, "model.bart"));
        Assert.Equal(expected, model.ToBytes());
        string sum = Convert.ToHexStringLower(System.Security.Cryptography.SHA256.HashData(model.ToBytes()));
        Assert.Contains($"{sum}  {name}/model.bart", File.ReadAllText(Path.Combine(Reference.Root(), "SHA256SUMS")));
        string file = Path.Combine(Path.GetTempPath(), $"mod\u00e8le-{Guid.NewGuid()}.bart");
        try
        {
            model.BartMachineSave(file);
            Assert.Equal(expected, File.ReadAllBytes(file));
            byte[] version1 = File.ReadAllBytes(Path.Combine(r.Folder, "model_v1.bart"));
            Assert.Equal(version1, model.ToBytes(1));
            Assert.Equal(File.ReadAllBytes(Path.Combine(r.Folder, model.IsClassification ? "model_v2.bart" : "model.bart")), model.ToBytes(2));
            Assert.Equal(expected, model.ToBytes(0));
            model.BartMachineSave(file, 1);
            Assert.Equal(version1, File.ReadAllBytes(file));
            Assert.Throws<ArgumentException>(() => model.ToBytes(model.IsClassification ? 4 : 3));
        }
        finally
        {
            File.Delete(file);
        }
    }

    internal static string Masked(string text) => Regex.Replace(text, "built in [0-9.]+ (secs|mins)", "built in TIME");

    private static void CheckSummary(Reference r, string file, string actual) =>
        Assert.Equal(Masked(File.ReadAllText(Path.Combine(r.Folder, file))), Masked(actual));

    [Theory]
    [InlineData("regression")]
    [InlineData("classification")]
    public void TheSummaryIsRs(string name)
    {
        var r = new Reference(name);
        var labels = new ClassLabels("0", "1");
        using (BartModel model = r.Fit(1))
        {
            Assert.Equal(r.Data.Rows, model.NumRows);
            CheckSummary(r, "summary_fit.txt", model.Summary(labels));
            CheckSummary(r, "summary_fit.txt", model.Summary());
            if (model.IsClassification)
            {
                CheckSummary(r, "summary_fit_prob_rule_0.7.txt", model.Summary(labels, 0.7));
            }
            Assert.StartsWith("BartModel[", model.ToString());
        }
        using (BartModel model = (BartModel)Bart.BartMachineLoad(Path.Combine(r.Folder, "model.bart")))
        {
            Assert.Equal(0, model.NumRows);
            CheckSummary(r, "summary_loaded.txt", model.Summary(labels));
            CheckSummary(r, "summary_loaded.txt", model.Summary());
        }
    }

    [Theory]
    [InlineData("regression")]
    [InlineData("classification")]
    public void TheFileOfTheReferenceGivesTheSame(string name)
    {
        var r = new Reference(name);
        using BartModel model = (BartModel)Bart.BartMachineLoad(Path.Combine(r.Folder, "model.bart"));
        Check(r, model, 1);
        Check(r, model, 4);
        Assert.Equal(["x1", "x2", "group"], model.TrainingColumns.Select(c => c.Name));
        Assert.Equal(["blue", "green", "red"], model.TrainingColumns[2].Levels);
        Assert.False(model.TrainingColumns[0].IsFactor);
        Assert.True(model.TrainingColumns[2].IsFactor);
    }

    [Theory]
    [InlineData("regression")]
    [InlineData("classification")]
    public void TheFileOfVersion1GivesTheSame(string name)
    {
        var r = new Reference(name);
        string file = Path.Combine(r.Folder, "model_v1.bart");
        Assert.Equal(name, Bart.KindName(Bart.KindOf(File.ReadAllBytes(file))));
        using ISavedModel saved = Bart.BartMachineLoad(file);
        BartModel model = Assert.IsType<BartModel>(saved);
        Assert.Equal(name == "regression" ? ModelKind.Regression : ModelKind.Classification, model.Kind);
        Check(r, model, 1);
        Check(r, model, 4);
        byte[] expected = File.ReadAllBytes(Path.Combine(r.Folder, "model.bart"));
        if (model.IsClassification) // without names, as model_v2.bart; with those the user gives it is model.bart
        {
            Assert.Null(model.Labels);
            byte[] without = File.ReadAllBytes(Path.Combine(r.Folder, "model_v2.bart"));
            Assert.Equal(without, model.ToBytes());
            using BartModel named = BartModel.FromBytes(without, new ClassLabels("0", "1"));
            Check(r, named, 1);
            Assert.Equal(expected, named.ToBytes());
        }
        else
        {
            Assert.Equal(expected, model.ToBytes());
        }
    }
}
