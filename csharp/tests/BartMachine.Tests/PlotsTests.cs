using System.Buffers.Binary;

namespace BartMachine.Tests;

/// <summary>Every plot of the R package, and the numbers behind them.</summary>
public class PlotsTests(Models models) : IClassFixture<Models>
{
    private static readonly BartOptions Small = new() { NumTrees = 10, NumBurnIn = 50, NumSamples = 100, NumChains = 2, Seed = 1 };

    private readonly Reference regression = models.Regression, classification = models.Classification;
    private readonly BartModel model = models.Model, classifier = models.Classifier;

    private double[] Y => regression.Column("data.csv", "y");

    /// <summary>That a figure is one: a PNG file of the right size, pixels with something drawn on them, and a description with a text of it.</summary>
    internal static void Check(Figure figure, string inTheDescription)
    {
        using (figure)
        {
            byte[] png = figure.Png(400, 300);
            Assert.Equal(new byte[] { 0x89, (byte)'P', (byte)'N', (byte)'G', 13, 10, 26, 10 }, png[..8]);
            Assert.Equal("IHDR"u8.ToArray(), png[12..16]);
            Assert.Equal(400, BinaryPrimitives.ReadInt32BigEndian(png.AsSpan(16)));
            Assert.Equal(300, BinaryPrimitives.ReadInt32BigEndian(png.AsSpan(20)));
            BartImage image = figure.Render(400, 300);
            Assert.Equal((400, 300, 400 * 300 * 4), (image.Width, image.Height, image.Rgba.Length));
            int different = 0;
            for (int at = 0; at < image.Rgba.Length; at += 4)
            {
                different += image.Rgba.AsSpan(at, 4).SequenceEqual(image.Rgba.AsSpan(0, 4)) ? 0 : 1;
            }
            Assert.True(different > 1000, $"{different} pixels differ from the corner");
            Assert.Equal(200 * 150 * 4, figure.Render(200, 150, 2).Rgba.Length);
            string json = figure.Json();
            Assert.StartsWith("{\"panels\"", json);
            Assert.EndsWith("}", json);
            Assert.Contains(inTheDescription, json);
        }
    }

    [Fact]
    public void EveryPlotOfAModel()
    {
        double[] fitted = model.Predict(regression.Data), residuals = Y.Zip(fitted, (a, b) => a - b).ToArray();
        Check(Plots.CheckAssumptionErrorNormality(residuals), "p-val");
        Check(Plots.CheckAssumptionHomoskedasticity(fitted, residuals), "Fitted Values");
        Check(Plots.CheckAssumptionHomoskedasticity(Y, new double[60], false), "Actual Values");
        ConvergencePlots plots = Plots.PlotConvergenceDiagnostics(model);
        Check(plots.Sigsqs!, "points");
        foreach (Figure? figure in new[] { plots.MhAcceptance, plots.NumNodes, plots.TreeDepths })
        {
            Check(figure!, "\"layers\"");
        }
        ConvergencePlots ofClasses = Plots.PlotConvergenceDiagnostics(classifier);
        Assert.Null(ofClasses.Sigsqs);
        Check(ofClasses.MhAcceptance!, "\"layers\"");
        ConvergencePlots one = Plots.PlotConvergenceDiagnostics(model, "num_nodes");
        Assert.Equal((null, null, null), (one.Sigsqs, one.MhAcceptance, one.TreeDepths));
        Check(one.NumNodes!, "\"layers\"");
        Assert.Throws<ArgumentException>(() => Plots.PlotConvergenceDiagnostics(model, "nodes"));
        foreach (IntervalKind kind in Enum.GetValues<IntervalKind>())
        {
            Check(Plots.PlotYVsYhat(model, regression.Data, Y, kind, 0.9), "Fitted");
        }
        Check(Plots.SigsqsHistogram(model), "bars");
        Check(Plots.SigsqsHistogram(model, 0.9, true), "bars");
        Check(model.PdPlot(regression.Data, "x1", [0.1, 0.3, 0.5, 0.7, 0.9]).Figure!, "x1");
        Check(classifier.PdPlot(classification.Data, "x2", [0.2, 0.8], 0.9).Figure!, "x2");
        Assert.Null(model.PdPlot(regression.Data, "x1", [0.1], plot: false).Figure);
    }

    [Fact]
    public void EveryPlotOfManyModels()
    {
        VariableImportance importance = Bart.InvestigateVarImportance(regression.Data, regression.Response, Small, 3, Small.NumTrees, CountType.Splits, 1);
        Assert.Equal(model.FeatureNames, importance.FeatureNames);
        Assert.Equal(3, importance.Inclusion.GetLength(0));
        Assert.Equal(1, Enumerable.Range(0, 5).Sum(j => importance.Inclusion[1, j]), 12);
        Assert.Equal((importance.Inclusion[0, 0] + importance.Inclusion[1, 0] + importance.Inclusion[2, 0]) / 3, importance.Mean()[0], 15);
        Assert.True(importance.Sd()[0] > 0);
        Check(Plots.InvestigateVarImportance(importance), "x1");
        VariableImportance one = Bart.InvestigateVarImportance(regression.Data, regression.Response, Small, 1, Small.NumTrees, CountType.Trees, 1);
        Assert.True(double.IsNaN(one.Sd()[0]));
        Check(Plots.InvestigateVarImportance(one, 3), "x1");

        Interactions interactions = Bart.InteractionInvestigator(regression.Data, regression.Response, Small, 3, Small.NumTrees, 1);
        Assert.Equal(5, interactions.Mean.GetLength(0));
        Assert.True(interactions.Mean[0, 1] > 0 && double.IsNaN(interactions.Mean[1, 0]));
        Check(Plots.InteractionInvestigator(interactions, 6), "x1 x x2");
        Check(Plots.InteractionInvestigator(interactions), "x1 x x2");

        int[] treeCounts = [2, 10, 20];
        double[,] errors = Bart.RmseByNumTrees(regression.Data, regression.Response, Small, treeCounts, 2, false, 0.2, 1);
        Assert.Equal((2, 3), (errors.GetLength(0), errors.GetLength(1)));
        Assert.All(errors.Cast<double>(), e => Assert.InRange(e, 1e-9, 10));
        Check(Plots.RmseByNumTrees(treeCounts, errors), "\"layers\"");
        Check(Plots.RmseByNumTrees(treeCounts, Bart.RmseByNumTrees(regression.Data, regression.Response, Small, treeCounts, 2, true, 0.2, 1), true), "\"layers\"");
        Assert.Throws<ArgumentException>(() => Bart.RmseByNumTrees(classification.Data, classification.Response, classification.Options, treeCounts, 2, true));

        // R's defaults: 20 trees whatever the options say; 9 numbers of trees, 4 replicates, 30% held out
        Assert.Equal(Bart.InvestigateVarImportance(regression.Data, regression.Response, Small, 5, 20, CountType.Splits, 1).Inclusion,
            Bart.InvestigateVarImportance(regression.Data, regression.Response, Small, numThreads: 1).Inclusion);
        Assert.Equal(Bart.InteractionInvestigator(regression.Data, regression.Response, Small, 5, 20, 1).Mean,
            Bart.InteractionInvestigator(regression.Data, regression.Response, Small, numThreads: 1).Mean);
        Assert.Equal(Bart.RmseByNumTrees(regression.Data, regression.Response, Small, [5, 10, 20, 30, 40, 50, 100, 150, 200], 4, false, 0.3, 1),
            Bart.RmseByNumTrees(regression.Data, regression.Response, Small, numThreads: 1));

        PermutationTestResult test = Bart.CovImportanceTest(regression.Data, regression.Response, Small, ["x1"], 9, 1);
        Check(Plots.CovImportanceTest(test, false, 60, "a test of x1"), "a test of x1");

        VariableSelection selection = Bart.VarSelectionByPermute(regression.Data, regression.Response, Small, 2, 19, 10, 0.05, 1);
        Assert.Equal(5, selection.LocalCutoffs.Length);
        for (int j = 0; j < 5; j++)
        {
            string feature = selection.FeatureNames[j];
            Assert.Equal(selection.Local.Contains(feature), selection.Inclusion[j] > selection.LocalCutoffs[j]);
            Assert.Equal(selection.GlobalSe.Contains(feature), selection.Inclusion[j] > selection.GlobalSeCutoffs[j]);
            Assert.Equal(selection.GlobalMax.Contains(feature), selection.Inclusion[j] > selection.GlobalMaxCutoff);
        }
        using (Figure figure = Plots.VarSelectionByPermute(selection))
        {
            Assert.Equal(2, figure.Json().Split("\"layers\"").Length - 1); // a panel for the local and one for the global rules
        }
        Check(Plots.VarSelectionByPermute(selection, 3), "x2");
    }

    [Fact]
    public void TheRecordOfTheSampler()
    {
        Assert.Equal((2, 50, 100), (model.NumChains, model.NumBurnIn, model.NumIterations));
        double[,] sigsqs = model.SigsqRecord();
        Assert.Equal((101, 2), (sigsqs.GetLength(0), sigsqs.GetLength(1)));
        // without thinning, the kept draw g of a chain is row numBurnIn + g of its record
        double[] kept = model.GetSigsqs();
        Assert.Equal(kept[..50], Enumerable.Range(50, 50).Select(t => sigsqs[t, 0]));
        Assert.Equal(kept[50..], Enumerable.Range(50, 50).Select(t => sigsqs[t, 1]));
        double[,] accepted = model.AcceptanceRecord();
        Assert.Equal(101, accepted.GetLength(0));
        Assert.Equal(0, accepted[0, 0]);
        Assert.All(accepted.Cast<double>(), a => Assert.InRange(a, 0, 1));
        Assert.True(accepted.Cast<double>().Sum() > 0);

        int[,] depths = model.TreeDepths(), nodes = model.TreeNumNodes();
        Assert.Equal((100, 10), (depths.GetLength(0), depths.GetLength(1)));
        long splits = 0;
        for (int g = 0; g < 100; g++)
        {
            for (int t = 0; t < 10; t++)
            {
                Assert.True(nodes[g, t] % 2 == 1 && depths[g, t] <= (nodes[g, t] - 1) / 2 && (depths[g, t] > 0) == (nodes[g, t] > 1));
                splits += (nodes[g, t] - 1) / 2;
            }
        }
        Assert.Equal(model.GetVarCountsOverChain().Cast<int>().Sum(), splits);

        // a file does not hold the record, and the plots of it say so
        using BartModel loaded = (BartModel)Bart.BartMachineLoad(Path.Combine(regression.Folder, "model.bart"));
        Assert.Equal(0, loaded.NumIterations);
        Assert.Throws<ArgumentException>(() => loaded.SigsqRecord());
        Assert.Throws<ArgumentException>(() => Plots.PlotConvergenceDiagnostics(loaded, "sigsqs"));
        Assert.Throws<ArgumentException>(() => Plots.PlotConvergenceDiagnostics(loaded, "mh_acceptance"));
        Assert.Throws<ArgumentException>(() => Plots.PlotConvergenceDiagnostics(loaded));
        Check(Plots.PlotConvergenceDiagnostics(loaded, "num_nodes", "tree_depths").TreeDepths!, "\"layers\"");
        Check(Plots.SigsqsHistogram(loaded), "bars");
    }

    [Fact]
    public void ShapiroWilkIsRs()
    {
        // sprintf("%.17g", ...) of shapiro.test(c(2.1, 3.4, 1.9, 5.6, 4.4, 3.8, 2.7, 6.1, 4.9, 3.3)) in R (r90668, October 2026)
        ShapiroWilk test = Bart.ShapiroWilk([2.1, 3.4, 1.9, 5.6, 4.4, 3.8, 2.7, 6.1, 4.9, 3.3]);
        Assert.Equal(0.96086375635328003, test.W, 12);
        Assert.Equal(0.79567565858813083, test.PValue, 9);
        Assert.Throws<ArgumentException>(() => Bart.ShapiroWilk([1, 2]));
    }

    [Fact]
    public void FeatureNamesWithoutAModel()
    {
        Assert.Equal(model.FeatureNames, Bart.FeatureNames(regression.Data, regression.Options));
        Assert.Equal(classifier.FeatureNames, Bart.FeatureNames(classification.Data, classification.Options, true));
    }

    [Fact]
    public void FiguresAreFilesAndAreDisposedOf()
    {
        Figure figure = Plots.PlotConvergenceDiagnostics(model, "tree_depths").TreeDepths!;
        string file = Path.Combine(Path.GetTempPath(), $"depths-{Guid.NewGuid()}.png");
        try
        {
            figure.SavePng(file, 320, 240);
            Assert.True(new FileInfo(file).Length > 320 * 240);
        }
        finally
        {
            File.Delete(file);
        }
        Assert.Throws<ArgumentException>(() => figure.Render(0, 10));
        figure.Dispose();
        figure.Dispose();
        Assert.Throws<ObjectDisposedException>(() => figure.Png(10, 10));
        Assert.Throws<ObjectDisposedException>(() => figure.Json());
        Assert.Throws<ArgumentException>(() => Plots.CheckAssumptionHomoskedasticity(new double[3], new double[2]));
        Assert.Throws<ArgumentException>(() => Plots.CheckAssumptionErrorNormality([]));
        using BartModel closed = BartModel.FromBytes(model.ToBytes());
        closed.Dispose();
        Assert.Throws<ObjectDisposedException>(() => Plots.PlotConvergenceDiagnostics(closed, "tree_depths"));
    }
}
