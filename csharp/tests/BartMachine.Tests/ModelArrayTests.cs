namespace BartMachine.Tests;

/// <summary>The reference fit and two replicates are R's bartMachineArr(fit, R = 3): their average is array_predictions.csv, to the last bit.</summary>
public class ModelArrayTests
{
    [Theory]
    [InlineData("regression", 1)]
    [InlineData("regression", 4)]
    [InlineData("classification", 1)]
    [InlineData("classification", 4)]
    public void TheArrayIsRs(string name, int numThreads)
    {
        var r = new Reference(name);
        double[] expected = r.Column("array_predictions.csv", "mean");
        BartModel[] models = [r.Fit(numThreads), .. Bart.Replicates(r.Data, r.Response, r.Options, 2, numThreads)];
        Assert.Equal(3, models.Length);
        Assert.Equal(expected, Bart.PredictBartMachineArr(models, r.Data, numThreads));
        BartModel[] array = Bart.BartMachineArr(r.Data, r.Response, r.Options, 3, numThreads);
        Assert.Equal(expected, Bart.PredictBartMachineArr(array, r.Data, numThreads));
        Assert.Equal(models[2].ToBytes(), array[2].ToBytes());
        foreach (BartModel m in models.Concat(array))
        {
            m.Dispose();
        }
        Assert.Throws<ArgumentOutOfRangeException>(() => Bart.Replicates(r.Data, r.Response, r.Options, 0, 1));
    }

    [Fact]
    public void TheSettingsOfReplicatesAreOptional()
    {
        var r = new Reference("regression");
        BartModel[] models = Bart.Replicates(r.Data, r.Response, numModels: 1, numThreads: 1);
        Assert.Single(models);
        Assert.Equal(new BartOptions().NumTrees, models[0].NumTrees);
        models[0].Dispose();
    }
}
