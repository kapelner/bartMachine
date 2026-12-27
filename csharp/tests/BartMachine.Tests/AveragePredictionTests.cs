namespace BartMachine.Tests;

/// <summary>The average of the predictions of several models, by the engine as R's predict() of a bartMachineArr.</summary>
public class AveragePredictionTests
{
    [Fact]
    public void Averages()
    {
        var r = new Reference("regression");
        var options = new BartOptions { NumTrees = 10, NumBurnIn = 50, NumSamples = 100, NumChains = 1, Seed = 1 };
        using BartModel m = Bart.BartMachine(r.Data, r.Response, options, 1);
        using BartModel other = Bart.BartMachine(r.Data, r.Response, options with { Seed = 2 }, 1);
        using BartModel classifier = new Reference("classification").Fit(1);
        Assert.Equal(m.Predict(r.Data, 1), Bart.PredictBartMachineArr([m, m], r.Data, 1));
        double[] average = Bart.PredictBartMachineArr([m, other], r.Data, 4);
        Assert.Equal(average, Bart.PredictBartMachineArr([m, other], r.Data, 1));
        Assert.NotEqual(m.Predict(r.Data, 1), average);
        Assert.Throws<ArgumentException>(() => Bart.PredictBartMachineArr([m, classifier], r.Data, 1));
        Assert.Throws<ArgumentException>(() => Bart.PredictBartMachineArr([], r.Data, 1));
        other.Dispose();
        Assert.Throws<ObjectDisposedException>(() => Bart.PredictBartMachineArr([m, other], r.Data, 1));
    }
}
