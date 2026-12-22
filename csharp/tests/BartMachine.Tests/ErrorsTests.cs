namespace BartMachine.Tests;

/// <summary>The errors of predictions come from the engine, as R's summary() and k_fold_cv() compute them.</summary>
public class ErrorsTests
{
    [Fact]
    public void RegressionErrors()
    {
        double[] y = [1, 2, 3, 6], p = [1.5, 2, 2, 6];
        RegressionErrors e = Bart.RegressionErrors(y, p);
        Assert.Equal(1.5, e.L1);
        Assert.Equal(1.25, e.L2);
        Assert.Equal(Math.Sqrt(1.25 / 4), e.Rmse);
        Assert.Equal(1 - 1.25 / 14, e.PseudoRsq);
        Assert.Throws<ArgumentException>(() => Bart.RegressionErrors(y, new double[3]));
    }

    [Fact]
    public void ClassificationErrors()
    {
        double[] y = [1, 1, 0, 0, 1], p = [0.9, 0.4, 0.2, 0.7, 0.6];
        ClassificationErrors e = Bart.ClassificationErrors(y, p, 0.5);
        Assert.Equal(new int[,] { { 2, 1 }, { 1, 1 } }, e.Counts);
        Assert.Equal(2.0 / 5, e.Misclassified);
        Assert.Equal((0.01 + 0.36 + 0.04 + 0.49 + 0.16) / 5, e.Brier, 15);
        Assert.Equal(1, Bart.ClassificationErrors(y, p, 0.65).Counts[0, 0]);
    }

    [Fact]
    public void CrossValidationErrorsAreTheEngines()
    {
        var r = new Reference("regression");
        var options = new BartOptions { NumTrees = 10, NumBurnIn = 50, NumSamples = 100, NumChains = 1, Seed = 1 };
        CrossValidation cv = Bart.CrossValidate(r.Data, r.Response, options, new Grid { NumTrees = [10, 20] }, 3, 1);
        for (int g = 0; g < 2; g++)
        {
            double[] column = Enumerable.Range(0, r.Data.Rows).Select(i => cv.Predictions[i, g]).ToArray();
            Assert.Equal(Bart.RegressionErrors(r.Response.Values, column).Rmse, cv.Errors[g]);
        }
        var c = new Reference("classification");
        CrossValidation ccv = Bart.CrossValidate(c.Data, c.Response, c.Options with { NumChains = 1 }, new Grid { NumTrees = [10] }, 3, 1);
        double[] probabilities = Enumerable.Range(0, c.Data.Rows).Select(i => ccv.Predictions[i, 0]).ToArray();
        Assert.Equal(Bart.ClassificationErrors(c.Response.Values, probabilities).Brier, ccv.OosError[0]);
        Assert.Equal(Bart.ClassificationErrors(c.Response.Values, probabilities).LogLoss, ccv.LogLoss![0]);
    }
}
