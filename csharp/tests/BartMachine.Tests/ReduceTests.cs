namespace BartMachine.Tests;

/// <summary>The engine's reduction, through which every sum or mean that R also shows goes.</summary>
public class ReduceTests
{
    [Fact]
    public void SumsAndMeans()
    {
        // 3 x 3, column by column: the second column is all NaN, the third has one NaN
        double[] x = [1, 2, 4, double.NaN, double.NaN, double.NaN, 0.1, double.NaN, 0.2];
        double[] columnMeans = Native.Reduce(x, 3, 3, false, true, true);
        Assert.Equal((1.0 + 2 + 4) / 3, columnMeans[0]);
        Assert.True(double.IsNaN(columnMeans[1]));
        Assert.Equal((0.1 + 0.2) / 2, columnMeans[2]);
        Assert.Equal([1 + 0.1, 2, 4 + 0.2], Native.Reduce(x, 3, 3, true, false, true));
        Assert.All(Native.Reduce(x, 3, 3, true, false, false), v => Assert.True(double.IsNaN(v)));
        Assert.Equal([7.0], Native.Reduce([1, 2, 4], 3, 1, false, false, false));
        Assert.Equal(7.0 / 3, Bart.Mean([1.0, 2, 4]));
        double[,] matrix = Bart.Matrix(3, 3, x);
        Assert.Equal(columnMeans, Bart.ColumnMeans(matrix, skipNaN: true));
        Assert.True(double.IsNaN(Bart.ColumnMeans(matrix)[2]));
    }

    [Fact]
    public void TheAveragesAreTheReductions()
    {
        double[] values = [0.1, 0.2, 0.3, 0.9, 0.8, 0.7];
        var importance = new VariableImportance(["a", "b"], Bart.Matrix(3, 2, values));
        Assert.Equal(Native.Reduce(values, 3, 2, false, true, false), importance.Mean());
        double[] draws = [0.1, 0.2, 0.3, 0.4, 0.5, 0.6];
        Assert.Equal(Native.Reduce(draws, 2, 3, true, true, false), Bart.RowMeans(Bart.Matrix(2, 3, draws)));
        double[] sigsqs = [0.1, 0.7, 0.2, 0.3];
        Assert.Equal(Native.Reduce(sigsqs, 4, 1, false, true, false)[0], Bart.Mean(sigsqs));
    }
}
