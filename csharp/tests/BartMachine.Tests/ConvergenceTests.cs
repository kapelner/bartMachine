namespace BartMachine.Tests;

/// <summary>R's bart_machine_convergence_diagnostics() and its print() of the reference models (make_convergence_reference.R), number for number.</summary>
public class ConvergenceTests
{
    private static void Same(Reference r, string name, ConvergenceDiagnostics d)
    {
        SameValues(NodesTests.NumbersOf(Path.Combine(r.Folder, $"convergence_{name}_values.txt")), d);
        Assert.Equal(File.ReadAllText(Path.Combine(r.Folder, $"convergence_{name}.txt")), d.Text);
        Assert.Equal(d.Text, d.ToString());
    }

    internal static void SameValues(Dictionary<string, double[]> values, ConvergenceDiagnostics d)
    {
        Assert.Equal(values.Keys.Order(), d.Values.Keys.Order());
        foreach (var (key, expected) in values)
        {
            // R's reference numbers row, rows and chains_f from 1, this package from 0 (NaN stays NaN)
            double[] want = key is "row" or "rows" or "chains_f" ? expected.Select(v => v - 1).ToArray() : expected;
            Assert.Equal(want, d.Values.Vector(key));
        }
    }

    [Theory]
    [InlineData("regression")]
    [InlineData("classification")]
    public void TheDiagnosticsAreRs(string kind)
    {
        var r = new Reference(kind);
        using (BartModel model = r.Fit(1))
        {
            Same(r, "fit", model.BartMachineConvergenceDiagnostics(r.Data, numThreads: 2));
            if (kind == "regression")
            {
                Same(r, "rows", model.BartMachineConvergenceDiagnostics(r.Data, new ConvergenceOptions
                {
                    Rows = [4, 0, 59, 21, 36], RhatThreshold = 1.05, GewekeFrac1 = 0.2, GewekeFrac2 = 0.4, GewekeZThreshold = 1, MaxRowsShown = 1,
                }, 1));
                using BartModel three = Bart.BartMachine(r.Data, r.Response, r.Options with { NumChains = 3, Thin = 2, DispersedStarts = true }, 2);
                Same(r, "uneven", three.BartMachineConvergenceDiagnostics(r.Data, new ConvergenceOptions { NumRows = 7 }, 1));
            }
            ConvergenceDiagnostics first = model.BartMachineConvergenceDiagnostics(r.Data, new ConvergenceOptions { Rows = [0, 59] }, 1);
            int firstF = Array.IndexOf(first.Values.Vector("quantity"), 3.0);
            Assert.Equal(0, first.Values.Vector("row")[firstF]); // rows count from 0: the first training row is row 0
            Assert.Equal(59, first.Values.Vector("row")[firstF + 1]);
            Assert.Equal([0.0, 59.0], first.Values.Vector("rows"));
            Assert.Equal(0, first.Values.Vector("chains_f").Min());
            Assert.Throws<ArgumentException>(() => model.BartMachineConvergenceDiagnostics(r.Data, new ConvergenceOptions { Rows = [60] }, 1));
            Assert.Throws<ArgumentException>(() => model.BartMachineConvergenceDiagnostics(r.Data, new ConvergenceOptions { Rows = [-1] }, 1));
        }
        using BartModel loaded = (BartModel)Bart.BartMachineLoad(Path.Combine(r.Folder, "model.bart"));
        Same(r, "loaded", loaded.BartMachineConvergenceDiagnostics());
    }
}
