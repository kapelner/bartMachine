namespace BartMachine.Tests;

/// <summary>R's bart_machine_convergence_diagnostics() and its print() of the reference models (make_convergence_reference.R), number for number.</summary>
public class ConvergenceTests
{
    private static void Same(Reference r, string name, ConvergenceDiagnostics d)
    {
        var values = NodesTests.NumbersOf(Path.Combine(r.Folder, $"convergence_{name}_values.txt"));
        Assert.Equal(values.Keys.Order(), d.Values.Keys.Order());
        foreach (var (key, expected) in values)
        {
            Assert.Equal(expected, d.Values.Vector(key));
        }
        Assert.Equal(File.ReadAllText(Path.Combine(r.Folder, $"convergence_{name}.txt")), d.Text);
        Assert.Equal(d.Text, d.ToString());
    }

    [Theory]
    [InlineData("regression")]
    [InlineData("classification")]
    public void TheDiagnosticsAreRs(string kind)
    {
        var r = new Reference(kind);
        using (BartModel model = r.Fit(1))
        {
            Same(r, "fit", model.ConvergenceDiagnostics(r.Data, numThreads: 2));
            if (kind == "regression")
            {
                Same(r, "rows", model.ConvergenceDiagnostics(r.Data, new ConvergenceOptions
                {
                    Rows = [5, 1, 60, 22, 37], RhatThreshold = 1.05, GewekeFrac1 = 0.2, GewekeFrac2 = 0.4, GewekeZThreshold = 1, MaxRowsShown = 1,
                }, 1));
                using BartModel three = BartModel.Fit(r.Data, r.Response, r.Options with { NumChains = 3, Thin = 2, DispersedStarts = true }, 2);
                Same(r, "uneven", three.ConvergenceDiagnostics(r.Data, new ConvergenceOptions { NumRows = 7 }, 1));
            }
            Assert.Throws<ArgumentException>(() => model.ConvergenceDiagnostics(r.Data, new ConvergenceOptions { Rows = [61] }, 1));
        }
        using BartModel loaded = BartModel.Load(Path.Combine(r.Folder, "model.bart"));
        Same(r, "loaded", loaded.ConvergenceDiagnostics());
    }
}
