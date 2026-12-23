namespace BartMachine;

/// <summary>The settings of <see cref="BartModel.BartMachineConvergenceDiagnostics"/>: R's arguments of <c>bart_machine_convergence_diagnostics()</c> and of its
/// <c>print()</c>, with R's defaults.</summary>
public sealed record ConvergenceOptions
{
    /// <summary>The number of evenly spaced training rows at which f(x) is checked (R's <c>num_rows</c>); 0 not to check f(x).</summary>
    public int NumRows { get; init; } = 50;

    /// <summary>The training rows to check instead, counted from 0; null for <see cref="NumRows"/> evenly spaced ones.</summary>
    public IReadOnlyList<int>? Rows { get; init; }

    /// <summary>R-hat above which a quantity is flagged.</summary>
    public double RhatThreshold { get; init; } = 1.01;

    /// <summary>The share of the first draws of a chain in Geweke's test.</summary>
    public double GewekeFrac1 { get; init; } = 0.1;

    /// <summary>The share of the last draws of a chain in Geweke's test.</summary>
    public double GewekeFrac2 { get; init; } = 0.5;

    /// <summary>|z| above which a quantity is flagged.</summary>
    public double GewekeZThreshold { get; init; } = 1.96;

    /// <summary>The most flagged rows that the text lists.</summary>
    public int MaxRowsShown { get; init; } = 10;
}

/// <summary>R's <c>bart_machine_convergence_diagnostics()</c> of a model: R-hat (rank-normalised split), the bulk and tail effective sample sizes and
/// the Geweke z-scores of sigma^2 (regression), k (if sampled), the number of leaves and f(x) at training rows, with R's <c>print()</c> of them.</summary>
/// <param name="Values">The numbers, named as at <c>bart_convergence_diagnostics()</c> in bindings/c/bart.h: a value per quantity ("quantity", "row",
/// "rhat", "ess_bulk", "ess_tail", "flag", "geweke_z_max", "geweke_flag", "geweke_z") and the summaries "max_rhat", "converged", "num_chains", ....
/// As every index of this package, "row", "rows" and "chains_f" count from 0 ("row" is NaN for a quantity that is not f(x)).</param>
/// <param name="Text">R's printed text, line for line, which numbers rows from 1 as R does.</param>
public sealed unsafe record ConvergenceDiagnostics(NamedArrays Values, string Text)
{
    internal delegate int Diagnose(ConvergenceOptions options, nint table, int numRows, int* rows, nint* results);

    internal delegate int Print(ConvergenceOptions options, nint results, byte* buffer, nuint* size);

    internal static ConvergenceDiagnostics Of(BartData? training, ConvergenceOptions o, Diagnose diagnose, Print print)
    {
        int[]? rows = o.Rows?.Select(i => i + 1).ToArray(); // rows from 0 here, from 1 in the engine (as R's)
        int numRows = training == null ? 0 : rows?.Length ?? o.NumRows;
        ConvergenceDiagnostics? result = null;
        void Run(nint table)
        {
            nint results = 0;
            fixed (int* r = rows)
            {
                Native.Check(diagnose(o, table, numRows, training == null ? null : r, &results));
            }
            string text = "";
            nint found = results; // a lambda cannot use a local whose address was taken
            NamedArrays values = NamedArrays.After(found, () => text = Native.TextOf((buffer, size) => print(o, found, buffer, size)));
            result = new ConvergenceDiagnostics(values.Shifted(-1, "row", "rows", "chains_f"), text);
        }
        if (training == null)
        {
            Run(0);
        }
        else
        {
            training.Use(table => Run(table.DangerousGetHandle()));
        }
        return result!;
    }

    /// <summary>Whether every R-hat is at most the threshold (R's <c>converged</c>); false when no R-hat could be computed.</summary>
    public bool Converged => Values.Scalar("converged") == 1;

    /// <summary>R's printed text.</summary>
    public override string ToString() => Text;
}
