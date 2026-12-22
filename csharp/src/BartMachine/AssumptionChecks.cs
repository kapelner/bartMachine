using System.Text;

namespace BartMachine;

/// <summary>One test of an assumption about the noise, a row of what R's <c>check_assumption_*()</c> functions return.</summary>
/// <param name="Test">R's name: "breusch_pagan", "white", "bart" (constant variance); "ljung_box", "durbin_watson", "bart_order", "groups", "bart_groups",
/// "morans_i", "bart_coordinates" (independence); "shapiro_wilk", "t_test_mean_zero" (normality).</param>
/// <param name="Structure">What a test of independence is along: "order", "groups" or "coordinates"; empty for the others.</param>
/// <param name="Statistic">The test's statistic.</param>
/// <param name="Df">Its degrees of freedom, NaN if it has none.</param>
/// <param name="PValue">The p-value: a small one is evidence against the assumption.</param>
/// <param name="N">The number of rows used.</param>
public sealed record AssumptionTest(string Test, string Structure, double Statistic, double Df, double PValue, int N);

/// <summary>What <see cref="BartModel.CheckAssumptionHomoskedasticity"/>, <see cref="BartModel.CheckAssumptionIndependence"/> and <see cref="BartModel.CheckAssumptionErrorNormality"/>
/// find.</summary>
/// <param name="Tests">A test per row of R's data frame, in R's order.</param>
/// <param name="Residuals">The residuals tested, one per training row.</param>
/// <param name="Fitted"><see cref="BartModel.CheckAssumptionHomoskedasticity"/>: the fitted values of these residuals; else null.</param>
/// <param name="Figure">R's plot: the normal QQ plot of the residuals of <see cref="BartModel.CheckAssumptionErrorNormality"/>, the residuals against the fitted
/// values (or the response) of <see cref="BartModel.CheckAssumptionHomoskedasticity"/>; null with the plot off, and of
/// <see cref="BartModel.CheckAssumptionIndependence"/>.</param>
public sealed unsafe record AssumptionChecks(IReadOnlyList<AssumptionTest> Tests, double[] Residuals, double[]? Fitted, Figure? Figure = null)
{
    /// <summary>The test of a name.</summary>
    /// <param name="name">R's name, such as "white".</param>
    /// <returns>The test.</returns>
    /// <exception cref="KeyNotFoundException">If it was not run.</exception>
    public AssumptionTest this[string name] => Tests.FirstOrDefault(t => t.Test == name) ?? throw new KeyNotFoundException($"the test \"{name}\" was not run");

    internal static AssumptionChecks Of(NamedArrays r)
    {
        double[] statistic = r.Vector("statistic"), p = r.Vector("p_value"), n = r.Vector("n");
        double[]? df = r.VectorOrNull("df");
        return new AssumptionChecks(r.Integers("test").Select((code, i) => new AssumptionTest(Native.Text(Native.bart_assumption_test_name(code))!,
            Native.Text(Native.bart_assumption_test_structure(code))!, statistic[i], df?[i] ?? double.NaN, p[i], (int)n[i])).ToArray(),
            r.Vector("residuals"), r.VectorOrNull("fitted"));
    }

    /// <summary>The engine's codes of the tests; null for all.</summary>
    internal static int[]? Codes(IReadOnlyList<string>? tests)
    {
        if (tests == null || tests.Count == 0)
        {
            return null;
        }
        List<string> names = [];
        while (Native.Text(Native.bart_assumption_test_name(names.Count)) is string name)
        {
            names.Add(name);
        }
        return tests.Select(t => names.IndexOf(t) is int at and >= 0 ? at
            : throw new ArgumentException($"there is no test \"{t}\"; the tests are {string.Join(", ", names)}")).ToArray();
    }
}

/// <summary>The settings of <see cref="BartModel.CheckAssumptionHomoskedasticity"/>: R's arguments of <c>check_assumption_homoskedasticity()</c>, with R's
/// defaults.</summary>
public sealed record HomoskedasticityOptions
{
    /// <summary>The tests to run, by R's names: "breusch_pagan", "white", "bart"; null for all three.</summary>
    public IReadOnlyList<string>? Tests { get; init; }

    /// <summary>The residuals to test, which the figure shows too: "in_sample" (R's default), or "out_of_fold" for those of models of <see cref="KFolds"/> folds,
    /// with which the tests reject too often.</summary>
    public string Residuals { get; init; } = "in_sample";

    /// <summary>The number of folds for "out_of_fold", at least 2.</summary>
    public int KFolds { get; init; } = 5;

    /// <summary>Of the test "bart": the number of permuted fits.</summary>
    public int NumPermutations { get; init; } = 50;

    /// <summary>Of the test "bart": the number of trees of its models.</summary>
    public int NumTrees { get; init; } = 20;

    /// <summary>The seed of the folds and of the test "bart"; null for a fresh one.</summary>
    public int? Seed { get; init; }

    /// <summary>What the residuals are drawn against: "yhats", the fitted values, or "ys", the response.</summary>
    public string HeteroPlot { get; init; } = "yhats";

    /// <summary>Whether the result has the figure of the residuals.</summary>
    public bool Plot { get; init; } = true;
}

/// <summary>The settings of <see cref="BartModel.CheckAssumptionIndependence"/>: R's arguments of <c>check_assumption_independence()</c>, with R's defaults. Give at least
/// one structure along which the training rows could be dependent.</summary>
public sealed record IndependenceOptions
{
    /// <summary>A number per training row, such as a time, for the tests "ljung_box", "durbin_watson" and "bart_order"; ties keep the order of the rows.</summary>
    public IReadOnlyList<double>? Order { get; init; }

    /// <summary>The name of the group of every training row, for the tests "groups" and "bart_groups"; the groups are sorted by the bytes of their names.</summary>
    public IReadOnlyList<string>? Groups { get; init; }

    /// <summary>The places of the rows, for the tests "morans_i" and "bart_coordinates": a row per training row and a column per dimension. Scale them first if
    /// their units differ.</summary>
    public double[,]? Coordinates { get; init; }

    /// <summary>The tests to run, by R's names; null for every one that the structures given allow.</summary>
    public IReadOnlyList<string>? Tests { get; init; }

    /// <summary>The largest lag of the test "ljung_box"; 0 for the smaller of 10 and a fifth of the rows.</summary>
    public int MaxLag { get; init; }

    /// <summary>The number of nearest neighbours of a row in the test "morans_i".</summary>
    public int KNeighbors { get; init; } = 8;

    /// <summary>The permutations of the tests "durbin_watson", "groups" and "morans_i", which are cheap.</summary>
    public int NumPermutations { get; init; } = 199;

    /// <summary>The permuted fits of each BART test.</summary>
    public int BartPermutations { get; init; } = 39;

    /// <summary>The trees of the BART models of the residuals.</summary>
    public int NumTrees { get; init; } = 20;

    /// <summary>The seed of the permutations and of the BART tests; null for a fresh one.</summary>
    public int? Seed { get; init; }

    internal int[]? GroupCodes()
    {
        if (Groups == null)
        {
            return null;
        }
        string[] sorted = Groups.Distinct().ToArray();
        Array.Sort(sorted, (a, b) => Encoding.UTF8.GetBytes(a).AsSpan().SequenceCompareTo(Encoding.UTF8.GetBytes(b)));
        var codes = sorted.Select((g, i) => (g, i)).ToDictionary(x => x.g, x => x.i);
        return Groups.Select(g => codes[g]).ToArray();
    }

    internal double[]? FlatCoordinates()
    {
        if (Coordinates is not double[,] c)
        {
            return null;
        }
        int n = c.GetLength(0);
        double[] flat = new double[c.Length];
        for (int i = 0; i < flat.Length; i++)
        {
            flat[i] = c[i % n, i / n];
        }
        return flat;
    }
}
