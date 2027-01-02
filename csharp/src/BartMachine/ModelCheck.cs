namespace BartMachine;

/// <summary>A table of a <see cref="ModelCheck"/>, a data frame in R: columns of numbers or texts under R's names, in R's order.</summary>
public sealed class CheckTable
{
    private readonly List<string> names = [];
    private readonly Dictionary<string, object> columns = []; // double[] or string[]

    internal CheckTable()
    {
    }

    internal void Add(string name, Array column)
    {
        names.Add(name);
        columns[name] = column;
        Rows = column.Length;
    }

    /// <summary>The names of the columns, in R's order.</summary>
    public IReadOnlyList<string> Names => names;

    /// <summary>The number of rows.</summary>
    public int Rows { get; private set; }

    private object Column(string name) => columns.TryGetValue(name, out object? column) ? column
        : throw new KeyNotFoundException($"the table has no column \"{name}\"; it has {string.Join(", ", names)}");

    /// <summary>A column of numbers. A missing one (R's NA) is NaN.</summary>
    /// <param name="name">The name of the column.</param>
    /// <returns>A number per row.</returns>
    public double[] Numbers(string name) => Column(name) as double[] ?? throw new InvalidOperationException($"the column \"{name}\" has texts");

    /// <summary>A column of texts.</summary>
    /// <param name="name">The name of the column.</param>
    /// <returns>A text per row.</returns>
    public string[] Texts(string name) => Column(name) as string[] ?? throw new InvalidOperationException($"the column \"{name}\" has numbers");

    /// <summary>A column of truth values, such as "flagged" of <c>CheckExtrapolation</c>, whose <see cref="Numbers"/> are 1, 0 and NaN.</summary>
    /// <param name="name">The name of the column.</param>
    /// <returns>A value per row, null where it is missing.</returns>
    public bool?[] Truths(string name) => Array.ConvertAll(Numbers(name), v => double.IsNaN(v) ? (bool?)null : v != 0);

    /// <summary>The number of rows and the names of the columns.</summary>
    /// <returns>A short description.</returns>
    public override string ToString() => $"CheckTable[{Rows} rows, columns {string.Join(", ", names)}]";
}

/// <summary>
/// What a check of a fitted model finds, a function of <see cref="ModelChecks"/>. It has R's tables and arrays; which of them a check has is said at each, and those that it does not have
/// are null. <see cref="ToString"/> is what R prints; <see cref="Figure"/> or, of the checks with several, <see cref="Figures"/> are R's plots. <see cref="Dispose"/> frees them and the engine's memory behind
/// the texts, as the garbage collector does later; the tables and arrays stay.
/// </summary>
public sealed unsafe class ModelCheck : IDisposable
{
    private readonly Native.CheckHandle handle;
    private readonly NamedArrays numbers;
    private readonly Dictionary<string, string[]> texts = [];
    private readonly Dictionary<string, CheckTable> tables = [];
    private readonly Dictionary<string, Figure> figures = [];

    internal ModelCheck(nint results, bool plot)
    {
        handle = new Native.CheckHandle(results);
        numbers = NamedArrays.CopyOf(results).Shifted(-1, "table.nearest"); // the engine counts rows from 1, as R does, and this package from 0
        foreach ((string name, int i) in numbers.Keys.Select((name, i) => (name, i)))
        {
            long count = Native.bart_results_num_texts(results, i);
            if (count > 0)
            {
                texts[name] = Enumerable.Range(0, checked((int)count)).Select(j => Native.Text(Native.bart_results_text(results, i, j))!).ToArray();
            }
            if (name.IndexOf('.') is int point and > 0)
            {
                string table = name[..point];
                if (!tables.ContainsKey(table))
                {
                    tables[table] = new CheckTable();
                }
                tables[table].Add(name[(point + 1)..], count > 0 ? texts[name] : numbers.Vector(name));
            }
        }
        IReadOnlyList<Figure> drawn = plot ? Plot() : [];
        if (drawn.Count == 1)
        {
            Figure = drawn[0];
            return;
        }
        string[] names = Check == "check_survival_predictions" ? ["brier", "risk_groups"] : ["overlap", "balance", "sensitivity"];
        for (int i = 0; i < drawn.Count; i++)
        {
            figures[names[i]] = drawn[i];
        }
    }

    /// <summary>R's name of the check, such as "check_calibration".</summary>
    public string Check => texts["check"][0];

    /// <summary>The names of the tables that this check has, R's, such as "table" and "coverage".</summary>
    public IReadOnlyList<string> TableNames => [.. tables.Keys];

    /// <summary>The data frame that R's function returns, of all but the checks of survival and of causal effects. Its columns are, of <c>CheckCalibration</c>, "level" (of
    /// classes), "test", "statistic", "df", "p_value", "n"; of <c>LogPredictiveDensity</c>, in one row, "log_density", "se", "mean", "n"; of <c>CheckPosteriorPredictive</c>
    /// "statistic", "observed", "mean", "lower", "upper", "p_value", "num_draws"; of <c>CheckSystematicErrorRegions</c> "region", "n", "mean_error", "lower", "upper",
    /// "statistic", "p_value", "share_of_mse"; of <c>CheckExtrapolation</c>, a row per new row, "dissimilarity", "flagged" (see <see cref="CheckTable.Truths"/>), "nearest" (the
    /// index of the nearest training row, from 0; R counts from 1) and "outside" (the columns outside of the range of the training data).</summary>
    public CheckTable? Table => tables.GetValueOrDefault("table");

    /// <summary><c>CheckCalibration</c> of classes: the bins of the predicted probabilities, with "level", "predicted", "observed", "lower", "upper", "n". Else null.</summary>
    public CheckTable? Bins => tables.GetValueOrDefault("bins");

    /// <summary><c>CheckCalibration</c> of numbers: the histogram of <see cref="Pit"/>, with "from", "to", "density", "lower", "upper". Else null.</summary>
    public CheckTable? Histogram => tables.GetValueOrDefault("histogram");

    /// <summary><c>CheckCalibration</c> of numbers: the shares of the responses within their prediction intervals, with "level", "coverage", "lower", "upper". Else
    /// null.</summary>
    public CheckTable? Coverage => tables.GetValueOrDefault("coverage");

    /// <summary><c>CheckCalibration</c> of numbers: the shares of the responses within the prediction intervals of <see cref="CheckOptions.CoverageLevel"/> by the size of the held-out
    /// prediction, with "from", "to", "n", "coverage", "lower", "upper". Else null.</summary>
    public CheckTable? CoverageByPrediction => tables.GetValueOrDefault("coverage_by_prediction");

    /// <summary><c>CheckSurvivalPredictions</c>: "measure", "estimate", "lower", "upper". Else null.</summary>
    public CheckTable? Summary => tables.GetValueOrDefault("summary");

    /// <summary><c>CheckSurvivalPredictions</c>: "group", "n", "observed", "expected", "statistic", "p_value". Else null.</summary>
    public CheckTable? RiskGroups => tables.GetValueOrDefault("risk_groups");

    /// <summary><c>CheckSurvivalPredictions</c>: the Brier scores, with "time", "brier", "brier_km", "scaled_brier". Else null.</summary>
    public CheckTable? Brier => tables.GetValueOrDefault("brier");

    /// <summary><c>CheckSurvivalPredictions</c>: the survival curves of the groups, with "group", "time", "predicted", "observed", "lower", "upper", "at_risk". Else
    /// null.</summary>
    public CheckTable? Curves => tables.GetValueOrDefault("curves");

    /// <summary><c>CheckCausalAssumptions</c>: the propensity scores of both arms, with "arm", "n", "effective_n", "min", "median", "max", "outside", "flagged". Else
    /// null.</summary>
    public CheckTable? Overlap => tables.GetValueOrDefault("overlap");

    /// <summary><c>CheckCausalAssumptions</c>: "covariate", "mean_treated", "mean_control", "difference", "weighted_difference", "variance_ratio", "weighted_variance_ratio". Else
    /// null.</summary>
    public CheckTable? Balance => tables.GetValueOrDefault("balance");

    /// <summary><c>CheckCausalAssumptions</c>: "estimand", "estimate", "lower", "upper", "bias_estimate", "bias_interval", "strength_estimate", "strength_interval". Else
    /// null.</summary>
    public CheckTable? Sensitivity => tables.GetValueOrDefault("sensitivity");

    /// <summary><c>CheckCausalAssumptions</c>: "covariate", "difference", "effect", "bias". Else null.</summary>
    public CheckTable? Benchmarks => tables.GetValueOrDefault("benchmarks");

    /// <summary>The fold of each training row, from 1, where folds were used. Else null.</summary>
    public int[]? Folds => numbers.ContainsKey("folds") ? numbers.Integers("folds") : null;

    /// <summary><c>CheckCalibration</c> of numbers: the probability integral transform of each record. Else null.</summary>
    public double[]? Pit => numbers.VectorOrNull("pit");

    /// <summary><c>CheckCalibration</c> of classes: the predicted probabilities, a row per record and a column per class of <see cref="Levels"/>. Else null.</summary>
    public double[,]? PHat => numbers.ContainsKey("p_hat") ? numbers.Matrix("p_hat") : null;

    /// <summary><c>CheckCalibration</c> of classes: the classes of the columns of <see cref="PHat"/>. Else null.</summary>
    public IReadOnlyList<string>? Levels => texts.GetValueOrDefault("levels");

    /// <summary><c>CheckCalibration</c> of classes: the expected calibration error of each class in <see cref="Table"/>, in the same order. Else null.</summary>
    public double[]? CalibrationError => numbers.VectorOrNull("calibration_error");

    /// <summary><c>LogPredictiveDensity</c>: the log predictive density of each record. Else null.</summary>
    public double[]? Pointwise => numbers.VectorOrNull("pointwise");

    /// <summary><c>CheckPosteriorPredictive</c>: the statistics of the simulated responses, a row per set of them and a column per statistic. Else null.</summary>
    public double[,]? Replicated => numbers.ContainsKey("replicated") ? numbers.Matrix("replicated") : null;

    /// <summary><c>CheckSurvivalPredictions</c>: the predicted survival, a row per subject and a column per time of <see cref="Brier"/>. Else null.</summary>
    public double[,]? Survival => numbers.ContainsKey("survival") ? numbers.Matrix("survival") : null;

    /// <summary><c>CheckSurvivalPredictions</c> and <c>CheckCausalAssumptions</c>: the title of the text. Else null.</summary>
    public string? Title => texts.GetValueOrDefault("title")?[0];

    /// <summary><c>CheckCausalAssumptions</c>: the propensity score of each training row. Else null.</summary>
    public double[]? Propensity => numbers.VectorOrNull("propensity");

    /// <summary><c>CheckCausalAssumptions</c>: the weight of each training row; <c>CheckExtrapolation</c>: that of each of <see cref="Features"/>. Else null.</summary>
    public double[]? Weights => numbers.VectorOrNull("weights");

    /// <summary><c>CheckSystematicErrorRegions</c>: the error of each record. Else null.</summary>
    public double[]? Errors => numbers.VectorOrNull("errors");

    /// <summary><c>CheckSystematicErrorRegions</c>: the region of each record, a row of <see cref="Table"/> from 1. Else null.</summary>
    public int[]? RegionOfRecord => numbers.ContainsKey("region_of_record") ? numbers.Integers("region_of_record") : null;

    /// <summary><c>CheckExtrapolation</c>: the dissimilarity above which a row is flagged. Else null.</summary>
    public double? Threshold => numbers.ContainsKey("threshold") ? numbers.Scalar("threshold") : null;

    /// <summary><c>CheckExtrapolation</c>: the dissimilarity of the training rows, which the threshold comes from. Else null.</summary>
    public double[]? Training => numbers.VectorOrNull("training");

    /// <summary><c>CheckExtrapolation</c>: the names of the features that <see cref="Weights"/> belong to. Else null.</summary>
    public IReadOnlyList<string>? Features => texts.GetValueOrDefault("features");

    /// <summary>R's plot of a check that has one; null with <c>Plot</c> off, of <c>LogPredictiveDensity</c>, which has none, and of the checks that have several (<see cref="Figures"/>).</summary>
    public Figure? Figure { get; }

    /// <summary>R's plots of a check that has several, by name: "brier" and "risk_groups" of <c>CheckSurvivalPredictions</c>; "overlap", "balance" and "sensitivity" of
    /// <c>CheckCausalAssumptions</c>. Empty for the others and with <c>Plot</c> off.</summary>
    public IReadOnlyDictionary<string, Figure> Figures => figures;

    /// <summary>Makes R's plots anew, for a check made with <c>Plot</c> off.</summary>
    /// <returns>The figures, in the order of <see cref="Figures"/>; yours to dispose of.</returns>
    public IReadOnlyList<Figure> Plot()
    {
        ObjectDisposedException.ThrowIf(handle.IsClosed, this);
        var drawn = new List<Figure>();
        int count = Native.bart_num_check_figures(handle);
        for (int i = 0; i < count; i++)
        {
            nint figure = 0;
            Native.Check(Native.bart_plot_check(handle, i, &figure));
            drawn.Add(new Figure(figure));
        }
        return drawn;
    }

    /// <summary>What R prints, with other digits.</summary>
    /// <param name="digits">The number of significant digits; 0 for R's default.</param>
    /// <returns>The text, with the ends of its lines.</returns>
    public string Text(int digits = 0)
    {
        ObjectDisposedException.ThrowIf(handle.IsClosed, this);
        return Native.TextOf((buffer, size) => Native.bart_check_text(handle, digits, buffer, size));
    }

    /// <summary>What R prints: the tables of the checks of survival and causal effects, else the data frame. After <see cref="Dispose"/> only the name of the check.</summary>
    /// <returns>The text.</returns>
    public override string ToString() => handle.IsClosed ? $"ModelCheck[{Check}, closed]" : Text();

    /// <summary>Frees the figures and the engine's results.</summary>
    public void Dispose()
    {
        Figure?.Dispose();
        foreach (Figure figure in figures.Values)
        {
            figure.Dispose();
        }
        handle.Dispose();
    }
}
