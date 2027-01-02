namespace BartMachine;

/// <summary>Test data for the held-out errors of <c>Summary()</c> and <c>SummaryValues()</c>, R's <c>summary(new_data = , new_y = )</c>: rows that the model was not
/// fitted to (this is not checked) and their responses. The errors are, for a regression, "held_out_rmse" and "held_out_coverage" (the share of responses
/// within their 95% prediction interval), both on the scale of the response also for a model of its logarithm; else "held_out_misclassification_error" and
/// "held_out_brier_score"; and "held_out_n", the rows. A model with a censored response has none.</summary>
public sealed unsafe class HeldOutData
{
    private readonly BartData newData;
    private readonly double[]? numbers;
    private readonly string[]? labels;

    /// <summary>Test data of a regression.</summary>
    /// <param name="newData">Rows with the columns of the training data.</param>
    /// <param name="newY">Their responses.</param>
    public HeldOutData(BartData newData, IReadOnlyList<double> newY)
    {
        ArgumentNullException.ThrowIfNull(newData);
        ArgumentNullException.ThrowIfNull(newY);
        this.newData = newData;
        numbers = [.. newY];
        CheckRows(numbers.Length);
    }

    /// <summary>Test data of a model of classes or of an ordinal response.</summary>
    /// <param name="newData">Rows with the columns of the training data.</param>
    /// <param name="newY">Their classes, by the names that the model has.</param>
    public HeldOutData(BartData newData, IReadOnlyList<string> newY)
    {
        ArgumentNullException.ThrowIfNull(newData);
        ArgumentNullException.ThrowIfNull(newY);
        this.newData = newData;
        labels = [.. newY];
        CheckRows(labels.Length);
    }

    internal int Rows => newData.Rows;

    private void CheckRows(int given)
    {
        if (given != newData.Rows)
        {
            throw new ArgumentException("newY needs one value for every row of newData");
        }
    }

    /// <summary>The engine's function that makes the errors.</summary>
    internal delegate int Call(Native.TableHandle table, double* y, int* classes, nint* results);

    /// <summary>The errors, and the text of a summary with them. classes: the place of each is its code; null: a regression.</summary>
    internal (NamedArrays Errors, string Text) Of(string summary, IReadOnlyList<string>? classes, Call call)
    {
        if ((classes == null) != (labels == null))
        {
            throw new ArgumentException(classes == null ? "the response of a regression is a list of numbers" : "the response of this model is a list of labels");
        }
        double[] y = numbers ?? [];
        if (classes != null)
        {
            BartModel.CheckClasses(labels!, classes);
            y = Array.ConvertAll(labels!, label => (double)classes.ToList().IndexOf(label));
        }
        int[] codes = classes == null ? [] : Array.ConvertAll(y, v => (int)v);
        nint results = 0;
        newData.Use(table =>
        {
            nint r = 0;
            fixed (double* numbersOfY = y)
            fixed (int* codesOfY = codes)
            {
                Native.Check(call(table, numbersOfY, codesOfY, &r));
            }
            results = r;
        });
        string text = "";
        NamedArrays errors = NamedArrays.After(results, () => text = Native.TextOf((buffer, size) => Native.bart_summary_with_held_out(summary, results, buffer, size)));
        return (errors, text);
    }
}
