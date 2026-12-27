using System.Globalization;

namespace BartMachine;

/// <summary>The two classes of a classification model.</summary>
/// <param name="Negative">The other class.</param>
/// <param name="Positive">The class whose probability is predicted.</param>
public sealed record ClassLabels(string Negative, string Positive);

/// <summary>What a model predicts: numbers for regression, two classes for classification, or three or more for a <see cref="MulticlassModel"/>.</summary>
public sealed class Response
{
    private Response(double[] values, ClassLabels? labels, string[]? classes = null)
    {
        Values = values;
        Labels = labels;
        ManyClasses = classes;
    }

    /// <summary>The classes of a response of three or more classes, sorted; else null.</summary>
    public IReadOnlyList<string>? AllClasses => ManyClasses;

    internal string[]? ManyClasses { get; }

    internal double[] Values { get; }

    /// <summary>The two classes, or null for regression or more than two classes.</summary>
    public ClassLabels? Labels { get; }

    /// <summary>The number of values.</summary>
    public int Count => Values.Length;

    /// <summary>Numbers, for regression.</summary>
    /// <param name="values">One per row of the data.</param>
    /// <returns>The response.</returns>
    public static Response Numeric(IEnumerable<double> values) => new(values.ToArray(), null);

    /// <summary>Numbers, for regression.</summary>
    /// <param name="values">One per row of the data.</param>
    public static implicit operator Response(double[] values) => Numeric(values);

    /// <summary>Classes. Two make a classification model; three or more a <see cref="MulticlassModel"/> (<see cref="Bart.BartMachineClasses"/> makes either, as R's
    /// bartMachine() does), with the classes sorted by the bytes of their text.</summary>
    /// <param name="values">One per row of the data, with two or more different values.</param>
    /// <param name="positive">Of two classes, the one whose probability is predicted; if null, the second one sorted by the bytes of their text.</param>
    /// <returns>The response.</returns>
    public static Response Classes(IEnumerable<string> values, string? positive = null) => Classes(values.ToArray(), BartData.ByBytes, positive);

    /// <summary>Classes given as numbers, such as 0 and 1. Of two, the probability of the larger one is predicted; more are sorted by size.</summary>
    /// <param name="values">One per row of the data, with two or more different values.</param>
    /// <returns>The response.</returns>
    public static Response Classes(IEnumerable<int> values) =>
        Classes(values.Select(v => v.ToString(CultureInfo.InvariantCulture)).ToArray(),
            Comparer<string>.Create((a, b) => int.Parse(a, CultureInfo.InvariantCulture).CompareTo(int.Parse(b, CultureInfo.InvariantCulture))), null);

    /// <summary>Two classes, "false" and "true". The probability of true is predicted.</summary>
    /// <param name="values">One per row of the data.</param>
    /// <returns>The response.</returns>
    public static Response Classes(IEnumerable<bool> values) => Classes(values.Select(v => v ? "true" : "false"));

    private static Response Classes(string[] values, IComparer<string> order, string? positive)
    {
        if (Array.Exists(values, v => v is null))
        {
            throw new ArgumentException("the response has a missing value");
        }
        string[] found = values.Distinct().ToArray();
        if (found.Length < 2)
        {
            throw new ArgumentException($"the response must have at least two classes, not {found.Length}");
        }
        Array.Sort(found, order);
        if (found.Length > 2)
        {
            if (positive != null)
            {
                throw new ArgumentException("a response of more than two classes has no positive class");
            }
            return new Response(Array.ConvertAll(values, v => (double)Array.IndexOf(found, v)), null, found);
        }
        string one = positive ?? found[1];
        if (!found.Contains(one))
        {
            throw new ArgumentException($"\"{one}\" is not a class of the response");
        }
        return new Response(Array.ConvertAll(values, v => v == one ? 1.0 : 0.0), new ClassLabels(found[0] == one ? found[1] : found[0], one));
    }
}
