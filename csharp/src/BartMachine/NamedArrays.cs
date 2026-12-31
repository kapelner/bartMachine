using System.Collections;

namespace BartMachine;

/// <summary>One array of results of a <see cref="WrapperModel"/>.</summary>
/// <param name="Name">Its name, R's where R has one.</param>
/// <param name="Dims">Its dimensions: one for a vector, rows and columns for a matrix.</param>
/// <param name="Values">Its numbers, column by column for a matrix.</param>
public sealed record NamedArray(string Name, long[] Dims, double[] Values)
{
    /// <summary>The array as a matrix.</summary>
    /// <returns>An element per row (first index) and column (second index).</returns>
    public double[,] ToMatrix() => Dims.Length == 2 ? Bart.Matrix((int)Dims[0], (int)Dims[1], Values)
        : throw new InvalidOperationException($"\"{Name}\" is not a matrix");

    /// <summary>The one number of an array of length 1.</summary>
    /// <returns>The number.</returns>
    public double ToScalar() => Values.Length == 1 ? Values[0] : throw new InvalidOperationException($"\"{Name}\" has {Values.Length} numbers, not one");

    /// <summary>The name and the dimensions.</summary>
    /// <returns>A short description.</returns>
    public override string ToString() => $"{Name}[{string.Join(", ", Dims)}]";
}

/// <summary>
/// Named arrays of numbers, the results of a <see cref="WrapperModel"/>, of <see cref="BartModel.ExtractRawNodeData"/>, of
/// <see cref="BartModel.BartMachineConvergenceDiagnostics"/> and of <see cref="Bart.BartMachineClassesCV"/>, copied from the engine once, in its order. The names are R's where R has them; every name
/// and its meaning is listed in bindings/c/bart.h at bart_wrapper_summary() and the functions after it.
/// </summary>
public sealed unsafe class NamedArrays : IReadOnlyDictionary<string, NamedArray>
{
    private readonly Dictionary<string, NamedArray> arrays = [];
    private readonly List<string> names = [];

    /// <summary>Copies the engine's results and frees them.</summary>
    internal NamedArrays(nint results)
    {
        try
        {
            Copy(results);
        }
        finally
        {
            Native.bart_results_free(results);
        }
    }

    /// <summary>Copies the engine's results, and leaves them.</summary>
    internal static NamedArrays CopyOf(nint results)
    {
        var copy = new NamedArrays();
        copy.Copy(results);
        return copy;
    }

    private void Copy(nint results)
    {
        int count = Native.bart_results_count(results);
        for (int i = 0; i < count; i++)
        {
            string name = Native.Text(Native.bart_results_name(results, i))!;
            long[] dims = new long[Native.bart_results_num_dims(results, i)];
            for (int d = 0; d < dims.Length; d++)
            {
                dims[d] = Native.bart_results_dim(results, i, d);
            }
            int length = Bart.CheckedSize(Native.bart_results_length(results, i));
            double[] values = new ReadOnlySpan<double>(Native.bart_results_values(results, i), length).ToArray();
            arrays[name] = new NamedArray(name, dims, values);
            names.Add(name);
        }
    }

    /// <summary>The texts of an entry of the engine's results, null if there is none of this name. The copy of the results has no texts.</summary>
    internal static string[]? Texts(nint results, string name)
    {
        for (int i = 0; i < Native.bart_results_count(results); i++)
        {
            if (Native.Text(Native.bart_results_name(results, i)) == name)
            {
                string[] texts = new string[Native.bart_results_num_texts(results, i)];
                for (int j = 0; j < texts.Length; j++)
                {
                    texts[j] = Native.Text(Native.bart_results_text(results, i, j))!;
                }
                return texts;
            }
        }
        return null;
    }

    /// <summary>Copies the engine's results after a use of them, and frees them whatever happens in it.</summary>
    internal static NamedArrays After(nint results, Action use)
    {
        try
        {
            use();
        }
        catch
        {
            Native.bart_results_free(results);
            throw;
        }
        return new NamedArrays(results);
    }

    private NamedArrays()
    {
    }

    /// <summary>These arrays and then the others.</summary>
    internal NamedArrays With(NamedArrays others)
    {
        var all = new NamedArrays();
        foreach (NamedArray a in Values.Concat(others.Values))
        {
            all.arrays[a.Name] = a;
            all.names.Add(a.Name);
        }
        return all;
    }

    /// <summary>The arrays under other names, without those for which name gives null.</summary>
    internal NamedArrays Renamed(Func<string, string?> name)
    {
        var renamed = new NamedArrays();
        foreach (NamedArray a in Values)
        {
            if (name(a.Name) is string to)
            {
                renamed.arrays[to] = a with { Name = to };
                renamed.names.Add(to);
            }
        }
        return renamed;
    }

    /// <summary>The numbers of an array of whole numbers.</summary>
    internal int[] Integers(string name) => Array.ConvertAll(Vector(name), v => (int)v);

    internal double[]? VectorOrNull(string name) => TryGetValue(name, out NamedArray? a) ? a.Values : null;

    /// <summary>Adds by to every number of the named arrays that are present (NaN stays NaN): the engine numbers some indexes from 1, as R does,
    /// and this package numbers every index from 0.</summary>
    internal NamedArrays Shifted(double by, params string[] shift)
    {
        foreach (string name in shift)
        {
            if (arrays.TryGetValue(name, out NamedArray? a))
            {
                arrays[name] = a with { Values = a.Values.Select(v => v + by).ToArray() };
            }
        }
        return this;
    }

    /// <summary>The array of a name.</summary>
    /// <param name="key">A name.</param>
    /// <returns>The array.</returns>
    public NamedArray this[string key] => arrays.TryGetValue(key, out NamedArray? a) ? a
        : throw new KeyNotFoundException($"the results have no \"{key}\"; they have {string.Join(", ", names)}");

    /// <summary>The names, in the engine's order.</summary>
    public IEnumerable<string> Keys => names;

    /// <summary>The arrays, in the engine's order.</summary>
    public IEnumerable<NamedArray> Values => names.Select(n => arrays[n]);

    /// <summary>The number of arrays.</summary>
    public int Count => names.Count;

    /// <summary>Whether there is an array of a name.</summary>
    /// <param name="key">A name.</param>
    /// <returns>Whether there is one.</returns>
    public bool ContainsKey(string key) => arrays.ContainsKey(key);

    /// <summary>The array of a name, if there is one.</summary>
    /// <param name="key">A name.</param>
    /// <param name="value">The array.</param>
    /// <returns>Whether there is one.</returns>
    public bool TryGetValue(string key, [System.Diagnostics.CodeAnalysis.MaybeNullWhen(false)] out NamedArray value) => arrays.TryGetValue(key, out value);

    /// <summary>The numbers of an array, column by column for a matrix.</summary>
    /// <param name="name">A name.</param>
    /// <returns>The numbers.</returns>
    public double[] Vector(string name) => this[name].Values;

    /// <summary>An array of two dimensions as a matrix.</summary>
    /// <param name="name">A name.</param>
    /// <returns>An element per row (first index) and column (second index).</returns>
    public double[,] Matrix(string name) => this[name].ToMatrix();

    /// <summary>The one number of an array of length 1.</summary>
    /// <param name="name">A name.</param>
    /// <returns>The number.</returns>
    public double Scalar(string name) => this[name].ToScalar();

    /// <summary>The arrays by name, in the engine's order.</summary>
    /// <returns>The pairs.</returns>
    public IEnumerator<KeyValuePair<string, NamedArray>> GetEnumerator() => names.Select(n => KeyValuePair.Create(n, arrays[n])).GetEnumerator();

    IEnumerator IEnumerable.GetEnumerator() => GetEnumerator();

    /// <summary>The names and dimensions.</summary>
    /// <returns>A short description.</returns>
    public override string ToString() => $"NamedArrays[{string.Join(", ", Values)}]";
}
