using System.Collections;
using System.Runtime.InteropServices;
using System.Text;

namespace BartMachine;

/// <summary>
/// Predictors: columns of numbers and factors, with names. It holds copies of what it is given.
/// <code>
/// var x = new BartData { { "age", ages }, { "region", regions } };
/// </code>
/// New data for a model need its training columns, found by name, in any order; other columns are ignored. The levels of a factor are sorted by the bytes of
/// their UTF-8 text. New data need not have all levels of the training data. A level that the training data did not have is none of theirs; that is not the
/// same as a missing value.
/// </summary>
/// <remarks>Several threads may use a table once all its columns are added.</remarks>
public sealed class BartData : IEnumerable<string>
{
    /// <summary>The numbers are pinned, as the engine reads them from here; codes are -1 where the value is missing.</summary>
    private sealed record Column(string Name, double[]? Numbers, int[]? Codes, string[] Levels);

    private readonly List<Column> columns = [];

    internal static readonly Comparer<string> ByBytes =
        Comparer<string>.Create((a, b) => Encoding.UTF8.GetBytes(a).AsSpan().SequenceCompareTo(Encoding.UTF8.GetBytes(b)));

    /// <summary>The number of rows.</summary>
    public int Rows { get; private set; }

    /// <summary>The names of the columns, in order.</summary>
    public IReadOnlyList<string> Names => columns.ConvertAll(c => c.Name);

    /// <summary>A table of numbers.</summary>
    /// <param name="matrix">A row per row of the data; <see cref="double.NaN"/> is a missing value.</param>
    /// <param name="names">A name per column, or none for x1, x2, ...</param>
    /// <returns>The table.</returns>
    public static BartData FromMatrix(double[,] matrix, params string[] names)
    {
        ArgumentNullException.ThrowIfNull(matrix);
        int p = matrix.GetLength(1);
        if (matrix.Length == 0)
        {
            throw new ArgumentException("the data are empty");
        }
        if (names.Length != 0 && names.Length != p)
        {
            throw new ArgumentException($"there are {p} columns and {names.Length} names");
        }
        var data = new BartData();
        for (int j = 0; j < p; j++)
        {
            double[] column = new double[matrix.GetLength(0)];
            for (int i = 0; i < column.Length; i++)
            {
                column[i] = matrix[i, j];
            }
            data.Add(names.Length == 0 ? $"x{j + 1}" : names[j], column);
        }
        return data;
    }

    /// <summary>Adds a column of numbers.</summary>
    /// <param name="name">Its name.</param>
    /// <param name="values">Its values; <see cref="double.NaN"/> is a missing value.</param>
    public void Add(string name, IEnumerable<double> values)
    {
        double[] given = values as double[] ?? values.ToArray();
        double[] pinned = GC.AllocateUninitializedArray<double>(given.Length, pinned: true);
        given.CopyTo(pinned, 0);
        Add(new Column(name, pinned, null, []), given.Length);
    }

    /// <summary>Adds a column of numbers.</summary>
    /// <param name="name">Its name.</param>
    /// <param name="values">Its values; null and <see cref="double.NaN"/> are missing values.</param>
    public void Add(string name, IEnumerable<double?> values) => Add(name, values.Select(v => v ?? double.NaN));

    /// <summary>Adds a factor whose levels are the different values.</summary>
    /// <param name="name">Its name.</param>
    /// <param name="values">Its values; null is a missing value.</param>
    public void Add(string name, IEnumerable<string?> values)
    {
        string?[] all = values.ToArray();
        Add(name, all, all.OfType<string>());
    }

    /// <summary>Adds a factor with given levels, of which some may not occur.</summary>
    /// <param name="name">Its name.</param>
    /// <param name="values">Its values, each a level or null for a missing value.</param>
    /// <param name="levels">The levels, in any order.</param>
    public void Add(string name, IEnumerable<string?> values, IEnumerable<string> levels)
    {
        string[] sorted = levels.Distinct().ToArray();
        Array.Sort(sorted, ByBytes);
        var code = new Dictionary<string, int>();
        foreach (string level in sorted)
        {
            CheckText(level);
            code.Add(level, code.Count);
        }
        int[] codes = values.Select(v => v == null ? -1
            : code.TryGetValue(v, out int at) ? at
            : throw new ArgumentException($"\"{v}\" is not a level of the factor \"{name}\"")).ToArray();
        Add(new Column(name, null, codes, sorted), codes.Length);
    }

    /// <summary>The names of the columns.</summary>
    /// <returns>The names, in order.</returns>
    public IEnumerator<string> GetEnumerator() => Names.GetEnumerator();

    IEnumerator IEnumerable.GetEnumerator() => GetEnumerator();

    /// <summary>The size and the names of the columns.</summary>
    /// <returns>A short description.</returns>
    public override string ToString() => $"BartData[{Rows} rows, columns {string.Join(", ", Names)}]";

    internal int IndexOf(string name)
    {
        int at = columns.FindIndex(c => c.Name == name);
        return at >= 0 ? at : throw new ArgumentException($"the data have no column \"{name}\"");
    }

    internal int NumColumns => columns.Count;

    /// <summary>Makes the engine's table for the time of a call.</summary>
    internal unsafe void Use(Action<Native.TableHandle> use)
    {
        if (columns.Count == 0)
        {
            throw new ArgumentException("the data are empty");
        }
        using (var table = new Native.TableHandle(Rows))
        {
            foreach (Column c in columns)
            {
                if (c.Numbers != null)
                {
                    Native.Check(Native.bart_table_add_numbers(table, c.Name, (double*)Marshal.UnsafeAddrOfPinnedArrayElement(c.Numbers, 0)));
                    continue;
                }
                nint[] levels = new nint[c.Levels.Length + 1]; // never empty, so that there is an address
                try
                {
                    for (int l = 0; l < c.Levels.Length; l++)
                    {
                        levels[l] = Marshal.StringToCoTaskMemUTF8(c.Levels[l]);
                    }
                    fixed (int* codes = c.Codes)
                    fixed (nint* texts = levels)
                    {
                        Native.Check(Native.bart_table_add_factor(table, c.Name, codes, (byte**)texts, c.Levels.Length));
                    }
                }
                finally
                {
                    Array.ForEach(levels, Marshal.FreeCoTaskMem);
                }
            }
            use(table);
        }
        GC.KeepAlive(this); // the engine reads the numbers until here
    }

    private void Add(Column column, int rows)
    {
        CheckText(column.Name);
        if (rows == 0)
        {
            throw new ArgumentException("the data are empty");
        }
        if (columns.Count > 0 && rows != Rows)
        {
            throw new ArgumentException($"column \"{column.Name}\" has {rows} values, the others have {Rows}");
        }
        if (columns.Exists(c => c.Name == column.Name))
        {
            throw new ArgumentException($"there are two columns \"{column.Name}\"");
        }
        columns.Add(column);
        Rows = rows;
    }

    private static void CheckText(string text)
    {
        ArgumentNullException.ThrowIfNull(text);
        if (text.Contains('\0'))
        {
            throw new ArgumentException("names and levels must not contain the character 0");
        }
    }
}
