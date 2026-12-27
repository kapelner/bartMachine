using System.Globalization;
using System.Runtime.CompilerServices;

namespace BartMachine.Tests;

/// <summary>One of the reference models in bindings/reference.</summary>
public sealed class Reference
{
    public static string Root([CallerFilePath] string here = "") =>
        Path.GetFullPath(Path.Combine(Path.GetDirectoryName(here)!, "..", "..", "..", "bindings", "reference"));

    public string Folder { get; }
    public BartData Data { get; }
    public Response Response { get; }
    public BartOptions Options { get; }

    public Reference(string name)
    {
        Folder = Path.Combine(Root(), name);
        Data = new BartData { { "x1", Column("data.csv", "x1") }, { "x2", Column("data.csv", "x2") }, { "group", Factor("group") } };
        var o = new BartOptions();
        bool classification = false;
        foreach (string line in File.ReadAllLines(Path.Combine(Folder, "options.txt")))
        {
            string[] setting = line.Split('=');
            int value = int.Parse(setting[1], CultureInfo.InvariantCulture);
            o = setting[0] switch
            {
                "num_trees" => o with { NumTrees = value },
                "num_burn_in" => o with { NumBurnIn = value },
                "num_samples" => o with { NumSamples = value },
                "num_chains" => o with { NumChains = value },
                "seed" => o with { Seed = value },
                "sparse" => o with { Sparse = value != 0 },
                "sample_k" => o with { SampleK = value < 0 ? null : value != 0 },
                "use_missing_data" => o with { UseMissingData = value != 0 },
                "missing_indicators" => o with { MissingIndicators = value != 0 },
                "classification" => o,
                _ => throw new InvalidDataException(line),
            };
            classification |= setting[0] == "classification" && value != 0;
        }
        Options = o;
        Response = classification ? Response.Classes(Csv("data.csv")["y"]) : Response.Numeric(Column("data.csv", "y"));
    }

    public BartModel Fit(int numThreads) => Bart.BartMachine(Data, Response, Options, numThreads);

    public string?[] Factor(string name) => Csv("data.csv")[name].Select(v => v.Length == 0 ? null : v).ToArray();

    public string[] Header(string file) => File.ReadLines(Path.Combine(Folder, file)).First().Split(',');

    public Dictionary<string, string[]> Csv(string file)
    {
        string[] lines = File.ReadAllLines(Path.Combine(Folder, file));
        string[] names = lines[0].Split(',');
        string[][] rows = lines.Skip(1).Select(l => l.Split(',')).ToArray();
        Assert.All(rows, r => Assert.Equal(names.Length, r.Length));
        return names.Select((name, j) => (name, rows.Select(r => r[j]).ToArray())).ToDictionary(c => c.name, c => c.Item2);
    }

    public double[] Column(string file, string name) =>
        Csv(file)[name].Select(v => v.Length == 0 ? double.NaN : double.Parse(v, CultureInfo.InvariantCulture)).ToArray();
}
