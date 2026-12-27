using System.Globalization;
using BartMachine;

string reference = args[0];
string[] rows = File.ReadAllLines(Path.Combine(reference, "data.csv")).Skip(1).ToArray();
double Num(string v) => v.Length == 0 ? double.NaN : double.Parse(v, CultureInfo.InvariantCulture);
var x = new BartData
{
    { "x1", rows.Select(r => Num(r.Split(',')[0])).ToArray() },
    { "x2", rows.Select(r => Num(r.Split(',')[1])).ToArray() },
    { "group", rows.Select(r => r.Split(',')[2] is { Length: > 0 } g ? g : null).ToArray() },
};
double[] expected = File.ReadAllLines(Path.Combine(reference, "predictions.csv")).Skip(1)
    .Select(l => double.Parse(l.Split(',')[0], CultureInfo.InvariantCulture)).ToArray();
using var model = (BartModel)Bart.BartMachineLoad(Path.Combine(reference, "model.bart"));
bool equal = model.Predict(x).SequenceEqual(expected);
Console.WriteLine($"engine {Bart.EngineVersion}, {rows.Length} rows, equal to predictions.csv: {equal}");
return equal ? 0 : 1;
