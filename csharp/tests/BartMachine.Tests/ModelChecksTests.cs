using System.Globalization;

namespace BartMachine.Tests;

/// <summary>The checks of fitted models against bindings/reference/diagnostics (make_diagnostics_reference.R): every number and text of R's equal, NaN equal to NaN.
/// cpp_tests/test_model_checks.py makes the same calls of the C interface.</summary>
public class ModelChecksTests
{
    private static readonly string Folder = Path.Combine(Reference.Root(), "diagnostics");
    private static readonly string[] Levels = ["low", "mid", "high"];
    /// <summary>The labels of the models of classes without an order: the package sorts them by their bytes, which gives R's order of the levels.</summary>
    private static readonly string[] SortedLevels = ["Low", "Mid", "high"];
    private static readonly BartOptions Options = new() { NumTrees = 10, NumBurnIn = 50, NumSamples = 100, NumChains = 1, Seed = 11 };
    private static readonly Dictionary<string, double[]> Want = ReadNumbers();
    private static readonly Dictionary<string, string[]> Texts = ReadTexts();
    private static readonly Dictionary<string, string[]> Columns = ReadColumns();
    private static readonly double[] X1 = Column("x1"), X2 = Column("x2"), Y = Column("y"), Time = Column("time"), Treatment = Column("treatment");
    private static readonly int N = Y.Length;
    private static readonly int[] Event = Array.ConvertAll(Column("event"), v => (int)v);
    private static readonly double[] Counts = Array.ConvertAll(Column("y_hurdle"), v => Math.Round(3 * v));
    private static readonly double[] Upper = Time.Select((t, i) => Event[i] == 1 ? t : double.PositiveInfinity).ToArray();
    private static readonly string[] Level = Array.ConvertAll(Y, v => v <= 0.8 ? "low" : v <= 1.6 ? "mid" : "high");
    private static readonly int[] FoldsVec = Enumerable.Range(0, N).Select(i => new[] { 7, 2, 9, 2 }[i % 4]).ToArray();
    private static readonly double[] MissingX1 = X1.Select((v, i) => i % 10 == 2 && i < 73 ? double.NaN : v).ToArray();
    private static readonly string?[] MissingG = Columns["g"].Select((v, i) => i % 20 == 4 && i < 65 ? null : v).ToArray();
    private static readonly BartData Data = Table(X1, X2, Columns["g"]), Incomplete = Table(MissingX1, X2, MissingG);
    private static readonly double[] Given = Array.ConvertAll(X1, v => 0.3 + 0.4 * v);
    private static readonly Dictionary<string, Lazy<ISavedModel>> Models = MakeModels();

    private static Dictionary<string, double[]> ReadNumbers() =>
        (from part in new[] { "calibration", "causal", "density", "extrapolation", "predictive", "regions", "survival" }
         from file in new[] { part, "more_" + part }
         from pair in NodesTests.NumbersOf(Path.Combine(Folder, file + ".txt"))
         select (part + "/" + pair.Key, pair.Value)).ToDictionary(p => p.Item1, p => p.Value);

    private static Dictionary<string, string[]> ReadTexts()
    {
        var texts = new Dictionary<string, string[]>();
        foreach (string file in new[] { "texts", "more_texts", "printed" })
        {
            string name = "";
            foreach (string line in File.ReadAllLines(Path.Combine(Folder, file + ".txt")))
            {
                if (line.StartsWith("== ", StringComparison.Ordinal))
                {
                    name = (file == "printed" ? "print/" : "") + line[3..];
                    texts[name] = [];
                }
                else
                {
                    texts[name] = [.. texts[name], line];
                }
            }
        }
        return texts;
    }

    private static Dictionary<string, string[]> ReadColumns()
    {
        string[][] rows = File.ReadAllLines(Path.Combine(Reference.Root(), "wrappers", "data.csv")).Select(l => l.Split(',')).ToArray();
        return rows[0].Select((name, j) => (name, rows.Skip(1).Select(r => r[j]).ToArray())).ToDictionary(c => c.name, c => c.Item2);
    }

    private static double[] Column(string name) => Array.ConvertAll(Columns[name], v => double.Parse(v, CultureInfo.InvariantCulture));

    private static BartData Table(double[] x1, double[] x2, IEnumerable<string?> g)
    {
        var data = new BartData { { "x1", x1 }, { "x2", x2 } };
        data.Add("g", g, ["a", "b", "c"]);
        return data;
    }

    private static double[] PlusOne(double[] v) => Array.ConvertAll(v, a => 1 + a);

    private static string[] Sorted(string[] levels) => Array.ConvertAll(levels, v => SortedLevels[Array.IndexOf(Levels, v)]);

    private static T[] Reversed<T>(T[] v) => Enumerable.Reverse(v).ToArray();

    private static Dictionary<string, Lazy<ISavedModel>> MakeModels()
    {
        Response events = Response.Classes(Columns["event"]), classes = Response.Classes(Sorted(Level));
        BartOptions log = Options with { ResponseTransform = ResponseTransform.Log };
        ExtendedModel Extended(Response y, ExtendedOptions parts, BartOptions? o = null) => Bart.BartMachineExtended(Data, y, o ?? Options, parts, 2);
        MulticlassModel Multiclass(MulticlassOptions o) => Bart.BartMachineMulticlass(Data, classes, Options, o, 2);
        var make = new Dictionary<string, Func<ISavedModel>>
        {
            ["regression"] = () => Bart.BartMachine(Data, Y, Options, 2),
            ["class"] = () => Bart.BartMachine(Data, events, Options, 2),
            ["incomplete"] = () => Bart.BartMachine(Incomplete, Y, Options with { UseMissingData = true, MissingIndicators = true }, 2),
            ["settings"] = () => Bart.BartMachine(Data, Y, Options with { VarianceEstimate = VarianceEstimate.Variance, NumTrees = 5, NumChains = 2 }, 2),
            ["heteroskedastic"] = () => Extended(Y, new ExtendedOptions { Heteroskedastic = true, NumVarianceTrees = 5 }),
            ["nonparametric"] = () => Extended(Y, new ExtendedOptions(), Options with { NonparametricErrors = true }),
            ["log"] = () => Extended(Time, new ExtendedOptions(), log),
            ["mixed"] = () => Extended(Y, new ExtendedOptions { LinearCovariates = ["x2"], RandomIntercepts = "g" }),
            ["censored"] = () => Extended(Time, new ExtendedOptions { YUpper = Upper }),
            ["quantile"] = () => Extended(Y, new ExtendedOptions(), Options with { Quantile = 0.3 }),
            ["class_parts"] = () => Extended(events, new ExtendedOptions { LinearCovariates = ["x2"], RandomIntercepts = "g" }),
            ["log_parts"] = () => Extended(Time, new ExtendedOptions { LinearCovariates = ["x2"], Heteroskedastic = true, NumVarianceTrees = 5 }, log),
            ["ordinal"] = () => Bart.BartMachineOrdinal(Data, Level, Levels, Options, numThreads: 2),
            ["ordinal_parts"] = () => Bart.BartMachineOrdinal(Data, Level, Levels, Options, new ExtendedOptions { LinearCovariates = ["x2"] }, 2),
            ["multiclass"] = () => Multiclass(new MulticlassOptions { MulticlassMethod = MulticlassMethod.ProbitIndependent }),
            ["sequential"] = () => Multiclass(new MulticlassOptions { MulticlassMethod = MulticlassMethod.Sequential }),
            ["probit"] = () => Multiclass(new MulticlassOptions { MulticlassMethod = MulticlassMethod.Probit, NumMc = 50 }),
            ["logit"] = () => Multiclass(new MulticlassOptions { MulticlassMethod = MulticlassMethod.Logit }),
            ["poisson"] = () => Bart.BartMachineCount(Data, Counts, Options, numThreads: 2),
            ["negative_binomial"] = () => Bart.BartMachineCount(Data, Counts, Options, new WrapperOptions { Family = CountFamily.NegativeBinomial, Exposure = PlusOne(X1) }, 2),
            ["hurdle"] = () => Bart.BartMachineHurdle(Data, Column("y_hurdle"), Options, numThreads: 2),
            ["discrete"] = () => Bart.BartMachineSurvival(Data, Time, Event, Options, numThreads: 2),
            ["effect"] = () => Causal(Y, new WrapperOptions()),
        };
        return make.ToDictionary(p => p.Key, p => new Lazy<ISavedModel>(p.Value));
    }

    private static WrapperModel Causal(double[] y, WrapperOptions o) => Bart.BartMachineCausal(Data, Treatment, y, Options, o, 2);

    private static ISavedModel Model(string name) => Models[name].Value;

    private static readonly CheckOptions Seeded = new() { Seed = 3, Plot = false };

    private static void Same(string name, params double[] values)
    {
        Assert.True(Want.ContainsKey(name), name);
        Assert.Equal(Want[name], values);
    }

    private static double[] Doubles(int[] values) => Array.ConvertAll(values, v => (double)v);

    private static double[] Flat(double[,] m) => (from j in Enumerable.Range(0, m.GetLength(1)) from i in Enumerable.Range(0, m.GetLength(0)) select m[i, j]).ToArray();

    /// <summary>Pairs of the name in the reference file and the column.</summary>
    private static void SameColumns(string name, CheckTable table, params (string To, string Of)[] columns)
    {
        foreach ((string to, string of) in columns)
        {
            Same($"{name}.{to}", table.Numbers(of));
        }
    }

    private static void SameColumns(string name, CheckTable table, params string[] columns) => SameColumns(name, table, Array.ConvertAll(columns, c => (c, c)));

    private static void SamePrint(string name, string text)
    {
        Assert.EndsWith("\n", text);
        Assert.Equal(Texts["print/" + name], text[..^1].Split('\n'));
    }

    private static void SamePrintIfThere(string name, string text)
    {
        if (Texts.ContainsKey("print/" + name))
        {
            SamePrint(name, text);
        }
    }

    /// <summary>The checks of new data that R's reference has: the training rows, with the responses in reverse.</summary>
    private static CheckOptions WithNewData(CheckOptions o, string model) => model switch
    {
        "class" or "class_parts" => o with { NewData = Data, NewY = Reversed(Columns["event"]) },
        "ordinal" => o with { NewData = Data, NewY = Reversed(Level) },
        "multiclass" => o with { NewData = Data, NewY = Reversed(Sorted(Level)) },
        "poisson" or "negative_binomial" => o with { NewData = Data, NewY = Reversed(Counts), NewExposure = PlusOne(X2) },
        "hurdle" => o with { NewData = Data, NewY = Reversed(Column("y_hurdle")) },
        "log" or "log_parts" => o with { NewData = Data, NewY = Reversed(Time) },
        "censored" => o with { NewData = Data, NewY = Reversed(Time), NewYUpper = Reversed(Upper) },
        _ => o with { NewData = model == "incomplete" ? Incomplete : Data, NewY = Reversed(Y) },
    };

    private static void SameCalibration(string name, ModelCheck c)
    {
        string at = "calibration/" + name;
        Assert.Equal("check_calibration", c.Check);
        SameColumns(at, c.Table!, "statistic", "df", "p_value");
        Assert.All(c.Table!.Numbers("n"), v => Assert.Equal(N, v));
        if (Want.ContainsKey(at + ".folds"))
        {
            Same(at + ".folds", Doubles(c.Folds!));
        }
        else
        {
            Assert.Null(c.Folds);
        }
        if (c.Pit != null)
        {
            Assert.Equal(["table", "histogram", "coverage", "coverage_by_prediction"], c.TableNames);
            Assert.Equal(["location", "spread", "skewness", "omnibus", "coverage"], c.Table.Texts("test"));
            Same(at + ".pit", c.Pit);
            SameColumns(at, c.Histogram!, "density");
            int bins = c.Histogram!.Rows;
            Assert.Equal(Enumerable.Range(0, bins).Select(b => (double)b / bins), c.Histogram.Numbers("from"));
            Assert.Equal(Enumerable.Range(1, bins).Select(b => (double)b / bins), c.Histogram.Numbers("to"));
            foreach (string end in new[] { "lower", "upper" })
            {
                Same($"{at}.density_{end}", c.Histogram.Numbers(end).Distinct().ToArray());
            }
            foreach (string column in new[] { "from", "to", "n", "coverage", "lower", "upper" })
            {
                Same($"{at}.group_{column}", c.CoverageByPrediction!.Numbers(column));
            }
            foreach ((string to, string of) in new[] { ("coverage", "coverage"), ("coverage_lower", "lower"), ("coverage_upper", "upper") })
            {
                double[] v = c.Coverage!.Numbers(of);
                Same($"{at}.{to}", Array.ConvertAll(new[] { 9, 24, 49, 74, 89, 94, 98 }, i => v[i]));
            }
            Assert.Equal(99, c.Coverage!.Rows);
            Assert.Null(c.Bins);
            return;
        }
        Assert.Equal(name.StartsWith("class", StringComparison.Ordinal) ? ["1", "0"] : name.StartsWith("ordinal", StringComparison.Ordinal) ? Levels : SortedLevels, c.Levels);
        Assert.Equal(2 * c.CalibrationError!.Length, c.Table.Texts("level").Length);
        Same(at + ".bin_level", Array.ConvertAll(c.Bins!.Texts("level"), l => (double)c.Levels!.ToList().IndexOf(l)));
        SameColumns(at, c.Bins, "predicted", "observed", "lower", "upper");
        SameColumns(at, c.Bins, ("bin_n", "n"));
        Same(at + ".calibration_error", c.CalibrationError);
        Same(at + ".p_hat", Flat(c.PHat!));
        Assert.Null(c.Coverage);
    }

    private static void SameDensity(string name, ModelCheck c)
    {
        SameColumns("density/" + name, c.Table!, "log_density", "se", "mean");
        Same($"density/{name}.pointwise", c.Pointwise!);
    }

    [Fact]
    public void CalibrationAndDensityAreRs()
    {
        const string end = ".pointwise";
        string[] names = Want.Keys.Where(k => k.StartsWith("density/", StringComparison.Ordinal) && k.EndsWith(end, StringComparison.Ordinal))
            .Select(k => k["density/".Length..^end.Length]).Except(["soft", "settings"]).ToArray(); // no language has soft splits
        Assert.True(names.Length >= 15);
        foreach (string name in names)
        {
            bool ofNew = name.EndsWith("_new", StringComparison.Ordinal);
            string model = ofNew ? name[..^4] : name;
            BartData? training = ofNew ? null : model == "incomplete" ? Incomplete : Data; // new data need no training data
            CheckOptions Made(CheckOptions o) => ofNew ? WithNewData(o, model) : o with { KFolds = 3 };
            using ModelCheck c = Model(model).CheckCalibration(training, Made(Seeded with { NumBins = 5 }), 2);
            SameCalibration(name, c);
            SamePrintIfThere("calibration." + name, c.ToString().Replace("Low", "low", StringComparison.Ordinal).Replace("Mid", "mid", StringComparison.Ordinal));
            using ModelCheck d = Model(model).LogPredictiveDensity(training, Made(new CheckOptions { Seed = 3 }), 2);
            SameDensity(name, d);
            Assert.Null(d.Figure);
            SamePrintIfThere("density." + name, d.ToString());
        }
        SameDensity("settings", Model("settings").LogPredictiveDensity(Data, new CheckOptions { Seed = 3, KFolds = double.PositiveInfinity }, 2));
        SameCalibration("given_folds", Model("regression").CheckCalibration(Data, Seeded with { NumBins = 5, FoldsVec = FoldsVec }, 2));
        SameCalibration("given_groups", Model("regression").CheckCalibration(Data, Seeded with { KFolds = 3, NumBins = 5, NumGroups = 3, CoverageLevel = 0.8 }, 2));
    }

    private static void SamePredictive(string name, ModelCheck c)
    {
        SameColumns("predictive/" + name, c.Table!, "observed", "mean", "lower", "upper", "p_value");
        Same($"predictive/{name}.replicated", Flat(c.Replicated!));
    }

    [Fact]
    public void ThePosteriorPredictiveChecksAreRs()
    {
        string[] all = ["mean", "variance", "skewness", "min", "max", "share_zeros"];
        foreach (string name in new[] { "regression", "heteroskedastic", "nonparametric", "log", "mixed", "poisson", "negative_binomial", "hurdle" })
        {
            foreach (string how in new[] { "in_sample", "out_of_fold" })
            {
                ModelCheck c = Model(name).CheckPosteriorPredictive(Data,
                    Seeded with { Statistics = ["mean", "variance", "skewness", "min", "max", "share_zeros"], Predictions = how, KFolds = 3, NumDraws = 40 }, 2);
                SamePredictive(name + (how == "in_sample" ? "" : "_folds"), c);
                Assert.Equal(all, c.Table!.Texts("statistic"));
                Assert.All(c.Table.Numbers("num_draws"), v => Assert.Equal(40, v));
            }
        }
        foreach ((string name, string model) in new[] { ("log_parts", "log_parts"), ("poisson_default", "poisson") })
        {
            ModelCheck c = Model(model).CheckPosteriorPredictive(Data, Seeded, 2);
            SamePredictive(name, c);
            Assert.Equal(Texts["predictive." + name], c.Table!.Texts("statistic"));
            SamePrintIfThere("predictive." + name, c.ToString());
        }
    }

    [Fact]
    public void YourOwnStatistics()
    {
        double SumOfSquares(double[] v)
        {
            double sum = 0;
            for (int i = 0; i < v.Length; i++)
            {
                sum += v[i] * v[i];
                v[i] = -1; // the array is the function's own
            }
            return sum;
        }
        ModelCheck c = Model("poisson").CheckPosteriorPredictive(Data, Seeded with
        {
            NumDraws = 40, ConfLevel = 0.8,
            Statistics = [new Statistic("above", v => v.Count(a => a > 2) / (double)v.Length), "max", new Statistic(null, SumOfSquares), new Statistic("max", "min"), "max"],
        }, 2);
        SamePredictive("functions", c);
        Assert.Equal(Texts["predictive.functions"], c.Table!.Texts("statistic"));
        SamePrint("predictive.functions", c.ToString());
        Refused("not defined for the data or for a simulated set: above.",
            () => Model("poisson").CheckPosteriorPredictive(Data, Seeded with { Statistics = [new Statistic("above", _ => double.NaN)] }, 2));
        Assert.Equal("mine", Assert.Throws<InvalidOperationException>(() => Model("poisson").CheckPosteriorPredictive(Data,
            Seeded with { Statistics = [new Statistic("above", new Func<double[], double>(_ => throw new InvalidOperationException("mine")))] }, 2)).Message);
    }

    private static readonly CheckOptions NewSurvival = Seeded with { NewData = Data, NewTime = Reversed(Time), NewEvent = Reversed(Event) };

    private static void SameSurvival(string name, ModelCheck c)
    {
        string at = "survival/" + name;
        SameColumns(at, c.Summary!, "estimate", "lower", "upper");
        SameColumns(at, c.RiskGroups!, "n", "observed", "expected", "statistic", "p_value");
        SameColumns(at, c.Brier!, "time", "brier", "brier_km", "scaled_brier");
        SameColumns(at, c.Curves!, ("predicted", "predicted"), ("km", "observed"), ("km_lower", "lower"), ("km_upper", "upper"), ("at_risk", "at_risk"));
        Assert.Equal((N, c.Brier!.Rows), (c.Survival!.GetLength(0), c.Survival.GetLength(1)));
        SamePrintIfThere("survival." + name, c.ToString());
        SamePrintIfThere($"survival.{name}.digits5", c.Text(5));
    }

    [Fact]
    public void TheSurvivalChecksAreRs()
    {
        ISavedModel discrete = Model("discrete"), ofTime = Model("censored");
        double[] logTime = Want["survival/aft.response"]; // log() of another platform can differ by a last bit
        using WrapperModel grid = Bart.BartMachineSurvival(Data, Time, Event, Options, new WrapperOptions { NumTimePoints = 8 }, 2);
        using ExtendedModel aft = Bart.BartMachineExtended(Data, logTime, Options,
            new ExtendedOptions { YUpper = logTime.Select((t, i) => Event[i] == 1 ? t : double.PositiveInfinity).ToArray() }, 2);
        CheckOptions folds = Seeded with { KFolds = 3 };
        SameSurvival("discrete", discrete.CheckSurvivalPredictions(Data, folds, 2));
        ModelCheck c = grid.CheckSurvivalPredictions(Data, folds with { Times = [0.5, 1, 2] }, 2);
        SameSurvival("grid", c);
        Same("survival/grid.survival", Flat(c.Survival!));
        SameSurvival("aft", aft.CheckSurvivalPredictions(Data, folds, 2));
        SameSurvival("aft_new", aft.CheckSurvivalPredictions(null, NewSurvival, 2));
        SameSurvival("new", discrete.CheckSurvivalPredictions(null, NewSurvival with { NumGroups = 2 }, 2));
        SameSurvival("time", ofTime.CheckSurvivalPredictions(Data, folds with { LogScale = false }, 2));
        SameSurvival("time_new", ofTime.CheckSurvivalPredictions(null, NewSurvival with { LogScale = false, Times = [0.5, 1], NumGroups = 1 }, 2));
        SameSurvival("settings", discrete.CheckSurvivalPredictions(Data, Seeded with { ConfLevel = 0.8, NumGroups = 5, FoldsVec = FoldsVec }, 2));

        Refused("Give new_data, new_time and new_event together.", () => discrete.CheckSurvivalPredictions(Data, Seeded with { NewTime = Time }));
        Refused("There are no events, so there is nothing to compare", () => discrete.CheckSurvivalPredictions(null, NewSurvival with { NewEvent = new int[N] }));
        Refused("new_event must be 1 (or TRUE) for an event",
            () => discrete.CheckSurvivalPredictions(null, NewSurvival with { NewEvent = Enumerable.Repeat(2, N).ToArray() }));
        Refused("needs a model of bart_machine_survival()", () => Model("regression").CheckSurvivalPredictions(Data));
        Refused("check_calibration() does not support survival models: see check_survival_predictions().", () => discrete.CheckCalibration(Data));
    }

    private static void SameCausal(string name, ModelCheck c)
    {
        string at = $"causal/{name}.";
        string[] keys = Want.Keys.Where(k => k.StartsWith(at, StringComparison.Ordinal)).ToArray();
        Assert.Equal(25, keys.Length);
        foreach (string key in keys)
        {
            string[] what = key[at.Length..].Split('.');
            Same(key, what[0] switch
            {
                "propensity" => c.Propensity!,
                "weights" => c.Weights!,
                "overlap" => c.Overlap!.Numbers(what[1]),
                "balance" => c.Balance!.Numbers(what[1]),
                "sensitivity" => c.Sensitivity!.Numbers(what[1]),
                _ => c.Benchmarks!.Numbers(what[1]),
            });
        }
        Assert.NotEmpty(c.Title!);
        SamePrintIfThere("causal." + name, c.ToString());
        SamePrintIfThere($"causal.{name}.digits5", c.Text(5));
    }

    [Fact]
    public void TheCausalChecksAreRs()
    {
        ISavedModel effect = Model("effect");
        CheckOptions folds = Seeded with { KFolds = 3 };
        SameCausal("folds", effect.CheckCausalAssumptions(Data, folds, 2));
        SameCausal("model", effect.CheckCausalAssumptions(Data, Seeded with { Propensity = "model", Estimand = "ATT" }, 2));
        SameCausal("given", effect.CheckCausalAssumptions(Data, Seeded with { Propensity = Given, Estimand = "ATC" }, 2));
        using WrapperModel binary = Causal(Column("event"), new WrapperOptions { Binary = true });
        using WrapperModel scores = Causal(Y, new WrapperOptions { PropensityScores = Given, Propensity = Propensity.Given });
        using WrapperModel none = Causal(Y, new WrapperOptions { Propensity = Propensity.None, ConfLevel = 0.9 });
        using BcfModel bcf = Bart.BartMachineBcf(Data, Treatment, Y, BcfModel.DefaultOptions with { NumTrees = 10, NumBurnIn = 50, NumSamples = 100, NumChains = 1, Seed = 11 },
            new BcfOptions { NumEffectTrees = 5 }, 2);
        SameCausal("binary", binary.CheckCausalAssumptions(Data, folds, 2));
        SameCausal("scores", scores.CheckCausalAssumptions(Data, folds, 2));
        SameCausal("none", none.CheckCausalAssumptions(Data, folds, 2));
        SameCausal("bcf", bcf.CheckCausalAssumptions(Data, folds, 2));
        Refused("propensity = FALSE", () => none.CheckCausalAssumptions(Data, Seeded with { Propensity = "model" }));
        Refused("this object has the class \"bartMachineBCF\"", () => bcf.CheckCalibration(Data));
        Refused("above 0 and below 1", () => effect.CheckCausalAssumptions(Data, Seeded with { Propensity = new double[N] }));
        Refused("a score, not missing, for each of the 80 training rows", () => effect.CheckCausalAssumptions(Data, Seeded with { Propensity = new[] { 0.5 } }));
        Refused("this object has the class \"bartMachineCount\"", () => Model("poisson").CheckCausalAssumptions(Data));
        Refused("Estimand must be \"ATE\" or \"ATT\" or \"ATC\", not \"ate\"", () => effect.CheckCausalAssumptions(Data, Seeded with { Estimand = "ate" }));
        Refused("Propensity must be \"model\"", () => effect.CheckCausalAssumptions(Data, Seeded with { Propensity = "none" }));
    }

    private static readonly CheckOptions OfRegions = Seeded with { NumSignFlips = 39, KFolds = 3 };

    private static void SameRegions(string name, ModelCheck c)
    {
        string at = "regions/" + name;
        SameColumns(at, c.Table!, "n", "mean_error", "lower", "upper", "statistic", "p_value", "share_of_mse");
        Same(at + ".errors", c.Errors!);
        Same(at + ".region_of_record", Doubles(c.RegionOfRecord!));
        Assert.Equal(Texts["regions." + name], c.Table!.Texts("region"));
        SamePrintIfThere("regions." + name, c.ToString());
    }

    [Fact]
    public void TheErrorRegionsAreRs()
    {
        foreach (string name in new[] { "regression", "class", "poisson", "hurdle", "mixed", "incomplete" })
        {
            SameRegions(name, Model(name).CheckSystematicErrorRegions(name == "incomplete" ? Incomplete : Data, OfRegions, 2));
        }
        ISavedModel regression = Model("regression");
        SameRegions("deep", regression.CheckSystematicErrorRegions(Data, OfRegions with { NewData = Data, NewY = Reversed(Y), MaxDepth = 3, MinSize = 5 }, 2));
        var elsewhere = new BartData { { "time", Time }, { "end_time", Column("end_time") } };
        SameRegions("elsewhere", regression.CheckSystematicErrorRegions(Data, OfRegions with { SearchIn = elsewhere }, 2));
        foreach (string name in new[] { "negative_binomial", "hurdle", "class", "censored" })
        {
            SameRegions(name + "_new", Model(name).CheckSystematicErrorRegions(null, WithNewData(OfRegions, name) with { NewYUpper = null }, 2));
        }
        Refused("binary classification models, not for ordinal ones, which have an error per level.", () => Model("ordinal").CheckSystematicErrorRegions(Data));
        Refused("does not support censored responses, whose errors are not known", () => Model("censored").CheckSystematicErrorRegions(Data));
        var small = new BartData { { "a", new double[5] } };
        Refused("search_in must have a row for each of the 80 records; it has 5.", () => regression.CheckSystematicErrorRegions(Data, Seeded with { SearchIn = small }));
    }

    [Fact]
    public void TheExtrapolationsAreRs()
    {
        BartData far = Table([-1.0, 0.2, 0.5, 3.0, 0.7], [0.5, 0.5, 9.0, -9.0, 0.1], Columns["g"][..5]), first = Table(MissingX1[..5], X2[..5], MissingG[..5]);
        foreach (string name in new[] { "regression", "multiclass", "mixed", "heteroskedastic", "class_parts", "ordinal", "quantile", "incomplete" })
        {
            bool missing = name == "incomplete";
            ModelCheck c = Model(name).CheckExtrapolation(missing ? Incomplete : Data, missing ? first : far, false, 2);
            string at = "extrapolation/" + name;
            SameColumns(at, c.Table!, "dissimilarity", "flagged");
            Same(at + ".nearest", PlusOne(c.Table!.Numbers("nearest"))); // from 0 here, from 1 in R
            Same(at + ".threshold", c.Threshold!.Value);
            Same(at + ".training", c.Training!);
            Same(at + ".weights", c.Weights!);
            Assert.Equal(c.Weights!.Length, c.Features!.Count);
            Assert.Equal(Texts["extrapolation." + name], c.Table.Texts("outside"));
            Assert.Equal(c.Table.Numbers("flagged"), c.Table.Truths("flagged").Select(t => t is bool b ? (b ? 1.0 : 0.0) : double.NaN));
            SamePrintIfThere("extrapolation." + name, c.ToString());
        }
        Refused("for models of bartMachine()", () => Model("poisson").CheckExtrapolation(Data, Data));
        Refused("new_data", () => Model("regression").CheckExtrapolation(Data, null));
    }

    private static void Refused(string words, Action call) => Assert.Contains(words, Assert.ThrowsAny<ArgumentException>(call).Message, StringComparison.Ordinal);

    [Fact]
    public void ALoadedModelChecksNewDataOnly()
    {
        const string main = "needs the training data, which an imported model does not have (see bart_machine_import): rebuild the model.";
        const string other = "needs the training data, which a model loaded from a file does not have: rebuild the model.";
        ISavedModel Loaded(string name) => Bart.FromBytes(Model(name).ToBytes());
        foreach (string name in new[] { "regression", "mixed", "class", "ordinal", "poisson", "hurdle" })
        {
            using ISavedModel loaded = Loaded(name);
            Refused("check_calibration() " + (loaded is WrapperModel ? other : main), () => loaded.CheckCalibration(Data));
            if (Want.ContainsKey($"calibration/{name}_new.statistic"))
            {
                SameCalibration(name + "_new", loaded.CheckCalibration(null, WithNewData(Seeded with { NumBins = 5 }, name), 2));
            }
        }
        using ISavedModel discrete = Loaded("discrete"), effect = Loaded("effect"), poisson = Loaded("poisson"), regression = Loaded("regression"), hurdle = Loaded("hurdle");
        Refused("check_survival_predictions() " + other, () => discrete.CheckSurvivalPredictions(Data));
        SameSurvival("new", discrete.CheckSurvivalPredictions(null, NewSurvival with { NumGroups = 2 }, 2));
        Refused("check_causal_assumptions() " + other, () => effect.CheckCausalAssumptions(Data));
        Refused(other, () => poisson.CheckPosteriorPredictive(Data));
        Refused("check_extrapolation() " + main, () => regression.CheckExtrapolation(Data, Data));
        SameRegions("hurdle_new", hurdle.CheckSystematicErrorRegions(null, WithNewData(OfRegions, "hurdle"), 2));
    }

    [Fact]
    public void TheRefusalsAreRs()
    {
        void Calibration(string words, string model, CheckOptions o) => Refused(words, () => Model(model).CheckCalibration(Data, o, 2));
        CheckOptions back = Seeded with { NewData = Data, NewY = Reversed(Y) };
        Refused("give the table the model was fitted to", () => Model("regression").CheckCalibration(null));
        Calibration("Give new_data and new_y together.", "regression", back with { NewData = null });
        Calibration("new_y must have a value, not missing, for each row of new_data.", "regression", back with { NewY = Y[..5] });
        Calibration("new_exposure is for count models.", "regression", back with { NewExposure = [1] });
        Calibration("new_data has rows with missing values", "regression", back with { NewData = Incomplete });
        Calibration("new_y must be positive: the model is one of log(y).", "log", back with { NewY = new double[N] });
        Calibration("new_y must have whole numbers: the model is of counts.", "poisson", back with { NewY = Enumerable.Repeat(0.5, N).ToArray() });
        Calibration("check_calibration() does not support quantile models (this one was built with quantile = 0.3): it models one quantile", "quantile", Seeded);
        Calibration("k_folds must be at least 2 and at most the number of rows (Inf for leave-one-out).", "regression", Seeded with { KFolds = 81 });
        Calibration("k_folds must be at least 2", "regression", Seeded with { KFolds = double.NaN });
        Calibration("folds_vec must have at least two folds.", "regression", Seeded with { FoldsVec = new int[N] });
        Calibration("folds_vec must have the fold of each of the 80 training rows", "regression", Seeded with { FoldsVec = [1, 2] });
        Calibration("conf_level", "regression", Seeded with { ConfLevel = 1 });
        Calibration("num_bins", "regression", Seeded with { NumBins = 1 });
        Refused("for the probabilities of a classification model see check_calibration().", () => Model("class").CheckPosteriorPredictive(Data));
        Refused("check_posterior_predictive() does not support censored responses", () => Model("censored").CheckPosteriorPredictive(Data));
        Refused("statistics must have names of statistics (mean, variance, skewness, min, max, share_zeros)",
            () => Model("regression").CheckPosteriorPredictive(Data, Seeded with { Statistics = ["median"] }));
        // the package's own
        string[] unknown = [.. Level[..3], "highest", .. Level[4..]];
        Calibration("new_y has levels the model was not trained on: highest.", "ordinal", back with { NewY = unknown });
        Calibration("an array of labels", "class", back);
        Calibration("an array of numbers", "regression", back with { NewY = unknown });
        Calibration("CheckCalibration() has no NumDraws", "regression", Seeded with { NumDraws = 2 });
        Refused("LogPredictiveDensity() has no Plot", () => Model("regression").LogPredictiveDensity(Data, Seeded));
        Refused("Predictions must be \"in_sample\" or \"out_of_fold\"", () => Model("regression").CheckPosteriorPredictive(Data, Seeded with { Predictions = "folds" }));
    }

    [Fact]
    public void ACheckCanBeStopped()
    {
        foreach (string name in new[] { "regression", "mixed", "ordinal", "multiclass", "poisson", "hurdle" })
        {
            var shares = new StudiesTests.Shares(0);
            Assert.ThrowsAny<OperationCanceledException>(() => Model(name).CheckCalibration(Data, null, 1, shares, shares.Stop.Token));
        }
        var all = new StudiesTests.Shares();
        Model("regression").LogPredictiveDensity(Data, null, 2, all).Dispose();
        Assert.NotEmpty(all.All);
        Assert.All(all.All, s => Assert.InRange(s, 0, 1));
    }

    [Fact]
    public void TheThreadsDoNotChangeTheResult()
    {
        CheckOptions o = Seeded with { KFolds = 3 };
        ModelCheck one = Model("mixed").CheckCalibration(Data, o, 1), two = Model("mixed").CheckCalibration(Data, o, 2);
        Assert.Equal(one.Pit, two.Pit);
        Assert.Equal(one.Text(15), two.Text(15));
    }

    [Fact]
    public void TheFigures()
    {
        var folds = new CheckOptions { KFolds = 3, Seed = 3 };
        using (ModelCheck c = Model("ordinal").CheckCalibration(Data, folds, 2))
        {
            Assert.Empty(c.Figures);
            using Figure again = Assert.Single(c.Plot());
            Assert.Equal(again.Json(), c.Figure!.Json());
            PlotsTests.Check(c.Figure, "\"layers\"");
        }
        foreach (ModelCheck c in new[] { Model("poisson").CheckPosteriorPredictive(Data), Model("mixed").CheckSystematicErrorRegions(Data, folds, 2), Model("mixed").CheckExtrapolation(Data, Data) })
        {
            PlotsTests.Check(c.Figure!, "\"layers\"");
        }
        ModelCheck survival = Model("discrete").CheckSurvivalPredictions(Data, folds, 2);
        ModelCheck causal = Model("effect").CheckCausalAssumptions(Data, new CheckOptions { Propensity = "model" }, 2);
        Assert.Null(survival.Figure);
        Assert.Equal(["brier", "risk_groups"], survival.Figures.Keys.Order(StringComparer.Ordinal));
        Assert.Equal(["balance", "overlap", "sensitivity"], causal.Figures.Keys.Order(StringComparer.Ordinal));
        Figure[] several = [.. survival.Figures.Values, .. causal.Figures.Values];
        Assert.Equal(5, several.Select(f => f.Json()).Distinct().Count());
        Assert.All(several, f => PlotsTests.Check(f, "\"layers\""));

        ModelCheck without = Model("effect").CheckCausalAssumptions(Data, new CheckOptions { Propensity = "model", Plot = false }, 2);
        Assert.Empty(without.Figures);
        Assert.Equal(3, without.Plot().Count);
        without.Dispose();
        without.Dispose();
        Assert.Throws<ObjectDisposedException>(() => without.Plot());
        Assert.Throws<ObjectDisposedException>(() => without.Text());
        Assert.Equal("ModelCheck[check_causal_assumptions, closed]", without.ToString());
        Assert.Equal(N, without.Propensity!.Length);
        Assert.Throws<KeyNotFoundException>(() => without.Overlap!.Numbers("x"));
        Assert.Throws<InvalidOperationException>(() => without.Overlap!.Numbers("arm"));
        Assert.Throws<InvalidOperationException>(() => without.Overlap!.Texts("n"));
        using ISavedModel closed = Bart.FromBytes(Model("regression").ToBytes());
        closed.Dispose();
        Assert.Throws<ObjectDisposedException>(() => closed.CheckCalibration(Data));
    }
}
