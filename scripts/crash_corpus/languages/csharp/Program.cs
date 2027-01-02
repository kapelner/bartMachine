// The crash corpus in C#: runs the cases and writes what the package makes of them (../README.md has the format).
//   Runner CORPUS_DIR RESULTS_FILE [FIRST_CASE]
using System.Security.Cryptography;
using System.Text;
using BartMachine;

string corpus = args[0];
int first = args.Length > 2 ? int.Parse(args[2]) : 0;
using var output = new FileStream(args[1], FileMode.Append, FileAccess.Write, FileShare.ReadWrite);
var data = new Dictionary<string, List<Column>>();
ILookup<string, string[]> analyses = Read(Path.Combine(corpus, "analyses.txt")).ToLookup(f => f[0], f => f[1..]);
foreach (Case c in Cases(Read(Path.Combine(corpus, "cases.txt"))))
{
    if (int.Parse(c.Id) < first)
    {
        continue;
    }
    Say("case", c.Id, c.Dataset, c.Model);
    if (!data.TryGetValue(c.Dataset, out List<Column>? x))
    {
        data[c.Dataset] = x = ReadTable(Read(Path.Combine(corpus, "data", c.Dataset + ".txt")), 1);
    }
    List<Column> training = c.Tables["training"];
    using (ISavedModel? m = Attempt("fit", () => Fit(c, Table(x), 2)))
    {
        if (m != null)
        {
            Say("fit", "ok");
            foreach (string what in new[] { "training", "odd" })
            {
                Attempt(what, () => Write(what, Predictions(c, m, Table(c.Tables[what]))));
            }
            if (!c.Arguments.ContainsKey("factor_orders")) // no language can write a model with them
            {
                using (ISavedModel? loaded = Attempt("saved", () => Saved(m, "saved")))
                {
                    if (loaded != null)
                    {
                        Attempt("loaded", () => Write("loaded", Predictions(c, loaded, Table(training))));
                    }
                }
                using ISavedModel? again = Attempt("threads", () => Fit(c, Table(x), 1));
                if (again != null)
                {
                    Attempt("threads", () => Saved(again, "threads"))?.Dispose();
                }
            }
            foreach (string[] f in analyses[c.Id])
            {
                Attempt("fn:" + f[0], () => Write("fn:" + f[0], Analysis(c, (BartModel)m, Table(x), f[0], f[1..])));
            }
            if (x.Count > 1 && Attempt("lacking", () => Predictions(c, m, Table(training.Skip(1)))) != null)
            {
                Say("lacking", "ok");
            }
            if (Attempt("text", () => Summary(m)) != null)
            {
                Say("text", "ok");
            }
        }
    }
    Say("end");
}
Say("finished");

void Say(params string[] fields)
{
    output.Write(Encoding.UTF8.GetBytes(string.Join('\t', fields.Select(f => f.Replace('\t', ' ').Replace('\n', ' ').Replace('\r', ' '))) + "\n"));
    output.Flush(); // a crash must not lose what came before it
}

T? Attempt<T>(string what, Func<T> action) where T : class
{
    try
    {
        return action();
    }
    catch (Exception e) when (e is BartException or ArgumentException and not ArgumentOutOfRangeException) // the package's own errors; a crash ends the process
    {
        Say(what, "refused", e.Message);
    }
    catch (Exception e)
    {
        Say(what, "error", $"{e.GetType().Name}: {e.Message}");
    }
    return null;
}

ISavedModel Saved(ISavedModel m, string what)
{
    string path = Path.GetTempFileName();
    try
    {
        m.BartMachineSave(path);
        Say(what, "sha256", Convert.ToHexString(SHA256.HashData(File.ReadAllBytes(path))).ToLowerInvariant());
        return Bart.BartMachineLoad(path);
    }
    finally
    {
        File.Delete(path);
    }
}

string Write(string what, List<(string, IEnumerable<double>)> results)
{
    foreach ((string name, IEnumerable<double> values) in results)
    {
        Say([what, name, .. values.Select(v => double.IsInfinity(v) ? v > 0 ? "Inf" : "-Inf" : v.ToString("R"))]);
    }
    return "";
}

static string[][] Read(string path) => File.ReadAllText(path).Split('\n', StringSplitOptions.RemoveEmptyEntries).Select(line => line.Split('\t')).ToArray();

static double Number(string v) => v == "Inf" ? double.PositiveInfinity : v == "-Inf" ? double.NegativeInfinity : double.Parse(v);

static T One<T>(string name) where T : struct, Enum => Enum.GetValues<T>().Cast<T?>().FirstOrDefault(e => string.Equals(e.ToString(), name.Replace("_", ""), StringComparison.OrdinalIgnoreCase))
    ?? throw new NotSupportedException("the runner does not know " + name);

static double[] Numbers(IEnumerable<string> v) => v.Select(Number).ToArray();

static int[] Integers(IEnumerable<string> v) => v.Select(int.Parse).ToArray();

// The values that the codes after the levels stand for
static string?[] Labels(string[] f, int k) => f.Skip(3 + k).Select(v => v == "-1" ? null : f[3 + int.Parse(v)]).ToArray();

// The columns from the line at on, until a line that is none
static List<Column> ReadTable(string[][] lines, int at)
{
    var columns = new List<Column>();
    for (; lines[at][0] is "number" or "factor"; at++)
    {
        string[] f = lines[at];
        int k = f[0] == "factor" ? int.Parse(f[2]) : 0;
        columns.Add(f[0] == "number" ? new Column(f[1], Numbers(f[2..]), null, null) : new Column(f[1], null, Labels(f, k), f[3..(3 + k)]));
    }
    return columns;
}

static BartData Table(IEnumerable<Column> columns)
{
    var table = new BartData();
    foreach (Column c in columns)
    {
        if (c.Numbers != null)
        {
            table.Add(c.Name, c.Numbers);
        }
        else
        {
            table.Add(c.Name, c.Values!, c.Levels!);
        }
    }
    return table;
}

static IEnumerable<Case> Cases(string[][] lines)
{
    for (int at = 0; at < lines.Length; at++)
    {
        string[] f = lines[at];
        var c = new Case(f[1], f[2], f[3], f[4]);
        for (f = lines[++at]; f[0] != "end"; f = lines[++at])
        {
            switch (f[0])
            {
                case "training" or "odd":
                    c.Tables[f[0]] = ReadTable(lines, at + 1);
                    at += c.Tables[f[0]].Count;
                    break;
                case "rows":
                    c.Rows = Integers(f[1..]);
                    break;
                case "events" or "groups":
                    int n = int.Parse(f[2]);
                    c.Lists[f[1]] = lines[(at + 1)..(at + 1 + n)].Select(v => v[1..]).ToArray();
                    at += n;
                    break;
                case "classes":
                    int k = int.Parse(f[2]);
                    c.Levels = f[3..(3 + k)];
                    c.Arguments[f[1]] = Labels(f, k)!;
                    break;
                default:
                    c.Arguments[f[1]] = f[2..];
                    break;
            }
        }
        yield return c;
    }
}

static Settings SettingsOf(Case c)
{
    BartOptions o = c.Function == "bart_machine_bcf" ? BcfModel.DefaultOptions : new BartOptions();
    var e = new ExtendedOptions();
    var m = new MulticlassOptions();
    var w = new WrapperOptions();
    var bcf = new BcfOptions();
    var cv = new CvOptions();
    Dictionary<string, string[]> a = c.Arguments;
    foreach ((string name, string[] v) in a)
    {
        bool flag = v[0] == "1";
        switch (name)
        {
            case "y" or "treatment" or "time" or "event" or "end_time" or "q_cvs": break;
            case "num_trees": o = o with { NumTrees = int.Parse(v[0]) }; break;
            case "num_burn_in": o = o with { NumBurnIn = int.Parse(v[0]) }; break;
            case "num_samples": o = o with { NumSamples = int.Parse(v[0]) }; break;
            case "num_chains": o = o with { NumChains = int.Parse(v[0]) }; break;
            case "num_cuts": o = o with { NumCuts = int.Parse(v[0]) }; break;
            case "num_warm_start": o = o with { NumWarmStart = int.Parse(v[0]) }; break;
            case "factor_orders": o = o with { FactorOrders = int.Parse(v[0]) }; break;
            case "thin": o = o with { Thin = int.Parse(v[0]) }; break;
            case "seed": o = o with { Seed = int.Parse(v[0]) }; break;
            case "change_any_node": o = o with { ChangeAnyNode = flag }; break;
            case "dispersed_starts": o = o with { DispersedStarts = flag }; break;
            case "missing_indicators": o = o with { MissingIndicators = flag }; break;
            case "use_missing_data": o = o with { UseMissingData = flag }; break;
            case "sample_k": o = o with { SampleK = flag }; break;
            case "sparse": o = o with { Sparse = flag }; break;
            case "nonparametric_errors": o = o with { NonparametricErrors = flag }; break;
            case "quantile": o = o with { Quantile = Number(v[0]) }; break;
            case "alpha": o = o with { Alpha = Number(v[0]) }; break;
            case "beta": o = o with { Beta = Number(v[0]) }; break;
            case "k": o = o with { K = Number(v[0]) }; break;
            case "q": o = o with { Q = Number(v[0]) }; break;
            case "nu": o = o with { Nu = Number(v[0]) }; break;
            case "mh_prob_steps": o = o with { MhProbSteps = (Number(v[0]), Number(v[1]), Number(v[2])) }; break;
            case "cov_prior_vec": o = o with { CovPriorVec = Numbers(v) }; break;
            case "sig_sq_est": o = o with { SigSqEst = Number(v[0]) }; break;
            case "keep_leaf_y_avg": o = o with { KeepLeafYAvg = flag }; break;
            case "s_sq_y": o = o with { VarianceEstimate = One<VarianceEstimate>(v[0] switch { "mse" => "ols", "mse_df" => "olsdf", "var" => "variance", _ => v[0] }) }; break;
            case "response_transform": o = o with { ResponseTransform = One<ResponseTransform>(v[0]) }; break;
            case "heteroskedastic": e = e with { Heteroskedastic = flag }; break;
            case "linear_covariates": e = e with { LinearCovariates = v }; break;
            case "random_intercepts": e = e with { RandomIntercepts = v[0] }; break;
            case "censored": e = e with { Censored = v.Select(f => f == "1").ToArray() }; break;
            case "ordinal_link": e = e with { OrdinalLink = One<OrdinalLink>(v[0]) }; break;
            case "multiclass_method": m = m with { MulticlassMethod = One<MulticlassMethod>(v[0]) }; break;
            case "family": w = w with { Family = One<CountFamily>(v[0]) }; break;
            case "exposure": w = w with { Exposure = Numbers(v) }; break;
            case "num_variance_trees": e = e with { NumVarianceTrees = int.Parse(v[0]) }; break;
            case "variance_prior_sd": e = e with { VariancePriorSd = Number(v[0]) }; break;
            case "num_time_points": w = w with { NumTimePoints = int.Parse(v[0]) }; break;
            case "prior_sd": w = w with { PriorSd = Number(v[0]) }; break;
            case "conf_level": (w, bcf) = (w with { ConfLevel = Number(v[0]) }, bcf with { ConfLevel = Number(v[0]) }); break;
            case "impute": bcf = bcf with { Impute = flag }; break;
            case "effect_alpha": bcf = bcf with { EffectAlpha = Number(v[0]) }; break;
            case "effect_beta": bcf = bcf with { EffectBeta = Number(v[0]) }; break;
            case "effect_k": bcf = bcf with { EffectK = Number(v[0]) }; break;
            case "num_effect_trees": bcf = bcf with { NumEffectTrees = int.Parse(v[0]) }; break;
            case "num_trees_cvs": cv = cv with { NumTreesCvs = Integers(v) }; break;
            case "k_cvs": cv = cv with { KCvs = Numbers(v) }; break;
            case "nu_cvs": cv = cv with { NuQCvs = [(Number(v[0]), Number(a["q_cvs"][0]))] }; break;
            case "folds_vec": cv = cv with { KFolds = 2, FoldsVec = Integers(v) }; break;
            default: throw new NotSupportedException("the runner does not know the argument " + name);
        }
    }
    if (c.Lists.TryGetValue("interaction_constraints", out string[][]? groups))
    {
        o = o with { InteractionConstraints = groups };
    }
    return new Settings(o, e, m, w, bcf, cv);
}

// Of bart_machine; R predicts the probability of the first level
static Response ResponseOf(Case c) => c.Levels == null ? Response.Numeric(Numbers(c.Arguments["y"])) : Response.Classes(c.Arguments["y"], c.Levels[0]);

static ISavedModel Fit(Case c, BartData x, int threads)
{
    (BartOptions o, ExtendedOptions e, MulticlassOptions m, WrapperOptions w, BcfOptions bcf, CvOptions cv) = SettingsOf(c);
    Dictionary<string, string[]> a = c.Arguments;
    double[] Of(string name) => Numbers(a[name]);
    return c.Function switch
    {
        "bart_machine" => Bart.BartMachine(x, ResponseOf(c), o, threads),
        "bart_machine_cv" => Bart.BartMachineCV(x, Response.Numeric(Of("y")), o, cv, threads).Model,
        "bart_machine_extended" => Bart.BartMachineExtended(x, Response.Numeric(Of("y")), o, e, threads),
        "bart_machine_multiclass" => Bart.BartMachineMulticlass(x, Response.Classes(a["y"]), o, m, threads),
        "bart_machine_ordinal" => Bart.BartMachineOrdinal(x, a["y"], c.Levels!, o, e, threads),
        "bart_machine_count" => Bart.BartMachineCount(x, Of("y"), o, w, threads),
        "bart_machine_hurdle" => Bart.BartMachineHurdle(x, Of("y"), o, w, threads),
        "bart_machine_survival" => Bart.BartMachineSurvival(x, Of("time"), Integers(a["event"]), o, w, threads),
        "bart_machine_competing_risks" => Bart.BartMachineCompetingRisks(x, Of("time"), Integers(a["event"]), o, w, threads),
        "bart_machine_recurrent" => Bart.BartMachineRecurrent(x, c.Histories, Of("end_time"), o, w, threads),
        "bart_machine_causal" => Bart.BartMachineCausal(x, Of("treatment"), Of("y"), o, w, threads),
        "bart_machine_bcf" => Bart.BartMachineBcf(x, Of("treatment"), Of("y"), o, bcf, threads),
        _ => throw new NotSupportedException("the runner does not know " + c.Function),
    };
}

static List<(string, IEnumerable<double>)> Predictions(Case c, ISavedModel model, BartData x)
{
    static List<(string, IEnumerable<double>)> Pick(NamedArrays r, params string[] names) =>
        names.Where(r.ContainsKey).Select(name => (name, (IEnumerable<double>)r[name].Values)).ToList();
    switch (model)
    {
        case BartModel m:
            Intervals ci = m.CalcCredibleIntervals(x);
            List<(string, IEnumerable<double>)> r = [("mean", m.Predict(x)), ("lower", ci.Lower), ("upper", ci.Upper)];
            if (!m.IsClassification)
            {
                Intervals pi = m.CalcPredictionIntervals(x);
                r.AddRange([("prediction_lower", pi.Lower), ("prediction_upper", pi.Upper)]);
            }
            return r;
        case MulticlassModel m: return [("mean", m.Predict(x).Cast<double>())]; // row by row
        case BcfModel m: return Pick(m.BcfEffects(x), "cate_mean", "cate_lower", "cate_upper");
        case ExtendedModel m when c.Function == "bart_machine_ordinal": return [("class_probs", m.Predict(x)["class_probs"].ToMatrix().Cast<double>())];
        case ExtendedModel m: return Pick(m.Predict(x), "mean", "lower", "upper", "prediction_lower", "prediction_upper");
    }
    var wrapper = (WrapperModel)model;
    return c.Function switch
    {
        "bart_machine_causal" => Pick(wrapper.PredictCausal(x), "cate_mean", "mu_0", "mu_1"),
        "bart_machine_count" => Pick(wrapper.PredictCount(x, [1.0]), "mean", "lower", "upper", "pi_lower", "pi_upper", "prob_zero"),
        "bart_machine_hurdle" => Pick(wrapper.PredictHurdle(x), "mean", "lower", "upper", "pi_lower", "pi_upper"),
        "bart_machine_recurrent" => Pick(wrapper.PredictRecurrent(x, c.Rows.Select(i => c.Histories[i]).ToArray(),
            c.Rows.Select(i => Number(c.Arguments["end_time"][i])).ToArray()), "expected_mean"),
        // times x (rows, for every event), column by column: all times of the first row come first
        "bart_machine_survival" => Pick(wrapper.PredictSurvival(x), "survival_mean", "survival_lower", "survival_upper"),
        _ => Pick(wrapper.PredictSurvival(x), "survival_mean", "incidence_mean"),
    };
}

// A matrix column by column
static IEnumerable<double> ByColumn<T>(T[,] v) => Enumerable.Range(0, v.GetLength(1)).SelectMany(j => Enumerable.Range(0, v.GetLength(0)).Select(i => Convert.ToDouble(v[i, j])));

// The results of an analysis function, on one thread as R's: refits of a classification have a chain per thread
static List<(string, IEnumerable<double>)> Analysis(Case c, BartModel m, BartData x, string name, string[] values)
{
    BartOptions o = SettingsOf(c).Options;
    Response y = ResponseOf(c);
    BartData training = Table(c.Tables["training"]);
    static List<(string, IEnumerable<double>)> Some(params (string, IEnumerable<double>?)[] results) => results.Where(r => r.Item2 != null).Select(r => (r.Item1, r.Item2!)).ToList();
    static List<(string, IEnumerable<double>)> Columns(ModelCheck t, string[] names, params (string, IEnumerable<double>?)[] more) =>
        [.. names.Where(t.Table!.Names.Contains).Select(n => (n, (IEnumerable<double>)t.Table.Numbers(n))), .. Some(more)];
    static List<(string, IEnumerable<double>)> Tests(AssumptionChecks t) => [("statistic", t.Tests.Select(v => v.Statistic)), ("p_value", t.Tests.Select(v => v.PValue))];
    static List<(string, IEnumerable<double>)> Permuted(PermutationTestResult t) => [("fit", [t.Fit]), ("permuted_fits", t.PermutedFits), ("p_value", [t.PValue])];
    static IEnumerable<double>? OrNone(double[,]? v) => v == null ? null : ByColumn(v);
    switch (name)
    {
        case "get_var_counts_over_chain": return [("splits", ByColumn(m.GetVarCountsOverChain(CountType.Splits))), ("trees", ByColumn(m.GetVarCountsOverChain(CountType.Trees)))];
        case "get_var_props_over_chain": return [("splits", m.GetVarPropsOverChain(CountType.Splits)), ("trees", m.GetVarPropsOverChain(CountType.Trees))];
        case "get_sigsqs": return [("sigsqs", m.GetSigsqs())];
        case "bart_machine_convergence_diagnostics":
            NamedArrays d = m.BartMachineConvergenceDiagnostics(x, new ConvergenceOptions { NumRows = 5 }, 1).Values;
            return new[] { "rhat", "ess_bulk", "ess_tail", "geweke_z_max", "max_rhat" }.Select(n => (n, (IEnumerable<double>)d.Vector(n))).ToList();
        case "check_assumption_homoskedasticity":
            AssumptionChecks h = m.CheckAssumptionHomoskedasticity(x, new HomoskedasticityOptions { NumPermutations = 3, NumTrees = 5, Seed = 1, Plot = false }, 1);
            return [.. Tests(h), ("residuals", h.Residuals)];
        case "check_assumption_independence":
            return Tests(m.CheckAssumptionIndependence(new IndependenceOptions
            {
                Order = Enumerable.Range(0, x.Rows).Select(i => (double)(x.Rows - i)).ToArray(), NumPermutations = 9, BartPermutations = 3, NumTrees = 5, Seed = 1,
            }, 1));
        case "check_assumption_error_normality": return Tests(m.CheckAssumptionErrorNormality(false));
        case "check_calibration":
        {
            using ModelCheck t = m.CheckCalibration(x, new CheckOptions { KFolds = 2, NumBins = 5, Seed = 1, Plot = false }, 1);
            return Columns(t, ["statistic", "p_value"], ("folds", t.Folds?.Select(f => (double)f)), ("pit", t.Pit), ("p_hat", OrNone(t.PHat)));
        }
        case "log_predictive_density":
        {
            using ModelCheck t = m.LogPredictiveDensity(x, new CheckOptions { KFolds = 2, Seed = 1 }, 1);
            return Columns(t, ["log_density", "se", "mean"], ("pointwise", t.Pointwise));
        }
        case "check_posterior_predictive":
        {
            using ModelCheck t = m.CheckPosteriorPredictive(x, new CheckOptions { Statistics = ["mean", "variance", "min", "max"], NumDraws = 20, Seed = 1, Plot = false }, 1);
            return Columns(t, ["observed", "mean", "lower", "upper", "p_value"], ("replicated", OrNone(t.Replicated)));
        }
        case "check_systematic_error_regions":
        {
            using ModelCheck t = m.CheckSystematicErrorRegions(x, new CheckOptions { NumSignFlips = 9, KFolds = 2, Seed = 1, Plot = false }, 1);
            return Columns(t, ["n", "mean_error", "lower", "upper", "statistic", "p_value", "share_of_mse"], ("errors", t.Errors));
        }
        case "check_extrapolation":
        {
            using ModelCheck t = m.CheckExtrapolation(x, Table(c.Tables["odd"]), false, 1);
            return Columns(t, ["dissimilarity", "flagged"], ("threshold", t.Threshold is double v ? [v] : null));
        }
        case "cov_importance_test": return Permuted(Bart.CovImportanceTest(x, y, o, [values[0]], 3, 1));
        case "linearity_test": return Permuted(Bart.LinearityTest(x, Numbers(c.Arguments["y"]), o, 3, numThreads: 1));
        case "k_fold_cv":
            CrossValidation cv = Bart.KFoldCv(x, y, o, new Grid(), 2, 1);
            return Some(("predictions", ByColumn(cv.Predictions)), ("folds", cv.Folds.Select(f => (double)f)), ("rmse", cv.Rmse), ("L1_err", cv.L1Err), ("brier_score", cv.BrierScore),
                ("log_loss", cv.LogLoss));
        case "investigate_var_importance": return [("mean", Bart.InvestigateVarImportance(x, y, o, 2, 5, numThreads: 1).Mean())];
        case "interaction_investigator": return [("mean", ByColumn(Bart.InteractionInvestigator(x, y, o, 2, 5, 1).Mean))];
        case "var_selection_by_permute": return [("inclusion", Bart.VarSelectionByPermute(x, y, o, 2, 3, 5, 0.05, 1).Inclusion)];
        case "rmse_by_num_trees": return [("rmses", ByColumn(Bart.RmseByNumTrees(x, y, o, [2, 5], 1, numThreads: 1)))];
        case "pd_plot": return [("averages", ByColumn(m.PdPlot(x, values[0], Numbers(values[1..]), plot: false, numThreads: 1).Averages))];
        case "get_projection_weights": return [("weights", ByColumn(m.GetProjectionWeights(x, newData: training, numThreads: 1)))];
        case "tidy.bartMachine": return [("inclusion_proportion", m.Tidy().Select(f => f.InclusionProportion)), ("count", m.Tidy().Select(f => (double)f.Count))];
        case "glance.bartMachine":
            Glance g = m.Glance();
            return new (string, double?)[]
            {
                ("nobs", g.Nobs), ("num_predictors", g.NumPredictors), ("num_trees", g.NumTrees), ("num_samples", g.NumSamples), ("num_chains", g.NumChains), ("rhat", g.Rhat),
                ("sigma", g.Sigma), ("rmse", g.Rmse), ("r.squared", g.RSquared), ("quantile", g.Quantile), ("check_loss", g.CheckLoss), ("pseudo.r1", g.PseudoR1),
                ("misclassification_error", g.MisclassificationError),
            }.Select(v => (v.Item1, (IEnumerable<double>)[v.Item2 ?? double.NaN])).ToList();
        case "bartMachineArr":
            BartModel[] models = Bart.BartMachineArr(x, y, o, 2, 1);
            double[] mean = Bart.PredictBartMachineArr(models, training, 1);
            Array.ForEach(models, model => model.Dispose());
            return [("mean", mean)];
        default: throw new NotSupportedException("the runner does not know the analysis " + name);
    }
}

static string Summary(ISavedModel model) => model switch
{
    BartModel m => m.Summary(),
    MulticlassModel m => m.Summary(),
    ExtendedModel m => m.Summary(),
    WrapperModel m => m.Summary(),
    BcfModel m => m.Summary(),
    _ => throw new NotSupportedException(model.GetType().Name),
};

/// <summary>A column as the files have it: the numbers, or the values of a factor (null is missing) and its levels.</summary>
internal sealed record Column(string Name, double[]? Numbers, string?[]? Values, string[]? Levels);

/// <summary>The arguments of a case as the options of every kind of model.</summary>
internal sealed record Settings(BartOptions Options, ExtendedOptions Extended, MulticlassOptions Multiclass, WrapperOptions Wrapper, BcfOptions Bcf, CvOptions Cv);

internal sealed record Case(string Id, string Dataset, string Model, string Function)
{
    public Dictionary<string, string[]> Arguments { get; } = []; // of classes, the label of every row
    public Dictionary<string, string[][]> Lists { get; } = []; // events and groups
    public Dictionary<string, List<Column>> Tables { get; } = []; // training and odd
    public string[]? Levels { get; set; } // of a response of classes
    public int[] Rows { get; set; } = [];
    public double[][] Histories => Lists["event_times"].Select(h => h.Select(v => v == "Inf" ? double.PositiveInfinity : double.Parse(v)).ToArray()).ToArray();
}
