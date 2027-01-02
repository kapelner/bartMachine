namespace BartMachine.Tests;

/// <summary>The checks of the assumptions about the noise, the list of summary(), glance(), tidy() and augment() against bindings/reference/checks
/// (make_checks_reference.R): every number equal, but the p-values of R's own shapiro.test() and t.test().</summary>
[Collection(nameof(Console))]
public class ChecksTests
{
    private static readonly string Folder = Path.Combine(Reference.Root(), "checks");
    private static readonly string[] Names = ["breusch_pagan", "white", "bart", "ljung_box", "durbin_watson", "bart_order", "groups", "bart_groups", "morans_i",
        "bart_coordinates", "shapiro_wilk", "t_test_mean_zero"];
    private static readonly HomoskedasticityOptions Quick = new() { NumPermutations = 19, NumTrees = 5, Seed = 3 };

    private static Dictionary<string, double[]> Numbers(string name) => NodesTests.NumbersOf(Path.Combine(Folder, name + ".txt"));

    private static void Near(double[] want, IEnumerable<double> got) =>
        Assert.All(want.Zip(got), pair => Assert.True(Math.Abs(pair.First - pair.Second) <= 1e-9 * Math.Abs(pair.First), $"{pair}"));

    private static void Same(Dictionary<string, double[]> want, string name, AssumptionChecks got, bool near = false)
    {
        Assert.Equal(want[name + ".test"], got.Tests.Select(t => (double)Array.IndexOf(Names, t.Test)));
        Action<double[], IEnumerable<double>> equal = near ? Near : (a, b) => Assert.Equal(a, b);
        equal(want[name + ".statistic"], got.Tests.Select(t => t.Statistic));
        equal(want[name + ".p_value"], got.Tests.Select(t => t.PValue));
        Assert.Equal(want.GetValueOrDefault(name + ".df", got.Tests.Select(_ => double.NaN).ToArray()), got.Tests.Select(t => t.Df));
        Assert.Equal(want[name + ".n"], got.Tests.Select(t => (double)t.N));
        Assert.Equal(want[name + ".residuals"], got.Residuals);
    }

    /// <summary>Every number of the reference is there, and nothing else is but the time of the build and, of a loaded model, the threads.</summary>
    private static void SameSummary(Dictionary<string, double[]> want, string name, SummaryValues got)
    {
        string prefix = name + ".";
        string[] keys = want.Keys.Where(k => k.StartsWith(prefix, StringComparison.Ordinal)).ToArray();
        Assert.NotEmpty(keys);
        foreach (string key in keys)
        {
            double[] values = got.Values.Vector(key[prefix.Length..]);
            if (key.EndsWith("_p_val", StringComparison.Ordinal))
            {
                Near(want[key], values);
            }
            else
            {
                Assert.Equal(want[key], values);
            }
        }
        Assert.Empty(got.Values.Keys.Except(keys.Select(k => k[prefix.Length..])).Except(["time_to_build", "num_cores"]));
        Assert.Equal(Bart.EngineVersion, got.Version);
    }

    [Fact]
    public void TheChecksAreRs()
    {
        var want = Numbers("regression");
        var r = new Reference("regression");
        double[] x1 = r.Column("data.csv", "x1"), x2 = r.Column("data.csv", "x2");
        double[,] at = new double[x1.Length, 2];
        for (int i = 0; i < x1.Length; i++)
        {
            (at[i, 0], at[i, 1]) = (x1[i], x2[i]);
        }
        string[] groups = r.Factor("group").Select(g => g!).ToArray();
        var independence = new IndependenceOptions
        {
            Order = want["order"], Groups = groups, Coordinates = at, NumPermutations = 99, BartPermutations = 19, NumTrees = 5, Seed = 4,
        };
        using BartModel model = r.Fit(2);
        foreach (int threads in new[] { 1, 3 })
        {
            var shares = new StudiesTests.Shares();
            AssumptionChecks h = model.CheckAssumptionHomoskedasticity(r.Data, Quick, threads, shares);
            Same(want, "homoskedasticity", h);
            Assert.All(r.Response.Values.Select((y, i) => y - h.Fitted![i] - h.Residuals[i]), d => Assert.InRange(d, -1e-12, 1e-12));
            HomoskedasticityOptions outOfFold = Quick with { Residuals = "out_of_fold", KFolds = 4 };
            AssumptionChecks folds = model.CheckAssumptionHomoskedasticity(r.Data, outOfFold, threads);
            Same(want, "homoskedasticity_folds", folds);
            // the plot shows the residuals that were tested, against their fitted values or the response
            foreach (AssumptionChecks checks in new[] { h, folds })
            {
                using Figure figure = checks.Figure!, same = Plots.CheckAssumptionHomoskedasticity(checks.Fitted!, checks.Residuals);
                Assert.Equal(same.Json(), figure.Json());
            }
            using Figure ys = model.CheckAssumptionHomoskedasticity(r.Data, outOfFold with { Tests = ["white"], HeteroPlot = "ys" }, threads).Figure!,
                actual = Plots.CheckAssumptionHomoskedasticity(folds.Fitted!.Zip(folds.Residuals, (a, b) => a + b).ToArray(), folds.Residuals, false);
            Assert.Equal(actual.Json(), ys.Json());
            Same(want, "independence", model.CheckAssumptionIndependence(independence, threads));
            Assert.NotEmpty(shares.All);
        }
        AssumptionChecks white = model.CheckAssumptionHomoskedasticity(r.Data, Quick with { Tests = ["white"] });
        Assert.Equal([white["white"]], white.Tests);
        Assert.Throws<KeyNotFoundException>(() => white["bart"]);
        AssumptionChecks some = model.CheckAssumptionIndependence(independence with { Tests = ["morans_i", "ljung_box"], MaxLag = 3, KNeighbors = 4 });
        Same(want, "independence_some", some);
        Assert.Equal(["order", "coordinates"], some.Tests.Select(t => t.Structure));
        Assert.Null(some.Fitted);
        Same(want, "normality", model.CheckAssumptionErrorNormality(), near: true);
        PlotsTests.Check(model.CheckAssumptionErrorNormality().Figure!, "Assessment of Normality");
        AssumptionChecks noFigure = model.CheckAssumptionErrorNormality(plot: false);
        Assert.Null(noFigure.Figure);
        Same(want, "normality", noFigure, near: true);
        PlotsTests.Check(white.Figure!, "Fitted Values");
        PlotsTests.Check(model.CheckAssumptionHomoskedasticity(r.Data, Quick with { Tests = ["white"], HeteroPlot = "ys" }).Figure!, "Actual Values");
        AssumptionChecks plain = model.CheckAssumptionHomoskedasticity(r.Data, Quick with { Plot = false });
        Assert.Null(plain.Figure);
        Same(want, "homoskedasticity", plain);
        Assert.Null(some.Figure);
        Refused("yhats", () => model.CheckAssumptionHomoskedasticity(r.Data, Quick with { HeteroPlot = "x" }));
        Refused("out_of_fold", () => model.CheckAssumptionHomoskedasticity(r.Data, Quick with { Residuals = "x" }));
        Refused("KFolds", () => model.CheckAssumptionHomoskedasticity(r.Data, Quick with { KFolds = 1 }));

        Refused("there is no test", () => model.CheckAssumptionHomoskedasticity(r.Data, Quick with { Tests = ["levene"] }));
        Refused("ljung_box", () => model.CheckAssumptionHomoskedasticity(r.Data, Quick with { Tests = ["ljung_box"] }));
        Refused("structure", () => model.CheckAssumptionIndependence(new IndependenceOptions()));
        Refused("per training row", () => model.CheckAssumptionIndependence(new IndependenceOptions { Order = [1.0, 2.0] }));
        var stop = new StudiesTests.Shares(0);
        Assert.Throws<OperationCanceledException>(() => model.CheckAssumptionHomoskedasticity(r.Data, Quick, 2, stop, stop.Stop.Token));
        using BartModel loaded = BartModel.FromBytes(model.ToBytes());
        Refused("loaded model", () => loaded.CheckAssumptionErrorNormality());
        Refused("loaded model", () => loaded.CheckAssumptionIndependence(independence));
    }

    /// <summary>The functions have R's names, and no others for the same.</summary>
    [Fact]
    public void TheNamesBeforeRsAreGone()
    {
        string[] old = ["Fit", "FitCv", "FitOrdinal", "FitCausal", "FitSurvival", "FitCompetingRisks", "FitRecurrent", "FitHurdle", "ModelArray", "AveragePrediction",
            "CrossValidate", "SelectVariables", "SelectVariablesCv", "ModelMatrix", "BuildInfo", "Load", "Save", "Probabilities", "ProbabilityDraws", "Classify",
            "CausalEffects", "EventCurves", "Recurrent", "Hurdle", "HazardRatio", "Posterior", "CredibleIntervals", "PredictionIntervals", "PartialDependence", "Sigsqs",
            "SplitCounts", "InclusionProportions", "LinearPart", "Cutpoints", "AftSurvival", "NodeTable", "SameLeaf", "ProjectionWeights", "ScaledProjectionWeights",
            "ConvergenceDiagnostics", "Acceptance", "YVsYhat", "SummaryText", "Results", "Residuals", "CheckHomoskedasticity", "CheckIndependence", "CheckErrorNormality",
            "ResidualsQq", "ResidualsVs", "SigsqHistogram", "VariableImportance", "Interactions", "PermutationTest", "MulticlassPermutationTest", "VariableSelection"];
        Type[] models = [typeof(BartModel), typeof(MulticlassModel), typeof(ExtendedModel), typeof(WrapperModel), typeof(BcfModel)];
        Assert.Empty(models.Append(typeof(Bart)).Append(typeof(Plots)).SelectMany(t => t.GetMethods()).Select(m => m.Name).Intersect(old));
        // BartModel.FitAsync is gone, WrapperModel.FitAsync, which starts any fit, is not
        Assert.DoesNotContain("FitAsync", new[] { typeof(Bart), typeof(BartModel), typeof(MulticlassModel) }.SelectMany(t => t.GetMethods()).Select(m => m.Name));
    }

    /// <summary>bart_predict_for_test_data() of the training data has the errors of summary().</summary>
    [Fact]
    public void ThePredictionsOfTestDataAreRs()
    {
        var want = Numbers("regression");
        var r = new Reference("regression");
        using BartModel model = r.Fit(2);
        TestPredictions got = model.BartPredictForTestData(r.Data, r.Response.Values);
        Assert.Equal(model.Predict(r.Data), got.YHat);
        Assert.Equal(r.Response.Values.Select((v, i) => v - got.YHat![i]), got.E);
        Assert.Equal((null, null, null), (got.YHatLabels, got.PHat, got.ClassificationErrors));
        Assert.Equal(want["summary.L1_err"][0], got.RegressionErrors!.L1, 1e-9);
        Assert.Equal(want["summary.L2_err"][0], got.RegressionErrors.L2, 1e-9);
        Assert.Equal(want["summary.rmse"][0], got.RegressionErrors.Rmse, 1e-9);
        Assert.Equal(want["summary.PseudoRsq"][0], got.RegressionErrors.PseudoRsq, 1e-9);
        Assert.Throws<InvalidOperationException>(() => model.BartPredictForTestData(r.Data, new string[r.Data.Rows]));
        Assert.Throws<ArgumentException>(() => model.BartPredictForTestData(r.Data, new double[2]));

        var c = new Reference("classification");
        using BartModel classifier = c.Fit(2);
        ClassLabels labels = c.Response.Labels!;
        string[] y = c.Response.Values.Select(v => v == 1 ? labels.Positive : labels.Negative).ToArray();
        foreach (double rule in new[] { 0.5, 0.7 })
        {
            TestPredictions found = rule == 0.5 ? classifier.BartPredictForTestData(c.Data, y) : classifier.BartPredictForTestData(c.Data, y, rule, 2);
            Assert.Equal(classifier.Predict(c.Data), found.PHat);
            Assert.Equal(classifier.PredictClass(c.Data, rule), found.YHatLabels);
            Assert.Equal((null, null, null), (found.YHat, found.E, found.RegressionErrors));
            // R's confusion matrix, column by column with the errors in the last row and column
            double[] confusion = classifier.SummaryValues(rule).Values.Vector("confusion_matrix");
            int[,] counts = found.ClassificationErrors!.Counts;
            Assert.Equal(new[] { confusion[0], confusion[1], confusion[3], confusion[4] }, new double[] { counts[0, 0], counts[1, 0], counts[0, 1], counts[1, 1] });
        }
        Assert.Equal(Numbers("classification")["summary.confusion_matrix"], classifier.SummaryValues().Values.Vector("confusion_matrix"));
        Refused("new_y has levels the model was not trained on: zebra", () => classifier.BartPredictForTestData(c.Data, y.Select((v, i) => i == 0 ? "zebra" : v).ToArray()));
        Refused("labels", () => classifier.BartPredictForTestData(c.Data, new double[c.Data.Rows]));
        using BartModel unnamed = BartModel.FromBytes(classifier.ToBytes(2));
        Assert.Throws<InvalidOperationException>(() => unnamed.BartPredictForTestData(c.Data, y));
        string file = Path.Combine(Reference.Root(), "classification", "model.bart");
        using var named = (BartModel)Bart.BartMachineLoad(file, labels);
        Assert.Equal(labels, named.Labels);
        Refused("this one is of kind causal", () => Bart.BartMachineLoad(Path.Combine(Reference.Root(), "wrappers", "causal.bart"), labels));
    }

    [Theory]
    [InlineData("regression")]
    [InlineData("classification")]
    public void SummaryGlanceAndTidyAreRs(string name)
    {
        var want = Numbers(name);
        using BartModel model = new Reference(name).Fit(2);
        using BartModel loaded = BartModel.FromBytes(model.ToBytes());
        SummaryValues summary = model.SummaryValues();
        SameSummary(want, "summary", summary);
        Assert.Equal((name, "f(x)"), (summary.PredType, summary.RhatOf));
        Assert.True(summary.Values.Scalar("time_to_build") >= 0);
        SameSummary(want, "summary_loaded", loaded.SummaryValues());
        Glance g = model.Glance();
        double? Of(string what) => want.TryGetValue("glance." + what, out double[]? v) ? v[0] : null;
        Assert.Equal([Of("nobs"), Of("num_predictors"), Of("num_trees"), Of("num_samples"), Of("num_chains")],
            new double?[] { g.Nobs, g.NumPredictors, g.NumTrees, g.NumSamples, g.NumChains });
        Assert.Equal([Of("rhat"), Of("sigma"), Of("rmse"), Of("r.squared"), Of("misclassification_error")],
            new[] { g.Rhat, g.Sigma, g.Rmse, g.RSquared, g.MisclassificationError });
        Assert.Equal((null, null, null), (loaded.Glance().Nobs, loaded.Glance().Rmse, loaded.Glance().MisclassificationError));
        foreach (bool trees in new[] { false, true })
        {
            string of = trees ? "tidy_trees." : "tidy.";
            IReadOnlyList<FeatureUse> tidy = trees ? model.Tidy(CountType.Trees) : model.Tidy();
            Assert.Equal(want[of + "term"], tidy.Select(f => (double)model.FeatureNames.ToList().IndexOf(f.Term)));
            Assert.Equal(want[of + "inclusion_proportion"], tidy.Select(f => f.InclusionProportion));
            Assert.Equal(want[of + "count"], tidy.Select(f => (double)f.Count));
        }
        if (name == "classification")
        {
            Refused("regression", () => model.CheckAssumptionErrorNormality());
            Refused("prob_rule", () => model.SummaryValues(1));
        }
    }

    [Fact]
    public void TidyAndAugmentOfACausalModelAreRs()
    {
        var want = Numbers("causal");
        using WrapperModel loaded = (WrapperModel)Bart.BartMachineLoad(Path.Combine(Reference.Root(), "wrappers", "causal.bart"));
        foreach ((string name, double? level) in new[] { ("tidy", (double?)null), ("tidy_80", 0.8) })
        {
            IReadOnlyList<AverageEffect> t = loaded.Tidy(level);
            Assert.Equal(["ATE", "ATT", "ATC"], t.Select(e => e.Term));
            Assert.Equal(want[name + ".estimate"], t.Select(e => e.Estimate));
            Assert.Equal(want[name + ".std.error"], t.Select(e => e.StdError));
            Assert.Equal(want[name + ".conf.low"], t.Select(e => e.ConfLow));
            Assert.Equal(want[name + ".conf.high"], t.Select(e => e.ConfHigh));
            Assert.Equal(want[name + ".n"], t.Select(e => (double)e.N));
        }
        double[] z = ExtendedTests.Numbers("treatment");
        using WrapperModel fitted = Bart.BartMachineCausal(ExtendedTests.All(), z, ExtendedTests.Numbers("y"),
            new BartOptions { NumTrees = 10, NumBurnIn = 50, NumSamples = 100, NumChains = 2, Seed = 7 }, numThreads: 2);
        NamedArrays fit = fitted.FitResults();
        IReadOnlyList<UnitEffect> rows = fitted.Augment(z);
        Assert.Equal(fit.Vector("cate_mean"), rows.Select(u => u.Cate));
        Assert.Equal(fit.Vector("cate_upper"), rows.Select(u => u.CateUpper));
        Assert.Equal(z.Select((t, i) => fit.Vector(t == 1 ? "mu_1" : "mu_0")[i]), rows.Select(u => u.Fitted));
        Refused("training rows", () => loaded.Augment(z));
        Refused("1 values", () => fitted.Augment([1.0]));
        using WrapperModel hurdle = (WrapperModel)Bart.BartMachineLoad(Path.Combine(Reference.Root(), "wrappers", "hurdle.bart"));
        Refused("causal", () => hurdle.Tidy());
    }

    /// <summary>The held-out errors of data given as test data, in the list and in the text.</summary>
    internal static void SameErrors(Dictionary<string, double[]> want, string name, SummaryValues without, SummaryValues with, string textWithout, string textWith)
    {
        string prefix = name + ".";
        string[] expected = want.Keys.Where(k => k.StartsWith(prefix, StringComparison.Ordinal)).Select(k => k[prefix.Length..]).Order().ToArray();
        Assert.Equal(3, expected.Length);
        Assert.Equal(expected, with.Values.Keys.Except(without.Values.Keys).Where(k => k != "unreliable_means").Order());
        Assert.Equal(name == "errors_of_log", with.Values.Keys.Contains("unreliable_means"));
        Assert.All(expected, what => Assert.Equal(want[prefix + what], with.Values.Vector(what)));
        Assert.Contains($"held-out statistics (n = {(int)with.Values.Scalar("held_out_n")}", textWith, StringComparison.Ordinal);
        Assert.DoesNotContain("held-out error:", textWith, StringComparison.Ordinal);
        Assert.Contains("held-out error:", textWithout, StringComparison.Ordinal);
    }

    private static T[] Reversed<T>(IEnumerable<T> y) => Enumerable.Reverse(y.ToArray()).ToArray();

    [Theory]
    [InlineData("regression")]
    [InlineData("classification")]
    public void TheHeldOutErrorsAreRs(string name)
    {
        var r = new Reference(name);
        using BartModel model = r.Fit(2);
        HeldOutData test = name == "regression" ? new(r.Data, Reversed(r.Response.Values))
            : new(r.Data, Reversed(r.Response.Values.Select(v => v == 1 ? model.Labels!.Positive : model.Labels!.Negative)));
        SameErrors(Numbers(name), "errors", model.SummaryValues(), model.SummaryValues(test: test, numThreads: 2), model.Summary(), model.Summary(test: test));
        static string[] Lines(string text) => text.Split('\n').Where(line => !line.StartsWith("built in", StringComparison.Ordinal)).ToArray();
        Assert.Equal(Lines(File.ReadAllText(Path.Combine(Reference.Root(), name, "summary_held_out.txt"))), Lines(model.Summary(test: test)));
        Assert.Throws<ArgumentException>(() => new HeldOutData(r.Data, new double[1]));
    }

    [Theory]
    [InlineData("mixed")]
    [InlineData("mixed_class")]
    [InlineData("ordinal")]
    [InlineData("heteroskedastic")]
    [InlineData("of_log")]
    public void TheHeldOutErrorsOfTheExtendedModelsAreRs(string name)
    {
        double[] y = ExtendedTests.Numbers("y");
        HeldOutData test = name switch
        {
            "mixed_class" => new(ExtendedTests.All(), Reversed(ExtendedTests.Numbers("event").Select(e => e == 1 ? "1" : "0"))),
            "ordinal" => new(ExtendedTests.All(), Reversed(y.Select(v => v <= 0.8 ? "low" : v <= 1.6 ? "mid" : "high"))),
            _ => new(ExtendedTests.All(), Reversed(name == "of_log" ? ExtendedTests.Numbers("time") : y)),
        };
        using ExtendedModel m = ExtendedTests.Fit(name, 2);
        SameErrors(Numbers("extended"), "errors_" + name, m.SummaryValues(), m.SummaryValues(test), m.Summary(), m.Summary(test));
        Assert.Equal(name == "of_log", m.Summary(test).Contains("on the scale of y", StringComparison.Ordinal));
    }

    [Fact]
    public void ACensoredModelHasNoHeldOutError()
    {
        using ExtendedModel m = ExtendedTests.Fit("censored", 2);
        Assert.DoesNotContain("held-out error:", m.Summary(), StringComparison.Ordinal);
        Refused("censored", () => m.Summary(new HeldOutData(ExtendedTests.All(), ExtendedTests.Numbers("y"))));
    }

    [Theory]
    [InlineData("mixed", "regression")]
    [InlineData("mixed_class", "classification")]
    [InlineData("censored", "regression")]
    [InlineData("ordinal", "ordinal")]
    [InlineData("heteroskedastic", "regression")]
    public void TheOtherModelsSummariesAreRs(string name, string predType)
    {
        ExtendedModel? model = null;
        (string text, string error) = StudiesTests.Printed(() => model = ExtendedTests.Fit(name, 2, verbose: true));
        using ExtendedModel m = model!;
        Assert.Equal(StudiesTests.TextsOf(Path.Combine(Folder, "messages.txt"))[name], text.TrimEnd('\n').Split('\n'));
        Assert.Empty(error);
        Assert.Equal(("", ""), StudiesTests.Printed(() => ExtendedTests.Fit(name, 2).Dispose()));
        SameSummary(Numbers("extended"), "summary_" + name, m.SummaryValues());
        Assert.Equal((predType, (int?)80), (m.Glance().PredType, m.Glance().Nobs));
        if (name == "mixed") // R's plot_y_vs_yhat() of such a model
        {
            NamedArrays at = m.Predict(ExtendedTests.All());
            var future = new Intervals(at.Vector("prediction_lower"), at.Vector("prediction_upper"));
            using Figure figure = Plots.PlotYVsYhat(ExtendedTests.Numbers("y"), at.Vector("mean"), future, IntervalKind.Prediction);
            Assert.True(figure.Png(300, 200).Length > 1000);
        }
        if (predType == "regression")
        {
            AssumptionChecks normality = m.CheckAssumptionErrorNormality();
            var want = Numbers("extended");
            PlotsTests.Check(normality.Figure!, "Assessment of Normality");
            Assert.Null(m.CheckAssumptionErrorNormality(plot: false).Figure);
            string of = "normality_" + name;
            Assert.Equal(want[of + ".test"], normality.Tests.Select(t => (double)Array.IndexOf(Names, t.Test)));
            Assert.Equal(want[of + ".n"], normality.Tests.Select(t => (double)t.N));
            Near(want[of + ".statistic"], normality.Tests.Select(t => t.Statistic));
            Near(want[of + ".p_value"], normality.Tests.Select(t => t.PValue));
            Assert.Equal(want[of + ".residuals"].Length, normality.Residuals.Length);
            Assert.All(want[of + ".residuals"].Zip(normality.Residuals), pair => Assert.Equal(pair.First, pair.Second, 1e-12));
            using BartModel trees = m.Trees();
            Refused("linear part", () => trees.CheckAssumptionHomoskedasticity(ExtendedTests.All(), Quick));
        }
        else
        {
            Refused("regression", () => m.CheckAssumptionErrorNormality());
        }
    }

    [Theory]
    [InlineData("interval")]
    [InlineData("ordinal_cloglog")]
    public void TheMessagesOfTheOtherAdditionsAreRs(string name)
    {
        (string text, string error) = StudiesTests.Printed(() => ExtendedTests.Fit(name, 2, verbose: true).Dispose());
        Assert.Equal(StudiesTests.TextsOf(Path.Combine(Folder, "messages.txt"))[name], text.TrimEnd('\n').Split('\n'));
        Assert.Empty(error);
        Assert.Equal(("", ""), StudiesTests.Printed(() => ExtendedTests.Fit(name, 2).Dispose()));
    }

    /// <summary>pd_plot(), investigate_var_importance() and cov_importance_test() of a multiclass model</summary>
    [Theory]
    [InlineData("sequential")]
    [InlineData("probit_independent")]
    [InlineData("probit")]
    public void MulticlassStudiesAreRs(string method)
    {
        var want = Numbers("multiclass");
        BartData data = MulticlassTests.Table(0, MulticlassTests.Rows);
        Response response = Response.Classes(MulticlassTests.Data["y"]);
        double[] values = want[$"pd_{method}.values"];
        using MulticlassModel model = Bart.BartMachineMulticlass(data, response, MulticlassTests.Options, MulticlassTests.OptionsOf(method), 2);
        using MulticlassModel loaded = MulticlassModel.FromBytes(model.ToBytes());
        foreach (MulticlassModel m in new[] { model, loaded })
        {
            MulticlassPartialDependence pd = m.PdPlot(data, "x1", values, 0.9, m == model, m == model ? 1 : 3);
            double[,,] averages = pd.Averages;
            Assert.Equal(values, pd.Values);
            if (m == model)
            {
                PlotsTests.Check(pd.Figure!, "mid");
            }
            else
            {
                Assert.Null(pd.Figure);
            }
            Assert.Equal((values.Length, m.NumDraws, 3), (averages.GetLength(0), averages.GetLength(1), averages.GetLength(2)));
            int n = values.Length, s = m.NumDraws;
            Assert.Equal(want[$"pd_{method}.draws"], Enumerable.Range(0, averages.Length).Select(i => averages[i % n, i / n % s, i / n / s]));
            foreach (bool trees in new[] { false, true })
            {
                string name = (trees ? "importance_trees_" : "importance_") + method;
                MulticlassImportance importance = trees ? m.InvestigateVarImportance(CountType.Trees) : m.InvestigateVarImportance();
                int[] order = want[name + ".term"].Select(t => (int)t).ToArray();
                Assert.Equal(importance.FeatureNames.Count, order.Length);
                Assert.Equal(want[name + ".mean"], order.Select(j => importance.Mean[j]));
                Assert.Equal(want[name + ".by_forest"], order.SelectMany(j => Enumerable.Range(0, importance.Forests.Count).Select(f => importance.ByForest[f, j])));
                Assert.Equal(method switch
                {
                    "sequential" => ["lo vs later", "mid vs later"],
                    "probit" => ["hi", "mid"],
                    _ => new[] { "hi", "lo", "mid" },
                }, importance.Forests);
                PlotsTests.Check(Plots.InvestigateVarImportance(importance, 2), importance.FeatureNames[order[0]]);
            }
        }
        Refused("no feature", () => model.PdPlot(data, "x9", values));
        void SameTest(string name, PermutationTestResult got)
        {
            Assert.Equal(want[$"{name}_{method}.fit"], new[] { got.Fit });
            Assert.Equal(want[$"{name}_{method}.permuted_fits"], got.PermutedFits);
            Assert.Equal(want[$"{name}_{method}.p_value"], new[] { got.PValue });
        }
        PermutationTestResult one = MulticlassModel.CovImportanceTest(data, response, MulticlassTests.Options, MulticlassTests.OptionsOf(method), ["g"], 7, 2);
        SameTest("test_g", one);
        SameTest("test_all", MulticlassModel.CovImportanceTest(data, response, MulticlassTests.Options, MulticlassTests.OptionsOf(method), null, 7, 1));
        if (method == "probit_independent") // the default method
        {
            SameTest("test_g", Bart.CovImportanceTest(data, response, MulticlassTests.Options, ["g"], 7, 2));
            Refused("early stop", () => Bart.CovImportanceTest(data, response, MulticlassTests.Options, ["g"], 7, 2, stopAlpha: 0.05));
        }
        PlotsTests.Check(Plots.CovImportanceTestMulticlass(one, "a test of g"), "a test of g");
    }

    [Theory]
    [InlineData("sequential")]
    [InlineData("probit_independent")]
    [InlineData("probit")]
    public void MulticlassSummariesAreRs(string method)
    {
        using MulticlassModel model = Bart.BartMachineMulticlass(MulticlassTests.Table(0, MulticlassTests.Rows), Response.Classes(MulticlassTests.Data["y"]),
            MulticlassTests.Options, MulticlassTests.OptionsOf(method), 2);
        SummaryValues summary = model.SummaryValues();
        SameSummary(Numbers("multiclass"), "summary_" + method, summary);
        Assert.Equal(("multiclass", method), (summary.PredType, summary.MulticlassMethod));
        Assert.Equal(["hi", "lo", "mid"], summary.Classes);
        var test = new HeldOutData(MulticlassTests.Table(0, MulticlassTests.Rows), Reversed(MulticlassTests.Data["y"]));
        SameErrors(Numbers("multiclass"), "errors_" + method, summary, model.SummaryValues(test, 2), model.Summary(), model.Summary(test));
    }

    /// <summary>The trees drawn to files in the working directory, with the sizes of R's (bindings/reference/illustrations). Here, as this collection runs alone.</summary>
    [Fact]
    public void TreesAreDrawnToFiles()
    {
        var regression = new Reference("regression");
        var options = new BartOptions { NumTrees = 3, NumBurnIn = 50, NumSamples = 4, NumChains = 1, Seed = 5 };
        int[][] sizes = File.ReadLines(Path.Combine(Reference.Root(), "illustrations", "layouts.txt")).Where(line => line.StartsWith("size\tsmall\t", StringComparison.Ordinal))
            .Select(line => line.Split('\t').Skip(3).Select(int.Parse).ToArray()).ToArray();
        Assert.Equal(4, sizes.Length);
        string before = Directory.GetCurrentDirectory();
        DirectoryInfo folder = Directory.CreateTempSubdirectory("illustrations");
        string[] Names() => folder.GetFiles().Select(f => f.Name).Order(StringComparer.Ordinal).ToArray();
        void Two(IDisposable fitted)
        {
            fitted.Dispose();
            Assert.Equal(["BART_sample_00001.png", "BART_sample_00002.png"], Names());
            Array.ForEach(folder.GetFiles(), f => f.Delete());
        }
        Directory.SetCurrentDirectory(folder.FullName);
        try
        {
            using BartModel plain = Bart.BartMachine(regression.Data, regression.Response, options, 1);
            Assert.Empty(Names());
            BartModel? drawn = null;
            (string said, _) = StudiesTests.Printed(() => drawn = Bart.BartMachine(regression.Data, regression.Response, options, 1, verbose: true, printTreeIllustrations: true));
            Assert.EndsWith("printing the illustrations of the trees of 4 posterior samples, which is slow...\n", said);
            Assert.Equal(plain.ToBytes(), drawn!.ToBytes());
            drawn.Dispose();
            Assert.Equal(["BART_sample_00001.png", "BART_sample_00002.png", "BART_sample_00003.png", "BART_sample_00004.png"], Names());
            for (int g = 0; g < 4; g++)
            {
                byte[] file = File.ReadAllBytes($"BART_sample_0000{g + 1}.png");
                Assert.Equal(new byte[] { 0x89, (byte)'P', (byte)'N', (byte)'G', 13, 10, 26, 10 }, file[..8]);
                int At(int i) => System.Buffers.Binary.BinaryPrimitives.ReadInt32BigEndian(file.AsSpan(i));
                Assert.Equal(sizes[g], new[] { At(16), At(20) });
                using var pixels = new System.IO.Compression.ZLibStream(new MemoryStream(file, 821, At(813)), System.IO.Compression.CompressionMode.Decompress);
                using var rows = new MemoryStream();
                pixels.CopyTo(rows);
                Assert.Equal((sizes[g][0] + 1L) * sizes[g][1], rows.Length);
            }
            Array.ForEach(folder.GetFiles(), f => f.Delete());
            var few = new BartOptions { NumTrees = 2, NumBurnIn = 5, NumSamples = 2, NumChains = 1, Seed = 1 };
            double[] y = regression.Column("data.csv", "y");
            string[] thirds = y.Select(v => v < 5 ? "a" : v < 9 ? "b" : "c").ToArray();
            Two(Bart.BartMachineExtended(regression.Data, regression.Response, few, new ExtendedOptions { Heteroskedastic = true }, 1, printTreeIllustrations: true));
            Two(Bart.BartMachineOrdinal(regression.Data, thirds, ["a", "b", "c"], few, numThreads: 1, printTreeIllustrations: true));
            Two(Bart.BartMachineClassesCV(regression.Data, regression.Response, few, new CvOptions { NumTreesCvs = [2], KCvs = [2], KFolds = 2 }, 1, printTreeIllustrations: true));
            Two(Bart.BartMachineCV(regression.Data, thirds, ["a", "b", "c"], few, null, new CvOptions { NumTreesCvs = [2], KCvs = [2], KFolds = 2 }, 1, printTreeIllustrations: true));
            // with a response transform, by BartMachineExtended() and by the cross-validation: once
            Response positive = Response.Numeric(y.Select(v => v - y.Min() + 1).ToArray());
            Bart.BartMachineExtended(regression.Data, positive, options with { ResponseTransform = ResponseTransform.Log }, new ExtendedOptions(), 1, printTreeIllustrations: true).Dispose();
            Assert.Equal(File.ReadLines(Path.Combine(Reference.Root(), "illustrations", "layouts.txt")).Where(line => line.StartsWith("size\tsmall_log\t", StringComparison.Ordinal))
                .Select(line => string.Join('x', line.Split('\t').Skip(3))), Names().Select(name =>
                {
                    byte[] file = File.ReadAllBytes(name);
                    int At(int i) => System.Buffers.Binary.BinaryPrimitives.ReadInt32BigEndian(file.AsSpan(i));
                    return $"{At(16)}x{At(20)}";
                }));
            Assert.Equal(4, Names().Length);
            Array.ForEach(folder.GetFiles(), f => f.Delete());
            (string saidOfLog, _) = StudiesTests.Printed(() => Two(Bart.BartMachineExtendedCV(regression.Data, positive, few with { ResponseTransform = ResponseTransform.Log },
                new CvOptions { NumTreesCvs = [2], KCvs = [2], KFolds = 2 }, 1, verbose: true, printTreeIllustrations: true)));
            Assert.Equal(2, saidOfLog.Split("printing the illustrations of the trees of 2 posterior samples").Length);
            Refused("three or more classes", () => Bart.BartMachineClasses(regression.Data, Response.Classes(thirds), few, 1, printTreeIllustrations: true));
            Refused("three or more classes", () => Bart.BartMachineClassesCV(regression.Data, Response.Classes(thirds), few, null, 1, printTreeIllustrations: true));
            Assert.Empty(Names());
        }
        finally
        {
            Directory.SetCurrentDirectory(before);
            folder.Delete(true);
        }
    }

    [Fact]
    public void TheBuildOfTheLibrary()
    {
        IReadOnlyDictionary<string, string> info = Bart.BartMachineBuildInfo();
        Assert.Equal(["compiler", "fast_math", "kernels", "openmp", "version"], info.Keys.Order(StringComparer.Ordinal));
        Assert.Equal(Bart.EngineVersion, info["version"]);
    }

    [Fact]
    public void TheChoiceOfAGpu()
    {
        try
        {
            Bart.SetBartMachineGpu("off");
            Assert.Equal("CPU (no GPU was asked for)", Bart.BartMachineGpuStatus());
            Bart.SetBartMachineGpu();
            Assert.NotEmpty(Bart.BartMachineGpuStatus());
            Assert.All(Bart.BartMachineGpuDevices(), gpu => Assert.True(gpu.Memory > 0));
            Refused("gpu must be auto, off", () => Bart.SetBartMachineGpu("cuda"));
        }
        finally
        {
            Bart.SetBartMachineGpu("off");
        }
    }

    private static void Refused(string part, Action action) => Assert.Contains(part, Assert.ThrowsAny<ArgumentException>(action).Message);
}
