using System.Runtime.InteropServices;

namespace BartMachine;

/// <summary>The intervals of <see cref="Plots.PlotYVsYhat(BartModel, BartData, double[], IntervalKind, double)"/>.</summary>
public enum IntervalKind
{
    /// <summary>No intervals.</summary>
    None = 0,

    /// <summary>Credible intervals, of the expected response.</summary>
    Credible = 1,

    /// <summary>Prediction intervals, of a new response.</summary>
    Prediction = 2,
}

/// <summary>
/// The plots of the R package bartMachine, drawn by the engine: each method gives a <see cref="Figure"/>, which becomes an image of any size.
/// <code>
/// using Figure figure = Plots.PlotYVsYhat(model, x, y, IntervalKind.Prediction);
/// figure.SavePng("fit.png", 800, 600);
/// </code>
/// The plots of the sampler's record (sigma^2 and the acceptance of <see cref="PlotConvergenceDiagnostics"/>) need a model that was built in this program: a file of a model does not
/// hold the record.
/// </summary>
public static unsafe class Plots
{
    private delegate int Builder(nint* figure);

    private static Figure Build(Builder builder)
    {
        nint figure;
        Native.Check(builder(&figure));
        return new Figure(figure);
    }

    private static void SameLength(int n, params double[]?[] arrays)
    {
        if (arrays.Any(a => a != null && a.Length != n))
        {
            throw new ArgumentException("the arrays have different lengths");
        }
    }

    /// <summary>Texts as C wants them, for the time of a call.</summary>
    private static T WithTexts<T>(IReadOnlyList<string> texts, Func<nint, T> use)
    {
        nint[] pointers = new nint[texts.Count + 1];
        try
        {
            for (int i = 0; i < texts.Count; i++)
            {
                pointers[i] = Marshal.StringToCoTaskMemUTF8(texts[i]);
            }
            fixed (nint* array = pointers)
            {
                return use((nint)array);
            }
        }
        finally
        {
            Array.ForEach(pointers, Marshal.FreeCoTaskMem);
        }
    }

    /// <summary>The normal QQ plot of residuals, with the p-value of the Shapiro-Wilk test of normality (R's check_assumption_error_normality()).</summary>
    /// <param name="residuals">The response less its prediction, per row.</param>
    /// <returns>The figure.</returns>
    public static Figure CheckAssumptionErrorNormality(double[] residuals) => Build(figure =>
    {
        fixed (double* r = residuals)
        {
            return Native.bart_plot_residuals_qq(r, residuals.Length, figure);
        }
    });

    /// <summary>Residuals against the fitted values or the response, to see whether their spread is the same everywhere.</summary>
    /// <param name="x">The fitted values or the response, per row.</param>
    /// <param name="residuals">The response less its prediction, per row.</param>
    /// <param name="xIsFitted">Whether x are the fitted values, for the label.</param>
    /// <returns>The figure.</returns>
    public static Figure CheckAssumptionHomoskedasticity(double[] x, double[] residuals, bool xIsFitted = true)
    {
        SameLength(x.Length, residuals);
        return Build(figure =>
        {
            fixed (double* a = x, r = residuals)
            {
                return Native.bart_plot_residuals_vs(a, r, x.Length, xIsFitted ? 1 : 0, figure);
            }
        });
    }

    /// <summary>R's plot_convergence_diagnostics(): how the sampler went, in four figures. sigma^2 and the acceptance need the record of the sampler, which a
    /// model has only in the program that built it: for one that was loaded, ask for "num_nodes" and "tree_depths" only.</summary>
    /// <param name="model">A model.</param>
    /// <param name="plots">R's names of the figures to make: "sigsqs" (left out for a classification), "mh_acceptance", "num_nodes", "tree_depths"; none for all
    /// four.</param>
    /// <returns>The figures, null for those not made.</returns>
    public static ConvergencePlots PlotConvergenceDiagnostics(BartModel model, params string[] plots)
    {
        ArgumentNullException.ThrowIfNull(model);
        ArgumentNullException.ThrowIfNull(plots);
        string[] all = ["sigsqs", "mh_acceptance", "num_nodes", "tree_depths"];
        if (Array.Find(plots, name => !all.Contains(name)) is string other)
        {
            throw new ArgumentException($"there is no plot \"{other}\"; the plots are {string.Join(", ", all)}", nameof(plots));
        }
        bool Made(string name) => plots.Length == 0 || plots.Contains(name);
        return new ConvergencePlots(Made("sigsqs") && !model.IsClassification ? Sigsqs(model) : null, Made("mh_acceptance") ? Acceptance(model) : null,
            Made("num_nodes") ? TreeNumNodes(model) : null, Made("tree_depths") ? TreeDepths(model) : null);
    }

    /// <summary>sigma^2 by iteration of every chain, with the burn-in marked. Regression only.</summary>
    private static Figure Sigsqs(BartModel model) => Build(figure => Native.bart_plot_sigsqs(model.Handle, figure));

    /// <summary>The share of the trees whose proposal was accepted, by iteration and chain.</summary>
    private static Figure Acceptance(BartModel model) => Build(figure => Native.bart_plot_acceptance(model.Handle, figure));

    /// <summary>The numbers of nodes of the trees by posterior draw.</summary>
    private static Figure TreeNumNodes(BartModel model) => Build(figure => Native.bart_plot_tree_num_nodes(model.Handle, figure));

    /// <summary>The depths of the trees by posterior draw.</summary>
    private static Figure TreeDepths(BartModel model) => Build(figure => Native.bart_plot_tree_depths(model.Handle, figure));

    /// <summary>Fitted against actual values, with intervals (R's plot_y_vs_yhat()).</summary>
    /// <param name="y">The response, per row.</param>
    /// <param name="yHat">Its prediction, per row.</param>
    /// <param name="intervals">The intervals of the predictions; null with <see cref="IntervalKind.None"/>.</param>
    /// <param name="kind">What the intervals are.</param>
    /// <param name="confLevel">Their probability, for the title.</param>
    /// <param name="inSample">Whether the rows are the training data, for the title.</param>
    /// <returns>The figure.</returns>
    public static Figure PlotYVsYhat(double[] y, double[] yHat, Intervals? intervals, IntervalKind kind, double confLevel = 0.95, bool inSample = true)
    {
        double[]? lower = kind == IntervalKind.None ? null : intervals?.Lower ?? throw new ArgumentNullException(nameof(intervals));
        double[]? upper = kind == IntervalKind.None ? null : intervals!.Upper;
        SameLength(y.Length, yHat, lower, upper);
        return Build(figure =>
        {
            fixed (double* a = y, b = yHat, l = lower, u = upper)
            {
                return Native.bart_plot_y_vs_yhat(a, b, l, u, y.Length, (int)kind, confLevel, inSample ? 1 : 0, figure);
            }
        });
    }

    /// <summary>Fitted against actual values of a regression model on data, with its intervals.</summary>
    /// <param name="model">A regression model.</param>
    /// <param name="data">The data, taken to be the training data in the title.</param>
    /// <param name="y">The response, per row.</param>
    /// <param name="kind">Which intervals to draw.</param>
    /// <param name="confLevel">Their probability.</param>
    /// <returns>The figure.</returns>
    public static Figure PlotYVsYhat(BartModel model, BartData data, double[] y, IntervalKind kind = IntervalKind.Credible, double confLevel = 0.95)
    {
        Intervals? intervals = kind switch
        {
            IntervalKind.Credible => model.CalcCredibleIntervals(data, confLevel),
            IntervalKind.Prediction => model.CalcPredictionIntervals(data, confLevel),
            _ => null,
        };
        return PlotYVsYhat(y, model.Predict(data), intervals, kind, confLevel);
    }

    /// <summary>The histogram of the draws of sigma^2, with a credible interval (R's get_sigsqs(plot_hist = TRUE)). Regression only.</summary>
    /// <param name="model">A regression model.</param>
    /// <param name="confLevel">The probability of the interval.</param>
    /// <param name="plotSigma">Whether to show sigma instead of sigma^2.</param>
    /// <returns>The figure.</returns>
    public static Figure SigsqsHistogram(BartModel model, double confLevel = 0.95, bool plotSigma = false) =>
        Build(figure => Native.bart_plot_sigsq_histogram(model.Handle, confLevel, plotSigma ? 1 : 0, figure));

    /// <summary>The inclusion proportions of the features, with error bars over the models (R's investigate_var_importance()).</summary>
    /// <param name="importance">The result of <see cref="Bart.InvestigateVarImportance"/>.</param>
    /// <param name="numVarPlot">The most features to show, the most important ones; 0 for all.</param>
    /// <returns>The figure.</returns>
    public static Figure InvestigateVarImportance(VariableImportance importance, int numVarPlot = 0)
    {
        int p = importance.FeatureNames.Count;
        double[] mean = importance.Mean(), sd = importance.Sd();
        return WithTexts(importance.FeatureNames, names => Build(figure =>
        {
            fixed (double* m = mean, s = sd)
            {
                return Native.bart_plot_var_importance((byte**)names, m, s, p, importance.Inclusion.GetLength(0), numVarPlot <= 0 ? p : numVarPlot, figure);
            }
        }));
    }

    /// <summary>The pairs of features that interact most, with error bars over the models (R's interaction_investigator()).</summary>
    /// <param name="interactions">The result of <see cref="Bart.InteractionInvestigator"/>.</param>
    /// <param name="numVarPlot">The most pairs to show; 0 for all.</param>
    /// <returns>The figure.</returns>
    public static Figure InteractionInvestigator(Interactions interactions, int numVarPlot = 0)
    {
        int p = interactions.FeatureNames.Count;
        double[] mean = Bart.ColumnMajor(interactions.Mean), sd = Bart.ColumnMajor(interactions.Sd);
        return WithTexts(interactions.FeatureNames, names => Build(figure =>
        {
            fixed (double* m = mean, s = sd)
            {
                return Native.bart_plot_interactions((byte**)names, m, s, p, interactions.NumReplicates, numVarPlot <= 0 ? p * (p + 1) / 2 : numVarPlot, figure);
            }
        }));
    }

    /// <summary>Partial dependence of the response on a feature, with a credible band (R's pd_plot()).</summary>
    /// <param name="values">The values of the feature.</param>
    /// <param name="averages">The result of <see cref="BartModel.PdPlot"/>: an element per value and draw.</param>
    /// <param name="j">The name of the feature, for the label.</param>
    /// <param name="classification">Whether the model is one for classification, whose averages are on the probit scale.</param>
    /// <param name="confLevel">The probability of the band.</param>
    /// <returns>The figure.</returns>
    internal static Figure PartialDependence(double[] values, double[,] averages, string j, bool classification, double confLevel)
    {
        if (averages.GetLength(0) != values.Length)
        {
            throw new ArgumentException("there must be a row of averages per value");
        }
        double[] columns = Bart.ColumnMajor(averages);
        return WithTexts([j], name => Build(figure =>
        {
            fixed (double* v = values, a = columns)
            {
                return Native.bart_plot_partial_dependence(v, values.Length, a, averages.GetLength(1), confLevel, *(byte**)name, classification ? 1 : 0, figure);
            }
        }));
    }

    /// <summary>Partial dependence of the probability of every class on a feature, a panel per class with one scale (R's pd_plot() of a multiclass model).</summary>
    internal static Figure PdPlotMulticlass(double[] values, double[,,] averages, IReadOnlyList<string> classLabels, string j, double confLevel)
    {
        int n = values.Length, s = averages.GetLength(1), k = averages.GetLength(2);
        double[] flat = Enumerable.Range(0, averages.Length).Select(i => averages[i % n, i / n % s, i / n / s]).ToArray();
        return WithTexts(classLabels, labels => WithTexts([j], name => Build(figure =>
        {
            fixed (double* v = values, a = flat)
            {
                return Native.bart_plot_multiclass_partial_dependence(v, n, a, s, (byte**)labels, k, confLevel, *(byte**)name, figure);
            }
        })));
    }

    /// <summary>The average inclusion proportions over the forests of a multiclass model (R's investigate_var_importance()).</summary>
    /// <param name="importance">The result of <see cref="MulticlassModel.InvestigateVarImportance"/>.</param>
    /// <param name="numVarPlot">The most features to show, the most important ones; 0 for all.</param>
    /// <returns>The figure.</returns>
    public static Figure InvestigateVarImportance(MulticlassImportance importance, int numVarPlot = 0) => WithTexts(importance.FeatureNames, names => Build(figure =>
    {
        int p = importance.FeatureNames.Count;
        fixed (double* m = importance.Mean)
        {
            return Native.bart_plot_multiclass_var_importance((byte**)names, m, p, numVarPlot <= 0 ? p : numVarPlot, figure);
        }
    }));

    /// <summary>The multiclass Brier scores of the models of permuted data and that of the model itself (R's cov_importance_test() of a multiclass model).</summary>
    /// <param name="test">The result of <see cref="MulticlassModel.CovImportanceTest"/>.</param>
    /// <param name="title">The title.</param>
    /// <returns>The figure.</returns>
    public static Figure CovImportanceTestMulticlass(PermutationTestResult test, string title = "bartMachine omnibus test for covariate importance (multiclass)") =>
        WithTexts([title], text => Build(figure =>
        {
            fixed (double* fits = test.PermutedFits)
            {
                return Native.bart_plot_multiclass_permutation_test(test.Fit, fits, test.PermutedFits.Length, test.PValue, *(byte**)text, figure);
            }
        }));

    /// <summary>The ranked probability scores of the models of permuted data and that of the model itself (R's cov_importance_test() of an ordinal model).</summary>
    /// <param name="test">The result of Bart.CovImportanceTest for an ordinal response.</param>
    /// <param name="title">The title.</param>
    /// <returns>The figure.</returns>
    public static Figure CovImportanceTestOrdinal(PermutationTestResult test, string title = "bartMachine omnibus test for covariate importance") =>
        WithTexts([title], text => Build(figure =>
        {
            fixed (double* fits = test.PermutedFits)
            {
                return Native.bart_plot_ordinal_permutation_test(test.Fit, fits, test.PermutedFits.Length, test.PValue, *(byte**)text, figure);
            }
        }));

    /// <summary>The error by the number of trees (R's rmse_by_num_trees()).</summary>
    /// <param name="numTrees">The numbers of trees.</param>
    /// <param name="rmses">The result of <see cref="Bart.RmseByNumTrees"/>: an element per replicate and number of trees.</param>
    /// <param name="inSample">Whether the errors are those on the training data, for the title.</param>
    /// <returns>The figure.</returns>
    public static Figure RmseByNumTrees(int[] numTrees, double[,] rmses, bool inSample = false)
    {
        if (rmses.GetLength(1) != numTrees.Length)
        {
            throw new ArgumentException("there must be a column of errors per number of trees");
        }
        double[] columns = Bart.ColumnMajor(rmses);
        return Build(figure =>
        {
            fixed (int* counts = numTrees)
            fixed (double* errors = columns)
            {
                return Native.bart_plot_rmse_by_num_trees(counts, numTrees.Length, errors, rmses.GetLength(0), inSample ? 1 : 0, figure);
            }
        });
    }

    /// <summary>The fits of the models of permuted data (for the linearity test, of sign-flipped residuals) and that of the model itself (R's
    /// cov_importance_test() and linearity_test()).</summary>
    /// <param name="test">The result of <see cref="Bart.CovImportanceTest"/> or <see cref="Bart.LinearityTest"/>.</param>
    /// <param name="classification">Whether the models are for classification.</param>
    /// <param name="numRows">The number of rows of the data.</param>
    /// <param name="title">The title.</param>
    /// <returns>The figure.</returns>
    public static Figure CovImportanceTest(PermutationTestResult test, bool classification, int numRows,
        string title = "bartMachine omnibus test for covariate importance") =>
        WithTexts([title], text => Build(figure =>
        {
            fixed (double* fits = test.PermutedFits)
            {
                return Native.bart_plot_permutation_test(test.Fit, fits, test.PermutedFits.Length, test.PValue, classification ? 1 : 0, numRows, *(byte**)text,
                    figure);
            }
        }));

    /// <summary>The inclusion of every feature with the cutoffs of the local and the global rules, in two panels (R's var_selection_by_permute()).</summary>
    /// <param name="selection">The result of <see cref="Bart.VarSelectionByPermute"/>.</param>
    /// <param name="numVarPlot">The most features to show; 0 for all.</param>
    /// <returns>The figure.</returns>
    public static Figure VarSelectionByPermute(VariableSelection selection, int numVarPlot = 0)
    {
        IReadOnlyList<string> features = selection.FeatureNames;
        int p = features.Count;
        // the engine's order: local, global max, global SE
        int[] chosen = new[] { selection.Local, selection.GlobalMax, selection.GlobalSe }.SelectMany(rule => features.Select(f => rule.Contains(f) ? 1 : 0)).ToArray();
        return WithTexts(features, names => Build(figure =>
        {
            fixed (double* inclusion = selection.Inclusion, local = selection.LocalCutoffs, globalSe = selection.GlobalSeCutoffs)
            fixed (int* c = chosen)
            {
                return Native.bart_plot_variable_selection((byte**)names, p, inclusion, c, local, selection.GlobalMaxCutoff, globalSe, numVarPlot <= 0 ? p : numVarPlot,
                    figure);
            }
        }));
    }
}
