package io.github.kapelner.bartmachine;

import static java.lang.foreign.ValueLayout.ADDRESS;
import static java.lang.foreign.ValueLayout.JAVA_DOUBLE;
import static java.lang.foreign.ValueLayout.JAVA_INT;

import java.lang.foreign.Arena;
import java.lang.foreign.MemorySegment;
import java.util.Arrays;
import java.util.List;
import java.util.Map;

/**
 * The plots of the R package bartMachine, drawn by the engine: each method gives a {@link Figure}, which becomes an image of any size.
 *
 * {@snippet lang=java :
 * try (Figure figure = Plots.yVsYhat(model, x, y, Plots.IntervalKind.PREDICTION, 0.95)) {
 *     figure.savePng(Path.of("fit.png"), 800, 600);
 *     BufferedImage image = figure.toBufferedImage(800, 600);
 * }
 * }
 *
 * <p>The plots of the sampler's record ({@link #sigsqs}, {@link #acceptance}) need a model that was built in this program: a file of a model does
 * not hold the record.
 */
public final class Plots {
    private Plots() {}

    /** The intervals of {@link #yVsYhat}. */
    public enum IntervalKind {
        /** No intervals. */
        NONE,
        /** Credible intervals, of the expected response. */
        CREDIBLE,
        /** Prediction intervals, of a new response. */
        PREDICTION
    }

    /** A call of a builder, which puts the figure into out. */
    @FunctionalInterface
    private interface Builder {
        int run(Arena arena, MemorySegment out) throws Throwable;
    }

    private static Figure build(Builder builder) {
        try (Arena arena = Arena.ofConfined()) {
            MemorySegment out = arena.allocate(ADDRESS);
            Native.call(() -> builder.run(arena, out));
            return new Figure(out.get(ADDRESS, 0));
        }
    }

    private static MemorySegment numbers(Arena arena, double[] values) {
        return values == null ? MemorySegment.NULL : arena.allocateFrom(JAVA_DOUBLE, values.length == 0 ? new double[1] : values);
    }

    private static MemorySegment texts(Arena arena, List<String> texts) {
        MemorySegment array = arena.allocate(ADDRESS, Math.max(1, texts.size()));
        for (int i = 0; i < texts.size(); i++) {
            array.setAtIndex(ADDRESS, i, arena.allocateFrom(texts.get(i)));
        }
        return array;
    }

    private static void sameLength(int n, double[]... arrays) {
        for (double[] a : arrays) {
            if (a != null && a.length != n) {
                throw new IllegalArgumentException("the arrays have different lengths");
            }
        }
    }

    /**
     * The normal QQ plot of residuals, with the p-value of the Shapiro-Wilk test of normality (R's {@code check_assumption_error_normality()}).
     *
     * @param residuals the response less its prediction, per row
     * @return the figure
     */
    public static Figure residualsQq(double[] residuals) {
        return build((arena, out) -> (int) Native.PLOT_RESIDUALS_QQ.invokeExact(numbers(arena, residuals), residuals.length, out));
    }

    /**
     * Residuals against the fitted values or the response, to see whether their spread is the same everywhere (R's
     * {@code check_assumption_homoskedasticity()}).
     *
     * @param x the fitted values or the response, per row
     * @param residuals the response less its prediction, per row
     * @param xIsFitted whether x are the fitted values, for the label
     * @return the figure
     */
    public static Figure residualsVs(double[] x, double[] residuals, boolean xIsFitted) {
        sameLength(x.length, residuals);
        return build((arena, out) -> (int) Native.PLOT_RESIDUALS_VS.invokeExact(numbers(arena, x), numbers(arena, residuals), x.length,
                xIsFitted ? 1 : 0, out));
    }

    /**
     * sigma^2 by iteration of every chain, with the burn-in marked (R's {@code plot_convergence_diagnostics()}). Regression only.
     *
     * @param model a model built in this program
     * @return the figure
     */
    public static Figure sigsqs(BartModel model) {
        return model.use(m -> build((arena, out) -> (int) Native.PLOT_SIGSQS.invokeExact(m, out)));
    }

    /**
     * The share of the trees whose proposal was accepted, by iteration and chain (R's {@code plot_convergence_diagnostics()}).
     *
     * @param model a model built in this program
     * @return the figure
     */
    public static Figure acceptance(BartModel model) {
        return model.use(m -> build((arena, out) -> (int) Native.PLOT_ACCEPTANCE.invokeExact(m, out)));
    }

    /**
     * The numbers of nodes of the trees by posterior draw (R's {@code plot_convergence_diagnostics()}).
     *
     * @param model a model
     * @return the figure
     */
    public static Figure treeNumNodes(BartModel model) {
        return model.use(m -> build((arena, out) -> (int) Native.PLOT_TREE_NUM_NODES.invokeExact(m, out)));
    }

    /**
     * The depths of the trees by posterior draw (R's {@code plot_convergence_diagnostics()}).
     *
     * @param model a model
     * @return the figure
     */
    public static Figure treeDepths(BartModel model) {
        return model.use(m -> build((arena, out) -> (int) Native.PLOT_TREE_DEPTHS.invokeExact(m, out)));
    }

    /**
     * Fitted against actual values, with intervals (R's {@code plot_y_vs_yhat()}).
     *
     * @param y the response, per row
     * @param yHat its prediction, per row
     * @param intervals the intervals of the predictions, or null with {@link IntervalKind#NONE}
     * @param kind what the intervals are
     * @param confLevel their probability, for the title
     * @param inSample whether the rows are the training data, for the title
     * @return the figure
     */
    public static Figure yVsYhat(double[] y, double[] yHat, Intervals intervals, IntervalKind kind, double confLevel, boolean inSample) {
        double[] lower = kind == IntervalKind.NONE ? null : intervals.lower();
        double[] upper = kind == IntervalKind.NONE ? null : intervals.upper();
        sameLength(y.length, yHat, lower, upper);
        return build((arena, out) -> (int) Native.PLOT_Y_VS_YHAT.invokeExact(numbers(arena, y), numbers(arena, yHat), numbers(arena, lower),
                numbers(arena, upper), y.length, kind.ordinal(), confLevel, inSample ? 1 : 0, out));
    }

    /**
     * Fitted against actual values of a regression model on data, with its intervals.
     *
     * @param model a regression model
     * @param data the data, taken to be the training data in the title
     * @param y the response, per row
     * @param kind which intervals to draw
     * @param confLevel their probability, such as 0.95
     * @return the figure
     */
    public static Figure yVsYhat(BartModel model, DataTable data, double[] y, IntervalKind kind, double confLevel) {
        Intervals intervals = switch (kind) {
            case NONE -> null;
            case CREDIBLE -> model.credibleIntervals(data, confLevel);
            case PREDICTION -> model.predictionIntervals(data, confLevel);
        };
        return yVsYhat(y, model.predict(data), intervals, kind, confLevel, true);
    }

    /**
     * The histogram of the draws of sigma^2, with a credible interval (R's {@code get_sigsqs(plot_hist = TRUE)}). Regression only.
     *
     * @param model a regression model
     * @param confLevel the probability of the interval, such as 0.95
     * @param sigma whether to show sigma instead of sigma^2
     * @return the figure
     */
    public static Figure sigsqHistogram(BartModel model, double confLevel, boolean sigma) {
        return model.use(m -> build((arena, out) -> (int) Native.PLOT_SIGSQ_HISTOGRAM.invokeExact(m, confLevel, sigma ? 1 : 0, out)));
    }

    /**
     * The inclusion proportions of the features, with error bars over the models (R's {@code investigate_var_importance()}).
     *
     * @param importance the result of {@link Bart#variableImportance}
     * @param numPlot the most features to show, the most important ones; 0 or less for all
     * @return the figure
     */
    public static Figure variableImportance(VariableImportance importance, int numPlot) {
        List<String> features = importance.featureNames();
        int show = numPlot <= 0 ? features.size() : Math.min(numPlot, features.size());
        return build((arena, out) -> (int) Native.PLOT_VAR_IMPORTANCE.invokeExact(texts(arena, features), numbers(arena, importance.mean()),
                numbers(arena, importance.sd()), features.size(), importance.inclusion().rows(), show, out));
    }

    /**
     * The pairs of features that interact most, with error bars over the models (R's {@code interaction_investigator()}).
     *
     * @param interactions the result of {@link Bart#interactions}
     * @param numPlot the most pairs to show; 0 or less for all
     * @return the figure
     */
    public static Figure interactions(Interactions interactions, int numPlot) {
        List<String> features = interactions.featureNames();
        int show = numPlot <= 0 ? features.size() * (features.size() + 1) / 2 : numPlot;
        return build((arena, out) -> (int) Native.PLOT_INTERACTIONS.invokeExact(texts(arena, features), numbers(arena, interactions.mean().toArray()),
                numbers(arena, interactions.sd().toArray()), features.size(), interactions.numReplicates(), show, out));
    }

    /**
     * Partial dependence of the response on a feature, with a credible band (R's {@code pd_plot()}).
     *
     * @param values the values of the feature
     * @param averages the result of {@link BartModel#partialDependence}: a row per value and a column per draw
     * @param confLevel the probability of the band, such as 0.95
     * @param feature the name of the feature, for the label
     * @param classification whether the model is one for classification, whose averages are on the probit scale
     * @return the figure
     */
    public static Figure partialDependence(double[] values, Matrix averages, double confLevel, String feature, boolean classification) {
        if (averages.rows() != values.length) {
            throw new IllegalArgumentException("there must be a row of averages per value");
        }
        return build((arena, out) -> (int) Native.PLOT_PARTIAL_DEPENDENCE.invokeExact(numbers(arena, values), values.length,
                numbers(arena, averages.toArray()), averages.columns(), confLevel, arena.allocateFrom(feature), classification ? 1 : 0, out));
    }

    /**
     * Partial dependence of a model on a feature over data.
     *
     * @param model a model
     * @param data the data to average over, such as the training data
     * @param feature one of {@link BartModel#featureNames()}
     * @param values the values of the feature
     * @param confLevel the probability of the band, such as 0.95
     * @return the figure
     */
    public static Figure partialDependence(BartModel model, DataTable data, String feature, double[] values, double confLevel) {
        return partialDependence(values, model.partialDependence(data, feature, values), confLevel, feature, model.isClassification());
    }

    /**
     * Partial dependence of the probability of every class on a feature, a panel per class with one scale (R's {@code pd_plot()} of a multiclass model).
     *
     * @param values the values of the feature
     * @param averages the result of {@link MulticlassModel#partialDependence}
     * @param confLevel the probability of the bands, such as 0.95
     * @param feature the name of the feature, for the label
     * @return the figure
     */
    public static Figure multiclassPartialDependence(double[] values, Map<String, Matrix> averages, double confLevel, String feature) {
        List<String> labels = List.copyOf(averages.keySet());
        if (labels.isEmpty() || averages.values().stream().anyMatch(m -> m.rows() != values.length)) {
            throw new IllegalArgumentException("there must be a row of averages per value for every class");
        }
        double[] all = averages.values().stream().flatMapToDouble(m -> Arrays.stream(m.toArray())).toArray();
        int numDraws = averages.get(labels.get(0)).columns();
        return build((arena, out) -> (int) Native.PLOT_MULTICLASS_PARTIAL_DEPENDENCE.invokeExact(numbers(arena, values), values.length, numbers(arena, all),
                numDraws, texts(arena, labels), labels.size(), confLevel, arena.allocateFrom(feature), out));
    }

    /**
     * Partial dependence of a multiclass model on a feature over data, a panel per class.
     *
     * @param model a model
     * @param data the data to average over, such as the training data
     * @param feature one of {@link MulticlassModel#featureNames()}
     * @param values the values of the feature
     * @param confLevel the probability of the bands, such as 0.95
     * @param numThreads the most threads the engine uses
     * @return the figure
     */
    public static Figure partialDependence(MulticlassModel model, DataTable data, String feature, double[] values, double confLevel, int numThreads) {
        return multiclassPartialDependence(values, model.partialDependence(data, feature, values, numThreads), confLevel, feature);
    }

    /**
     * The average inclusion proportions over the forests of a multiclass model (R's {@code investigate_var_importance()}).
     *
     * @param importance the result of {@link MulticlassModel#variableImportance}
     * @param numPlot the most features to show, the most important ones; 0 or less for all
     * @return the figure
     */
    public static Figure variableImportance(MulticlassImportance importance, int numPlot) {
        List<String> features = importance.featureNames();
        int show = numPlot <= 0 ? features.size() : Math.min(numPlot, features.size());
        return build((arena, out) -> (int) Native.PLOT_MULTICLASS_VAR_IMPORTANCE.invokeExact(texts(arena, features), numbers(arena, importance.mean()),
                features.size(), show, out));
    }

    /**
     * The multiclass Brier scores of the models of permuted data and that of the model itself (R's {@code cov_importance_test()} of a multiclass model).
     *
     * @param test the result of {@link MulticlassModel#permutationTest}
     * @param title the title, such as "bartMachine omnibus test for covariate importance (multiclass)"
     * @return the figure
     */
    public static Figure multiclassPermutationTest(PermutationTest test, String title) {
        return build((arena, out) -> (int) Native.PLOT_MULTICLASS_PERMUTATION_TEST.invokeExact(test.fit(), numbers(arena, test.permutedFits()),
                test.permutedFits().length, test.pValue(), arena.allocateFrom(title), out));
    }

    /**
     * The error by the number of trees (R's {@code rmse_by_num_trees()}).
     *
     * @param treeCounts the numbers of trees
     * @param rmses the result of {@link Bart#rmseByNumTrees}: a row per replicate and a column per number of trees
     * @param inSample whether the errors are those on the training data, for the title
     * @return the figure
     */
    public static Figure rmseByNumTrees(int[] treeCounts, Matrix rmses, boolean inSample) {
        if (rmses.columns() != treeCounts.length) {
            throw new IllegalArgumentException("there must be a column of errors per number of trees");
        }
        return build((arena, out) -> (int) Native.PLOT_RMSE_BY_NUM_TREES.invokeExact(arena.allocateFrom(JAVA_INT, treeCounts), treeCounts.length,
                numbers(arena, rmses.toArray()), rmses.rows(), inSample ? 1 : 0, out));
    }

    /**
     * The fits of the models of permuted data (for the linearity test, of sign-flipped residuals) and that of the model itself (R's
     * {@code cov_importance_test()} and {@code linearity_test()}).
     *
     * @param test the result of {@link Bart#permutationTest} or {@link Bart#linearityTest}
     * @param classification whether the models are for classification
     * @param numRows the number of rows of the data
     * @param title the title, such as "bartMachine omnibus test for covariate importance"
     * @return the figure
     */
    public static Figure permutationTest(PermutationTest test, boolean classification, int numRows, String title) {
        return build((arena, out) -> (int) Native.PLOT_PERMUTATION_TEST.invokeExact(test.fit(), numbers(arena, test.permutedFits()),
                test.permutedFits().length, test.pValue(), classification ? 1 : 0, numRows, arena.allocateFrom(title), out));
    }

    /**
     * The inclusion of every feature with the cutoffs of the local and the global rules, in two panels (R's
     * {@code var_selection_by_permute()}).
     *
     * @param selection the result of {@link Bart#selectVariables}
     * @param numPlot the most features to show; 0 or less for all
     * @return the figure
     */
    public static Figure variableSelection(VariableSelection selection, int numPlot) {
        List<String> features = selection.featureNames();
        int p = features.size();
        int[] chosen = new int[3 * p]; // the engine's order: local, global max, global SE
        for (int j = 0; j < p; j++) {
            chosen[j] = selection.local().contains(features.get(j)) ? 1 : 0;
            chosen[p + j] = selection.globalMax().contains(features.get(j)) ? 1 : 0;
            chosen[2 * p + j] = selection.globalSe().contains(features.get(j)) ? 1 : 0;
        }
        int show = numPlot <= 0 ? p : Math.min(numPlot, p);
        return build((arena, out) -> (int) Native.PLOT_VARIABLE_SELECTION.invokeExact(texts(arena, features), p, numbers(arena, selection.inclusion()),
                arena.allocateFrom(JAVA_INT, chosen), numbers(arena, selection.localCutoffs()), selection.globalMaxCutoff(),
                numbers(arena, selection.globalSeCutoffs()), show, out));
    }
}
