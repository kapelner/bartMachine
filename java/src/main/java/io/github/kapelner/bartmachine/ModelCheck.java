package io.github.kapelner.bartmachine;

import static java.lang.foreign.ValueLayout.ADDRESS;
import static java.lang.foreign.ValueLayout.JAVA_DOUBLE;

import java.lang.foreign.Arena;
import java.lang.foreign.MemorySegment;
import java.lang.invoke.MethodHandle;
import java.lang.ref.Cleaner;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collections;
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.function.BiFunction;
import java.util.function.ToDoubleFunction;

/**
 * What a check of a fitted model finds: {@link SavedModel#checkCalibration}, {@link SavedModel#logPredictiveDensity}, {@link SavedModel#checkPosteriorPredictive},
 * {@link SavedModel#checkSurvivalPredictions}, {@link SavedModel#checkCausalAssumptions}, {@link SavedModel#checkSystematicErrorRegions} and
 * {@link SavedModel#checkExtrapolation}. It has R's tables and arrays; which of them a check has is said at each, and those that it does not have are null.
 *
 * <p>{@link #toString()} is what R prints. {@link #figure()} or, of the checks with several, {@link #figures()} are R's plots.
 * {@link #close()} frees them and the engine's memory behind the texts, as the garbage collector does later; the tables and arrays stay.
 */
public final class ModelCheck implements AutoCloseable {
    private static final Cleaner CLEANER = Cleaner.create();
    private static final Set<String> FOLDS = Set.of("k_folds", "folds_vec", "seed");
    private static final Set<String> NEW_RESPONSES = Set.of("new_data", "new_y", "new_exposure");

    private final MemorySegment handle;
    private final Cleaner.Cleanable cleanable;
    private boolean closed;
    private final Results numbers;
    private final Map<String, List<String>> texts = new LinkedHashMap<>();
    private final Map<String, CheckTable> tables = new LinkedHashMap<>();
    private final Figure figure;
    private final Map<String, Figure> figures;

    private ModelCheck(MemorySegment results, boolean plot) {
        handle = results;
        cleanable = CLEANER.register(this, () -> free(results));
        numbers = Results.copy(results);
        Map<String, Map<String, Object>> columns = new LinkedHashMap<>();
        List<String> names = numbers.names();
        for (int i = 0; i < names.size(); i++) {
            int at = i;
            String name = names.get(i);
            long count = Native.get(() -> (long) Native.RESULTS_NUM_TEXTS.invokeExact(results, at));
            if (count > 0) {
                List<String> column = new ArrayList<>();
                for (long j = 0; j < count; j++) {
                    long row = j;
                    column.add(Native.get(() -> Native.string((MemorySegment) Native.RESULTS_TEXT.invokeExact(results, at, row))));
                }
                texts.put(name, Collections.unmodifiableList(column));
            }
            int point = name.indexOf('.');
            if (point > 0) {
                // the engine counts rows from 1, as R does, and this package from 0
                double[] values = name.equals("table.nearest") ? numbers.shifted(-1, name).get(name) : numbers.get(name);
                columns.computeIfAbsent(name.substring(0, point), t -> new LinkedHashMap<>()).put(name.substring(point + 1), count > 0 ? texts.get(name) : values);
            }
        }
        columns.forEach((name, table) -> tables.put(name, new CheckTable(table)));
        List<Figure> drawn = plot ? plot() : List.of();
        figure = drawn.size() == 1 ? drawn.get(0) : null;
        Map<String, Figure> byName = new LinkedHashMap<>();
        List<String> figureNames = check().equals("check_survival_predictions") ? List.of("brier", "risk_groups") : List.of("overlap", "balance", "sensitivity");
        for (int i = 0; drawn.size() > 1 && i < drawn.size(); i++) {
            byName.put(figureNames.get(i), drawn.get(i));
        }
        figures = Collections.unmodifiableMap(byName);
    }

    private static void free(MemorySegment results) {
        Native.get(() -> {
            Native.RESULTS_FREE.invokeExact(results);
            return null;
        });
    }

    static ModelCheck calibration(SavedModel model, DataTable training, CheckOptions options, RunOptions run) {
        options.require("checkCalibration", union(NEW_RESPONSES, FOLDS, Set.of("new_y_upper", "num_bins", "num_groups", "coverage_level", "conf_level", "plot")));
        return run(Native.CHECK_CALIBRATION, model, training, options, run);
    }

    static ModelCheck density(SavedModel model, DataTable training, CheckOptions options, RunOptions run) {
        options.require("logPredictiveDensity", union(NEW_RESPONSES, FOLDS, Set.of("new_y_upper")));
        return run(Native.LOG_PREDICTIVE_DENSITY, model, training, options, run);
    }

    static ModelCheck predictive(SavedModel model, DataTable training, CheckOptions options, RunOptions run) {
        options.require("checkPosteriorPredictive", union(FOLDS, Set.of("statistics", "out_of_fold", "num_draws", "conf_level", "plot")));
        return run(Native.CHECK_POSTERIOR_PREDICTIVE, model, training, options, run);
    }

    static ModelCheck survival(SavedModel model, DataTable training, CheckOptions options, RunOptions run) {
        options.require("checkSurvivalPredictions",
                union(FOLDS, Set.of("new_data", "new_time", "new_event", "times", "num_groups", "log_scale", "conf_level", "plot")));
        return run(Native.CHECK_SURVIVAL_PREDICTIONS, model, training, options, run);
    }

    static ModelCheck causal(SavedModel model, DataTable training, CheckOptions options, RunOptions run) {
        options.require("checkCausalAssumptions", union(FOLDS, Set.of("estimand", "propensity", "model_propensity", "conf_level", "plot")));
        return run(Native.CHECK_CAUSAL_ASSUMPTIONS, model, training, options, run);
    }

    static ModelCheck regions(SavedModel model, DataTable training, CheckOptions options, RunOptions run) {
        options.require("checkSystematicErrorRegions",
                union(NEW_RESPONSES, FOLDS, Set.of("search_in", "max_depth", "min_size", "num_sign_flips", "conf_level", "plot")));
        return run(Native.CHECK_SYSTEMATIC_ERROR_REGIONS, model, training, options, run);
    }

    static ModelCheck extrapolation(SavedModel model, DataTable training, DataTable newData, boolean plot, RunOptions run) {
        CheckOptions.Builder options = CheckOptions.builder().plot(plot);
        return run(Native.CHECK_EXTRAPOLATION, model, training, (newData == null ? options : options.newData(newData)).build(), run);
    }

    @SafeVarargs
    private static Set<String> union(Set<String>... sets) {
        Set<String> all = new HashSet<>();
        for (Set<String> set : sets) {
            all.addAll(set);
        }
        return all;
    }

    /** The classes of the model in the order of their codes; null: its response is of numbers (or it is a loaded classification without labels, which takes 0 and 1). */
    private static List<String> classes(SavedModel model) {
        return switch (model) {
            case BartModel m -> m.classLabels() == null ? null : List.of(m.classLabels().negative(), m.classLabels().positive());
            case ExtendedModel m -> m.codedClasses();
            case MulticlassModel m -> m.classLabels();
            case WrapperModel m -> null;
            case BcfModel m -> null;
        };
    }

    /** Holds the engine's model for the time of a call, which also gets the kind of the pointer (BART_OF_MODEL and the values after it). */
    private static <T> T use(SavedModel model, BiFunction<Integer, MemorySegment, T> call) {
        return switch (model) {
            case BartModel m -> m.use(pointer -> call.apply(0, pointer));
            case ExtendedModel m -> m.handle.use(pointer -> call.apply(1, pointer));
            case MulticlassModel m -> m.use(pointer -> call.apply(2, pointer));
            case WrapperModel m -> m.use(pointer -> call.apply(3, pointer));
            case BcfModel m -> m.handle.use(pointer -> call.apply(4, pointer));
        };
    }

    private static ModelCheck run(MethodHandle check, SavedModel model, DataTable training, CheckOptions options, RunOptions run) {
        MemorySegment[] results = new MemorySegment[1];
        use(model, (type, pointer) -> {
            int kind = type;
            CheckOptions.useTable(training, (table, unused) -> options.use(classes(model), (o, arena) -> {
                MemorySegment out = arena.allocate(ADDRESS);
                if (check == Native.CHECK_EXTRAPOLATION) {
                    Native.call(() -> (int) check.invokeExact(kind, pointer, table, o, run.numThreads(), out));
                } else {
                    Native.ProgressCall progress = Native.ProgressCall.of(run);
                    MemorySegment stub = Native.ProgressCall.stub(progress, arena);
                    Native.call(() -> (int) check.invokeExact(kind, pointer, table, o, run.numThreads(), stub, MemorySegment.NULL, out), progress);
                }
                results[0] = out.get(ADDRESS, 0);
            }));
            return null;
        });
        List<ToDoubleFunction<double[]>> functions = options.functions();
        return new ModelCheck(functions.isEmpty() ? results[0] : finish(results[0], functions), options.plot());
    }

    /** Applies the user's statistics to the responses and to every simulated set of them, and frees the unfinished results. */
    private static MemorySegment finish(MemorySegment unfinished, List<ToDoubleFunction<double[]>> functions) {
        try (Arena arena = Arena.ofConfined()) {
            Results r = Results.copy(unfinished);
            double[] y = r.get("y");
            Matrix replicates = r.matrix("replicates");
            double[] simulated = replicates.toArray();
            int n = y.length;
            int sets = replicates.columns();
            double[] observed = new double[functions.size()];
            double[] replicated = new double[functions.size() * sets];
            for (int f = 0; f < observed.length; f++) {
                observed[f] = functions.get(f).applyAsDouble(y.clone());
                for (int s = 0; s < sets; s++) {
                    replicated[f * sets + s] = functions.get(f).applyAsDouble(Arrays.copyOfRange(simulated, s * n, (s + 1) * n));
                }
            }
            MemorySegment ofData = arena.allocateFrom(JAVA_DOUBLE, observed);
            MemorySegment ofSets = arena.allocateFrom(JAVA_DOUBLE, replicated);
            MemorySegment out = arena.allocate(ADDRESS);
            Native.call(() -> (int) Native.FINISH_POSTERIOR_PREDICTIVE.invokeExact(unfinished, ofData, ofSets, observed.length, out));
            return out.get(ADDRESS, 0);
        } finally {
            free(unfinished);
        }
    }

    private MemorySegment open() {
        if (closed) {
            throw new IllegalStateException("the check is closed");
        }
        return handle;
    }

    /**
     * R's name of the check, such as {@code check_calibration}.
     *
     * @return the name
     */
    public String check() {
        return texts.get("check").get(0);
    }

    /**
     * The names of the tables that this check has.
     *
     * @return R's names, such as {@code table} and {@code coverage}
     */
    public List<String> tableNames() {
        return List.copyOf(tables.keySet());
    }

    /**
     * The data frame that R's function returns, of all but the checks of survival and of causal effects. Its columns are, of {@code checkCalibration}, {@code level} (of classes), {@code test},
     * {@code statistic}, {@code df}, {@code p_value}, {@code n}; of {@code logPredictiveDensity}, in one row, {@code log_density}, {@code se}, {@code mean}, {@code n}; of
     * {@code checkPosteriorPredictive} {@code statistic}, {@code observed}, {@code mean}, {@code lower}, {@code upper}, {@code p_value}, {@code num_draws}; of
     * {@code checkSystematicErrorRegions} {@code region}, {@code n}, {@code mean_error}, {@code lower}, {@code upper}, {@code statistic}, {@code p_value}, {@code share_of_mse}; of
     * {@code checkExtrapolation}, a row per new row, {@code dissimilarity}, {@code flagged} (see {@link CheckTable#truths}), {@code nearest} (the index of the nearest training row, from
     * 0; R counts from 1) and {@code outside} (the columns outside of the range of the training data).
     *
     * @return the table, or null
     */
    public CheckTable table() {
        return tables.get("table");
    }

    /**
     * {@code checkCalibration} of classes: the bins of the predicted probabilities, with {@code level}, {@code predicted}, {@code observed}, {@code lower}, {@code upper}, {@code n}.
     *
     * @return the table, or null
     */
    public CheckTable bins() {
        return tables.get("bins");
    }

    /**
     * {@code checkCalibration} of numbers: the histogram of {@link #pit}, with {@code from}, {@code to}, {@code density}, {@code lower}, {@code upper}.
     *
     * @return the table, or null
     */
    public CheckTable histogram() {
        return tables.get("histogram");
    }

    /**
     * {@code checkCalibration} of numbers: the shares of the responses within their prediction intervals, with {@code level}, {@code coverage}, {@code lower}, {@code upper}.
     *
     * @return the table, or null
     */
    public CheckTable coverage() {
        return tables.get("coverage");
    }

    /**
     * {@code checkCalibration} of numbers: the shares of the responses within the prediction intervals of {@code coverageLevel} by the size of the held-out prediction, with {@code from},
     * {@code to}, {@code n}, {@code coverage}, {@code lower}, {@code upper}.
     *
     * @return the table, or null
     */
    public CheckTable coverageByPrediction() {
        return tables.get("coverage_by_prediction");
    }

    /**
     * {@code checkSurvivalPredictions}: {@code measure}, {@code estimate}, {@code lower}, {@code upper}.
     *
     * @return the table, or null
     */
    public CheckTable summary() {
        return tables.get("summary");
    }

    /**
     * {@code checkSurvivalPredictions}: {@code group}, {@code n}, {@code observed}, {@code expected}, {@code statistic}, {@code p_value}.
     *
     * @return the table, or null
     */
    public CheckTable riskGroups() {
        return tables.get("risk_groups");
    }

    /**
     * {@code checkSurvivalPredictions}: the Brier scores, with {@code time}, {@code brier}, {@code brier_km}, {@code scaled_brier}.
     *
     * @return the table, or null
     */
    public CheckTable brier() {
        return tables.get("brier");
    }

    /**
     * {@code checkSurvivalPredictions}: the survival curves of the groups, with {@code group}, {@code time}, {@code predicted}, {@code observed}, {@code lower}, {@code upper},
     * {@code at_risk}.
     *
     * @return the table, or null
     */
    public CheckTable curves() {
        return tables.get("curves");
    }

    /**
     * {@code checkCausalAssumptions}: the propensity scores of both arms, with {@code arm}, {@code n}, {@code effective_n}, {@code min}, {@code median}, {@code max}, {@code outside},
     * {@code flagged}.
     *
     * @return the table, or null
     */
    public CheckTable overlap() {
        return tables.get("overlap");
    }

    /**
     * {@code checkCausalAssumptions}: {@code covariate}, {@code mean_treated}, {@code mean_control}, {@code difference}, {@code weighted_difference}, {@code variance_ratio},
     * {@code weighted_variance_ratio}.
     *
     * @return the table, or null
     */
    public CheckTable balance() {
        return tables.get("balance");
    }

    /**
     * {@code checkCausalAssumptions}: {@code estimand}, {@code estimate}, {@code lower}, {@code upper}, {@code bias_estimate}, {@code bias_interval}, {@code strength_estimate},
     * {@code strength_interval}.
     *
     * @return the table, or null
     */
    public CheckTable sensitivity() {
        return tables.get("sensitivity");
    }

    /**
     * {@code checkCausalAssumptions}: {@code covariate}, {@code difference}, {@code effect}, {@code bias}.
     *
     * @return the table, or null
     */
    public CheckTable benchmarks() {
        return tables.get("benchmarks");
    }

    private Matrix matrix(String name) {
        return numbers.has(name) ? numbers.matrix(name) : null;
    }

    private int[] integers(String name) {
        return numbers.has(name) ? numbers.integers(name) : null;
    }

    /**
     * The fold of each training row, from 1, where folds were used.
     *
     * @return the folds, or null
     */
    public int[] folds() {
        return integers("folds");
    }

    /**
     * {@code checkCalibration} of numbers: the probability integral transform of each record.
     *
     * @return the numbers, or null
     */
    public double[] pit() {
        return numbers.getOrNull("pit");
    }

    /**
     * {@code checkCalibration} of classes: the predicted probabilities, a row per record and a column per class of {@link #levels()}.
     *
     * @return the matrix, or null
     */
    public Matrix pHat() {
        return matrix("p_hat");
    }

    /**
     * {@code checkCalibration} of classes: the classes of the columns of {@link #pHat()}.
     *
     * @return the classes, or null
     */
    public List<String> levels() {
        return texts.get("levels");
    }

    /**
     * {@code checkCalibration} of classes: the expected calibration error of each class in {@link #table()}, in the same order.
     *
     * @return the numbers, or null
     */
    public double[] calibrationError() {
        return numbers.getOrNull("calibration_error");
    }

    /**
     * {@code logPredictiveDensity}: the log predictive density of each record.
     *
     * @return the numbers, or null
     */
    public double[] pointwise() {
        return numbers.getOrNull("pointwise");
    }

    /**
     * {@code checkPosteriorPredictive}: the statistics of the simulated responses, a row per set of them and a column per statistic.
     *
     * @return the matrix, or null
     */
    public Matrix replicated() {
        return matrix("replicated");
    }

    /**
     * {@code checkSurvivalPredictions}: the predicted survival, a row per subject and a column per time of {@link #brier()}.
     *
     * @return the matrix, or null
     */
    public Matrix survival() {
        return matrix("survival");
    }

    /**
     * {@code checkSurvivalPredictions} and {@code checkCausalAssumptions}: the title of the text.
     *
     * @return the title, or null
     */
    public String title() {
        return texts.containsKey("title") ? texts.get("title").get(0) : null;
    }

    /**
     * {@code checkCausalAssumptions}: the propensity score of each training row.
     *
     * @return the numbers, or null
     */
    public double[] propensity() {
        return numbers.getOrNull("propensity");
    }

    /**
     * {@code checkCausalAssumptions}: the weight of each training row; {@code checkExtrapolation}: that of each of {@link #features()}.
     *
     * @return the numbers, or null
     */
    public double[] weights() {
        return numbers.getOrNull("weights");
    }

    /**
     * {@code checkSystematicErrorRegions}: the error of each record.
     *
     * @return the numbers, or null
     */
    public double[] errors() {
        return numbers.getOrNull("errors");
    }

    /**
     * {@code checkSystematicErrorRegions}: the region of each record, a row of {@link #table()} from 1.
     *
     * @return the regions, or null
     */
    public int[] regionOfRecord() {
        return integers("region_of_record");
    }

    /**
     * {@code checkExtrapolation}: the dissimilarity above which a row is flagged.
     *
     * @return the number, or null
     */
    public Double threshold() {
        return numbers.has("threshold") ? (Double) numbers.scalar("threshold") : null;
    }

    /**
     * {@code checkExtrapolation}: the dissimilarity of the training rows, which the threshold comes from.
     *
     * @return the numbers, or null
     */
    public double[] training() {
        return numbers.getOrNull("training");
    }

    /**
     * {@code checkExtrapolation}: the names of the features that {@link #weights()} belong to.
     *
     * @return the names, or null
     */
    public List<String> features() {
        return texts.get("features");
    }

    /**
     * R's plot of a check that has one; null without {@code plot}, of {@code logPredictiveDensity}, which has none, and of the checks that have several.
     *
     * @return the figure, which {@link #close()} frees
     * @see #figures()
     */
    public Figure figure() {
        return figure;
    }

    /**
     * R's plots of a check that has several, by name: {@code brier} and {@code risk_groups} of {@code checkSurvivalPredictions}; {@code overlap}, {@code balance} and
     * {@code sensitivity} of {@code checkCausalAssumptions}. Empty for the others and without {@code plot}.
     *
     * @return the figures, which {@link #close()} frees
     */
    public Map<String, Figure> figures() {
        return figures;
    }

    /**
     * Makes R's plots anew, for a check made without {@code plot}.
     *
     * @return the figures, in the order of {@link #figures()}; yours to close
     */
    public synchronized List<Figure> plot() {
        MemorySegment results = open();
        int count = Native.get(() -> (int) Native.NUM_CHECK_FIGURES.invokeExact(results));
        List<Figure> drawn = new ArrayList<>();
        try (Arena arena = Arena.ofConfined()) {
            MemorySegment out = arena.allocate(ADDRESS);
            for (int i = 0; i < count; i++) {
                int which = i;
                Native.call(() -> (int) Native.PLOT_CHECK.invokeExact(results, which, out));
                drawn.add(new Figure(out.get(ADDRESS, 0)));
            }
        }
        return drawn;
    }

    /**
     * What R prints, with other digits.
     *
     * @param digits the number of significant digits; 0 for R's default
     * @return the text, with the ends of its lines
     */
    public synchronized String text(int digits) {
        MemorySegment results = open();
        return Native.text((buffer, size) -> (int) Native.CHECK_TEXT.invokeExact(results, digits, buffer, size));
    }

    /** What R prints: the tables of the checks of survival and causal effects, else the data frame. After {@link #close()} only the name of the check. */
    @Override
    public synchronized String toString() {
        return closed ? "ModelCheck[" + check() + ", closed]" : text(0);
    }

    /** Frees the figures and the engine's results. Closing it again does nothing. */
    @Override
    public synchronized void close() {
        closed = true;
        cleanable.clean();
        if (figure != null) {
            figure.close();
        }
        figures.values().forEach(Figure::close);
    }
}
