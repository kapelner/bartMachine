package io.github.kapelner.bartmachine;

import static java.lang.foreign.ValueLayout.ADDRESS;
import static java.lang.foreign.ValueLayout.JAVA_DOUBLE;
import static java.lang.foreign.ValueLayout.JAVA_INT;

import java.lang.foreign.Arena;
import java.lang.foreign.MemoryLayout.PathElement;
import java.lang.foreign.MemorySegment;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.function.ToDoubleFunction;

/**
 * The settings of the checks of fitted models, such as {@link SavedModel#checkCalibration} and {@link SavedModel#checkSurvivalPredictions}: R's arguments of these
 * functions. What is not set has R's default. Each check has some of the settings, named at each of them, and refuses the others, as R does.
 *
 * {@snippet :
 * CheckOptions options = CheckOptions.builder().kFolds(10).seed(1).build();
 * }
 */
public final class CheckOptions {
    private static final long SIZE = Native.CHECK_OPTIONS.byteSize();
    private static final CheckOptions DEFAULTS = builder().build();

    /** What was set, by the names of bart_check_options; besides these "plot" and, as "statistics", a list of Statistic. */
    private final Map<String, Object> values;

    private CheckOptions(Map<String, Object> values) {
        this.values = values;
    }

    /** A statistic of the responses: a built-in one or the user's function, and the name that the user gave it, or null. */
    record Statistic(String builtIn, ToDoubleFunction<double[]> function, String name) {}

    /**
     * R's defaults.
     *
     * @return the defaults
     */
    public static CheckOptions defaults() {
        return DEFAULTS;
    }

    /**
     * Starts from R's defaults.
     *
     * @return a builder
     */
    public static Builder builder() {
        return new Builder();
    }

    boolean plot() {
        return !Boolean.FALSE.equals(values.get("plot"));
    }

    /** The user's own statistics, in their order. */
    List<ToDoubleFunction<double[]>> functions() {
        return statistics().stream().<ToDoubleFunction<double[]>>map(Statistic::function).filter(Objects::nonNull).toList();
    }

    @SuppressWarnings("unchecked")
    private List<Statistic> statistics() {
        return (List<Statistic>) values.getOrDefault("statistics", List.of());
    }

    /** Refuses settings that the check does not have. */
    void require(String check, Set<String> has) {
        for (String name : values.keySet()) {
            if (!has.contains(name)) {
                throw new IllegalArgumentException(check + "() has no " + switch (name) {
                    case "out_of_fold" -> "predictions";
                    case "model_propensity" -> "propensity";
                    default -> name;
                });
            }
        }
    }

    /** What to do with a bart_check_options. */
    @FunctionalInterface
    interface Use {
        void run(MemorySegment options, Arena arena);
    }

    /** Makes the engine's options for the time of a call. classes: the place of each is its code; null: the response is of numbers. */
    void use(List<String> classes, Use use) {
        table("new_data", newData -> table("search_in", searchIn -> {
            try (Arena arena = Arena.ofConfined()) {
                MemorySegment o = arena.allocate(Native.CHECK_OPTIONS);
                Native.get(() -> {
                    Native.CHECK_OPTIONS_DEFAULT.invokeExact(o, SIZE);
                    return null;
                });
                o.set(ADDRESS, at("new_data"), newData);
                o.set(ADDRESS, at("search_in"), searchIn);
                values.forEach((name, value) -> {
                    switch (value) {
                        case Integer v -> o.set(JAVA_INT, at(name), v);
                        case Double v -> o.set(JAVA_DOUBLE, at(name), v);
                        case double[] v -> array(o, name, arena.allocateFrom(JAVA_DOUBLE, name.equals("new_y") ? numbers(v, classes) : v), v.length);
                        case int[] v -> array(o, name, arena.allocateFrom(JAVA_INT, v), v.length);
                        case String[] v -> array(o, name, arena.allocateFrom(JAVA_DOUBLE, codes(v, classes)), v.length);
                        default -> { } // the tables, the statistics and the plot
                    }
                });
                if (values.containsKey("seed")) {
                    o.set(JAVA_INT, at("has_seed"), 1);
                }
                List<Statistic> statistics = statistics();
                if (!statistics.isEmpty()) {
                    array(o, "statistics", texts(statistics.stream().map(Statistic::builtIn).toList(), arena), statistics.size());
                    o.set(ADDRESS, at("statistic_names"), texts(statistics.stream().map(Statistic::name).toList(), arena));
                }
                use.run(o, arena);
            }
        }));
    }

    private static long at(String name) {
        return Native.CHECK_OPTIONS.byteOffset(PathElement.groupElement(name));
    }

    private static void array(MemorySegment options, String name, MemorySegment values, int length) {
        options.set(ADDRESS, at(name), length == 0 ? MemorySegment.NULL : values);
        options.set(JAVA_INT, at("num_" + name), length);
    }

    private static MemorySegment texts(List<String> texts, Arena arena) {
        MemorySegment out = arena.allocate(ADDRESS, texts.size());
        for (int i = 0; i < texts.size(); i++) {
            out.setAtIndex(ADDRESS, i, texts.get(i) == null ? MemorySegment.NULL : arena.allocateFrom(texts.get(i)));
        }
        return out;
    }

    @FunctionalInterface
    private interface UseTable {
        void run(MemorySegment table);
    }

    private void table(String name, UseTable use) {
        useTable((DataTable) values.get(name), (table, arena) -> use.run(table));
    }

    /** A table that may be missing: a null pointer then. */
    static void useTable(DataTable data, DataTable.Use use) {
        if (data != null) {
            data.use(use);
            return;
        }
        try (Arena arena = Arena.ofConfined()) {
            use.run(MemorySegment.NULL, arena);
        }
    }

    private static double[] numbers(double[] newY, List<String> classes) {
        if (classes != null) {
            throw new IllegalArgumentException("the response of this model is an array of labels");
        }
        return newY;
    }

    private static double[] codes(String[] newY, List<String> classes) {
        if (classes == null) {
            throw new IllegalArgumentException("the response of this model is an array of numbers");
        }
        BartModel.checkClasses(newY, classes);
        return Arrays.stream(newY).mapToDouble(classes::indexOf).toArray();
    }

    /** Sets {@link CheckOptions}. */
    public static final class Builder {
        private final Map<String, Object> values = new LinkedHashMap<>();
        private final List<Statistic> statistics = new ArrayList<>();

        private Builder() {}

        private Builder set(String name, Object value) {
            values.put(name, Objects.requireNonNull(value, name));
            return this;
        }

        /**
         * Data that the model was not fitted to (this is not checked), with {@link #newY(double...)} or, of survival, {@link #newTime} and {@link #newEvent}. Without them each
         * fold of the training data is predicted by a model of the others. Of {@code checkCalibration}, {@code logPredictiveDensity}, {@code checkSurvivalPredictions} and
         * {@code checkSystematicErrorRegions}.
         *
         * @param newData rows with the columns of the training data
         * @return this builder
         */
        public Builder newData(DataTable newData) {
            return set("new_data", newData);
        }

        /**
         * The responses of the rows of {@link #newData}, of a model of numbers. Of {@code checkCalibration}, {@code logPredictiveDensity} and {@code checkSystematicErrorRegions}.
         *
         * @param newY a number per row
         * @return this builder
         */
        public Builder newY(double... newY) {
            return set("new_y", newY.clone());
        }

        /**
         * The classes or levels of the rows of {@link #newData}, of a model of classes or of an ordinal response. Of the same checks as {@link #newY(double...)}.
         *
         * @param newY their names, as the model has them
         * @return this builder
         */
        public Builder newY(String... newY) {
            return set("new_y", newY.clone());
        }

        /**
         * Counts: the exposures of the rows of {@link #newData}. Of the same checks as {@link #newY(double...)}.
         *
         * @param newExposure a positive number per row, or one for all
         * @return this builder
         */
        public Builder newExposure(double... newExposure) {
            return set("new_exposure", newExposure.clone());
        }

        /**
         * Models with censored responses: the upper ends of the responses of {@link #newData}, whose lower ends are {@link #newY(double...)}; infinite for a right-censored one.
         * Without them all are observed. Of {@code checkCalibration} and {@code logPredictiveDensity}.
         *
         * @param newYUpper a number per row
         * @return this builder
         */
        public Builder newYUpper(double... newYUpper) {
            return set("new_y_upper", newYUpper.clone());
        }

        /**
         * Of {@code checkSurvivalPredictions}: the times of the rows of {@link #newData}, of an event or of the end of the observation.
         *
         * @param newTime a time per row
         * @return this builder
         */
        public Builder newTime(double... newTime) {
            return set("new_time", newTime.clone());
        }

        /**
         * Of {@code checkSurvivalPredictions}: whether the rows of {@link #newData} had the event.
         *
         * @param newEvent per row 1 for an event, 0 for a censored time
         * @return this builder
         */
        public Builder newEvent(int... newEvent) {
            return set("new_event", newEvent.clone());
        }

        /**
         * The number of random folds of the training data, 5 by default. Of all checks but {@code checkExtrapolation}.
         *
         * @param kFolds at least 2; {@link Double#POSITIVE_INFINITY}: leave-one-out
         * @return this builder
         */
        public Builder kFolds(double kFolds) {
            return set("k_folds", kFolds);
        }

        /**
         * The fold of each training row, in the place of random folds. Of all checks but {@code checkExtrapolation}.
         *
         * @param foldsVec any numbers, one per training row
         * @return this builder
         */
        public Builder foldsVec(int... foldsVec) {
            return set("folds_vec", foldsVec.clone());
        }

        /**
         * The probability of the intervals: 0.95 by default, or, of {@code checkCausalAssumptions}, that of the model. Of all checks but {@code logPredictiveDensity} and
         * {@code checkExtrapolation}.
         *
         * @param confLevel between 0 and 1
         * @return this builder
         */
        public Builder confLevel(double confLevel) {
            return set("conf_level", confLevel);
        }

        /**
         * The seed of the folds, of their models and of the simulated numbers; a fresh one by default. Of all checks but {@code checkExtrapolation}.
         *
         * @param seed the seed
         * @return this builder
         */
        public Builder seed(int seed) {
            return set("seed", seed);
        }

        /**
         * Whether the result has R's figures, as it has by default. Of all checks but {@code logPredictiveDensity}, which has none.
         *
         * @param plot whether it has
         * @return this builder
         */
        public Builder plot(boolean plot) {
            return set("plot", plot);
        }

        /**
         * Of {@code checkCalibration}: the number of bins of the histogram or of the predicted probabilities, 10 by default.
         *
         * @param numBins at least 2
         * @return this builder
         */
        public Builder numBins(int numBins) {
            return set("num_bins", numBins);
        }

        /**
         * Of {@code checkPosteriorPredictive}: adds built-in statistics of the responses. Without any statistic R's choice for the model is taken.
         *
         * @param statistics of {@code mean}, {@code variance}, {@code skewness}, {@code min}, {@code max} and {@code share_zeros}
         * @return this builder
         */
        public Builder statistics(String... statistics) {
            for (String statistic : statistics) {
                statistic(null, statistic);
            }
            return this;
        }

        /**
         * Of {@code checkPosteriorPredictive}: adds a built-in statistic under another name.
         *
         * @param name the name in the results, or null for that of the statistic
         * @param statistic one of the names of {@link #statistics}
         * @return this builder
         */
        public Builder statistic(String name, String statistic) {
            statistics.add(new Statistic(Objects.requireNonNull(statistic), null, name));
            return this;
        }

        /**
         * Of {@code checkPosteriorPredictive}: adds a statistic of your own. It is called on the thread of the check, once with the responses and once with each simulated set of them.
         *
         * @param name the name in the results, or null for R's
         * @param statistic a function of the responses, in the order of the training rows
         * @return this builder
         */
        public Builder statistic(String name, ToDoubleFunction<double[]> statistic) {
            statistics.add(new Statistic(null, Objects.requireNonNull(statistic), name));
            return this;
        }

        /**
         * Of {@code checkPosteriorPredictive}: the model that simulates the responses.
         *
         * @param predictions {@code in_sample} (the default): the model itself; {@code out_of_fold}: for each fold a model of the others
         * @return this builder
         */
        public Builder predictions(String predictions) {
            return set("out_of_fold", place("predictions", predictions, "in_sample", "out_of_fold"));
        }

        /**
         * Of {@code checkPosteriorPredictive}: the number of simulated sets of responses, 1000 by default.
         *
         * @param numDraws at least 1
         * @return this builder
         */
        public Builder numDraws(int numDraws) {
            return set("num_draws", numDraws);
        }

        /**
         * Of {@code checkSurvivalPredictions}: the times at which the predictions are compared; chosen from the data by default.
         *
         * @param times increasing
         * @return this builder
         */
        public Builder times(double... times) {
            return set("times", times.clone());
        }

        /**
         * Of {@code checkCalibration}: the level of the prediction intervals whose coverage is given by the size of the prediction, 0.9 by default.
         *
         * @param coverageLevel between 0 and 1
         * @return this builder
         */
        public Builder coverageLevel(double coverageLevel) {
            return set("coverage_level", coverageLevel);
        }

        /**
         * Of {@code checkSurvivalPredictions}: the number of groups of predicted risk, 3 by default. Of {@code checkCalibration}: the number of groups by the size of the prediction, 4 by
         * default.
         *
         * @param numGroups at least 1
         * @return this builder
         */
        public Builder numGroups(int numGroups) {
            return set("num_groups", numGroups);
        }

        /**
         * Of {@code checkSurvivalPredictions}, for a regression with censored responses: whether it is one of the logarithm of the time, as by default.
         *
         * @param logScale whether it is
         * @return this builder
         */
        public Builder logScale(boolean logScale) {
            return set("log_scale", logScale ? 1 : 0);
        }

        /**
         * Of {@code checkCausalAssumptions}: the average effect that the weights are for.
         *
         * @param estimand {@code ATE} (the default), {@code ATT} or {@code ATC}
         * @return this builder
         */
        public Builder estimand(String estimand) {
            return set("estimand", place("estimand", estimand, "ATE", "ATT", "ATC"));
        }

        /**
         * Of {@code checkCausalAssumptions}: the propensity scores, in the place of those given to the model or estimated out of fold.
         *
         * @param propensity a probability of treatment per training row
         * @return this builder
         */
        public Builder propensity(double... propensity) {
            values.remove("model_propensity");
            return set("propensity", propensity.clone());
        }

        /**
         * Of {@code checkCausalAssumptions}: takes the propensity scores of the model itself.
         *
         * @param propensity {@code model}
         * @return this builder
         */
        public Builder propensity(String propensity) {
            place("propensity", propensity, "model");
            values.remove("propensity");
            return set("model_propensity", 1);
        }

        /**
         * Of {@code checkSystematicErrorRegions}: other columns to search for regions in than those of the model.
         *
         * @param searchIn a row per record
         * @return this builder
         */
        public Builder searchIn(DataTable searchIn) {
            return set("search_in", searchIn);
        }

        /**
         * Of {@code checkSystematicErrorRegions}: the most conditions of a region, 2 by default.
         *
         * @param maxDepth at least 1
         * @return this builder
         */
        public Builder maxDepth(int maxDepth) {
            return set("max_depth", maxDepth);
        }

        /**
         * Of {@code checkSystematicErrorRegions}: the fewest records of a region; the larger of 10 and 5% of the records by default.
         *
         * @param minSize at least 1
         * @return this builder
         */
        public Builder minSize(int minSize) {
            return set("min_size", minSize);
        }

        /**
         * Of {@code checkSystematicErrorRegions}: the number of random changes of the errors' signs behind the p-values, 199 by default.
         *
         * @param numSignFlips at least 1
         * @return this builder
         */
        public Builder numSignFlips(int numSignFlips) {
            return set("num_sign_flips", numSignFlips);
        }

        private static int place(String what, String given, String... names) {
            int at = Arrays.asList(names).indexOf(given);
            if (at < 0) {
                throw new IllegalArgumentException(what + " must be \"" + String.join("\" or \"", names) + "\", not \"" + given + "\"");
            }
            return at;
        }

        /**
         * The settings.
         *
         * @return the settings
         */
        public CheckOptions build() {
            Map<String, Object> copy = new LinkedHashMap<>(values);
            if (!statistics.isEmpty()) {
                copy.put("statistics", List.copyOf(statistics));
            }
            return new CheckOptions(copy);
        }
    }
}
