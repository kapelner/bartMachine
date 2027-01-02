package io.github.kapelner.bartmachine;

import static java.lang.foreign.ValueLayout.ADDRESS;
import static java.lang.foreign.ValueLayout.JAVA_DOUBLE;
import static java.lang.foreign.ValueLayout.JAVA_INT;

import java.lang.foreign.Arena;
import java.lang.foreign.MemorySegment;
import java.util.Arrays;
import java.util.List;
import java.util.Objects;

/**
 * Test data for the held-out errors of {@code summary} and {@code summaryValues}, R's {@code summary(new_data = , new_y = )}: rows that the model was
 * not fitted to (this is not checked) and their responses. The errors are, for a regression, {@code held_out_rmse} and {@code held_out_coverage} (the
 * share of responses within their 95% prediction interval), both on the scale of the response also for a model of its logarithm; else
 * {@code held_out_misclassification_error} and {@code held_out_brier_score}; and {@code held_out_n}, the rows. A model with a censored response has none.
 */
public final class HeldOutData {
    private final DataTable newData;
    private final double[] numbers;
    private final String[] labels;

    private HeldOutData(DataTable newData, double[] numbers, String[] labels) {
        this.newData = Objects.requireNonNull(newData);
        this.numbers = numbers;
        this.labels = labels;
        int given = numbers != null ? numbers.length : labels.length;
        if (given != newData.rows()) {
            throw new IllegalArgumentException("newY needs one value for every row of newData");
        }
    }

    /**
     * Test data of a regression.
     *
     * @param newData rows with the columns of the training data
     * @param newY their responses
     * @return the test data
     */
    public static HeldOutData of(DataTable newData, double[] newY) {
        return new HeldOutData(newData, newY.clone(), null);
    }

    /**
     * Test data of a model of classes or of an ordinal response.
     *
     * @param newData rows with the columns of the training data
     * @param newY their classes, by the names that the model has
     * @return the test data
     */
    public static HeldOutData of(DataTable newData, String[] newY) {
        return new HeldOutData(newData, null, newY.clone());
    }

    /** The codes of the classes: their places in the list. Null: the responses of a regression. */
    private double[] codes(List<String> classes) {
        if ((classes == null) != (labels == null)) {
            throw new IllegalArgumentException(classes == null ? "the response of a regression is an array of numbers" : "the response of this model is an array of labels");
        }
        if (classes == null) {
            return numbers;
        }
        BartModel.checkClasses(labels, classes);
        return Arrays.stream(labels).mapToDouble(classes::indexOf).toArray();
    }

    /** A function of the engine that makes the errors: of the table, the responses and where the results go. */
    @FunctionalInterface
    interface Call {
        int run(MemorySegment table, MemorySegment y, MemorySegment out) throws Throwable;
    }

    /** What the engine's errors make of the text of a summary, or without one their numbers. classes: the place of each is its code; null: a regression. */
    private Object errors(List<String> classes, boolean asIntegers, String summary, RunOptions run, Call call) {
        double[] y = codes(classes);
        Object[] result = new Object[1];
        Results[] errors = new Results[1];
        newData.use((table, arena) -> {
            MemorySegment codes = asIntegers ? arena.allocateFrom(JAVA_INT, Arrays.stream(y).mapToInt(v -> (int) v).toArray()) : arena.allocateFrom(JAVA_DOUBLE, y);
            MemorySegment out = arena.allocate(ADDRESS);
            Native.call(() -> call.run(table, codes, out));
            MemorySegment held = out.get(ADDRESS, 0);
            String text = null;
            try {
                if (summary != null) {
                    MemorySegment given = arena.allocateFrom(summary);
                    text = Native.text((buffer, size) -> (int) Native.SUMMARY_WITH_HELD_OUT.invokeExact(given, held, buffer, size));
                }
            } finally {
                errors[0] = Results.take(held); // which frees them
                result[0] = summary == null ? errors[0] : text;
            }
        });
        Bart.warnOfUnreliableMeans(errors[0], newData.rows(), run);
        return result[0];
    }

    String in(String summary, List<String> classes, boolean asIntegers, Call call) {
        return in(summary, classes, asIntegers, RunOptions.defaults(), call);
    }

    /** run: whether it is verbose, for the warning about the means of a model of log(y). */
    String in(String summary, List<String> classes, boolean asIntegers, RunOptions run, Call call) {
        return (String) errors(classes, asIntegers, summary, run, call);
    }

    Results values(List<String> classes, boolean asIntegers, Call call) {
        return values(classes, asIntegers, RunOptions.defaults(), call);
    }

    Results values(List<String> classes, boolean asIntegers, RunOptions run, Call call) {
        return (Results) errors(classes, asIntegers, null, run, call);
    }
}
