package io.github.kapelner.bartmachine;

import java.util.Arrays;
import java.util.Comparator;
import java.util.HashSet;
import java.util.List;
import java.util.Objects;
import java.util.TreeSet;

/**
 * What a model predicts: {@linkplain #numeric numbers} for regression, {@linkplain #classes(String[]) two classes} for classification, or three or
 * more classes for a {@link MulticlassModel}.
 */
public final class Response {
    private final double[] values;
    private final ClassLabels labels;
    private final List<String> classes;

    private Response(double[] values, ClassLabels labels, List<String> classes) {
        this.values = values;
        this.labels = labels;
        this.classes = classes;
    }

    /**
     * Numbers, for regression.
     *
     * @param values one per row of the data
     * @return the response
     */
    public static Response numeric(double[] values) {
        return new Response(values.clone(), null, null);
    }

    /**
     * Classes. Of two, the second one, sorted by the bytes of their text, is that whose probability is predicted. Three or more make a
     * {@link MulticlassModel}, whose classes are sorted the same way.
     *
     * @param values one per row of the data, with two or more different values
     * @return the response
     */
    public static Response classes(String[] values) {
        return classes(Arrays.asList(values), DataTable.BY_BYTES, null);
    }

    /**
     * Two classes.
     *
     * @param values one per row of the data, with two different values
     * @param positive the one whose probability is predicted
     * @return the response
     */
    public static Response classes(String[] values, String positive) {
        return classes(Arrays.asList(values), DataTable.BY_BYTES, Objects.requireNonNull(positive));
    }

    /**
     * Classes given as numbers, such as 0 and 1. Of two, the probability of the larger one is predicted; three or more are sorted by size.
     *
     * @param values one per row of the data, with two or more different values
     * @return the response
     */
    public static Response classes(int[] values) {
        return classes(Arrays.stream(values).mapToObj(String::valueOf).toList(), Comparator.comparingInt(Integer::parseInt), null);
    }

    /**
     * Two classes, {@code false} and {@code true}. The probability of {@code true} is predicted.
     *
     * @param values one per row of the data
     * @return the response
     */
    public static Response classes(boolean[] values) {
        String[] text = new String[values.length];
        for (int i = 0; i < values.length; i++) {
            text[i] = String.valueOf(values[i]);
        }
        return classes(text);
    }

    private static Response classes(List<String> values, Comparator<String> order, String positive) {
        TreeSet<String> found = new TreeSet<>(order);
        for (String v : new HashSet<>(values)) {
            found.add(Objects.requireNonNull(v, "the response has a missing value"));
        }
        if (found.size() < 2) {
            throw new IllegalArgumentException("the response must have at least two classes, not " + found.size());
        }
        if (found.size() > 2) {
            if (positive != null) {
                throw new IllegalArgumentException("a response of more than two classes has no positive class");
            }
            List<String> all = List.copyOf(found);
            return new Response(values.stream().mapToDouble(all::indexOf).toArray(), null, all);
        }
        if (positive != null && !found.contains(positive)) {
            throw new IllegalArgumentException("\"" + positive + "\" is not a class of the response");
        }
        String one = positive == null ? found.last() : positive;
        String zero = found.first().equals(one) ? found.last() : found.first();
        return new Response(values.stream().mapToDouble(v -> v.equals(one) ? 1 : 0).toArray(), new ClassLabels(zero, one), null);
    }

    /**
     * The number of values.
     *
     * @return the number of values
     */
    public int size() {
        return values.length;
    }

    /**
     * The classes of a response of three or more classes, sorted, or null.
     *
     * @return the classes
     */
    public List<String> classes() {
        return classes;
    }

    boolean isMulticlass() {
        return classes != null;
    }

    /**
     * The two classes, or null for regression or more than two classes.
     *
     * @return the classes
     */
    public ClassLabels classLabels() {
        return labels;
    }

    double[] values() {
        return values;
    }

    boolean isClassification() {
        return labels != null;
    }
}
