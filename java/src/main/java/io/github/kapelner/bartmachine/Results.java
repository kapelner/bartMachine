package io.github.kapelner.bartmachine;

import static java.lang.foreign.ValueLayout.JAVA_DOUBLE;

import java.lang.foreign.MemorySegment;
import java.util.Arrays;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.function.UnaryOperator;

/**
 * Named arrays of numbers, the results of a {@link WrapperModel}, of {@link BartModel#extractRawNodeData}, of {@link BartModel#bartMachineConvergenceDiagnostics()} and of
 * {@link Bart#bartMachineClassesCV}, copied from the engine once. The names are R's where R has them, and every name and
 * its meaning is listed in {@code bindings/c/bart.h} at {@code bart_wrapper_summary()} and the functions after it. A vector has one dimension, a matrix
 * two (rows, then columns); a matrix is stored column by column, as {@link Matrix} is.
 */
public final class Results {
    /**
     * One named array.
     *
     * @param name its name
     * @param dims its dimensions: one for a vector, rows and columns for a matrix
     * @param values its numbers, column by column
     */
    public record Array(String name, long[] dims, double[] values) {
        @Override
        public String toString() {
            return name + Arrays.toString(dims);
        }
    }

    private final Map<String, Array> arrays;

    private Results(Map<String, Array> arrays) {
        this.arrays = arrays;
    }

    /** Copies the engine's results and frees them. */
    static Results take(MemorySegment results) {
        try {
            return copy(results);
        } finally {
            Native.get(() -> {
                Native.RESULTS_FREE.invokeExact(results);
                return null;
            });
        }
    }

    /** Copies the engine's results. */
    static Results copy(MemorySegment results) {
        Map<String, Array> arrays = new LinkedHashMap<>();
        int count = Native.get(() -> (int) Native.RESULTS_COUNT.invokeExact(results));
        for (int i = 0; i < count; i++) {
            int at = i;
            String name = Native.get(() -> Native.string((MemorySegment) Native.RESULTS_NAME.invokeExact(results, at)));
            int numDims = Native.get(() -> (int) Native.RESULTS_NUM_DIMS.invokeExact(results, at));
            long[] dims = new long[numDims];
            for (int d = 0; d < numDims; d++) {
                int dim = d;
                dims[d] = Native.get(() -> (long) Native.RESULTS_DIM.invokeExact(results, at, dim));
            }
            long length = Native.get(() -> (long) Native.RESULTS_LENGTH.invokeExact(results, at));
            BartModel.checkedSize(length, 1);
            MemorySegment values = Native.get(() -> (MemorySegment) Native.RESULTS_VALUES.invokeExact(results, at));
            double[] copy = length == 0 ? new double[0] : values.reinterpret(length * Double.BYTES).toArray(JAVA_DOUBLE);
            arrays.put(name, new Array(name, dims, copy));
        }
        return new Results(arrays);
    }

    /** The texts of an entry of the engine's results, null if there is none of this name. The copy of the results has no texts. */
    static List<String> texts(MemorySegment results, String name) {
        int count = Native.get(() -> (int) Native.RESULTS_COUNT.invokeExact(results));
        for (int i = 0; i < count; i++) {
            int at = i;
            if (name.equals(Native.get(() -> Native.string((MemorySegment) Native.RESULTS_NAME.invokeExact(results, at))))) {
                long length = Native.get(() -> (long) Native.RESULTS_NUM_TEXTS.invokeExact(results, at));
                return ExtendedModel.texts((int) length, j -> Native.get(() -> Native.string((MemorySegment) Native.RESULTS_TEXT.invokeExact(results, at, (long) j))));
            }
        }
        return null;
    }

    /**
     * The same results with {@code by} added to every number of the named arrays that are present (NaN stays NaN): the engine numbers some
     * indexes from 1, as R does, and this package numbers every index from 0.
     */
    Results shifted(double by, String... names) {
        Map<String, Array> copy = new LinkedHashMap<>(arrays);
        for (String name : names) {
            Array a = copy.get(name);
            if (a != null) {
                double[] values = a.values().clone();
                for (int i = 0; i < values.length; i++) {
                    values[i] += by;
                }
                copy.put(name, new Array(name, a.dims(), values));
            }
        }
        return new Results(copy);
    }

    /** These arrays and then the others. */
    Results with(Results others) {
        Map<String, Array> all = new LinkedHashMap<>(arrays);
        all.putAll(others.arrays);
        return new Results(all);
    }

    /** The arrays under other names, without those for which {@code name} gives null. */
    Results renamed(UnaryOperator<String> name) {
        Map<String, Array> out = new LinkedHashMap<>();
        for (Array a : arrays.values()) {
            String to = name.apply(a.name());
            if (to != null) {
                out.put(to, new Array(to, a.dims(), a.values()));
            }
        }
        return new Results(out);
    }

    /** The numbers of an array of whole numbers. */
    int[] integers(String name) {
        return Arrays.stream(array(name).values()).mapToInt(v -> (int) v).toArray();
    }

    /** The numbers of an array, or null if there is none of this name. */
    double[] getOrNull(String name) {
        return has(name) ? get(name) : null;
    }

    /**
     * The names of the arrays, in the engine's order.
     *
     * @return the names
     */
    public List<String> names() {
        return List.copyOf(arrays.keySet());
    }

    /**
     * Whether there is an array of this name.
     *
     * @param name a name
     * @return whether there is one
     */
    public boolean has(String name) {
        return arrays.containsKey(name);
    }

    /**
     * The array of this name.
     *
     * @param name a name
     * @return the array
     * @throws IllegalArgumentException if there is none of this name
     */
    public Array array(String name) {
        Array a = arrays.get(name);
        if (a == null) {
            throw new IllegalArgumentException("the results have no \"" + name + "\"; they have " + arrays.keySet());
        }
        return a;
    }

    /**
     * The numbers of an array, column by column for a matrix.
     *
     * @param name a name
     * @return a copy of the numbers
     */
    public double[] get(String name) {
        return array(name).values().clone();
    }

    /**
     * The one number of an array of length 1.
     *
     * @param name a name
     * @return the number
     */
    public double scalar(String name) {
        double[] v = array(name).values();
        if (v.length != 1) {
            throw new IllegalArgumentException("\"" + name + "\" has " + v.length + " numbers, not one");
        }
        return v[0];
    }

    /**
     * An array of two dimensions as a matrix.
     *
     * @param name a name
     * @return the matrix
     */
    public Matrix matrix(String name) {
        Array a = array(name);
        if (a.dims().length != 2) {
            throw new IllegalArgumentException("\"" + name + "\" is not a matrix");
        }
        return new Matrix((int) a.dims()[0], (int) a.dims()[1], a.values().clone());
    }

    @Override
    public String toString() {
        return "Results" + arrays.values();
    }
}
