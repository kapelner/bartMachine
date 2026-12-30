package io.github.kapelner.bartmachine;

import java.util.Arrays;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * A table of a {@link ModelCheck}, a data frame in R: columns of numbers or texts under R's names, in R's order.
 */
public final class CheckTable {
    private final Map<String, Object> columns; // double[] or List<String>
    private final int rows;

    CheckTable(Map<String, Object> columns) {
        this.columns = new LinkedHashMap<>(columns);
        rows = columns.values().stream().findFirst().map(c -> c instanceof double[] v ? v.length : ((List<?>) c).size()).orElse(0);
    }

    /**
     * The names of the columns.
     *
     * @return the names, in R's order
     */
    public List<String> names() {
        return List.copyOf(columns.keySet());
    }

    /**
     * The number of rows.
     *
     * @return the number
     */
    public int rows() {
        return rows;
    }

    private Object column(String name) {
        Object column = columns.get(name);
        if (column == null) {
            throw new IllegalArgumentException("the table has no column \"" + name + "\"; it has " + columns.keySet());
        }
        return column;
    }

    /**
     * A column of numbers. A missing one (R's {@code NA}) is NaN.
     *
     * @param name the name of the column
     * @return a copy of its numbers, one per row
     * @throws IllegalArgumentException if there is no such column, or it has texts
     */
    public double[] numbers(String name) {
        if (column(name) instanceof double[] values) {
            return values.clone();
        }
        throw new IllegalArgumentException("the column \"" + name + "\" has texts");
    }

    /**
     * A column of texts.
     *
     * @param name the name of the column
     * @return its texts, one per row
     * @throws IllegalArgumentException if there is no such column, or it has numbers
     */
    @SuppressWarnings("unchecked")
    public List<String> texts(String name) {
        if (column(name) instanceof List<?> values) {
            return (List<String>) values;
        }
        throw new IllegalArgumentException("the column \"" + name + "\" has numbers");
    }

    /**
     * A column of truth values, such as {@code flagged} of {@code checkExtrapolation}, whose {@link #numbers} are 1, 0 and NaN.
     *
     * @param name the name of the column
     * @return a value per row, null where it is missing
     */
    public Boolean[] truths(String name) {
        return Arrays.stream(numbers(name)).mapToObj(v -> Double.isNaN(v) ? null : (Boolean) (v != 0)).toArray(Boolean[]::new);
    }

    @Override
    public String toString() {
        return "CheckTable[" + rows + " rows, columns " + columns.keySet() + "]";
    }
}
