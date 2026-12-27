package io.github.kapelner.bartmachine;

import static java.lang.foreign.ValueLayout.ADDRESS;
import static java.lang.foreign.ValueLayout.JAVA_DOUBLE;
import static java.lang.foreign.ValueLayout.JAVA_INT;

import java.lang.foreign.Arena;
import java.lang.foreign.MemorySegment;
import java.lang.ref.Reference;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collection;
import java.util.Comparator;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.TreeSet;

/**
 * Predictors: columns of numbers and factors, with names. It is immutable, holds copies of what it is given, and can be used by several threads.
 *
 * <p>New data for a model need its training columns, found by name, in any order; other columns are ignored. The levels of a factor are sorted by the
 * bytes of their UTF-8 text. New data need not have all levels of the training data. A level that the training data did not have is none of theirs;
 * that is not the same as a missing value.
 */
public final class DataTable {
    /** Numbers are off the heap, so that the engine reads them without another copy; codes are -1 where the value is missing. */
    private record Column(String name, MemorySegment numbers, int[] codes, List<String> levels) {}

    static final Comparator<String> BY_BYTES =
            (a, b) -> Arrays.compareUnsigned(a.getBytes(StandardCharsets.UTF_8), b.getBytes(StandardCharsets.UTF_8));

    private final int rows;
    private final List<Column> columns;
    private final List<String> names;

    private DataTable(int rows, List<Column> columns) {
        this.rows = rows;
        this.columns = List.copyOf(columns);
        this.names = columns.stream().map(Column::name).toList();
    }

    /**
     * Starts a table without columns.
     *
     * @return a builder
     */
    public static Builder builder() {
        return new Builder();
    }

    /**
     * A table of numbers from rows.
     *
     * @param rows one array per row; NaN is a missing value
     * @param names a name per column, or none for x1, x2, ...
     * @return the table
     */
    public static DataTable ofRows(double[][] rows, String... names) {
        if (rows.length == 0 || rows[0].length == 0) {
            throw new IllegalArgumentException("the data are empty");
        }
        int p = rows[0].length;
        if (names.length != 0 && names.length != p) {
            throw new IllegalArgumentException("there are " + p + " columns and " + names.length + " names");
        }
        Builder builder = builder();
        for (int j = 0; j < p; j++) {
            double[] column = new double[rows.length];
            for (int i = 0; i < rows.length; i++) {
                if (rows[i].length != p) {
                    throw new IllegalArgumentException("row " + i + " has " + rows[i].length + " numbers, not " + p);
                }
                column[i] = rows[i][j];
            }
            builder.numbers(names.length == 0 ? "x" + (j + 1) : names[j], column);
        }
        return builder.build();
    }

    /**
     * The number of rows.
     *
     * @return the number of rows
     */
    public int rows() {
        return rows;
    }

    /**
     * The names of the columns.
     *
     * @return the names, in order
     */
    public List<String> names() {
        return names;
    }

    int indexOf(String name) {
        int at = names.indexOf(name);
        if (at < 0) {
            throw new IllegalArgumentException("the data have no column \"" + name + "\"");
        }
        return at;
    }

    /** What to do with a bart_table. */
    @FunctionalInterface
    interface Use {
        void run(MemorySegment table, Arena arena);
    }

    /** Makes the engine's table for the time of a call. */
    void use(Use use) {
        MemorySegment table = Native.get(() -> (MemorySegment) Native.TABLE_NEW.invokeExact(rows));
        if (table.equals(MemorySegment.NULL)) {
            throw new BartException(Native.get(() -> Native.string((MemorySegment) Native.LAST_ERROR.invokeExact())));
        }
        try (Arena arena = Arena.ofConfined()) {
            for (Column c : columns) {
                MemorySegment name = arena.allocateFrom(c.name);
                if (c.numbers != null) {
                    Native.call(() -> (int) Native.TABLE_ADD_NUMBERS.invokeExact(table, name, c.numbers));
                } else {
                    int numLevels = c.levels.size();
                    MemorySegment levels = arena.allocate(ADDRESS, Math.max(1, numLevels));
                    for (int l = 0; l < numLevels; l++) {
                        levels.setAtIndex(ADDRESS, l, arena.allocateFrom(c.levels.get(l)));
                    }
                    MemorySegment codes = arena.allocateFrom(JAVA_INT, c.codes);
                    Native.call(() -> (int) Native.TABLE_ADD_FACTOR.invokeExact(table, name, codes, levels, numLevels));
                }
            }
            use.run(table, arena);
        } finally {
            Native.get(() -> {
                Native.TABLE_FREE.invokeExact(table);
                return null;
            });
            Reference.reachabilityFence(this); // the engine reads the numbers until here
        }
    }

    @Override
    public String toString() {
        return "DataTable[" + rows + " rows, columns " + names + "]";
    }

    /** Puts a {@link DataTable} together column by column. */
    public static final class Builder {
        private final List<Column> columns = new ArrayList<>();
        private int rows = -1;

        private Builder() {}

        /**
         * Adds a column of numbers.
         *
         * @param name its name
         * @param values its values; NaN is a missing value
         * @return this builder
         */
        public Builder numbers(String name, double[] values) {
            check(name, values.length);
            MemorySegment numbers = Arena.ofAuto().allocate(JAVA_DOUBLE, values.length);
            MemorySegment.copy(values, 0, numbers, JAVA_DOUBLE, 0, values.length);
            columns.add(new Column(name, numbers, null, null));
            return this;
        }

        /**
         * Adds a column of numbers.
         *
         * @param name its name
         * @param values its values; null and NaN are missing values
         * @return this builder
         */
        public Builder numbers(String name, List<? extends Number> values) {
            return numbers(name, values.stream().mapToDouble(v -> v == null ? Double.NaN : v.doubleValue()).toArray());
        }

        /**
         * Adds a factor whose levels are the different values.
         *
         * @param name its name
         * @param values its values; null is a missing value
         * @return this builder
         */
        public Builder factor(String name, List<String> values) {
            return factor(name, values, values.stream().filter(Objects::nonNull).distinct().toList());
        }

        /**
         * Adds a factor whose levels are the different values.
         *
         * @param name its name
         * @param values its values; null is a missing value
         * @return this builder
         */
        public Builder factor(String name, String[] values) {
            return factor(name, Arrays.asList(values));
        }

        /**
         * Adds a factor with given levels, of which some may not occur.
         *
         * @param name its name
         * @param values its values, each a level or null for a missing value
         * @param levels the levels, in any order
         * @return this builder
         */
        public Builder factor(String name, List<String> values, Collection<String> levels) {
            check(name, values.size());
            TreeSet<String> sorted = new TreeSet<>(BY_BYTES);
            sorted.addAll(levels);
            Map<String, Integer> code = new HashMap<>();
            for (String level : sorted) {
                checkText(level);
                code.put(level, code.size());
            }
            int[] codes = new int[values.size()];
            int i = 0;
            for (String v : values) {
                Integer at = v == null ? Integer.valueOf(-1) : code.get(v);
                if (at == null) {
                    throw new IllegalArgumentException("\"" + v + "\" is not a level of the factor \"" + name + "\"");
                }
                codes[i++] = at;
            }
            columns.add(new Column(name, null, codes, List.copyOf(sorted)));
            return this;
        }

        /**
         * The table.
         *
         * @return the table
         */
        public DataTable build() {
            if (rows < 1) {
                throw new IllegalArgumentException("the data are empty");
            }
            return new DataTable(rows, columns);
        }

        private void check(String name, int length) {
            checkText(Objects.requireNonNull(name, "a column needs a name"));
            if (rows >= 0 && rows != length) {
                throw new IllegalArgumentException("column \"" + name + "\" has " + length + " values, the others have " + rows);
            }
            if (columns.stream().anyMatch(c -> c.name.equals(name))) {
                throw new IllegalArgumentException("there are two columns \"" + name + "\"");
            }
            rows = length;
        }

        private static void checkText(String text) {
            if (text.indexOf('\0') >= 0) {
                throw new IllegalArgumentException("names and levels must not contain the character 0");
            }
        }
    }
}
