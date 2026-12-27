package io.github.kapelner.bartmachine;

import java.util.Arrays;
import java.util.Objects;

/** A matrix of numbers, column by column in one array. */
public final class Matrix {
    private final int rows;
    private final int columns;
    private final double[] values;

    Matrix(int rows, int columns, double[] values) {
        this.rows = rows;
        this.columns = columns;
        this.values = values;
    }

    /**
     * A matrix of rows, for example to combine results before they are plotted.
     *
     * @param rows the rows, all of the same length
     * @return the matrix
     */
    public static Matrix of(double[]... rows) {
        int columns = rows.length == 0 ? 0 : rows[0].length;
        double[] values = new double[rows.length * columns];
        for (int i = 0; i < rows.length; i++) {
            if (rows[i].length != columns) {
                throw new IllegalArgumentException("the rows have different lengths");
            }
            for (int j = 0; j < columns; j++) {
                values[j * rows.length + i] = rows[i][j];
            }
        }
        return new Matrix(rows.length, columns, values);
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
     * The number of columns.
     *
     * @return the number of columns
     */
    public int columns() {
        return columns;
    }

    /**
     * One element.
     *
     * @param row from 0
     * @param column from 0
     * @return the element
     */
    public double get(int row, int column) {
        return values[Objects.checkIndex(row, rows) + rows * Objects.checkIndex(column, columns)];
    }

    /**
     * A copy of a row.
     *
     * @param row from 0
     * @return its elements
     */
    public double[] row(int row) {
        double[] out = new double[columns];
        for (int j = 0; j < columns; j++) {
            out[j] = get(row, j);
        }
        return out;
    }

    /**
     * A copy of a column.
     *
     * @param column from 0
     * @return its elements
     */
    public double[] column(int column) {
        Objects.checkIndex(column, columns);
        return Arrays.copyOfRange(values, rows * column, rows * (column + 1));
    }

    /**
     * The average of every row: of posterior draws, the posterior means. As R's summaries compute it (the engine's reduction: the same bits as R).
     *
     * @return an average per row
     */
    public double[] rowMeans() {
        return Native.reduce(values, rows, columns, true, true, false);
    }

    /**
     * The average of every column, as R's summaries compute it (the engine's reduction: the same bits as R).
     *
     * @return an average per column
     */
    public double[] columnMeans() {
        return Native.reduce(values, rows, columns, false, true, false);
    }

    /**
     * The average of every column, leaving out missing values (NaN), as R's {@code colMeans(x, na.rm = TRUE)} in bartMachine's summaries, such as
     * the errors of {@link Bart#rmseByNumTrees}.
     *
     * @return an average per column; NaN for a column of NaN only
     */
    public double[] columnMeansSkippingNaN() {
        return Native.reduce(values, rows, columns, false, true, true);
    }

    /**
     * A copy of all elements, column by column: element (i, j) is at {@code i + rows() * j}.
     *
     * @return the elements
     */
    public double[] toArray() {
        return values.clone();
    }

    @Override
    public String toString() {
        return "Matrix[" + rows + " x " + columns + "]";
    }
}
