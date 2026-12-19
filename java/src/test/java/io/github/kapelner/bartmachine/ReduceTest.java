package io.github.kapelner.bartmachine;

import static org.junit.jupiter.api.Assertions.assertArrayEquals;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.util.List;
import org.junit.jupiter.api.Test;

/** The engine's reduction, through which every sum or mean that R also shows goes. */
class ReduceTest {
    @Test
    void sumsAndMeans() {
        // 3 x 3, column by column: the second column is all NaN, the third has one NaN
        double[] x = {1, 2, 4, Double.NaN, Double.NaN, Double.NaN, 0.1, Double.NaN, 0.2};
        double[] columnMeans = Native.reduce(x, 3, 3, false, true, true);
        assertEquals((1.0 + 2 + 4) / 3, columnMeans[0]);
        assertTrue(Double.isNaN(columnMeans[1]));
        assertEquals((0.1 + 0.2) / 2, columnMeans[2]);
        assertArrayEquals(new double[] {1 + 0.1, 2, 4 + 0.2}, Native.reduce(x, 3, 3, true, false, true));
        double[] withNaN = Native.reduce(x, 3, 3, true, false, false);
        assertTrue(Double.isNaN(withNaN[0]) && Double.isNaN(withNaN[1]) && Double.isNaN(withNaN[2]));
        assertArrayEquals(new double[] {7}, Native.reduce(new double[] {1, 2, 4}, 3, 1, false, false, false));
        assertEquals(7.0 / 3, Bart.mean(new double[] {1, 2, 4}));
        Matrix m = new Matrix(3, 3, x);
        assertArrayEquals(Native.reduce(x, 3, 3, false, true, true), m.columnMeansSkippingNaN());
        assertTrue(Double.isNaN(m.columnMeans()[2]));
    }

    @Test
    void theAveragesAreTheReductions() {
        Matrix inclusion = new Matrix(3, 2, new double[] {0.1, 0.2, 0.3, 0.9, 0.8, 0.7});
        VariableImportance importance = new VariableImportance(List.of("a", "b"), inclusion);
        assertArrayEquals(Native.reduce(inclusion.toArray(), 3, 2, false, true, false), importance.mean());
        Matrix draws = new Matrix(2, 3, new double[] {0.1, 0.2, 0.3, 0.4, 0.5, 0.6});
        assertArrayEquals(Native.reduce(draws.toArray(), 2, 3, true, true, false), draws.rowMeans());
        double[] sigsqs = {0.1, 0.7, 0.2, 0.3};
        assertEquals(Native.reduce(sigsqs, 4, 1, false, true, false)[0], Bart.mean(sigsqs));
    }
}
