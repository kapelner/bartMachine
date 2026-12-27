package io.github.kapelner.bartmachine;

import static java.lang.foreign.ValueLayout.JAVA_INT;

import java.lang.foreign.Arena;
import java.lang.foreign.MemorySegment;
import java.util.ArrayList;
import java.util.List;

/**
 * What {@link BartModel#checkAssumptionHomoskedasticity}, {@link BartModel#checkAssumptionIndependence} and {@link BartModel#checkAssumptionErrorNormality} find.
 *
 * @param tests a test per row of R's data frame, in R's order
 * @param residuals the residuals tested, one per training row
 * @param fitted {@code checkAssumptionHomoskedasticity}: the fitted values of these residuals; else null
 * @param figure R's plot: the normal QQ plot of the residuals of {@code checkAssumptionErrorNormality}, the residuals against the fitted values (or the
 *     response) of {@code checkAssumptionHomoskedasticity}; null without {@code plot}, and of {@code checkAssumptionIndependence}. Close it, or leave it to
 *     the garbage collector.
 */
public record AssumptionChecks(List<AssumptionTest> tests, double[] residuals, double[] fitted, Figure figure) {
    static AssumptionChecks of(Results r) {
        List<AssumptionTest> tests = new ArrayList<>();
        int[] codes = r.integers("test");
        double[] statistic = r.get("statistic"), df = r.getOrNull("df"), pValue = r.get("p_value"), n = r.get("n");
        for (int i = 0; i < codes.length; i++) {
            int code = codes[i];
            String structure = Native.get(() -> Native.string((MemorySegment) Native.ASSUMPTION_TEST_STRUCTURE.invokeExact(code)));
            tests.add(new AssumptionTest(name(code), structure, statistic[i], df == null ? Double.NaN : df[i], pValue[i], (int) n[i]));
        }
        return new AssumptionChecks(List.copyOf(tests), r.get("residuals"), r.getOrNull("fitted"), null);
    }

    AssumptionChecks with(Figure figure) {
        return new AssumptionChecks(tests, residuals, fitted, figure);
    }

    /** The residuals against the fitted values, or against the response, which is the sum of the two. */
    AssumptionChecks withResidualPlot(boolean againstFitted) {
        double[] x = fitted.clone();
        for (int i = 0; i < x.length && !againstFitted; i++) {
            x[i] += residuals[i];
        }
        return with(Plots.checkAssumptionHomoskedasticity(x, residuals, againstFitted));
    }

    /**
     * The test of this name.
     *
     * @param name R's name, such as {@code white}
     * @return the test
     * @throws IllegalArgumentException if it was not run
     */
    public AssumptionTest test(String name) {
        return tests.stream().filter(t -> t.test().equals(name)).findFirst()
                .orElseThrow(() -> new IllegalArgumentException("the test \"" + name + "\" was not run"));
    }

    private static String name(int code) {
        return Native.get(() -> Native.string((MemorySegment) Native.ASSUMPTION_TEST_NAME.invokeExact(code)));
    }

    /** The engine's codes of the tests, or NULL for none: all of them. */
    static MemorySegment codes(List<String> tests, Arena arena) {
        if (tests.isEmpty()) {
            return MemorySegment.NULL;
        }
        List<String> names = new ArrayList<>();
        for (String name = name(0); name != null; name = name(names.size())) {
            names.add(name);
        }
        int[] codes = new int[tests.size()];
        for (int i = 0; i < codes.length; i++) {
            codes[i] = names.indexOf(tests.get(i));
            if (codes[i] < 0) {
                throw new IllegalArgumentException("there is no test \"" + tests.get(i) + "\"; the tests are " + names);
            }
        }
        return arena.allocateFrom(JAVA_INT, codes);
    }

    static MemorySegment seed(Integer seed, Arena arena) {
        return seed == null ? MemorySegment.NULL : arena.allocateFrom(JAVA_INT, seed);
    }
}
