package io.github.kapelner.bartmachine;

/**
 * The settings of {@link BartModel#bartMachineConvergenceDiagnostics(DataTable, ConvergenceOptions, int)}, R's arguments of
 * {@code bart_machine_convergence_diagnostics()} and of its {@code print()}.
 *
 * @param numRows the number of evenly spaced training rows at which f(x) is checked (R's {@code num_rows}); 0 not to check f(x)
 * @param rows the training rows to check instead, counted from 0; null for {@code numRows} evenly spaced ones
 * @param rhatThreshold R-hat above which a quantity is flagged (1.01)
 * @param gewekeFrac1 the share of the first draws of a chain in Geweke's test (0.1)
 * @param gewekeFrac2 the share of the last draws (0.5)
 * @param gewekeZThreshold |z| above which a quantity is flagged (1.96)
 * @param maxRowsShown the most flagged rows that the text lists (10)
 */
public record ConvergenceOptions(int numRows, int[] rows, double rhatThreshold, double gewekeFrac1, double gewekeFrac2, double gewekeZThreshold,
        int maxRowsShown) {
    /**
     * R's defaults: 50 rows, 1.01, 0.1, 0.5, 1.96 and 10 rows shown.
     *
     * @return the defaults
     */
    public static ConvergenceOptions defaults() {
        return new ConvergenceOptions(50, null, 1.01, 0.1, 0.5, 1.96, 10);
    }

    /**
     * The same settings with f(x) checked at these rows.
     *
     * @param rows training rows, counted from 0
     * @return the settings
     */
    public ConvergenceOptions withRows(int... rows) {
        return new ConvergenceOptions(rows.length, rows.clone(), rhatThreshold, gewekeFrac1, gewekeFrac2, gewekeZThreshold, maxRowsShown);
    }
}
