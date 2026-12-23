package io.github.kapelner.bartmachine;

import static java.lang.foreign.ValueLayout.ADDRESS;
import static java.lang.foreign.ValueLayout.JAVA_INT;

import java.lang.foreign.Arena;
import java.lang.foreign.MemorySegment;
import java.util.Arrays;

/**
 * R's {@code bart_machine_convergence_diagnostics()} of a model: R-hat (rank-normalised split), the bulk and tail effective sample sizes and the
 * Geweke z-scores of sigma^2 (regression), k (if sampled), the number of leaves and f(x) at training rows, with R's {@code print()} of them.
 * The names and meanings of the {@link #values()} are listed at {@code bart_convergence_diagnostics()} in {@code bindings/c/bart.h}: a value
 * per quantity ({@code quantity}, {@code row}, {@code rhat}, {@code ess_bulk}, {@code ess_tail}, {@code flag}, {@code geweke_z_max},
 * {@code geweke_flag}, {@code geweke_z}) and the summaries {@code max_rhat}, {@code converged}, {@code num_chains}, ...
 * As every index of this package, {@code row}, {@code rows} and {@code chains_f} count from 0 (NaN in {@code row} for a quantity that is not
 * f(x)); the {@link #text()}, R's print(), numbers rows from 1 as R does.
 *
 * @param values the numbers
 * @param text R's printed text, line for line
 */
public record ConvergenceDiagnostics(Results values, String text) {
    /** The engine's function for the numbers. */
    @FunctionalInterface
    interface Diagnose {
        int run(MemorySegment table, int numRows, MemorySegment rows, MemorySegment out) throws Throwable;
    }

    /** The engine's function for R's text of them. */
    @FunctionalInterface
    interface Print {
        int run(MemorySegment results, MemorySegment buffer, MemorySegment size) throws Throwable;
    }

    static ConvergenceDiagnostics of(DataTable training, ConvergenceOptions options, Diagnose diagnose, Print print) {
        ConvergenceDiagnostics[] result = new ConvergenceDiagnostics[1];
        DataTable.Use run = (table, arena) -> {
            // rows from 0 here, from 1 in the engine (as R's)
            MemorySegment rows = options.rows() == null ? MemorySegment.NULL
                    : arena.allocateFrom(JAVA_INT, Arrays.stream(options.rows()).map(i -> i + 1).toArray());
            int numRows = options.rows() == null ? options.numRows() : options.rows().length;
            MemorySegment out = arena.allocate(ADDRESS);
            Native.call(() -> diagnose.run(table, numRows, rows, out));
            MemorySegment results = out.get(ADDRESS, 0);
            String text;
            try {
                text = Native.text((buffer, size) -> print.run(results, buffer, size));
            } catch (RuntimeException e) {
                Results.take(results);
                throw e;
            }
            result[0] = new ConvergenceDiagnostics(Results.take(results).shifted(-1, "row", "rows", "chains_f"), text);
        };
        if (training == null) {
            try (Arena arena = Arena.ofConfined()) {
                run.run(MemorySegment.NULL, arena);
            }
        } else {
            training.use(run);
        }
        return result[0];
    }

    /**
     * Whether every R-hat is at most the threshold (R's {@code converged}).
     *
     * @return yes or no; false when no R-hat could be computed
     */
    public boolean converged() {
        return values.scalar("converged") == 1;
    }

    /** R's printed text. */
    @Override
    public String toString() {
        return text;
    }
}
