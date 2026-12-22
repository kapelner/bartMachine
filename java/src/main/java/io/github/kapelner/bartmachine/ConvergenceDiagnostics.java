package io.github.kapelner.bartmachine;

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
