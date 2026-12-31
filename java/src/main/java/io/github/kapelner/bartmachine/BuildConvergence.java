package io.github.kapelner.bartmachine;

import java.util.List;

/**
 * The convergence of the draws after the burn-in that a {@link BartMachineBuild} has so far, the same number from every chain: the list {@code convergence} of R's
 * {@code bart_machine_progress()}.
 *
 * @param diagnostics of {@code f(x)}, the largest R-hat and the smallest effective sizes of {@code numRows} training rows, and, if the model has a single one, of {@code sigma^2}
 * @param numRows the training rows at which f(x) was looked at
 * @param numChains the chains that were compared
 * @param numDrawsPerChain the draws of each
 * @param every if more than 1, only 1 of every so many of these draws was used
 * @param reason why the numbers are not known (they are NaN then); null if they are
 */
public record BuildConvergence(List<Quantity> diagnostics, int numRows, int numChains, int numDrawsPerChain, int every, String reason) {
    /**
     * A row of the diagnostics.
     *
     * @param quantity {@code f(x)} or {@code sigma^2}
     * @param convergence its R-hat and effective sizes
     */
    public record Quantity(String quantity, Convergence convergence) {}

    static BuildConvergence of(Results r, List<String> quantities, String reason) {
        double[] rhat = r.get("convergence_rhat");
        double[] bulk = r.get("convergence_ess_bulk");
        double[] tail = r.get("convergence_ess_tail");
        List<Quantity> rows = java.util.stream.IntStream.range(0, quantities.size())
                .mapToObj(i -> new Quantity(quantities.get(i), new Convergence(rhat[i], bulk[i], tail[i]))).toList();
        return new BuildConvergence(rows, (int) r.scalar("convergence_num_rows"), (int) r.scalar("convergence_num_chains"), (int) r.scalar("convergence_num_draws_per_chain"),
                (int) r.scalar("convergence_every"), reason.isEmpty() ? null : reason);
    }
}
