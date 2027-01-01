package io.github.kapelner.bartmachine;

/**
 * The draws of a {@link BartMachineBuild} so far, with an element for every iteration of every chain, the burn-in included, chain after chain: the data frame {@code draws} of R's
 * {@code bart_machine_progress()}.
 *
 * @param chain the chain of each, from 1
 * @param iteration its iteration, from 0, the start of the chain
 * @param sigsq sigma^2; null if the model has no single one
 * @param numLeaves the number of leaves of all trees
 */
public record BuildDraws(int[] chain, int[] iteration, double[] sigsq, int[] numLeaves) {
    static BuildDraws of(Results r) {
        return new BuildDraws(r.integers("draws_chain"), r.integers("draws_iteration"), r.getOrNull("draws_sigsq"), r.integers("draws_num_leaves"));
    }
}
