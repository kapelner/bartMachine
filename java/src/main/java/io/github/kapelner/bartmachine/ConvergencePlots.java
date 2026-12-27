package io.github.kapelner.bartmachine;

/**
 * The figures of {@link Plots#plotConvergenceDiagnostics}, by the names of R's argument {@code plots}, null for those not made. Close them, or leave them
 * to the garbage collector.
 *
 * @param sigsqs sigma^2 by iteration of every chain, with the burn-in marked; null for a classification
 * @param mhAcceptance the share of the trees whose proposal was accepted, by iteration and chain
 * @param numNodes the numbers of nodes of the trees by posterior draw
 * @param treeDepths the depths of the trees by posterior draw
 */
public record ConvergencePlots(Figure sigsqs, Figure mhAcceptance, Figure numNodes, Figure treeDepths) {}
