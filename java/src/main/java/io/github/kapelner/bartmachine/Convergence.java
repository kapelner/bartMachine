package io.github.kapelner.bartmachine;

/**
 * How well the Markov chains mixed, judged by the draws of sigma^2 or, for classification, of the number of leaves.
 *
 * @param rhat split R-hat: near 1 (below 1.01, or 1.05 for a rough look) if the chains agree
 * @param essBulk the effective sample size for the middle of the distribution
 * @param essTail the effective sample size for its tails
 */
public record Convergence(double rhat, double essBulk, double essTail) {}
