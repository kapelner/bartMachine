package io.github.kapelner.bartmachine;

/**
 * The settings of {@link Bart#varSelectionByPermute}.
 *
 * @param numReplicates the number of models whose shares of splits are averaged
 * @param numPermutations the number of models of a permuted response; nothing can be chosen if 1 / (numPermutations + 1) is larger than alpha
 * @param numTrees the number of trees of every model: few, so that the features compete
 * @param alpha the level of the rules, such as 0.05
 */
public record SelectionOptions(int numReplicates, int numPermutations, int numTrees, double alpha) {}
