package io.github.kapelner.bartmachine;

/**
 * The result of {@link Bart#permutationTest}.
 *
 * @param fit how well the model fits its training data: the pseudo R^2 or, for classification, the share of records misclassified
 * @param permutedFits the same of models of permuted data
 * @param pValue (b + 1) / (number of permutations + 1), where b of the permuted fits are at least as good as {@code fit}
 */
public record PermutationTest(double fit, double[] permutedFits, double pValue) {}
