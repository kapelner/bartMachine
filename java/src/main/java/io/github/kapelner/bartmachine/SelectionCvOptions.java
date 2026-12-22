package io.github.kapelner.bartmachine;

/**
 * The settings of {@link Bart#selectVariablesCv}, R's arguments of {@code var_selection_by_permute_cv()}.
 *
 * @param numFolds the number of folds (5); ignored with {@code folds}
 * @param folds the fold of every row, from 0 to the number of folds - 1, or null for random folds, which follow from the seed
 * @param numReplicates the number of models whose shares of splits are averaged (5)
 * @param numPermutations the number of models of a permuted response (100)
 * @param numTrees the number of trees of the models that select (20)
 * @param alpha the level of the rules (0.05)
 * @param numTreesFinal the number of trees of the models that predict (50)
 * @param probRule classification: the probability above which the positive class is predicted (0.5)
 */
public record SelectionCvOptions(int numFolds, int[] folds, int numReplicates, int numPermutations, int numTrees, double alpha, int numTreesFinal,
        double probRule) {
    /**
     * R's defaults.
     *
     * @return the defaults
     */
    public static SelectionCvOptions defaults() {
        return new SelectionCvOptions(5, null, 5, 100, 20, 0.05, 50, 0.5);
    }

    /**
     * The same settings with given folds.
     *
     * @param folds the fold of every row, from 0
     * @return the settings
     */
    public SelectionCvOptions withFolds(int... folds) {
        return new SelectionCvOptions(numFolds, folds.clone(), numReplicates, numPermutations, numTrees, alpha, numTreesFinal, probRule);
    }
}
