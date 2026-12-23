package io.github.kapelner.bartmachine;

/**
 * The settings of {@link Bart#varSelectionByPermuteCv}, R's arguments of {@code var_selection_by_permute_cv()}.
 *
 * @param kFolds the number of folds (5); ignored with {@code foldsVec}
 * @param foldsVec the fold of every row, from 0 to the number of folds - 1, or null for random foldsVec, which follow from the seed
 * @param numReplicates the number of models whose shares of splits are averaged (5)
 * @param numPermutations the number of models of a permuted response (100)
 * @param numTrees the number of trees of the models that select (20)
 * @param alpha the level of the rules (0.05)
 * @param numTreesFinal the number of trees of the models that predict (50)
 * @param probRuleClass classification: the probability above which the positive class is predicted (0.5)
 */
public record SelectionCvOptions(int kFolds, int[] foldsVec, int numReplicates, int numPermutations, int numTrees, double alpha, int numTreesFinal,
        double probRuleClass) {
    /**
     * R's defaults.
     *
     * @return the defaults
     */
    public static SelectionCvOptions defaults() {
        return new SelectionCvOptions(5, null, 5, 100, 20, 0.05, 50, 0.5);
    }

    /**
     * The same settings with given foldsVec.
     *
     * @param foldsVec the fold of every row, from 0
     * @return the settings
     */
    public SelectionCvOptions withFoldsVec(int... foldsVec) {
        return new SelectionCvOptions(kFolds, foldsVec.clone(), numReplicates, numPermutations, numTrees, alpha, numTreesFinal, probRuleClass);
    }
}
