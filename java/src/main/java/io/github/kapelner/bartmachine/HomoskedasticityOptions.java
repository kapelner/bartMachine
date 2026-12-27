package io.github.kapelner.bartmachine;

import java.util.List;

/**
 * The settings of {@link BartModel#checkAssumptionHomoskedasticity}, R's arguments of {@code check_assumption_homoskedasticity()}.
 *
 * @param tests the tests to run, by R's names: {@code breusch_pagan}, {@code white}, {@code bart}; empty for all three
 * @param residuals the residuals to test, which the figure shows too: {@code in_sample} (R's default), or {@code out_of_fold} for those of models of
 *     {@code kFolds} folds, with which the tests reject too often
 * @param kFolds the number of folds for {@code out_of_fold} (5)
 * @param numPermutations of the test {@code bart}: the number of permuted fits (50)
 * @param numTrees of the test {@code bart}: the number of trees of its models (20)
 * @param seed the seed of the folds and of the test {@code bart}, or null for a fresh one
 * @param heteroPlot what the residuals are drawn against: {@code yhats}, the fitted values (R's default), or {@code ys}, the response
 * @param plot whether the result has the figure of the residuals (R's default)
 */
public record HomoskedasticityOptions(List<String> tests, String residuals, int kFolds, int numPermutations, int numTrees, Integer seed,
        String heteroPlot, boolean plot) {
    /** Copies the names of the tests, and refuses other {@code residuals} and {@code heteroPlot}, and fewer than 2 folds. */
    public HomoskedasticityOptions {
        tests = List.copyOf(tests);
        if (!List.of("in_sample", "out_of_fold").contains(residuals)) {
            throw new IllegalArgumentException("residuals must be \"in_sample\" or \"out_of_fold\", not \"" + residuals + "\"");
        }
        if (kFolds < 2) {
            throw new IllegalArgumentException("kFolds must be at least 2");
        }
        if (!List.of("yhats", "ys").contains(heteroPlot)) {
            throw new IllegalArgumentException("heteroPlot must be \"yhats\" or \"ys\", not \"" + heteroPlot + "\"");
        }
    }

    /**
     * R's defaults.
     *
     * @return the defaults
     */
    public static HomoskedasticityOptions defaults() {
        return new HomoskedasticityOptions(List.of(), "in_sample", 5, 50, 20, null, "yhats", true);
    }

    /**
     * The same settings with other tests.
     *
     * @param tests R's names of the tests
     * @return the settings
     */
    public HomoskedasticityOptions withTests(String... tests) {
        return new HomoskedasticityOptions(List.of(tests), residuals, kFolds, numPermutations, numTrees, seed, heteroPlot, plot);
    }

    /**
     * The same settings with other residuals.
     *
     * @param residuals {@code in_sample} or {@code out_of_fold}
     * @return the settings
     */
    public HomoskedasticityOptions withResiduals(String residuals) {
        return new HomoskedasticityOptions(tests, residuals, kFolds, numPermutations, numTrees, seed, heteroPlot, plot);
    }

    /**
     * The same settings with another number of folds for {@code out_of_fold}.
     *
     * @param kFolds the number of folds, at least 2
     * @return the settings
     */
    public HomoskedasticityOptions withKFolds(int kFolds) {
        return new HomoskedasticityOptions(tests, residuals, kFolds, numPermutations, numTrees, seed, heteroPlot, plot);
    }

    /**
     * The same settings with a seed.
     *
     * @param seed the seed
     * @return the settings
     */
    public HomoskedasticityOptions withSeed(int seed) {
        return new HomoskedasticityOptions(tests, residuals, kFolds, numPermutations, numTrees, seed, heteroPlot, plot);
    }

    /**
     * The same settings with other numbers for the test {@code bart}.
     *
     * @param numPermutations the number of permuted fits
     * @param numTrees the number of trees of its models
     * @return the settings
     */
    public HomoskedasticityOptions withPermutations(int numPermutations, int numTrees) {
        return new HomoskedasticityOptions(tests, residuals, kFolds, numPermutations, numTrees, seed, heteroPlot, plot);
    }

    /**
     * The same settings with the residuals drawn against something else.
     *
     * @param heteroPlot {@code yhats}, the fitted values, or {@code ys}, the response
     * @return the settings
     */
    public HomoskedasticityOptions withHeteroPlot(String heteroPlot) {
        return new HomoskedasticityOptions(tests, residuals, kFolds, numPermutations, numTrees, seed, heteroPlot, plot);
    }

    /**
     * The same settings with or without the figure.
     *
     * @param plot whether the result has the figure
     * @return the settings
     */
    public HomoskedasticityOptions withPlot(boolean plot) {
        return new HomoskedasticityOptions(tests, residuals, kFolds, numPermutations, numTrees, seed, heteroPlot, plot);
    }
}
