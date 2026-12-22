package io.github.kapelner.bartmachine;

import java.util.List;

/**
 * The settings of {@link BartModel#checkAssumptionHomoskedasticity}, R's arguments of {@code check_assumption_homoskedasticity()}.
 *
 * @param tests the tests to run, by R's names: {@code breusch_pagan}, {@code white}, {@code bart}; empty for all three
 * @param numFolds 0 for the in-sample residuals (R's default); else the residuals are the out-of-fold ones of so many folds (R's
 *     {@code residuals = "out_of_fold"}, {@code k_folds}), with which the tests reject too often
 * @param numPermutations of the test {@code bart}: the number of permuted fits (50)
 * @param numTrees of the test {@code bart}: the number of trees of its models (20)
 * @param seed the seed of the folds and of the test {@code bart}, or null for a fresh one
 * @param heteroPlot what the residuals are drawn against: {@code yhats}, the fitted values (R's default), or {@code ys}, the response
 * @param plot whether the result has the figure of the residuals (R's default)
 */
public record HomoskedasticityOptions(List<String> tests, int numFolds, int numPermutations, int numTrees, Integer seed, String heteroPlot, boolean plot) {
    /** Copies the names of the tests, and refuses another {@code heteroPlot}. */
    public HomoskedasticityOptions {
        tests = List.copyOf(tests);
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
        return new HomoskedasticityOptions(List.of(), 0, 50, 20, null, "yhats", true);
    }

    /**
     * The same settings with other tests.
     *
     * @param tests R's names of the tests
     * @return the settings
     */
    public HomoskedasticityOptions withTests(String... tests) {
        return new HomoskedasticityOptions(List.of(tests), numFolds, numPermutations, numTrees, seed, heteroPlot, plot);
    }

    /**
     * The same settings with out-of-fold residuals.
     *
     * @param numFolds the number of folds (5 in R), or 0 for the in-sample residuals
     * @return the settings
     */
    public HomoskedasticityOptions withFolds(int numFolds) {
        return new HomoskedasticityOptions(tests, numFolds, numPermutations, numTrees, seed, heteroPlot, plot);
    }

    /**
     * The same settings with a seed.
     *
     * @param seed the seed
     * @return the settings
     */
    public HomoskedasticityOptions withSeed(int seed) {
        return new HomoskedasticityOptions(tests, numFolds, numPermutations, numTrees, seed, heteroPlot, plot);
    }

    /**
     * The same settings with other numbers for the test {@code bart}.
     *
     * @param numPermutations the number of permuted fits
     * @param numTrees the number of trees of its models
     * @return the settings
     */
    public HomoskedasticityOptions withPermutations(int numPermutations, int numTrees) {
        return new HomoskedasticityOptions(tests, numFolds, numPermutations, numTrees, seed, heteroPlot, plot);
    }

    /**
     * The same settings with the residuals drawn against something else.
     *
     * @param heteroPlot {@code yhats}, the fitted values, or {@code ys}, the response
     * @return the settings
     */
    public HomoskedasticityOptions withHeteroPlot(String heteroPlot) {
        return new HomoskedasticityOptions(tests, numFolds, numPermutations, numTrees, seed, heteroPlot, plot);
    }

    /**
     * The same settings with or without the figure.
     *
     * @param plot whether the result has the figure
     * @return the settings
     */
    public HomoskedasticityOptions withPlot(boolean plot) {
        return new HomoskedasticityOptions(tests, numFolds, numPermutations, numTrees, seed, heteroPlot, plot);
    }
}
