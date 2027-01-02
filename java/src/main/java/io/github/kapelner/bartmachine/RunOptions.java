package io.github.kapelner.bartmachine;

import java.util.Objects;

/**
 * How a call runs. Nothing here changes a result, as long as {@link BartOptions.Builder#numChains(int)} is set.
 *
 * @param numThreads the most threads the engine uses
 * @param progress is told how much is done, or {@code null}; predictions do not use it
 * @param verbose whether R's messages and warnings are printed; see {@link #withVerbose}
 * @param printTreeIllustrations whether the trees of a model that is built are drawn to files; see {@link #withPrintTreeIllustrations}
 */
public record RunOptions(int numThreads, Progress progress, boolean verbose, boolean printTreeIllustrations) {
    /** Checks the number of threads. */
    public RunOptions {
        if (numThreads < 1) {
            throw new IllegalArgumentException("numThreads must be at least 1");
        }
    }

    /**
     * Without R's messages and warnings.
     *
     * @param numThreads the most threads the engine uses
     * @param progress is told how much is done, or {@code null}
     */
    public RunOptions(int numThreads, Progress progress) {
        this(numThreads, progress, false, false);
    }

    /**
     * One thread per processor and no progress function.
     *
     * @return the default
     */
    public static RunOptions defaults() {
        return new RunOptions(Runtime.getRuntime().availableProcessors(), null);
    }

    /**
     * With a number of threads and no progress function.
     *
     * @param numThreads the most threads the engine uses
     * @return the options
     */
    public static RunOptions threads(int numThreads) {
        return new RunOptions(numThreads, null);
    }

    /**
     * The same with a progress function.
     *
     * @param progress is told how much is done and can stop the call
     * @return the options
     */
    public RunOptions withProgress(Progress progress) {
        return new RunOptions(numThreads, Objects.requireNonNull(progress), verbose, printTreeIllustrations);
    }

    /**
     * The same with or without what R prints with {@code verbose = TRUE}, line for line: the messages of {@link Bart#bartMachineClasses}, {@link Bart#bartMachineClassesCV},
     * {@link Bart#bartMachineExtended} and {@link Bart#bartMachineBcf} to the standard output, and the warnings to the standard error: of {@link Bart#varSelectionByPermute} and {@link Bart#varSelectionByPermuteCv} when the
     * permutations are too few to select anything, and of the predictions when new data have columns or levels that the training data did not have.
     * Other calls print nothing, and neither does the building of a {@link WrapperModel}. Printed always, verbose or not: the warning that a covariate with the name of a column
     * that the model adds, such as {@code time}, has another name in the trees.
     *
     * @param verbose whether to print them; off by default
     * @return the options
     */
    public RunOptions withVerbose(boolean verbose) {
        return new RunOptions(numThreads, progress, verbose, printTreeIllustrations);
    }

    /**
     * The same with or without what R's {@code print_tree_illustrations = TRUE} does: the trees of the model that {@link Bart#bartMachine}, {@link Bart#bartMachineCV},
     * {@link Bart#bartMachineExtended}, {@link Bart#bartMachineExtendedCV} or {@link Bart#bartMachineOrdinal} builds are drawn to PNG files in the working directory, a file per posterior sample with its trees
     * side by side: {@code BART_sample_00001.png}, {@code BART_sample_00002.png}, ... At a split is its rule, which sends a row to the left, at a leaf its
     * value. This is slow, and there are as many files as samples: use it with few trees and samples. As in R, models of three or more classes and those
     * built on the fits (causal effects, survival, ...) refuse it; calls that build no model for the user draw nothing.
     *
     * @param printTreeIllustrations whether to draw them; off by default
     * @return the options
     */
    public RunOptions withPrintTreeIllustrations(boolean printTreeIllustrations) {
        return new RunOptions(numThreads, progress, verbose, printTreeIllustrations);
    }

    /** For the builds in the background, whose thread calls no function of Java. */
    void refuseProgress() {
        if (progress != null) {
            throw new IllegalArgumentException("a progress function is not called for a build in the background: ask bartMachineProgress() of the build instead");
        }
    }

    /** For the models that R does not draw. */
    void refuseTreeIllustrations(String models) {
        if (printTreeIllustrations) {
            throw new IllegalArgumentException("printTreeIllustrations is not available for " + models);
        }
    }
}
