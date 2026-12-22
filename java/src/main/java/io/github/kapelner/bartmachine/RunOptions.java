package io.github.kapelner.bartmachine;

import java.util.Objects;

/**
 * How a call runs. Nothing here changes a result, as long as {@link BartOptions.Builder#numChains(int)} is set.
 *
 * @param numThreads the most threads the engine uses
 * @param progress is told how much is done, or {@code null}; predictions do not use it
 * @param verbose whether R's messages and warnings are printed; see {@link #withVerbose}
 */
public record RunOptions(int numThreads, Progress progress, boolean verbose) {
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
        this(numThreads, progress, false);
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
        return new RunOptions(numThreads, Objects.requireNonNull(progress), verbose);
    }

    /**
     * The same with or without what R prints with {@code verbose = TRUE}, line for line: the messages of {@link Bart#bartMachineClasses}, {@link Bart#bartMachineClassesCV},
     * {@link Bart#bartMachineExtended} and {@link Bart#bartMachineBcf} to the standard output, and the warnings to the standard error: of {@link Bart#varSelectionByPermute} and {@link Bart#varSelectionByPermuteCv} when the
     * permutations are too few to select anything, and of the predictions when new data have columns or levels that the training data did not have.
     * Other calls print nothing, and neither does the building of a {@link WrapperModel}.
     *
     * @param verbose whether to print them; off by default
     * @return the options
     */
    public RunOptions withVerbose(boolean verbose) {
        return new RunOptions(numThreads, progress, verbose);
    }
}
