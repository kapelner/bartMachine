package io.github.kapelner.bartmachine;

import java.util.Objects;

/**
 * How a call runs. Nothing here changes a result, as long as {@link BartOptions.Builder#numChains(int)} is set.
 *
 * @param numThreads the most threads the engine uses
 * @param progress is told how much is done, or {@code null}
 */
public record RunOptions(int numThreads, Progress progress) {
    /** Checks the number of threads. */
    public RunOptions {
        if (numThreads < 1) {
            throw new IllegalArgumentException("numThreads must be at least 1");
        }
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
        return new RunOptions(numThreads, Objects.requireNonNull(progress));
    }
}
