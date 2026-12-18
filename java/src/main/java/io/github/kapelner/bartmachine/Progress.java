package io.github.kapelner.bartmachine;

/** Is told now and then how much of a long call is done, on the thread that made the call. */
@FunctionalInterface
public interface Progress {
    /**
     * Called by the engine. An exception thrown here stops the call too, and comes out of it.
     *
     * @param shareDone the share of the work that is done, between 0 and 1
     * @return whether to go on; {@code false} stops the call with a {@link BartInterruptedException}
     */
    boolean update(double shareDone);
}
