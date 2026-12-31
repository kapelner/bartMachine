package io.github.kapelner.bartmachine;

import java.lang.foreign.MemorySegment;
import java.util.OptionalDouble;

/** How far a {@link BartMachineBuild} is: what R's {@code bart_machine_progress()} returns. */
public final class BuildProgress {
    private final Results results;

    private BuildProgress(Results results) {
        this.results = results;
    }

    static BuildProgress take(MemorySegment results) {
        return new BuildProgress(Results.take(results));
    }

    private double number(String name) {
        return results.get(name)[0];
    }

    /**
     * What each chain has done.
     *
     * @return the iterations of every chain, burn-in included
     */
    public int[] iterations() {
        return results.integers("iterations");
    }

    /**
     * What each chain will do.
     *
     * @return the iterations of a chain, burn-in included
     */
    public int numIterations() {
        return (int) number("num_iterations");
    }

    /**
     * The draws after the burn-in so far.
     *
     * @return their number in all chains together
     */
    public int numSamplesCompleted() {
        return (int) number("num_samples_completed");
    }

    /**
     * The draws that were asked for.
     *
     * @return their number in all chains together
     */
    public int numSamples() {
        return (int) number("num_samples");
    }

    /**
     * The share of the iterations that is done.
     *
     * @return from 0 to 1
     */
    public double progress() {
        return number("progress");
    }

    /**
     * Whether nothing runs any more.
     *
     * @return whether the build has ended
     */
    public boolean done() {
        return number("done") != 0;
    }

    /**
     * Whether {@link BartMachineBuild#bartMachineStop} ended the build.
     *
     * @return whether it was stopped
     */
    public boolean stopped() {
        return number("stopped") != 0;
    }

    /**
     * Whether the build ended by an error, which {@link BartMachineBuild#bartMachineWait} throws.
     *
     * @return whether it failed
     */
    public boolean failed() {
        return number("failed") != 0;
    }

    /**
     * The time since the build began, or that it took.
     *
     * @return minutes
     */
    public double timeElapsedInMin() {
        return number("time_elapsed_in_min");
    }

    /**
     * An estimate of the time until the build is done.
     *
     * @return minutes; empty before the first iteration, after a stop and when done
     */
    public OptionalDouble timeRemainingEstimate() {
        double t = number("time_remaining_estimate");
        return Double.isNaN(t) ? OptionalDouble.empty() : OptionalDouble.of(t);
    }

    @Override
    public String toString() {
        return numSamplesCompleted() + " / " + numSamples() + " draws, " + 100 * progress() + "% of the iterations";
    }
}
