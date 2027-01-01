package io.github.kapelner.bartmachine;

import java.lang.foreign.MemorySegment;
import java.util.List;
import java.util.Optional;
import java.util.OptionalDouble;

/** How far a {@link BartMachineBuild} is: what R's {@code bart_machine_progress()} returns. */
public final class BuildProgress {
    private final Results results;

    private final List<String> models;
    private final BuildConvergence convergence;
    private final Figure figure;

    private BuildProgress(Results results, List<String> models, BuildConvergence convergence, Figure figure) {
        this.results = results;
        this.models = models;
        this.convergence = convergence;
        this.figure = figure;
    }

    /** The same with the plot of its draws, which may be null. */
    BuildProgress with(Figure plot) {
        return new BuildProgress(results, models, convergence, plot);
    }

    /** Copies the engine's results and frees them. */
    static BuildProgress take(MemorySegment results) {
        List<String> models;
        List<String> quantity;
        List<String> reason;
        Results numbers;
        try {
            models = Results.texts(results, "models");
            quantity = Results.texts(results, "convergence_quantity");
            reason = Results.texts(results, "convergence_reason");
        } finally {
            numbers = Results.take(results);
        }
        return new BuildProgress(numbers, models == null ? List.of() : models, quantity == null ? null : BuildConvergence.of(numbers, quantity, reason.get(0)), null);
    }

    private OptionalDouble known(String name) {
        double value = results.has(name) ? number(name) : Double.NaN;
        return Double.isNaN(value) ? OptionalDouble.empty() : OptionalDouble.of(value);
    }

    private double number(String name) {
        return results.get(name)[0];
    }

    /**
     * The models that belong together, if the build has several: propensity scores and outcome, the types of event, the two parts of a hurdle model, the binary models of the sequential
     * multiclass method.
     *
     * @return their names, the columns of {@link #iterationsByModel}; empty for a single model
     */
    public List<String> models() {
        return models;
    }

    /**
     * What each chain has done.
     *
     * @return the iterations of every chain, burn-in included; with several {@link #models}, those of every chain of the first one, then of the second, ...
     */
    public int[] iterations() {
        return results.integers("iterations");
    }

    /**
     * What each chain of each model has done.
     *
     * @return the iterations, burn-in included: a row per chain, a column per model
     */
    public Matrix iterationsByModel() {
        double[] all = results.get("iterations");
        int columns = Math.max(1, models.size());
        return new Matrix(all.length / columns, columns, all);
    }

    /**
     * What each chain will do.
     *
     * @return the iterations of a chain, burn-in included; with several {@link #models}, the sum of {@link #numIterationsByModel}
     */
    public int numIterations() {
        return java.util.Arrays.stream(numIterationsByModel()).sum();
    }

    /**
     * What each chain of each model will do.
     *
     * @return the iterations of a chain, burn-in included, for every model; one number for a single model
     */
    public int[] numIterationsByModel() {
        return results.integers("num_iterations");
    }

    /**
     * The draws after the burn-in so far.
     *
     * @return their number in all chains together; with several {@link #models}, those that all of them have, and for causal effects those of the outcome model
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
     * The share of the iterations that is done; with several {@link #models} or a cross-validation, about the share of all the work.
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
        return known("time_remaining_estimate");
    }

    /**
     * About how much of the cross-validation is done. {@link #iterations} and {@link #numSamplesCompleted} are those of the model after it.
     *
     * @return from 0 to 1; empty if the build has none
     */
    public OptionalDouble crossValidated() {
        return known("cross_validated");
    }

    /**
     * The convergence of the draws after the burn-in so far, if it was asked for.
     *
     * @return it, also when its numbers are not known yet; empty for the kinds of model that do not show their draws
     */
    public Optional<BuildConvergence> convergence() {
        return Optional.ofNullable(convergence);
    }

    /**
     * The sampling error of the mean prediction so far, if the convergence was asked for. It falls as chains or draws are added and is no sign of convergence.
     *
     * @return it as a share of the variance of y; empty if it is not known, and for the kinds of model that do not show their draws or are ordinal
     */
    public OptionalDouble samplingError() {
        return known("sampling_error");
    }

    /**
     * The draws so far, which only {@link BartMachineBuild#bartMachineWatch} gives.
     *
     * @return those of every iteration of every chain, burn-in included; empty from {@link BartMachineBuild#bartMachineProgress}
     */
    public Optional<BuildDraws> draws() {
        return results.has("draws_chain") ? Optional.of(BuildDraws.of(results)) : Optional.empty();
    }

    /**
     * The plot of the {@link #draws} so far, which only {@link BartMachineBuild#bartMachineWatch} gives.
     *
     * @return the same figure every time; empty from {@link BartMachineBuild#bartMachineProgress}, and before the first iteration
     */
    public Optional<Figure> figure() {
        return Optional.ofNullable(figure);
    }

    @Override
    public String toString() {
        return numSamplesCompleted() + " / " + numSamples() + " draws, " + 100 * progress() + (models.isEmpty() && !results.has("cross_validated") ? "% of the iterations" : "% of the work");
    }
}
