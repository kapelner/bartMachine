package io.github.kapelner.bartmachine;

import static java.lang.foreign.ValueLayout.ADDRESS;
import static java.lang.foreign.ValueLayout.JAVA_DOUBLE;
import static java.lang.foreign.ValueLayout.JAVA_INT;

import java.lang.foreign.Arena;
import java.lang.foreign.MemoryLayout.PathElement;
import java.lang.foreign.MemorySegment;

/**
 * The settings of a {@link WrapperModel} besides those of its fits ({@link BartOptions}). The defaults are the engine's; the engine checks the
 * settings when a model is built. Each setting is for some kinds only and is ignored by the others.
 */
public final class WrapperOptions {
    /** How the propensity score of a causal model is used. */
    public enum Propensity {
        /** Not at all. */
        NONE(0),
        /** Estimated by a BART model of the treatment, and added to the covariates of the outcome model (the default). */
        ESTIMATED(1),
        /** Given, one per row, and added to the covariates of the outcome model. */
        GIVEN(2);

        private final int code;

        Propensity(int code) {
            this.code = code;
        }
    }

    /** The rule that flags units without overlap (R's {@code overlap_rule}). */
    public enum OverlapRule {
        /** By the posterior standard deviations ({@code "sd"}). */
        SD,
        /** By a chi-squared test ({@code "chisq"}). */
        CHISQ
    }

    /** The distribution of the counts of {@link Bart#bartMachineCount} (R's {@code family}). */
    public enum CountFamily {
        /** Poisson ({@code "poisson"}, the default). */
        POISSON,
        /** Negative binomial, for counts that vary more: the variance is mean + mean<sup>2</sup> / kappa ({@code "negative_binomial"}). */
        NEGATIVE_BINOMIAL
    }

    private static final long SIZE = Native.WRAPPER_OPTIONS.byteSize();

    /** A bart_wrapper_options without its pointers, which are set for a call. */
    private final MemorySegment values;
    private final double[] addedWeights;
    private final double[] propensityScores;
    private final String eventLevel;
    private final double[] exposure;

    private WrapperOptions(Builder b) {
        values = Arena.ofAuto().allocate(Native.WRAPPER_OPTIONS);
        values.copyFrom(b.values);
        addedWeights = b.addedWeights;
        propensityScores = b.propensityScores;
        eventLevel = b.eventLevel;
        exposure = b.exposure;
    }

    /**
     * The settings that the engine starts from.
     *
     * @return the defaults
     */
    public static WrapperOptions defaults() {
        return builder().build();
    }

    /**
     * Starts from the defaults.
     *
     * @return a builder
     */
    public static Builder builder() {
        MemorySegment values = Arena.ofAuto().allocate(Native.WRAPPER_OPTIONS);
        Native.get(() -> {
            Native.WRAPPER_OPTIONS_DEFAULT.invokeExact(values, SIZE);
            return null;
        });
        return new Builder(values, null, null, null, null);
    }

    /**
     * Starts from these settings.
     *
     * @return a builder
     */
    public Builder toBuilder() {
        MemorySegment copy = Arena.ofAuto().allocate(Native.WRAPPER_OPTIONS);
        copy.copyFrom(values);
        return new Builder(copy, addedWeights, propensityScores, eventLevel, exposure);
    }

    private static long at(String name) {
        return Native.WRAPPER_OPTIONS.byteOffset(PathElement.groupElement(name));
    }

    /** The struct for a call. */
    MemorySegment forCall(Arena arena) {
        MemorySegment w = arena.allocate(Native.WRAPPER_OPTIONS);
        w.copyFrom(values);
        if (addedWeights != null) {
            w.set(ADDRESS, at("added_weights"), arena.allocateFrom(JAVA_DOUBLE, addedWeights.length == 0 ? new double[1] : addedWeights));
            w.set(JAVA_INT, at("num_added_weights"), addedWeights.length);
        }
        if (propensityScores != null) {
            w.set(ADDRESS, at("propensity_scores"), arena.allocateFrom(JAVA_DOUBLE, propensityScores.length == 0 ? new double[1] : propensityScores));
        }
        if (eventLevel != null) {
            w.set(ADDRESS, at("event_level"), arena.allocateFrom(eventLevel));
        }
        if (exposure != null) {
            w.set(ADDRESS, at("exposure"), arena.allocateFrom(JAVA_DOUBLE, exposure.length == 0 ? new double[1] : exposure));
        }
        return w;
    }

    double[] exposure() {
        return exposure;
    }

    double[] propensityScores() {
        return propensityScores;
    }

    boolean hasPropensityScore() {
        return values.get(JAVA_INT, at("propensity")) != Propensity.NONE.code;
    }

    /**
     * The probability of the intervals computed when the model is built (R's {@code conf_level}).
     *
     * @return such as 0.95
     */
    public double confLevel() {
        return values.get(JAVA_DOUBLE, at("conf_level"));
    }

    /**
     * The number of points of the grid of times of survival, competing risks and recurrent events.
     *
     * @return 0 for every distinct time
     */
    public int numTimePoints() {
        return values.get(JAVA_INT, at("num_time_points"));
    }

    /** Changes settings. */
    public static final class Builder {
        private final MemorySegment values;
        private double[] addedWeights;
        private double[] propensityScores;
        private String eventLevel;
        private double[] exposure;

        private Builder(MemorySegment values, double[] addedWeights, double[] propensityScores, String eventLevel, double[] exposure) {
            this.values = values;
            this.addedWeights = addedWeights;
            this.propensityScores = propensityScores;
            this.eventLevel = eventLevel;
            this.exposure = exposure;
        }

        private Builder set(String name, int value) {
            values.set(JAVA_INT, at(name), value);
            return this;
        }

        /**
         * The probability of the intervals computed when the model is built (R's {@code conf_level}); predictions take their own.
         *
         * @param confLevel between 0 and 1
         * @return this builder
         */
        public Builder confLevel(double confLevel) {
            values.set(JAVA_DOUBLE, at("conf_level"), confLevel);
            return this;
        }

        /**
         * Prior weights of the columns that the model adds to the covariates, with {@link BartOptions.Builder#covPriorVec(double...)} for those of
         * the data: causal {@code treatment} and, with a propensity score, {@code propensity_score}; survival and competing risks {@code time};
         * recurrent events {@code time}, {@code num_previous}, {@code time_since}; hurdle none. Interaction groups may name these columns too.
         *
         * @param weights a positive weight per added column, in that order
         * @return this builder
         */
        public Builder addedWeights(double... weights) {
            addedWeights = weights.clone();
            return this;
        }

        /**
         * Causal effects: whether the response is 0/1 and the effects are differences of probabilities.
         *
         * @param binary whether it is
         * @return this builder
         */
        public Builder binary(boolean binary) {
            return set("binary", binary ? 1 : 0);
        }

        /**
         * Causal effects: how the propensity score is used. {@link Propensity#GIVEN} needs {@link #propensityScores(double[])}.
         *
         * @param propensity the mode
         * @return this builder
         */
        public Builder propensity(Propensity propensity) {
            return set("propensity", propensity.code);
        }

        /**
         * Causal effects: the propensity score of every row, which also sets {@link Propensity#GIVEN}.
         *
         * @param scores one per row, between 0 and 1
         * @return this builder
         */
        public Builder propensityScores(double[] scores) {
            propensityScores = scores.clone();
            return propensity(Propensity.GIVEN);
        }

        /**
         * Causal effects: the rule that flags units without overlap.
         *
         * @param rule the rule
         * @return this builder
         */
        public Builder overlapRule(OverlapRule rule) {
            return set("overlap_chisq", rule == OverlapRule.CHISQ ? 1 : 0);
        }

        /**
         * Causal effects: the cutoff of the rule; NaN (the default) for that of the rule.
         *
         * @param cut the cutoff
         * @return this builder
         */
        public Builder overlapCut(double cut) {
            values.set(JAVA_DOUBLE, at("overlap_cut"), cut);
            return this;
        }

        /**
         * Causal effects: whether the flagged units are left out of the average effects.
         *
         * @param exclude whether they are
         * @return this builder
         */
        public Builder excludeFlagged(boolean exclude) {
            return set("exclude_flagged", exclude ? 1 : 0);
        }

        /**
         * Causal effects: the sparse prior for the covariates, in both models, but not for the treatment and the propensity score, which have the fixed share 1 / (number of covariates + 2) of the splits each.
         * For observational studies with a numeric response and many covariates of which few are expected to matter; it cannot be combined with {@code sparse(false)} or
         * {@code addedWeights}.
         *
         * @param sparseCovariatesOnly whether to use it; not by default
         * @return this builder
         */
        public Builder sparseCovariatesOnly(boolean sparseCovariatesOnly) {
            return set("sparse_covariates_only", sparseCovariatesOnly ? 1 : 0);
        }

        /**
         * Causal effects: for display, the level of a binary response that is coded 1.
         *
         * @param level the level
         * @return this builder
         */
        public Builder eventLevel(String level) {
            eventLevel = level;
            return this;
        }

        /**
         * Survival, competing risks and recurrent events: the number of points of the grid of times.
         *
         * @param numTimePoints at least 2, or 0 for every distinct time
         * @return this builder
         */
        public Builder numTimePoints(int numTimePoints) {
            return set("num_time_points", numTimePoints);
        }

        /**
         * Hurdle: whether the positive part is modelled on the log scale.
         *
         * @param logTransform whether it is
         * @return this builder
         */
        public Builder logTransform(boolean logTransform) {
            return set("log_transform", logTransform ? 1 : 0);
        }

        /**
         * Counts: their distribution.
         *
         * @param family Poisson (the default) or negative binomial
         * @return this builder
         */
        public Builder family(CountFamily family) {
            return set("negative_binomial", family == CountFamily.NEGATIVE_BINOMIAL ? 1 : 0);
        }

        /**
         * Counts: the exposure of every row, the time or the population that its count is of, which multiplies its mean; 1 each if not given.
         *
         * @param exposure a positive number per row, or null for 1 each
         * @return this builder
         */
        public Builder exposure(double[] exposure) {
            this.exposure = exposure == null ? null : exposure.clone();
            return this;
        }

        /**
         * Counts: the prior standard deviation of the logarithm of the rate; NaN (the default): from the counts and {@code k}.
         *
         * @param priorSd positive, or NaN
         * @return this builder
         */
        public Builder priorSd(double priorSd) {
            values.set(JAVA_DOUBLE, at("prior_sd"), priorSd);
            return this;
        }

        /**
         * Negative binomial counts: the prior of the dispersion, kappa / (1 + kappa) ~ Beta(first, second); 5 and 3 by default.
         *
         * @param first positive
         * @param second positive
         * @return this builder
         */
        public Builder dispersionPrior(double first, double second) {
            values.set(JAVA_DOUBLE, at("dispersion_prior"), first);
            values.set(JAVA_DOUBLE, at("dispersion_prior") + JAVA_DOUBLE.byteSize(), second);
            return this;
        }

        /**
         * The settings.
         *
         * @return the settings
         */
        public WrapperOptions build() {
            return new WrapperOptions(this);
        }
    }
}
