package io.github.kapelner.bartmachine;

import static java.lang.foreign.ValueLayout.ADDRESS;
import static java.lang.foreign.ValueLayout.JAVA_DOUBLE;
import static java.lang.foreign.ValueLayout.JAVA_INT;

import java.lang.foreign.Arena;
import java.lang.foreign.MemoryLayout.PathElement;
import java.lang.foreign.MemorySegment;

/** The settings of a {@link BcfModel} besides those of its prognostic forest ({@link BcfModel#defaultOptions()}). The defaults are the engine's. */
public final class BcfOptions {
    private static final long SIZE = Native.BCF_OPTIONS.byteSize();
    private static final long OPTIONS_SIZE = Native.OPTIONS.byteSize();

    private final MemorySegment values;
    private final double[] propensityScores;

    private BcfOptions(Builder b) {
        values = Arena.ofAuto().allocate(Native.BCF_OPTIONS);
        values.copyFrom(b.values);
        propensityScores = b.propensityScores;
    }

    /** Fills both structs with R's defaults. */
    static void defaults(MemorySegment options, MemorySegment bcfOptions) {
        Native.get(() -> {
            Native.BCF_OPTIONS_DEFAULT.invokeExact(options, OPTIONS_SIZE, bcfOptions, SIZE);
            return null;
        });
    }

    /**
     * The settings that the engine starts from.
     *
     * @return the defaults
     */
    public static BcfOptions defaults() {
        return builder().build();
    }

    /**
     * Starts from the defaults.
     *
     * @return a builder
     */
    public static Builder builder() {
        MemorySegment values = Arena.ofAuto().allocate(Native.BCF_OPTIONS);
        try (Arena arena = Arena.ofConfined()) {
            defaults(arena.allocate(Native.OPTIONS), values);
        }
        return new Builder(values);
    }

    private static long at(String name) {
        return Native.BCF_OPTIONS.byteOffset(PathElement.groupElement(name));
    }

    /** The struct for a call with data of this many rows. */
    MemorySegment forCall(int rows, Arena arena) {
        MemorySegment b = arena.allocate(Native.BCF_OPTIONS);
        b.copyFrom(values);
        if (propensityScores != null) {
            BcfModel.checkScores(propensityScores, rows);
            b.set(ADDRESS, at("propensity_scores"), arena.allocateFrom(JAVA_DOUBLE, propensityScores));
        }
        return b;
    }

    /** Changes settings. */
    public static final class Builder {
        private final MemorySegment values;
        private double[] propensityScores;

        private Builder(MemorySegment values) {
            this.values = values;
        }

        /**
         * The number of trees of the forest of the effect (50).
         *
         * @param numEffectTrees at least 1
         * @return this builder
         */
        public Builder numEffectTrees(int numEffectTrees) {
            values.set(JAVA_INT, at("num_effect_trees"), numEffectTrees);
            return this;
        }

        /**
         * The prior of the effect's trees: alpha (0.25), beta (3) and k (2), as {@link BartOptions.Builder#alpha}, {@code beta} and {@code k}.
         *
         * @param alpha the probability that the root of a tree is split
         * @param beta how fast that probability falls with depth
         * @param k how strongly the values of the leaves are shrunk
         * @return this builder
         */
        public Builder effectPrior(double alpha, double beta, double k) {
            values.set(JAVA_DOUBLE, at("effect_alpha"), alpha);
            values.set(JAVA_DOUBLE, at("effect_beta"), beta);
            values.set(JAVA_DOUBLE, at("effect_k"), k);
            return this;
        }

        /**
         * Gives the propensity scores instead of having them estimated by a probit BART model of the treatment.
         *
         * @param scores the probability of the treatment per row
         * @return this builder
         */
        public Builder propensityScores(double... scores) {
            propensityScores = scores.clone();
            return this;
        }

        /**
         * The rule that flags units without overlap (R's {@code overlap_rule}).
         *
         * @param rule by the posterior standard deviations or a chi-squared test
         * @return this builder
         */
        public Builder overlapRule(WrapperOptions.OverlapRule rule) {
            values.set(JAVA_INT, at("overlap_chisq"), rule.ordinal());
            return this;
        }

        /**
         * The cutoff of the rule.
         *
         * @param overlapCut the cutoff; NaN for that of the rule
         * @return this builder
         */
        public Builder overlapCut(double overlapCut) {
            values.set(JAVA_DOUBLE, at("overlap_cut"), overlapCut);
            return this;
        }

        /**
         * Whether the flagged units are left out of the average effects.
         *
         * @param excludeFlagged yes or no
         * @return this builder
         */
        public Builder excludeFlagged(boolean excludeFlagged) {
            values.set(JAVA_INT, at("exclude_flagged"), excludeFlagged ? 1 : 0);
            return this;
        }

        /**
         * The probability of the intervals of the average effects (0.95).
         *
         * @param confLevel between 0 and 1
         * @return this builder
         */
        public Builder confLevel(double confLevel) {
            values.set(JAVA_DOUBLE, at("conf_level"), confLevel);
            return this;
        }

        /**
         * The settings.
         *
         * @return the settings
         */
        public BcfOptions build() {
            return new BcfOptions(this);
        }
    }
}
