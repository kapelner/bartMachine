package io.github.kapelner.bartmachine;

import static java.lang.foreign.ValueLayout.ADDRESS;
import static java.lang.foreign.ValueLayout.JAVA_DOUBLE;
import static java.lang.foreign.ValueLayout.JAVA_INT;

import java.lang.foreign.Arena;
import java.lang.foreign.MemoryLayout.PathElement;
import java.lang.foreign.MemorySegment;
import java.util.List;

/**
 * What an {@link ExtendedModel} has besides its trees, R's arguments {@code linear_covariates}, {@code random_intercepts}, {@code censored},
 * {@code y_upper}, {@code heteroskedastic} and {@code ordinal_link} of {@code bartMachine()}. The parts can be combined, but censoring and
 * heteroskedastic noise need a regression, and the cloglog link takes neither a linear part nor random intercepts. The engine checks them.
 */
public final class ExtendedOptions {
    /** The link of an ordinal model. */
    public enum OrdinalLink {
        /** The cumulative probit (the default). */
        PROBIT,
        /** The cumulative complementary log-log. */
        CLOGLOG
    }

    private static final long SIZE = Native.EXTENDED_OPTIONS.byteSize();

    private final MemorySegment values;
    private final List<String> linearCovariates;
    private final String randomIntercepts;
    private final boolean[] censored;
    private final double[] yUpper;

    private ExtendedOptions(Builder b) {
        values = Arena.ofAuto().allocate(Native.EXTENDED_OPTIONS);
        values.copyFrom(b.values);
        linearCovariates = b.linearCovariates;
        randomIntercepts = b.randomIntercepts;
        censored = b.censored;
        yUpper = b.yUpper;
    }

    /**
     * None of the parts, with the engine's other defaults: enough for an ordinal response.
     *
     * @return the defaults
     */
    public static ExtendedOptions defaults() {
        return builder().build();
    }

    /**
     * Starts from the defaults.
     *
     * @return a builder
     */
    public static Builder builder() {
        MemorySegment values = Arena.ofAuto().allocate(Native.EXTENDED_OPTIONS);
        Native.get(() -> {
            Native.EXTENDED_OPTIONS_DEFAULT.invokeExact(values, SIZE);
            return null;
        });
        return new Builder(values);
    }

    private static long at(String name) {
        return Native.EXTENDED_OPTIONS.byteOffset(PathElement.groupElement(name));
    }

    /** The struct for a call with this response, null for an ordinal one. */
    MemorySegment forCall(double[] y, int rows, Arena arena) {
        MemorySegment e = arena.allocate(Native.EXTENDED_OPTIONS);
        e.copyFrom(values);
        if (!linearCovariates.isEmpty()) {
            MemorySegment names = arena.allocate(ADDRESS, linearCovariates.size());
            for (int i = 0; i < linearCovariates.size(); i++) {
                names.setAtIndex(ADDRESS, i, arena.allocateFrom(linearCovariates.get(i)));
            }
            e.set(ADDRESS, at("linear_covariates"), names);
            e.set(JAVA_INT, at("num_linear_covariates"), linearCovariates.size());
        }
        if (randomIntercepts != null) {
            e.set(ADDRESS, at("random_intercepts"), arena.allocateFrom(randomIntercepts));
        }
        if (censored != null && yUpper != null) {
            throw new IllegalArgumentException("give censored or yUpper, not both");
        }
        double[] upper = yUpper;
        if (censored != null) {
            if (y == null) {
                throw new IllegalArgumentException("censoring needs a regression");
            }
            if (censored.length != rows) {
                throw new IllegalArgumentException("censored has " + censored.length + " values, the data " + rows + " rows");
            }
            upper = y.clone();
            for (int i = 0; i < rows; i++) {
                upper[i] = censored[i] ? Double.POSITIVE_INFINITY : y[i];
            }
        }
        if (upper != null) {
            if (upper.length != rows) {
                throw new IllegalArgumentException("yUpper has " + upper.length + " values, the data " + rows + " rows");
            }
            e.set(ADDRESS, at("y_upper"), arena.allocateFrom(JAVA_DOUBLE, upper));
        }
        return e;
    }

    /** Changes settings. */
    public static final class Builder {
        private final MemorySegment values;
        private List<String> linearCovariates = List.of();
        private String randomIntercepts;
        private boolean[] censored;
        private double[] yUpper;

        private Builder(MemorySegment values) {
            this.values = values;
        }

        /**
         * Covariates that enter linearly. The trees do not split on them.
         *
         * @param names the names of columns of numbers
         * @return this builder
         */
        public Builder linearCovariates(String... names) {
            linearCovariates = List.of(names);
            return this;
        }

        /**
         * Random intercepts of groups. The trees do not split on them.
         *
         * @param name the name of a factor whose levels are the groups
         * @return this builder
         */
        public Builder randomIntercepts(String name) {
            randomIntercepts = name;
            return this;
        }

        /**
         * Which responses are right censored: only known to be at least the value given. Regression only.
         *
         * @param censored a flag per row
         * @return this builder
         */
        public Builder censored(boolean... censored) {
            this.censored = censored.clone();
            return this;
        }

        /**
         * The upper ends of responses known to lie in an interval, whose lower ends are the response. Regression only.
         *
         * @param yUpper a value per row: equal to the response where it was observed exactly, infinite where it is right censored
         * @return this builder
         */
        public Builder yUpper(double... yUpper) {
            this.yUpper = yUpper.clone();
            return this;
        }

        /**
         * Whether the standard deviation of the noise depends on the predictors, by a forest of its own. Regression only.
         *
         * @param heteroskedastic yes or no
         * @return this builder
         */
        public Builder heteroskedastic(boolean heteroskedastic) {
            values.set(JAVA_INT, at("heteroskedastic"), heteroskedastic ? 1 : 0);
            return this;
        }

        /**
         * The number of trees of the forest of the variance (50).
         *
         * @param numVarianceTrees at least 1
         * @return this builder
         */
        public Builder numVarianceTrees(int numVarianceTrees) {
            values.set(JAVA_INT, at("num_variance_trees"), numVarianceTrees);
            return this;
        }

        /**
         * How much the standard deviation s(x) of the noise may vary a priori: the prior standard deviation of log s^2(x) (1.5). With a probability of about 95%
         * s(x) is a priori within a factor of exp(variancePriorSd) of the prior estimate of sigma: 4.5 for 1.5, 2.1 for 0.75. Heteroskedastic models only.
         *
         * @param variancePriorSd from 0.01 to 10
         * @return this builder
         */
        public Builder variancePriorSd(double variancePriorSd) {
            values.set(JAVA_DOUBLE, at("variance_prior_sd"), variancePriorSd);
            return this;
        }

        /**
         * The link of an ordinal model.
         *
         * @param link probit or cloglog
         * @return this builder
         */
        public Builder ordinalLink(OrdinalLink link) {
            values.set(JAVA_INT, at("ordinal_link"), link.ordinal());
            return this;
        }

        /**
         * The probability above which the confusion matrix of {@link ExtendedModel#summary()} predicts the positive class (0.5). Classification only.
         *
         * @param probRuleClass between 0 and 1
         * @return this builder
         */
        public Builder probRuleClass(double probRuleClass) {
            values.set(JAVA_DOUBLE, at("prob_rule"), probRuleClass);
            return this;
        }

        /**
         * The settings.
         *
         * @return the settings
         */
        public ExtendedOptions build() {
            return new ExtendedOptions(this);
        }
    }
}
