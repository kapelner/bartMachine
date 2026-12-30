package io.github.kapelner.bartmachine;

import static java.lang.foreign.ValueLayout.ADDRESS;
import static java.lang.foreign.ValueLayout.JAVA_DOUBLE;
import static java.lang.foreign.ValueLayout.JAVA_INT;

import java.lang.foreign.Arena;
import java.lang.foreign.MemoryLayout.PathElement;
import java.lang.foreign.MemorySegment;
import java.util.ArrayList;
import java.util.List;
import java.util.OptionalDouble;
import java.util.OptionalInt;

/**
 * The settings of a model. The defaults are the engine's. The names are those of R's {@code bartMachine()}, whose help says more about each. The
 * engine checks them when a model is built.
 */
public final class BartOptions {
    /** From what the rough estimate of the error variance is computed, on which its prior is based. */
    public enum VarianceEstimate {
        /** The residuals of a linear regression. */
        OLS,
        /** The variance of the response. */
        VARIANCE
    }

    /** What a regression models (R's {@code response_transform}). */
    public enum ResponseTransform {
        /** The response as it is. */
        NONE,
        /** Its logarithm, for a response above 0; predictions are on the scale of the response. */
        LOG
    }

    private static final long SIZE = Native.OPTIONS.byteSize();

    /** A bart_options without its pointers, which are set for a call. */
    private final MemorySegment values;
    private final double[] covPriorVec;
    private final List<List<String>> interactionConstraints;

    private BartOptions(Builder b) {
        values = Arena.ofAuto().allocate(Native.OPTIONS);
        values.copyFrom(b.values);
        covPriorVec = b.covPriorVec;
        interactionConstraints = b.interactionConstraints;
    }

    /**
     * The settings that the engine starts from.
     *
     * @return the defaults
     */
    public static BartOptions defaults() {
        return builder().build();
    }

    /**
     * Starts from the defaults.
     *
     * @return a builder
     */
    public static Builder builder() {
        MemorySegment values = Arena.ofAuto().allocate(Native.OPTIONS);
        Native.get(() -> {
            Native.OPTIONS_DEFAULT.invokeExact(values, SIZE);
            return null;
        });
        return new Builder(values, null, List.of());
    }

    /** The defaults of a causal forest. */
    static BartOptions ofBcf() {
        MemorySegment values = Arena.ofAuto().allocate(Native.OPTIONS);
        try (Arena arena = Arena.ofConfined()) {
            BcfOptions.defaults(values, arena.allocate(Native.BCF_OPTIONS));
        }
        return new Builder(values, null, List.of()).build();
    }

    /** Puts the best setting of a cross-validation (the first of its table) into a bart_options. */
    static void setBest(MemorySegment o, Results stats, boolean regression) {
        o.set(JAVA_INT, at("num_trees"), (int) stats.get("num_trees")[0]);
        o.set(JAVA_DOUBLE, at("k"), stats.get("k")[0]);
        o.set(JAVA_DOUBLE, at("alpha"), stats.get("alpha")[0]);
        double cuts = stats.get("num_cuts")[0];
        o.set(JAVA_INT, at("num_cuts"), Double.isNaN(cuts) ? 0 : (int) cuts);
        if (regression) {
            o.set(JAVA_DOUBLE, at("nu"), stats.get("nu")[0]);
            o.set(JAVA_DOUBLE, at("q"), stats.get("q")[0]);
        }
    }

    /**
     * Starts from these settings.
     *
     * @return a builder
     */
    public Builder toBuilder() {
        MemorySegment copy = Arena.ofAuto().allocate(Native.OPTIONS);
        copy.copyFrom(values);
        return new Builder(copy, covPriorVec, interactionConstraints);
    }

    private static long at(String name) {
        return Native.OPTIONS.byteOffset(PathElement.groupElement(name));
    }

    private int integer(String name) {
        return values.get(JAVA_INT, at(name));
    }

    private double number(String name) {
        return values.get(JAVA_DOUBLE, at(name));
    }

    private OptionalDouble optional(String name) {
        double v = number(name);
        return Double.isNaN(v) ? OptionalDouble.empty() : OptionalDouble.of(v);
    }

    /** The struct for a call about these data. */
    MemorySegment forCall(DataTable data, boolean classification, Arena arena) {
        return forCall(data, classification, List.of(), arena);
    }

    /** The same for a model built on the fits, whose interaction groups may also name the columns it adds (after those of the data). */
    MemorySegment forCall(DataTable data, boolean classification, List<String> added, Arena arena) {
        MemorySegment o = arena.allocate(Native.OPTIONS);
        o.copyFrom(values);
        o.set(JAVA_INT, at("classification"), classification ? 1 : 0);
        if (covPriorVec != null) {
            if (covPriorVec.length != data.names().size()) {
                throw new IllegalArgumentException("covPriorVec has " + covPriorVec.length + " weights, the data " + data.names().size() + " columns");
            }
            o.set(ADDRESS, at("cov_prior_vec"), arena.allocateFrom(JAVA_DOUBLE, covPriorVec));
        }
        if (!interactionConstraints.isEmpty()) {
            int[] starts = new int[interactionConstraints.size() + 1];
            List<Integer> columns = new ArrayList<>();
            for (int g = 0; g < interactionConstraints.size(); g++) {
                for (String name : interactionConstraints.get(g)) {
                    int at = data.names().indexOf(name);
                    if (at < 0 && added.contains(name)) {
                        at = data.names().size() + added.indexOf(name);
                    }
                    columns.add(at < 0 ? data.indexOf(name) : at);
                }
                starts[g + 1] = columns.size();
            }
            o.set(JAVA_INT, at("num_interaction_groups"), interactionConstraints.size());
            o.set(ADDRESS, at("interaction_group_starts"), arena.allocateFrom(JAVA_INT, starts));
            o.set(ADDRESS, at("interaction_columns"), arena.allocateFrom(JAVA_INT, columns.stream().mapToInt(Integer::intValue).toArray()));
        }
        return o;
    }

    /**
     * The number of trees.
     *
     * @return trees
     */
    public int numTrees() {
        return integer("num_trees");
    }

    /**
     * The number of iterations of each chain that are thrown away at its start.
     *
     * @return iterations
     */
    public int numBurnIn() {
        return integer("num_burn_in");
    }

    /**
     * The number of draws from the posterior distribution, over all chains.
     *
     * @return draws
     */
    public int numSamples() {
        return integer("num_samples");
    }

    /**
     * The number of independent Markov chains; 0 for one per thread. Set it for results that do not depend on the number of threads.
     *
     * @return chains
     */
    public int numChains() {
        return integer("num_chains");
    }

    /**
     * Every how many iterations after the burn-in a draw is kept.
     *
     * @return iterations per draw
     */
    public int thin() {
        return integer("thin");
    }

    /**
     * The number of evenly spaced split values of each predictor; 0 for the values in the data.
     *
     * @return split values
     */
    public int numCuts() {
        return integer("num_cuts");
    }

    /**
     * How many of the first burn-in iterations grow every tree anew from its root, which helps with many predictors or strong signals.
     *
     * @return iterations
     */
    public int numWarmStart() {
        return integer("num_warm_start");
    }

    /**
     * Of a heteroskedastic model, the share of the burn-in in which the trees of the mean are fitted at a constant variance.
     *
     * @return at least 0 and below 1; 0 for none
     */
    public double constantVarianceShare() {
        return number("constant_variance_share");
    }

    /**
     * With a number such as 30, a factor with more than two levels becomes that many numeric features, each with its levels in a random order,
     * instead of an indicator per level. Helps when there are many levels.
     *
     * @return orders; 0 for indicators
     */
    public int factorOrders() {
        return integer("factor_orders");
    }

    /**
     * The probability that the root of a tree is split, in the prior.
     *
     * @return between 0 and 1
     */
    public double alpha() {
        return number("alpha");
    }

    /**
     * How fast that probability falls with depth d: alpha (1 + d)^-beta.
     *
     * @return not negative
     */
    public double beta() {
        return number("beta");
    }

    /**
     * How strongly the values of the leaves are shrunk; larger is more. Without a value it is the engine's default: 5 with a {@link #quantile()}, else 2.
     *
     * @return the value, if one was given
     */
    public OptionalDouble k() {
        return optional("k");
    }

    /**
     * The quantile of the prior of the error variance at which its rough estimate lies. Regression only.
     *
     * @return between 0 and 1
     */
    public double q() {
        return number("q");
    }

    /**
     * The degrees of freedom of the prior of the error variance. Regression only.
     *
     * @return positive
     */
    public double nu() {
        return number("nu");
    }

    /**
     * Whether the chains start from trees drawn from the prior instead of from stumps.
     *
     * @return yes or no
     */
    public boolean dispersedStarts() {
        return integer("dispersed_starts") != 0;
    }

    /**
     * Whether the change step may pick any split, not only those above two leaves.
     *
     * @return yes or no
     */
    public boolean changeAnyNode() {
        return integer("change_any_node") != 0;
    }

    /**
     * Whether the shrinkage that k sets is sampled too; k is then its start.
     *
     * @return yes or no, or null (the engine's default) for: for classification only
     */
    public Boolean sampleK() {
        int value = integer("sample_k");
        return value < 0 ? null : value != 0;
    }

    /**
     * Whether the probabilities that predictors are chosen have a sparse prior (Linero 2018): for many predictors of which few matter.
     *
     * @return yes or no, or null (the default) for that of the model: yes, but no for causal effects, whose small averages it shrinks
     */
    public Boolean sparse() {
        int value = integer("sparse");
        return value < 0 ? null : value != 0;
    }

    /**
     * Whether the data may have missing values, which then are sent left or right by each split. Otherwise they are an error.
     *
     * @return yes or no
     */
    public boolean useMissingData() {
        return integer("use_missing_data") != 0;
    }

    /**
     * Whether indicators of missing values become features as well. Needs {@link Builder#useMissingData(boolean)}.
     *
     * @return yes or no
     */
    public boolean missingIndicators() {
        return integer("missing_indicators") != 0;
    }

    /**
     * Whether the kept trees also hold the average response of the training rows in every leaf, for {@link BartModel#extractRawNodeData}'s {@code y_avg}
     * and posterior moments. It changes no draw, and the model file never holds them.
     *
     * @return yes or no
     */
    public boolean keepLeafYAvg() {
        return integer("keep_leaf_y_avg") != 0;
    }

    /**
     * What a regression models: the response or its logarithm.
     *
     * @return {@link ResponseTransform#NONE} by default
     */
    public ResponseTransform responseTransform() {
        return ResponseTransform.values()[integer("response_transform")];
    }

    /**
     * The quantile of the response that a regression models instead of its mean.
     *
     * @return its probability, if one was given
     */
    public OptionalDouble quantile() {
        return optional("quantile");
    }

    /**
     * Whether the errors of a regression are a Dirichlet-process mixture of normals instead of normal.
     *
     * @return no by default
     */
    public boolean nonparametricErrors() {
        return integer("nonparametric_errors") != 0;
    }

    /**
     * The prior of nonparametric errors.
     *
     * @return the parts that were given
     */
    public ErrorPrior errorPrior() {
        double clusters = number("error_prior_max_clusters");
        return new ErrorPrior(part("error_prior_nu"), part("error_prior_q"), part("error_prior_mean_scale"), Double.isNaN(clusters) ? null : (int) clusters,
                part("error_prior_power"), part("error_prior_concentration"));
    }

    private Double part(String name) {
        double v = number(name);
        return Double.isNaN(v) ? null : v;
    }

    /**
     * The relative probabilities of the three proposals of the sampler: to grow, prune and change a tree.
     *
     * @return three weights
     */
    public double[] mhProbSteps() {
        return values.asSlice(at("mh_prob_steps"), 3 * JAVA_DOUBLE.byteSize()).toArray(JAVA_DOUBLE);
    }

    /**
     * From what the rough estimate of the error variance is computed.
     *
     * @return the kind of estimate
     */
    public VarianceEstimate varianceEstimate() {
        return VarianceEstimate.values()[integer("s_sq_y")];
    }

    /**
     * The given rough estimate of the error variance.
     *
     * @return the estimate, if one was given
     */
    public OptionalDouble sigSqEst() {
        return optional("sig_sq_est");
    }

    /**
     * The seed of the random numbers.
     *
     * @return the seed, if one was given
     */
    public OptionalInt seed() {
        return integer("has_seed") == 0 ? OptionalInt.empty() : OptionalInt.of(integer("seed"));
    }

    /**
     * The prior weights of the columns of the data.
     *
     * @return a weight per column, or null for equal ones
     */
    public double[] covPriorVec() {
        return covPriorVec == null ? null : covPriorVec.clone();
    }

    /**
     * The groups of columns that may interact.
     *
     * @return the names of the columns of every group; none for no constraints
     */
    public List<List<String>> interactionConstraints() {
        return interactionConstraints;
    }

    /** Changes settings. */
    public static final class Builder {
        private final MemorySegment values;
        private double[] covPriorVec;
        private List<List<String>> interactionConstraints;

        private Builder(MemorySegment values, double[] covPriorVec, List<List<String>> interactionConstraints) {
            this.values = values;
            this.covPriorVec = covPriorVec;
            this.interactionConstraints = interactionConstraints;
        }

        private Builder set(String name, int value) {
            values.set(JAVA_INT, at(name), value);
            return this;
        }

        private Builder set(String name, double value) {
            values.set(JAVA_DOUBLE, at(name), value);
            return this;
        }

        /**
         * The number of trees.
         *
         * @param numTrees trees
         * @return this builder
         */
        public Builder numTrees(int numTrees) {
            return set("num_trees", numTrees);
        }

        /**
         * The number of iterations of each chain that are thrown away at its start.
         *
         * @param numBurnIn iterations
         * @return this builder
         */
        public Builder numBurnIn(int numBurnIn) {
            return set("num_burn_in", numBurnIn);
        }

        /**
         * The number of draws from the posterior distribution, over all chains.
         *
         * @param numSamples draws; 0 (the default): 1500 for binary classification with a sampled k, else 1000
         * @return this builder
         */
        public Builder numSamples(int numSamples) {
            return set("num_samples", numSamples);
        }

        /**
         * The number of independent Markov chains; 0 for one per thread. Set it for results that do not depend on the number of threads.
         *
         * @param numChains chains
         * @return this builder
         */
        public Builder numChains(int numChains) {
            return set("num_chains", numChains);
        }

        /**
         * Every how many iterations after the burn-in a draw is kept.
         *
         * @param thin iterations per draw
         * @return this builder
         */
        public Builder thin(int thin) {
            return set("thin", thin);
        }

        /**
         * The number of evenly spaced split values of each predictor; 0 for the values in the data.
         *
         * @param numCuts split values
         * @return this builder
         */
        public Builder numCuts(int numCuts) {
            return set("num_cuts", numCuts);
        }

        /**
         * How many of the first burn-in iterations grow every tree anew from its root, which helps with many predictors or strong signals.
         *
         * @param numWarmStart iterations
         * @return this builder
         */
        public Builder numWarmStart(int numWarmStart) {
            return set("num_warm_start", numWarmStart);
        }

        /**
         * Of a heteroskedastic model ({@code heteroskedastic} of {@link ExtendedOptions}), the share of the burn-in in which the trees of the mean are fitted at a
         * constant variance, before the variance forest gives the weights. Models of constant variance refuse it.
         *
         * @param constantVarianceShare at least 0 and below 1; 0, the default, for none
         * @return this builder
         */
        public Builder constantVarianceShare(double constantVarianceShare) {
            return set("constant_variance_share", constantVarianceShare);
        }

        /**
         * With a number such as 30, a factor with more than two levels becomes that many numeric features, each with its levels in a random order,
         * instead of an indicator per level. Helps when there are many levels.
         *
         * @param factorOrders orders; 0 for indicators
         * @return this builder
         */
        public Builder factorOrders(int factorOrders) {
            return set("factor_orders", factorOrders);
        }

        /**
         * The probability that the root of a tree is split, in the prior.
         *
         * @param alpha between 0 and 1
         * @return this builder
         */
        public Builder alpha(double alpha) {
            return set("alpha", alpha);
        }

        /**
         * How fast that probability falls with depth d: alpha (1 + d)^-beta.
         *
         * @param beta not negative
         * @return this builder
         */
        public Builder beta(double beta) {
            return set("beta", beta);
        }

        /**
         * How strongly the values of the leaves are shrunk; larger is more. The default is 2, and 5 with a {@link #quantile(double)}.
         *
         * @param k positive
         * @return this builder
         */
        public Builder k(double k) {
            return set("k", k);
        }

        /**
         * The quantile of the prior of the error variance at which its rough estimate lies. Regression only.
         *
         * @param q between 0 and 1
         * @return this builder
         */
        public Builder q(double q) {
            return set("q", q);
        }

        /**
         * The degrees of freedom of the prior of the error variance. Regression only.
         *
         * @param nu positive
         * @return this builder
         */
        public Builder nu(double nu) {
            return set("nu", nu);
        }

        /**
         * Whether the chains start from trees drawn from the prior instead of from stumps.
         *
         * @param dispersedStarts yes or no
         * @return this builder
         */
        public Builder dispersedStarts(boolean dispersedStarts) {
            return set("dispersed_starts", dispersedStarts ? 1 : 0);
        }

        /**
         * Whether the change step may pick any split, not only those above two leaves.
         *
         * @param changeAnyNode yes or no
         * @return this builder
         */
        public Builder changeAnyNode(boolean changeAnyNode) {
            return set("change_any_node", changeAnyNode ? 1 : 0);
        }

        /**
         * Whether the shrinkage that k sets is sampled too; k is then its start.
         *
         * @param sampleK yes or no, or null for classification only (the engine's default)
         * @return this builder
         */
        public Builder sampleK(Boolean sampleK) {
            return set("sample_k", sampleK == null ? -1 : sampleK ? 1 : 0);
        }

        /**
         * Whether the probabilities that predictors are chosen have a sparse prior (Linero 2018): for many predictors of which few matter.
         *
         * @param sparse yes or no, or null for the default of the model: yes, but no for causal effects, whose small averages it shrinks
         * @return this builder
         */
        public Builder sparse(Boolean sparse) {
            return set("sparse", sparse == null ? -1 : sparse ? 1 : 0);
        }

        /**
         * Whether the data may have missing values, which then are sent left or right by each split. Otherwise they are an error.
         *
         * @param useMissingData yes or no
         * @return this builder
         */
        public Builder useMissingData(boolean useMissingData) {
            return set("use_missing_data", useMissingData ? 1 : 0);
        }

        /**
         * Whether indicators of missing values become features as well. Needs {@link #useMissingData(boolean)}.
         *
         * @param missingIndicators yes or no
         * @return this builder
         */
        public Builder missingIndicators(boolean missingIndicators) {
            return set("missing_indicators", missingIndicators ? 1 : 0);
        }

        /**
         * Whether the kept trees also hold the average response of the training rows in every leaf ({@link BartModel#extractRawNodeData}). It changes no
         * draw; off by default.
         *
         * @param keepLeafYAvg yes or no
         * @return this builder
         */
        public Builder keepLeafYAvg(boolean keepLeafYAvg) {
            return set("keep_leaf_y_avg", keepLeafYAvg ? 1 : 0);
        }

        /**
         * {@link ResponseTransform#LOG}: a regression of log(y), y &gt; 0, whose predictions, intervals and errors of {@code Bart.kFoldCv} are on the scale of y. For
         * {@link Bart#bartMachineExtended}, {@link Bart#bartMachineExtendedCV} and {@code Bart.kFoldCv}; everything else refuses it: give it log(y) as the response.
         *
         * @param transform what to model
         * @return this builder
         */
        public Builder responseTransform(ResponseTransform transform) {
            return set("response_transform", transform.ordinal());
        }

        /**
         * A regression of a quantile of the response instead of its mean, such as 0.5 for the median (quantile BART). For {@link Bart#bartMachineExtended}, which then needs
         * none of its parts, and {@code Bart.kFoldCv}, whose errors are then {@link QuantileErrors}; everything else refuses it. Not to be confused with {@link #q(double)}.
         *
         * @param quantile a probability strictly between 0 and 1
         * @return this builder
         */
        public Builder quantile(double quantile) {
            if (Double.isNaN(quantile)) { // C's "none"
                throw new IllegalArgumentException("quantile must be strictly between 0 and 1.");
            }
            return set("quantile", quantile);
        }

        /**
         * R's {@code nonparametric_errors}: the errors of a regression are not assumed normal. Their distribution, the same at every x, is a Dirichlet-process mixture of
         * normals, estimated with the trees. For {@link Bart#bartMachineExtended}, with linear covariates or without; everything else refuses it. See
         * {@link ExtendedModel#getErrorDensity()}.
         *
         * @param nonparametricErrors yes or no
         * @return this builder
         */
        public Builder nonparametricErrors(boolean nonparametricErrors) {
            return set("nonparametric_errors", nonparametricErrors ? 1 : 0);
        }

        /**
         * The prior of nonparametric errors (R's {@code error_prior}), only with {@link #nonparametricErrors}.
         *
         * @param prior some of its parts
         * @return this builder
         */
        public Builder errorPrior(ErrorPrior prior) {
            set("error_prior_nu", given(prior.nu()));
            set("error_prior_q", given(prior.q()));
            set("error_prior_mean_scale", given(prior.meanScale()));
            set("error_prior_max_clusters", given(prior.maxClusters() == null ? null : (Double) prior.maxClusters().doubleValue()));
            set("error_prior_power", given(prior.power()));
            return set("error_prior_concentration", given(prior.concentration()));
        }

        private static double given(Double part) {
            if (part != null && !Double.isFinite(part)) {
                throw new IllegalArgumentException("the parts of the error prior must be finite numbers");
            }
            return part == null ? Double.NaN : part;
        }

        /**
         * The relative probabilities of the three proposals of the sampler.
         *
         * @param grow to split a leaf
         * @param prune to undo a split above two leaves
         * @param change to give a split another rule
         * @return this builder
         */
        public Builder mhProbSteps(double grow, double prune, double change) {
            MemorySegment.copy(new double[] {grow, prune, change}, 0, values, JAVA_DOUBLE, at("mh_prob_steps"), 3);
            return this;
        }

        /**
         * From what the rough estimate of the error variance is computed. Regression only.
         *
         * @param estimate the kind of estimate
         * @return this builder
         */
        public Builder varianceEstimate(VarianceEstimate estimate) {
            return set("s_sq_y", estimate.ordinal());
        }

        /**
         * Gives the rough estimate of the error variance instead of having it computed. Regression only.
         *
         * @param sigSqEst the estimate, on the scale of the response squared
         * @return this builder
         */
        public Builder sigSqEst(double sigSqEst) {
            return set("sig_sq_est", sigSqEst);
        }

        /**
         * Makes the results reproducible; see {@link #numChains(int)}.
         *
         * @param seed any number
         * @return this builder
         */
        public Builder seed(int seed) {
            return set("has_seed", 1).set("seed", seed);
        }

        /**
         * How often the columns of the data are tried for splits, relative to each other.
         *
         * @param weights a positive weight per column of the data, in their order; the features of a factor share its weight
         * @return this builder
         */
        public Builder covPriorVec(double... weights) {
            covPriorVec = weights.clone();
            return this;
        }

        /**
         * Lets columns interact only within groups.
         *
         * @param groups the names of the columns of every group; a column may be in several
         * @return this builder
         */
        public Builder interactionConstraints(List<List<String>> groups) {
            interactionConstraints = groups.stream().map(List::copyOf).toList();
            return this;
        }

        /**
         * The settings.
         *
         * @return the settings
         */
        public BartOptions build() {
            return new BartOptions(this);
        }
    }
}
