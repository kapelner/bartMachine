package io.github.kapelner.bartmachine;

import static java.lang.foreign.ValueLayout.ADDRESS;
import static java.lang.foreign.ValueLayout.JAVA_DOUBLE;
import static java.lang.foreign.ValueLayout.JAVA_INT;

import java.lang.foreign.Arena;
import java.lang.foreign.MemoryLayout.PathElement;
import java.lang.foreign.MemorySegment;
import java.util.Arrays;
import java.util.LinkedHashMap;
import java.util.Map;

/**
 * The settings of {@link Bart#bartMachineClassesCV}, R's arguments of {@code bartMachineCV()} besides those of the model. What is not given has the engine's default,
 * which is R's. The engine checks them.
 */
public final class CvOptions {
    /** The error that a choice among settings minimizes (R's {@code loss_function}). */
    public enum Loss {
        /** The Brier score, the default of classification. For regression this and the next two mean that none is given. */
        BRIER,
        /** The mean negative log likelihood. */
        LOG,
        /** The share of rows whose class is predicted wrongly. */
        MISCLASSIFICATION,
        /** Of ordinal responses only, whose default it is: the ranked probability score, the sum over the cutpoints of the Brier scores of P(y &lt;= level). */
        RPS,
        /** Of regression only, whose default it is unless both values of {@link Builder#heteroskedasticCvs} are compared: the root mean squared error. */
        RMSE,
        /**
         * Of regression only: minus the mean log predictive density of the held-out responses, on the scale of y. It judges the whole predictive
         * distribution, so also the noise, not only the mean, and can have any sign.
         */
        LOG_DENSITY
    }

    /** How the settings are found. */
    public enum Search {
        /** Every combination of the values (the default). */
        GRID,
        /** Random settings between the smallest and the largest of the values. */
        RANDOM,
        /** Many settings with short chains, of which the best go on with longer ones (successive halving). */
        HALVING,
        /** Settings that a model of the errors so far proposes (Bayesian optimization). */
        BAYESOPT
    }

    private static final long SIZE = Native.CV_OPTIONS.byteSize();
    private static final String HETEROSKEDASTIC = "heteroskedastic_cvs";

    private final MemorySegment values;
    private final Map<String, Object> arrays; // int[] or double[] by the name of the pointer
    private final int[] folds;
    private final boolean lossGiven;
    private final ExtendedOptions noise;
    private final boolean variancePriorGiven;

    private CvOptions(Builder b) {
        values = Arena.ofAuto().allocate(Native.CV_OPTIONS);
        values.copyFrom(b.values);
        arrays = new LinkedHashMap<>(b.arrays);
        folds = b.folds;
        lossGiven = b.lossGiven;
        noise = b.noise.build();
        variancePriorGiven = b.variancePriorGiven;
        if (b.heteroskedastic != null) {
            if (arrays.containsKey(HETEROSKEDASTIC)) {
                throw new IllegalArgumentException("give heteroskedasticCvs or heteroskedastic, not both");
            }
            if (b.heteroskedastic) {
                arrays.put(HETEROSKEDASTIC, new int[] {1});
                values.set(JAVA_INT, at("num_" + HETEROSKEDASTIC), 1);
            }
        }
    }

    /** Whether some of the models to try are heteroskedastic, and whether all are. */
    boolean triesHeteroskedastic() {
        return arrays.get(HETEROSKEDASTIC) instanceof int[] kinds && Arrays.stream(kinds).anyMatch(v -> v == 1);
    }

    /** Whether the prior of the variance was given, which the engine refuses without heteroskedastic models. */
    boolean variancePriorGiven() {
        return variancePriorGiven;
    }

    boolean onlyHeteroskedastic() {
        return arrays.get(HETEROSKEDASTIC) instanceof int[] kinds && Arrays.stream(kinds).allMatch(v -> v == 1);
    }

    /** Whether the engine's cross-validation of regressions that may be heteroskedastic is needed. */
    boolean needsRegressionCv(Response response) {
        return (triesHeteroskedastic() || variancePriorGiven) && !response.isClassification();
    }

    /** The bart_extended_options of those models: the number of trees of their variance. */
    MemorySegment noiseForCall(int rows, Arena arena) {
        return noise.forCall(null, rows, arena);
    }

    /**
     * The settings that the engine starts from.
     *
     * @return the defaults
     */
    public static CvOptions defaults() {
        return builder().build();
    }

    /**
     * Starts from the defaults.
     *
     * @return a builder
     */
    public static Builder builder() {
        MemorySegment values = Arena.ofAuto().allocate(Native.CV_OPTIONS);
        Native.get(() -> {
            Native.CV_OPTIONS_DEFAULT.invokeExact(values, SIZE);
            return null;
        });
        return new Builder(values);
    }

    private static long at(String name) {
        return Native.CV_OPTIONS.byteOffset(PathElement.groupElement(name));
    }

    /** The struct for a call with data of this many rows. */
    MemorySegment forCall(int rows, Arena arena) {
        MemorySegment out = arena.allocate(Native.CV_OPTIONS);
        out.copyFrom(values);
        arrays.forEach((name, array) ->
                out.set(ADDRESS, at(name), array instanceof int[] i ? arena.allocateFrom(JAVA_INT, i) : arena.allocateFrom(JAVA_DOUBLE, (double[]) array)));
        if (folds != null) {
            int[] fromOne = Bart.foldsFromOne(folds, rows);
            out.set(ADDRESS, at("folds"), arena.allocateFrom(JAVA_INT, fromOne));
            out.set(JAVA_INT, at("num_folds"), Bart.numFolds(fromOne));
        }
        return out;
    }

    /** The same for an ordinal response, whose loss is the ranked probability score unless another was given. */
    MemorySegment forOrdinalCall(int rows, Arena arena) {
        MemorySegment out = forCall(rows, arena);
        if (!lossGiven) {
            out.set(JAVA_INT, at("loss"), Loss.RPS.ordinal());
        }
        return out;
    }

    /** Changes settings. */
    public static final class Builder {
        private final MemorySegment values;
        private final Map<String, Object> arrays = new LinkedHashMap<>();
        private final ExtendedOptions.Builder noise = ExtendedOptions.builder();
        private Boolean heteroskedastic;
        private boolean variancePriorGiven;
        private boolean lossGiven;
        private int[] folds;

        private Builder(MemorySegment values) {
            this.values = values;
        }

        private Builder array(String name, String count, Object array, int length) {
            if (length == 0) {
                throw new IllegalArgumentException(name + " has no values");
            }
            arrays.put(name, array);
            values.set(JAVA_INT, at(count), length);
            return this;
        }

        /**
         * The numbers of trees (by default 50 and 200).
         *
         * @param numTrees the values
         * @return this builder
         */
        public Builder numTreesCvs(int... numTrees) {
            return array("num_trees_cvs", "num_num_trees_cvs", numTrees.clone(), numTrees.length);
        }

        /**
         * The values of {@code k} (by default 2, 3 and 5 for regression and 0.5, 1 and 2 for classification (1, 2 and 3.5 for LOGIT), or only 2 if k is drawn).
         *
         * @param k the values
         * @return this builder
         */
        public Builder kCvs(double... k) {
            return array("k_cvs", "num_k_cvs", k.clone(), k.length);
        }

        /**
         * The pairs of {@code nu} and {@code q} (by default (3, 0.9), (3, 0.99) and (10, 0.75)). Regression only.
         *
         * @param nuQ arrays of two numbers, nu and q
         * @return this builder
         */
        public Builder nuQCvs(double[]... nuQ) {
            double[] nu = new double[nuQ.length];
            double[] q = new double[nuQ.length];
            for (int i = 0; i < nuQ.length; i++) {
                if (nuQ[i].length != 2) {
                    throw new IllegalArgumentException("nuQCvs takes pairs of nu and q");
                }
                nu[i] = nuQ[i][0];
                q[i] = nuQ[i][1];
            }
            return array("nu_cvs", "num_nu_q_cvs", nu, nu.length).array("q_cvs", "num_nu_q_cvs", q, q.length);
        }

        /**
         * The values of {@code alpha} (by default that of the {@link BartOptions}).
         *
         * @param alpha the values
         * @return this builder
         */
        public Builder alphaCvs(double... alpha) {
            return array("alpha_cvs", "num_alpha_cvs", alpha.clone(), alpha.length);
        }

        /**
         * The numbers of split points per feature (by default that of the {@link BartOptions}).
         *
         * @param numCuts the values; 0 for the values of the data (R's {@code NULL})
         * @return this builder
         */
        public Builder numCutsCvs(int... numCuts) {
            return array("num_cuts_cvs", "num_num_cuts_cvs", numCuts.clone(), numCuts.length);
        }

        /**
         * {@code false, true} compares a k that is drawn with the trees with the fixed values of k: one more setting for each combination of the others
         * (by default, whether it is drawn is that of the {@link BartOptions}). Not for multiclass models.
         *
         * @param sampleK the values
         * @return this builder
         */
        public Builder sampleKCvs(boolean... sampleK) {
            return array("sample_k_cvs", "num_sample_k_cvs", zeroOrOne(sampleK), sampleK.length);
        }

        /**
         * {@code true, false} compares models with and without the sparse prior, twice the grid (by default that of the {@link BartOptions}). Not for
         * multiclass models.
         *
         * @param sparse the values
         * @return this builder
         */
        public Builder sparseCvs(boolean... sparse) {
            return array("sparse_cvs", "num_sparse_cvs", zeroOrOne(sparse), sparse.length);
        }

        /**
         * {@code false, true} compares regressions with a constant variance of the noise with heteroskedastic ones, by {@link Loss#LOG_DENSITY} unless
         * {@link #lossFunction} says otherwise. nu and q have no effect on a heteroskedastic model, so only the first pair is tried with it.
         *
         * @param heteroskedastic the values
         * @return this builder
         */
        public Builder heteroskedasticCvs(boolean... heteroskedastic) {
            return array(HETEROSKEDASTIC, "num_" + HETEROSKEDASTIC, zeroOrOne(heteroskedastic), heteroskedastic.length);
        }

        /**
         * Whether all models to try have a noise whose standard deviation depends on the predictors, as in {@link ExtendedOptions}. Regression only; not
         * together with {@link #heteroskedasticCvs}.
         *
         * @param heteroskedastic yes or no
         * @return this builder
         */
        public Builder heteroskedastic(boolean heteroskedastic) {
            this.heteroskedastic = heteroskedastic;
            return this;
        }

        /**
         * The number of trees of the forest of the variance of the heteroskedastic models (50).
         *
         * @param numVarianceTrees at least 1
         * @return this builder
         */
        public Builder numVarianceTrees(int numVarianceTrees) {
            noise.numVarianceTrees(numVarianceTrees);
            return this;
        }

        /**
         * The prior of that forest, {@link ExtendedOptions.Builder#variancePriorSd} (1.5). Only if some of the models to try are heteroskedastic.
         *
         * @param variancePriorSd from 0.01 to 10
         * @return this builder
         */
        public Builder variancePriorSd(double variancePriorSd) {
            noise.variancePriorSd(variancePriorSd);
            variancePriorGiven = true;
            return this;
        }

        private static int[] zeroOrOne(boolean[] values) {
            int[] out = new int[values.length];
            for (int i = 0; i < out.length; i++) {
                out[i] = values[i] ? 1 : 0;
            }
            return out;
        }

        /**
         * The number of random folds, which follow from the seed (5).
         *
         * @param kFolds at least 2
         * @return this builder
         */
        public Builder kFolds(int kFolds) {
            values.set(JAVA_INT, at("num_folds"), kFolds);
            folds = null;
            return this;
        }

        /**
         * Given folds.
         *
         * @param foldsVec the fold of every row, from 0 to the number of folds - 1
         * @return this builder
         */
        public Builder foldsVec(int... foldsVec) {
            folds = foldsVec.clone();
            return this;
        }

        /**
         * The error to minimize: for classification the Brier score by default, for regression the RMSE, or the log density where
         * {@link #heteroskedasticCvs} has both values.
         *
         * @param lossFunction the kind of error
         * @return this builder
         */
        public Builder lossFunction(Loss lossFunction) {
            values.set(JAVA_INT, at("loss"), lossFunction.ordinal());
            lossGiven = true;
            return this;
        }

        /**
         * The probability above which the positive class is predicted, for the misclassification error (0.5).
         *
         * @param probRuleClass between 0 and 1
         * @return this builder
         */
        public Builder probRuleClass(double probRuleClass) {
            values.set(JAVA_DOUBLE, at("prob_rule"), probRuleClass);
            return this;
        }

        /**
         * How the settings are found.
         *
         * @param search all combinations, or a search between the smallest and the largest of the values
         * @return this builder
         */
        public Builder search(Search search) {
            values.set(JAVA_INT, at("search"), search.ordinal());
            return this;
        }

        /**
         * The work of a search, in settings.
         *
         * @param searchBudget the number of settings; 0 for the size of the grid that the values make
         * @return this builder
         */
        public Builder searchBudget(int searchBudget) {
            values.set(JAVA_INT, at("search_budget"), searchBudget);
            return this;
        }

        /**
         * The share of the burn-in and of the samples that the folds' models have (1).
         *
         * @param share above 0 and at most 1
         * @return this builder
         */
        public Builder cvChainShare(double share) {
            values.set(JAVA_DOUBLE, at("cv_chain_share"), share);
            return this;
        }

        /**
         * Whether settings that differ in nu and q only share their models where that is accurate (yes by default).
         *
         * @param shareModels yes or no
         * @return this builder
         */
        public Builder shareModels(boolean shareModels) {
            values.set(JAVA_INT, at("share_models"), shareModels ? 1 : 0);
            return this;
        }

        /**
         * The settings.
         *
         * @return the settings
         */
        public CvOptions build() {
            return new CvOptions(this);
        }
    }
}
