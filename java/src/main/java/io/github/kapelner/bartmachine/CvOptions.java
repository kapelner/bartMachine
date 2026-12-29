package io.github.kapelner.bartmachine;

import static java.lang.foreign.ValueLayout.ADDRESS;
import static java.lang.foreign.ValueLayout.JAVA_DOUBLE;
import static java.lang.foreign.ValueLayout.JAVA_INT;

import java.lang.foreign.Arena;
import java.lang.foreign.MemoryLayout.PathElement;
import java.lang.foreign.MemorySegment;
import java.util.LinkedHashMap;
import java.util.Map;

/**
 * The settings of {@link Bart#bartMachineClassesCV}, R's arguments of {@code bartMachineCV()} besides those of the model. What is not given has the engine's default,
 * which is R's. The engine checks them.
 */
public final class CvOptions {
    /** The error that a choice among classification models minimizes (R's {@code loss_function}); for regression it is always the RMSE. */
    public enum Loss {
        /** The Brier score (the default). */
        BRIER,
        /** The mean negative log likelihood. */
        LOG,
        /** The share of rows whose class is predicted wrongly. */
        MISCLASSIFICATION,
        /** Of ordinal responses only, whose default it is: the ranked probability score, the sum over the cutpoints of the Brier scores of P(y &lt;= level). */
        RPS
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

    private final MemorySegment values;
    private final Map<String, Object> arrays; // int[] or double[] by the name of the pointer
    private final int[] folds;
    private final boolean lossGiven;

    private CvOptions(Builder b) {
        values = Arena.ofAuto().allocate(Native.CV_OPTIONS);
        values.copyFrom(b.values);
        arrays = new LinkedHashMap<>(b.arrays);
        folds = b.folds;
        lossGiven = b.lossGiven;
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
         * The error to minimize, for classification.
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
