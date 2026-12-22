package io.github.kapelner.bartmachine;

import static java.lang.foreign.ValueLayout.ADDRESS;
import static java.lang.foreign.ValueLayout.JAVA_BYTE;
import static java.lang.foreign.ValueLayout.JAVA_DOUBLE;
import static java.lang.foreign.ValueLayout.JAVA_INT;
import static java.lang.foreign.ValueLayout.JAVA_LONG;

import java.io.IOException;
import java.lang.foreign.Arena;
import java.lang.foreign.MemorySegment;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.EnumMap;
import java.util.List;
import java.util.Map;

/** What builds many models: cross-validation, the choice of the settings by it, the permutation test and variable selection. */
public final class Bart {
    private Bart() {}

    /**
     * The version of the engine, which is not that of this package.
     *
     * @return such as 2.2.0
     */
    public static String engineVersion() {
        return Native.get(() -> Native.string((MemorySegment) Native.VERSION.invokeExact()));
    }

    /**
     * How the engine's library was built (what R's {@code bart_machine_build_info()} gives of it): {@code version}, {@code compiler}, {@code openmp}
     * (true or false), {@code kernels} (the vectorized version of the inner loops in use on this processor) and {@code fast_math} (always false).
     *
     * @return the values by name
     */
    public static Map<String, String> buildInfo() {
        Map<String, String> info = new java.util.LinkedHashMap<>();
        Native.text((buffer, size) -> (int) Native.BUILD_INFO.invokeExact(buffer, size)).lines().forEach(line -> {
            int at = line.indexOf('=');
            info.put(line.substring(0, at), line.substring(at + 1));
        });
        return info;
    }

    /**
     * The mean of numbers as R's summaries compute it, such as the average of the draws of sigma^2 ({@link BartModel#sigsqs()}): a plain sum in
     * order, divided once by the count (the engine's reduction, the same bits as R on every platform).
     *
     * @param values the numbers
     * @return their mean; NaN for none
     */
    public static double mean(double[] values) {
        return Native.reduce(values, values.length, 1, false, true, false)[0];
    }

    /**
     * More models of the same data with the same settings, with other trees: with the model that {@link BartModel#fit} builds from these data and
     * settings first, they are R's {@code bartMachineArr(model, R = numModels + 1)}, to the last bit (their seeds follow from the settings' seed).
     * Average their predictions with {@link #averagePrediction}.
     *
     * @param data the predictors of the model
     * @param response its response
     * @param options its settings
     * @param numModels how many more models
     * @param run the number of threads and the progress function
     * @return the models, each to be closed
     */
    public static List<BartModel> replicates(DataTable data, Response response, BartOptions options, int numModels, RunOptions run) {
        if (numModels < 1) {
            throw new IllegalArgumentException("numModels must be at least 1");
        }
        if (response.isMulticlass()) {
            throw new IllegalArgumentException("replicates are of regression and classification models, not of " + response.classes().size() + " classes");
        }
        List<BartModel> models = new ArrayList<>();
        call(data, response, options, run, (table, y, o, progress, stub, arena) -> {
            MemorySegment out = arena.allocate(ADDRESS, numModels);
            Native.call(() -> (int) Native.REPLICATES.invokeExact(table, y, o, numModels, run.numThreads(), stub, MemorySegment.NULL, out), progress);
            for (int i = 0; i < numModels; i++) {
                models.add(BartModel.of(out.getAtIndex(ADDRESS, i), response.classLabels()));
            }
        });
        return List.copyOf(models);
    }

    /**
     * R's {@code bartMachineArr}: the model of these data and settings and {@code numModels - 1} more with other trees, to the last bit R's
     * {@code bartMachineArr(bartMachine(...), R = numModels)}. Average their predictions with {@link #averagePrediction}. With a model already
     * built, {@link #replicates} gives the others.
     *
     * @param data the predictors
     * @param response the response
     * @param options the settings
     * @param numModels the number of models, at least 2 (R's default is 10)
     * @param run the number of threads and the progress function
     * @return the models, each to be closed
     */
    public static List<BartModel> modelArray(DataTable data, Response response, BartOptions options, int numModels, RunOptions run) {
        List<BartModel> models = new ArrayList<>();
        models.add(BartModel.fit(data, response, options, run));
        models.addAll(replicates(data, response, options, numModels - 1, run));
        return List.copyOf(models);
    }

    /**
     * The average of the posterior means of several models at every row, as R's {@code predict()} of a {@code bartMachineArr} computes it (by the
     * engine): for example of models of the same data built with different seeds, which average over the modes of the posterior that each sampler
     * visits.
     *
     * @param models models with the same columns, all for regression or all for classification
     * @param data new data
     * @param numThreads the most threads the engine uses
     * @return a value per row
     */
    public static double[] averagePrediction(List<BartModel> models, DataTable data, int numThreads) {
        if (models.isEmpty()) {
            throw new IllegalArgumentException("there are no models to average");
        }
        if (numThreads < 1) {
            throw new IllegalArgumentException("numThreads must be at least 1");
        }
        int entered = 0;
        try (Arena arena = Arena.ofConfined()) {
            MemorySegment handles = arena.allocate(ADDRESS, models.size());
            for (BartModel model : models) {
                handles.setAtIndex(ADDRESS, entered, model.enter());
                entered++;
            }
            double[][] result = new double[1][];
            int count = models.size();
            data.use((table, inner) -> {
                MemorySegment out = inner.allocate(JAVA_DOUBLE, Math.max(1, data.rows()));
                Native.call(() -> (int) Native.AVERAGE_PREDICTION.invokeExact(handles, count, table, numThreads, out));
                result[0] = out.asSlice(0, (long) data.rows() * Double.BYTES).toArray(JAVA_DOUBLE);
            });
            return result[0];
        } finally {
            for (int i = 0; i < entered; i++) {
                models.get(i).leave();
            }
        }
    }

    /**
     * The errors of predictions of a numeric response, computed by the engine as R's {@code summary()} (in sample) and {@code k_fold_cv()} (out of
     * fold) compute them.
     *
     * @param y the response
     * @param prediction a prediction per value of the response
     * @return L1, L2, RMSE and pseudo-R^2
     */
    public static RegressionErrors regressionErrors(double[] y, double[] prediction) {
        checkLengths(y, prediction);
        try (Arena arena = Arena.ofConfined()) {
            MemorySegment ys = arena.allocateFrom(JAVA_DOUBLE, y.length == 0 ? new double[1] : y);
            MemorySegment ps = arena.allocateFrom(JAVA_DOUBLE, prediction.length == 0 ? new double[1] : prediction);
            MemorySegment out = arena.allocate(JAVA_DOUBLE, 4);
            int n = y.length;
            Native.call(() -> (int) Native.REGRESSION_ERRORS.invokeExact(ys, ps, n, out));
            return new RegressionErrors(out.getAtIndex(JAVA_DOUBLE, 0), out.getAtIndex(JAVA_DOUBLE, 1), out.getAtIndex(JAVA_DOUBLE, 2),
                    out.getAtIndex(JAVA_DOUBLE, 3));
        }
    }

    /**
     * The errors of predicted probabilities of a binary response, computed by the engine as R's {@code summary()} (in sample) and
     * {@code k_fold_cv()} (out of fold) compute them.
     *
     * @param y 1 for the class whose probability is given (R's first level, the target), 0 for the other
     * @param probability the probability of that class per row
     * @param probRule the class is predicted where its probability is above this, such as 0.5 (R's {@code prob_rule_class})
     * @return the counts of actual and predicted classes, the misclassified share, the Brier score and the log loss
     */
    public static ClassificationErrors classificationErrors(double[] y, double[] probability, double probRule) {
        checkLengths(y, probability);
        try (Arena arena = Arena.ofConfined()) {
            MemorySegment ys = arena.allocateFrom(JAVA_DOUBLE, y.length == 0 ? new double[1] : y);
            MemorySegment ps = arena.allocateFrom(JAVA_DOUBLE, probability.length == 0 ? new double[1] : probability);
            MemorySegment counts = arena.allocate(JAVA_INT, 4);
            MemorySegment out = arena.allocate(JAVA_DOUBLE, 3);
            int n = y.length;
            Native.call(() -> (int) Native.CLASSIFICATION_ERRORS.invokeExact(ys, ps, n, probRule, counts, out));
            int[][] table = {{counts.getAtIndex(JAVA_INT, 0), counts.getAtIndex(JAVA_INT, 1)}, {counts.getAtIndex(JAVA_INT, 2), counts.getAtIndex(JAVA_INT, 3)}};
            return new ClassificationErrors(table, out.getAtIndex(JAVA_DOUBLE, 0), out.getAtIndex(JAVA_DOUBLE, 1), out.getAtIndex(JAVA_DOUBLE, 2));
        }
    }

    private static void checkLengths(double[] y, double[] prediction) {
        if (y.length != prediction.length) {
            throw new IllegalArgumentException("there are " + y.length + " responses and " + prediction.length + " predictions");
        }
    }

    /**
     * Reads a model file of any kind: a {@link BartModel} for regression and classification, a {@link WrapperModel} for the models built on the
     * fits, a {@link MulticlassModel} for three or more classes, an {@link ExtendedModel} for those with more than trees, a {@link BcfModel} for causal
     * forests. Use a {@code switch} on the result, or {@link SavedModel#kind()}.
     *
     * @param file a file that a package of bartMachine (any language, or R's {@code bart_machine_save()}) wrote
     * @return the model
     * @throws IOException if the file cannot be read
     */
    public static SavedModel load(Path file) throws IOException {
        return fromBytes(Files.readAllBytes(file));
    }

    /**
     * Builds a model as R's {@code bartMachine()} does: a {@link BartModel} for numbers or two classes, a {@link MulticlassModel} (with the
     * default method) for three or more classes.
     *
     * @param data the predictors
     * @param response what to predict, one value per row
     * @param options the settings
     * @param run the number of threads and the progress function
     * @return the model
     */
    public static SavedModel fit(DataTable data, Response response, BartOptions options, RunOptions run) {
        return response.isMulticlass() ? MulticlassModel.fit(data, response, options, MulticlassOptions.defaults(), run)
                : BartModel.fit(data, response, options, run);
    }

    /**
     * Reads a model of any kind from the content of its file.
     *
     * @param bytes the content of a model file
     * @return the model
     */
    public static SavedModel fromBytes(byte[] bytes) {
        return switch (kindOf(bytes)) {
            case REGRESSION, CLASSIFICATION -> BartModel.fromBytes(bytes);
            case MULTICLASS_SEQUENTIAL, MULTICLASS_PROBIT_INDEPENDENT, MULTICLASS_PROBIT -> MulticlassModel.fromBytes(bytes);
            case LINEAR_PART, RANDOM_INTERCEPTS, ORDINAL, HETEROSKEDASTIC, CENSORED -> ExtendedModel.fromBytes(bytes);
            case BCF -> BcfModel.fromBytes(bytes);
            default -> WrapperModel.fromBytes(bytes);
        };
    }

    /**
     * The kind of model that the content of a model file holds, without reading the model.
     *
     * @param bytes the content of a model file
     * @return the kind
     */
    public static ModelKind kindOf(byte[] bytes) {
        try (Arena arena = Arena.ofConfined()) {
            MemorySegment buffer = arena.allocate(Math.max(1, bytes.length));
            MemorySegment.copy(bytes, 0, buffer, JAVA_BYTE, 0, bytes.length);
            MemorySegment kind = arena.allocate(JAVA_INT);
            long size = bytes.length;
            Native.call(() -> (int) Native.KIND_OF.invokeExact(buffer, size, kind));
            return ModelKind.of(kind.get(JAVA_INT, 0));
        }
    }

    /**
     * R's {@code k_fold_cv()} at every point of a grid: predicts every row by models that did not see it, with random folds. With a seed, the folds are
     * always the same. As in R, a fold's model of a regression has one chain unless {@link BartOptions.Builder#numChains(int)} is set. The error
     * that decides is the RMSE or, for classification, the Brier score.
     *
     * @param data the predictors
     * @param response what to predict
     * @param options the settings that the grid does not change
     * @param grid the settings to compare
     * @param numFolds the number of folds, such as 5
     * @param run the number of threads and the progress function
     * @return the predictions and their errors
     */
    public static CrossValidation crossValidate(DataTable data, Response response, BartOptions options, Grid grid, int numFolds, RunOptions run) {
        return crossValidate(data, response, options, grid, numFolds, CvOptions.Loss.BRIER, 0.5, run);
    }

    /**
     * The same with given folds.
     *
     * @param data the predictors
     * @param response what to predict
     * @param options the settings that the grid does not change
     * @param grid the settings to compare
     * @param folds the fold of every row, from 0 to the number of folds - 1
     * @param run the number of threads and the progress function
     * @return the predictions and their errors
     */
    public static CrossValidation crossValidate(DataTable data, Response response, BartOptions options, Grid grid, int[] folds, RunOptions run) {
        return crossValidate(data, response, options, grid, folds, CvOptions.Loss.BRIER, 0.5, run);
    }

    /**
     * The same with random folds and, for classification, another error that decides.
     *
     * @param data the predictors
     * @param response what to predict
     * @param options the settings that the grid does not change
     * @param grid the settings to compare
     * @param numFolds the number of folds, such as 5
     * @param loss the error that {@link CrossValidation#oosError} has and {@link CrossValidation#best} minimizes; ignored for regression
     * @param probRule the probability above which the positive class is predicted, such as 0.5
     * @param run the number of threads and the progress function
     * @return the predictions and their errors
     */
    public static CrossValidation crossValidate(DataTable data, Response response, BartOptions options, Grid grid, int numFolds, CvOptions.Loss loss,
            double probRule, RunOptions run) {
        return kFoldCv(data, response, options, grid, null, numFolds, loss, probRule, run);
    }

    /**
     * The same with given folds and, for classification, another error that decides.
     *
     * @param data the predictors
     * @param response what to predict
     * @param options the settings that the grid does not change
     * @param grid the settings to compare
     * @param folds the fold of every row, from 0 to the number of folds - 1
     * @param loss the error that {@link CrossValidation#oosError} has and {@link CrossValidation#best} minimizes; ignored for regression
     * @param probRule the probability above which the positive class is predicted, such as 0.5
     * @param run the number of threads and the progress function
     * @return the predictions and their errors
     */
    public static CrossValidation crossValidate(DataTable data, Response response, BartOptions options, Grid grid, int[] folds, CvOptions.Loss loss,
            double probRule, RunOptions run) {
        int[] fromOne = foldsFromOne(folds, data.rows());
        return kFoldCv(data, response, options, grid, fromOne, numFolds(fromOne), loss, probRule, run);
    }

    private static CrossValidation kFoldCv(DataTable data, Response response, BartOptions options, Grid grid, int[] folds, int numFolds,
            CvOptions.Loss loss, double probRule, RunOptions run) {
        CrossValidation[] result = new CrossValidation[1];
        call(data, response, options, run, (table, y, o, progress, stub, arena) -> {
            MemorySegment g = grid.forCall(arena);
            MemorySegment fold = folds == null ? MemorySegment.NULL : arena.allocateFrom(JAVA_INT, folds);
            MemorySegment out = arena.allocate(ADDRESS);
            Native.call(() -> (int) Native.K_FOLD_CV.invokeExact(table, y, o, g, fold, numFolds, loss.ordinal(), probRule, run.numThreads(), stub,
                    MemorySegment.NULL, out), progress);
            result[0] = CrossValidation.of(Results.take(out.get(ADDRESS, 0)), response);
        });
        return result[0];
    }

    /** Folds are numbered from 0 here and from 1 in the engine (as R's). */
    static int[] foldsFromOne(int[] folds, int rows) {
        if (folds.length != rows) {
            throw new IllegalArgumentException("there must be one fold per row");
        }
        int[] fromOne = new int[folds.length];
        for (int i = 0; i < folds.length; i++) {
            if (folds[i] < 0) {
                throw new IllegalArgumentException("the folds are numbered from 0; row " + i + " has fold " + folds[i]);
            }
            fromOne[i] = folds[i] + 1;
        }
        return fromOne;
    }

    static int numFolds(int[] fromOne) {
        return Arrays.stream(fromOne).max().orElse(0);
    }

    /**
     * R's {@code bartMachineCV()}: tries settings by cross-validation and builds the model of all rows with the best one: a {@link BartModel} for
     * numbers or two classes, a {@link MulticlassModel} (with the default method) for three or more classes. {@link BartModel#fitCv} and
     * {@link MulticlassModel#fitCv} do the same for one kind.
     *
     * @param data the predictors
     * @param response what to predict, one value per row
     * @param options the settings that the cross-validation does not choose
     * @param cvOptions the settings to try, the folds, the loss and the search
     * @param run the number of threads and the progress function
     * @return the model and what the cross-validation found; close it, or its model
     */
    public static CvFit<? extends SavedModel> fitCv(DataTable data, Response response, BartOptions options, CvOptions cvOptions, RunOptions run) {
        return response.isMulticlass() ? MulticlassModel.fitCv(data, response, options, MulticlassOptions.defaults(), cvOptions, run)
                : BartModel.fitCv(data, response, options, cvOptions, run);
    }

    /**
     * Tests whether some columns help to predict the response: the model is compared with models of data whose rows of these columns are permuted
     * together.
     *
     * @param data the predictors
     * @param response what to predict
     * @param options the settings of the models
     * @param columns the names of the columns to test; none for all of them, by permuting the response
     *     (a response of three or more classes goes to {@link MulticlassModel#permutationTest})
     * @param numPermutations the number of models of permuted data; the p-value is at least 1 / (numPermutations + 1)
     * @param run the number of threads and the progress function
     * @return the fits and the p-value
     */
    public static PermutationTest permutationTest(DataTable data, Response response, BartOptions options, List<String> columns, int numPermutations,
            RunOptions run) {
        if (response.isMulticlass()) {
            return MulticlassModel.permutationTest(data, response, options, MulticlassOptions.defaults(), columns, numPermutations, run);
        }
        PermutationTest[] result = new PermutationTest[1];
        call(data, response, options, run, (table, y, o, progress, stub, arena) -> {
            MemorySegment at = arena.allocate(JAVA_INT, Math.max(1, columns.size()));
            int numColumns = columns.size();
            for (int i = 0; i < numColumns; i++) {
                at.setAtIndex(JAVA_INT, i, data.indexOf(columns.get(i)));
            }
            MemorySegment fit = arena.allocate(JAVA_DOUBLE);
            MemorySegment permuted = arena.allocate(JAVA_DOUBLE, Math.max(1, numPermutations));
            MemorySegment p = arena.allocate(JAVA_DOUBLE);
            Native.call(() -> (int) Native.PERMUTATION_TEST.invokeExact(table, y, o, at, numColumns, numPermutations, run.numThreads(), stub,
                    MemorySegment.NULL, fit, permuted, p), progress);
            result[0] = new PermutationTest(fit.get(JAVA_DOUBLE, 0), permuted.toArray(JAVA_DOUBLE), p.get(JAVA_DOUBLE, 0));
        });
        return result[0];
    }

    /**
     * R's {@code cov_importance_test(..., stop_alpha)}: {@link #permutationTest} that stops as soon as the p-value is above {@code stopAlpha}
     * whatever the remaining permutations give (the sequential p-value of Besag and Clifford 1991). The permuted fits are those of the permutations
     * done, the first ones of the test without a stop; the p-value is (b + 1) / (permutations done + 1).
     *
     * @param data the predictors
     * @param response what to predict
     * @param options the settings of the models
     * @param columns the columns whose rows are permuted; empty for all of them
     * @param numPermutations the most models of permuted data
     * @param stopAlpha between 0 and 1, or NaN never to stop
     * @param run the number of threads (the result does not depend on it) and the progress function
     * @return the fit, the permuted fits done and the p-value
     */
    public static PermutationTest permutationTest(DataTable data, Response response, BartOptions options, List<String> columns, int numPermutations,
            double stopAlpha, RunOptions run) {
        int stopAfter = permutationStopAfter(stopAlpha, numPermutations);
        PermutationTest[] result = new PermutationTest[1];
        call(data, response, options, run, (table, y, o, progress, stub, arena) -> {
            MemorySegment at = arena.allocate(JAVA_INT, Math.max(1, columns.size()));
            int numColumns = columns.size();
            for (int i = 0; i < numColumns; i++) {
                at.setAtIndex(JAVA_INT, i, data.indexOf(columns.get(i)));
            }
            MemorySegment fit = arena.allocate(JAVA_DOUBLE);
            MemorySegment permuted = arena.allocate(JAVA_DOUBLE, Math.max(1, numPermutations));
            MemorySegment done = arena.allocate(JAVA_INT);
            MemorySegment p = arena.allocate(JAVA_DOUBLE);
            MemorySegment which = numColumns == 0 ? MemorySegment.NULL : at;
            Native.call(() -> (int) Native.PERMUTATION_TEST_EX.invokeExact(table, y, o, which, numColumns,
                    numPermutations, stopAfter, run.numThreads(), stub, MemorySegment.NULL, fit, permuted, done, p), progress);
            result[0] = new PermutationTest(fit.get(JAVA_DOUBLE, 0), permuted.asSlice(0, (long) done.get(JAVA_INT, 0) * Double.BYTES).toArray(JAVA_DOUBLE),
                    p.get(JAVA_DOUBLE, 0));
        });
        return result[0];
    }

    /**
     * The number of permuted models at least as good as the model after which a permutation test with R's {@code stop_alpha} stops:
     * max(1, floor(stopAlpha * (numPermutations + 1))), or 0 (never) for NaN.
     *
     * @param stopAlpha between 0 and 1, or NaN
     * @param numPermutations the number of permutations
     * @return the count
     */
    public static int permutationStopAfter(double stopAlpha, int numPermutations) {
        try (Arena arena = Arena.ofConfined()) {
            MemorySegment out = arena.allocate(JAVA_INT);
            Native.call(() -> (int) Native.PERMUTATION_STOP_AFTER.invokeExact(stopAlpha, numPermutations, out));
            return out.get(JAVA_INT, 0);
        }
    }

    /**
     * The residuals of the least-squares regression of {@code y} on the model matrix of the data ({@link #modelMatrix} with the default
     * settings), as R's {@code linearity_test()} computes them; NaN for rows with missing values, which the regression leaves out.
     *
     * @param data the predictors
     * @param y the response
     * @return a residual per row
     */
    public static double[] olsResiduals(DataTable data, double[] y) {
        if (y.length != data.rows()) {
            throw new IllegalArgumentException("y has " + y.length + " values, the data " + data.rows() + " rows");
        }
        double[][] out = new double[1][];
        data.use((table, arena) -> {
            MemorySegment residuals = arena.allocate(JAVA_DOUBLE, Math.max(1, y.length));
            Native.call(() -> (int) Native.OLS_RESIDUALS.invokeExact(table, arena.allocateFrom(JAVA_DOUBLE, y), residuals));
            out[0] = residuals.asSlice(0, (long) y.length * Double.BYTES).toArray(JAVA_DOUBLE);
        });
        return out[0];
    }

    /**
     * R's {@code linearity_test()}: whether BART finds anything in what a linear model leaves. A model of the residuals of {@link #olsResiduals}
     * is compared with models of null draws of them; a small p-value says that the response is not linear in the predictors.
     *
     * <p>The null draws are sign flips, not permutations: each residual keeps its record and its size, divided by sqrt(1 - h_i) (h_i its
     * leverage), and gets a random sign, and the residuals of the same regression are taken again. If the noise is independent and symmetric about
     * 0, a random sign does not change its distribution whatever its variance, so the test keeps its level under heteroskedastic noise, which
     * permuting did not (the wild bootstrap: Wu 1986, Liu 1988, Mammen 1993; a sign-flip test: Hemerik, Goeman &amp; Finos 2020; leverage scaling:
     * Davidson &amp; Flachaire 2008; re-projection: Freedman &amp; Lane 1983). It is exact for the noise and approximately so for the residuals, the
     * more so the smaller the leverages; strongly skewed noise can still look like non-linearity. In simulations (100 data sets, 19 draws) linear
     * data were rejected at 5% in 5% (n = 100) and 3% (n = 500) of data sets, heteroskedastic linear data in 7% and 8%.
     *
     * @param data the predictors, without missing values
     * @param y the response (not the residuals)
     * @param options the settings of the models
     * @param numPermutations the most models of null draws (R's default is 100)
     * @param stopAlpha R's {@code stop_alpha}: stop once the p-value is above it whatever the rest gives; NaN never to stop
     * @param run the number of threads and the progress function
     * @return the test
     */
    public static PermutationTest linearityTest(DataTable data, double[] y, BartOptions options, int numPermutations, double stopAlpha,
            RunOptions run) {
        if (y.length != data.rows()) {
            throw new IllegalArgumentException("y has " + y.length + " values, the data " + data.rows() + " rows");
        }
        int stopAfter = permutationStopAfter(stopAlpha, numPermutations);
        PermutationTest[] result = new PermutationTest[1];
        call(data, Response.numeric(y), options, run, (table, response, o, progress, stub, arena) -> {
            MemorySegment fit = arena.allocate(JAVA_DOUBLE);
            MemorySegment permuted = arena.allocate(JAVA_DOUBLE, Math.max(1, numPermutations));
            MemorySegment done = arena.allocate(JAVA_INT);
            MemorySegment p = arena.allocate(JAVA_DOUBLE);
            Native.call(() -> (int) Native.LINEARITY_TEST.invokeExact(table, response, o, numPermutations, stopAfter, run.numThreads(), stub,
                    MemorySegment.NULL, fit, permuted, done, p), progress);
            result[0] = new PermutationTest(fit.get(JAVA_DOUBLE, 0), permuted.asSlice(0, (long) done.get(JAVA_INT, 0) * Double.BYTES).toArray(JAVA_DOUBLE),
                    p.get(JAVA_DOUBLE, 0));
        });
        return result[0];
    }

    /**
     * The model matrix that the trees of a model of these data and settings split on (R's {@code dummify_data()} with the default settings): the
     * numeric columns, an indicator per level of every factor and, with {@code useMissingData} and {@code missingIndicators}, the indicators of
     * missing values. Its columns are {@link #featureNames}; NaN where a value is missing.
     *
     * @param data the predictors
     * @param options the settings, or null for the defaults
     * @return a row per row of the data and a column per feature
     */
    public static Matrix modelMatrix(DataTable data, BartOptions options) {
        BartOptions settings = options == null ? BartOptions.defaults() : options;
        int p = featureNames(data, settings, false).size();
        double[][] out = new double[1][];
        int size = BartModel.checkedSize(data.rows(), p);
        data.use((table, arena) -> {
            MemorySegment o = settings.forCall(data, false, arena);
            MemorySegment matrix = arena.allocate(JAVA_DOUBLE, Math.max(1, size));
            Native.call(() -> (int) Native.MODEL_MATRIX.invokeExact(table, o, matrix));
            out[0] = matrix.asSlice(0, (long) size * Double.BYTES).toArray(JAVA_DOUBLE);
        });
        return new Matrix(data.rows(), p, out[0]);
    }

    /**
     * Selects features by comparing how often the trees split on them with how often they do when the response is permuted (Bleich et al. 2014).
     *
     * <p>The models always have uniform split probabilities, so {@code sparse} in {@code options} is ignored: the sparse prior piles the splits of
     * every model, null ones included, onto a few features, which raises the cutoffs until hardly anything is selected.
     *
     * <p>How much the rules find depends on the data, and not always in the expected direction. In the package's calibration study
     * (calibration/inference/var_selection_study.R, 50 data sets per setting) the local rule found all five useful features of Friedman's function
     * with 250 and with 500 records, but the global max rule found 95% of them with 250 records and 89% with 500: with more records the weakest
     * useful feature fell below the global cutoff more often. With small linear effects the global rules found 30-40% of the useful features and
     * in classification 40-65%, where the local rule found 60-90%. The error rates kept to {@code alpha} in every setting. This is a property of
     * the procedures, not of their implementation (run with the models of the R package dbarts they found the same): the global rules guard
     * against any false selection, which costs power for weak effects, so the local rule is the one to use when weak effects matter.
     *
     * @param data the predictors
     * @param response what to predict
     * @param options the settings of the models, except for the number of trees
     * @param settings the settings of the procedure
     * @param run the number of threads and the progress function
     * @return the features chosen by each of three rules
     */
    public static VariableSelection selectVariables(DataTable data, Response response, BartOptions options, SelectionOptions settings, RunOptions run) {
        List<String> features = featureNames(data, options, response.isClassification());
        int num = features.size();
        VariableSelection[] result = new VariableSelection[1];
        call(data, response, options, run, (table, y, o, progress, stub, arena) -> {
            warnOfPermutations(settings.numPermutations(), settings.alpha(), run);
            MemorySegment inclusion = arena.allocate(JAVA_DOUBLE, num);
            MemorySegment chosen = arena.allocate(JAVA_INT, 3L * num);
            MemorySegment local = arena.allocate(JAVA_DOUBLE, num);
            MemorySegment globalSe = arena.allocate(JAVA_DOUBLE, num);
            MemorySegment globalMax = arena.allocate(JAVA_DOUBLE);
            Native.call(() -> (int) Native.SELECT_VARIABLES_WITH_CUTOFFS.invokeExact(table, y, o, settings.numReplicates(), settings.numPermutations(),
                    settings.numTrees(), settings.alpha(), run.numThreads(), stub, MemorySegment.NULL, inclusion, chosen, local, globalMax, globalSe),
                    progress);
            List<List<String>> rules = new ArrayList<>(); // local, global max, global SE
            double[] all = Arrays.stream(chosen.toArray(JAVA_INT)).asDoubleStream().toArray();
            for (int rule = 0; rule < 3; rule++) {
                rules.add(chosenBy(rule, all, features));
            }
            result[0] = new VariableSelection(features, inclusion.toArray(JAVA_DOUBLE), rules.get(0), rules.get(2), rules.get(1),
                    local.toArray(JAVA_DOUBLE), globalSe.toArray(JAVA_DOUBLE), globalMax.get(JAVA_DOUBLE, 0));
        });
        return result[0];
    }

    /**
     * R's {@code var_selection_by_permute_cv()}: which of the three rules of {@link #selectVariables} selects the features that predict best out of
     * fold, and what this rule selects from all rows. The models that select have R's settings: one chain for regression, at most 250 iterations of
     * burn-in, at least 100 samples, no sparse prior. For classification they have a chain per thread, as in R, so the result can depend on the number
     * of threads.
     *
     * @param data the predictors
     * @param response what to predict
     * @param options the settings of the models, except for the numbers of trees
     * @param settings the settings of the procedure
     * @param run the number of threads and the progress function
     * @return the best rule, its features and the errors of the rules
     */
    public static VariableSelectionCv selectVariablesCv(DataTable data, Response response, BartOptions options, SelectionCvOptions settings,
            RunOptions run) {
        int[] folds = settings.folds() == null ? null : foldsFromOne(settings.folds(), data.rows());
        int numFolds = folds == null ? settings.numFolds() : numFolds(folds);
        VariableSelectionCv[] result = new VariableSelectionCv[1];
        call(data, response, options, run, (table, y, o, progress, stub, arena) -> {
            warnOfPermutations(settings.numPermutations(), settings.alpha(), run);
            MemorySegment fold = folds == null ? MemorySegment.NULL : arena.allocateFrom(JAVA_INT, folds);
            MemorySegment out = arena.allocate(ADDRESS);
            Native.call(() -> (int) Native.SELECT_VARIABLES_CV.invokeExact(table, y, o, fold, numFolds, settings.numReplicates(),
                    settings.numPermutations(), settings.numTrees(), settings.alpha(), settings.numTreesFinal(), settings.probRule(), run.numThreads(),
                    stub, MemorySegment.NULL, out), progress);
            Results r = Results.take(out.get(ADDRESS, 0)).shifted(-1, "folds");
            List<String> features = featureNames(data, options, response.isClassification());
            Map<SelectionRule, List<String>> chosen = new EnumMap<>(SelectionRule.class);
            for (SelectionRule rule : SelectionRule.values()) {
                chosen.put(rule, chosenBy(rule.ordinal(), r.get("chosen"), features));
            }
            result[0] = new VariableSelectionCv(SelectionRule.values()[(int) r.scalar("best_method")],
                    Arrays.stream(r.integers("important_vars_cv")).mapToObj(features::get).toList(), r.matrix("error_by_method"), r.integers("folds"),
                    features, r.get("inclusion"), chosen);
        });
        return result[0];
    }

    private static void warnOfPermutations(int numPermutations, double alpha, RunOptions run) {
        if (run.verbose()) {
            Native.warning((buffer, size) -> (int) Native.PERMUTATIONS_WARNING.invokeExact(numPermutations, alpha, buffer, size));
        }
    }

    /** The features of a rule: the column of the engine's features x 3 matrix of 1 and 0. */
    private static List<String> chosenBy(int rule, double[] chosen, List<String> features) {
        List<String> names = new ArrayList<>();
        for (int j = 0; j < features.size(); j++) {
            if (chosen[j + features.size() * rule] != 0) {
                names.add(features.get(j));
            }
        }
        return List.copyOf(names);
    }

    /**
     * The features that a model of these data would have.
     *
     * @param data the predictors
     * @param options the settings, of which those about missing values and factors matter
     * @param classification whether the model would be one for classification
     * @return their names, in the order of the model
     */
    public static List<String> featureNames(DataTable data, BartOptions options, boolean classification) {
        List<String> names = new ArrayList<>();
        data.use((table, arena) -> {
            MemorySegment o = options.forCall(data, classification, arena);
            MemorySegment size = arena.allocate(JAVA_LONG);
            Native.call(() -> (int) Native.FEATURE_NAMES_OF.invokeExact(table, o, MemorySegment.NULL, size));
            MemorySegment buffer = arena.allocate(Math.max(1, size.get(JAVA_LONG, 0)));
            Native.call(() -> (int) Native.FEATURE_NAMES_OF.invokeExact(table, o, buffer, size));
            byte[] all = buffer.asSlice(0, size.get(JAVA_LONG, 0)).toArray(JAVA_BYTE);
            int start = 0;
            for (int i = 0; i < all.length; i++) {
                if (all[i] == 0) {
                    names.add(new String(all, start, i - start, StandardCharsets.UTF_8));
                    start = i + 1;
                }
            }
        });
        return List.copyOf(names);
    }

    /**
     * How much models of the same data use each feature, with R's 20 trees in every model: few trees show the important features best.
     *
     * @param data the predictors
     * @param response what to predict
     * @param options the settings of the models, except for the number of trees
     * @param numReplicates the number of models (5 in R)
     * @param countTrees whether to count the trees that use a feature instead of the splits on it
     * @param run the number of threads and the progress function
     * @return the share of every feature in every model
     */
    public static VariableImportance variableImportance(DataTable data, Response response, BartOptions options, int numReplicates, boolean countTrees,
            RunOptions run) {
        return variableImportance(data, response, options, numReplicates, 20, countTrees, run);
    }

    /**
     * How much models of the same data use each feature (R's {@code investigate_var_importance()}).
     *
     * @param data the predictors
     * @param response what to predict
     * @param options the settings of the models, except for the number of trees
     * @param numReplicates the number of models (5 in R)
     * @param numTrees the number of trees of every model (20 in R)
     * @param countTrees whether to count the trees that use a feature instead of the splits on it
     * @param run the number of threads and the progress function
     * @return the share of every feature in every model
     */
    public static VariableImportance variableImportance(DataTable data, Response response, BartOptions options, int numReplicates, int numTrees,
            boolean countTrees, RunOptions run) {
        List<String> features = featureNames(data, options, response.isClassification());
        int size = BartModel.checkedSize(Math.max(1, numReplicates), features.size());
        double[][] shares = new double[1][];
        call(data, response, options.toBuilder().numTrees(numTrees).build(), run, (table, y, o, progress, stub, arena) -> {
            MemorySegment out = arena.allocate(JAVA_DOUBLE, size);
            Native.call(() -> (int) Native.REPLICATE_INCLUSION.invokeExact(table, y, o, numReplicates, countTrees ? 1 : 0, run.numThreads(), stub,
                    MemorySegment.NULL, out), progress);
            shares[0] = out.toArray(JAVA_DOUBLE);
        });
        return new VariableImportance(features, new Matrix(numReplicates, features.size(), shares[0]));
    }

    /**
     * How often pairs of features interact in models of the same data, with R's 20 trees in every model.
     *
     * @param data the predictors
     * @param response what to predict
     * @param options the settings of the models, except for the number of trees
     * @param numReplicates the number of models (5 in R)
     * @param run the number of threads and the progress function
     * @return the average and the standard deviation of the counts of every pair
     */
    public static Interactions interactions(DataTable data, Response response, BartOptions options, int numReplicates, RunOptions run) {
        return interactions(data, response, options, numReplicates, 20, run);
    }

    /**
     * How often pairs of features interact in models of the same data (R's {@code interaction_investigator()}).
     *
     * @param data the predictors
     * @param response what to predict
     * @param options the settings of the models, except for the number of trees
     * @param numReplicates the number of models (5 in R)
     * @param numTrees the number of trees of every model (20 in R)
     * @param run the number of threads and the progress function
     * @return the average and the standard deviation of the counts of every pair
     */
    public static Interactions interactions(DataTable data, Response response, BartOptions options, int numReplicates, int numTrees, RunOptions run) {
        List<String> features = featureNames(data, options, response.isClassification());
        int p = features.size();
        int size = BartModel.checkedSize(p, p);
        Interactions[] result = new Interactions[1];
        call(data, response, options.toBuilder().numTrees(numTrees).build(), run, (table, y, o, progress, stub, arena) -> {
            MemorySegment mean = arena.allocate(JAVA_DOUBLE, size);
            MemorySegment sd = arena.allocate(JAVA_DOUBLE, size);
            Native.call(() -> (int) Native.REPLICATE_INTERACTIONS.invokeExact(table, y, o, numReplicates, run.numThreads(), stub, MemorySegment.NULL, mean,
                    sd), progress);
            result[0] = new Interactions(features, new Matrix(p, p, mean.toArray(JAVA_DOUBLE)), new Matrix(p, p, sd.toArray(JAVA_DOUBLE)), numReplicates);
        });
        return result[0];
    }

    /**
     * The error of models with R's numbers of trees (5, 10, 20, 30, 40, 50, 100, 150 and 200, in the order of the columns) on 30% of the rows, held out
     * at random, in 4 replicates: R's {@code rmse_by_num_trees()} with its defaults. Regression only.
     *
     * @param data the predictors
     * @param response what to predict
     * @param options the settings of the models, except for the number of trees
     * @param run the number of threads and the progress function
     * @return the root mean squared error of every replicate (rows) for every number of trees (columns)
     */
    public static Matrix rmseByNumTrees(DataTable data, Response response, BartOptions options, RunOptions run) {
        return rmseByNumTrees(data, response, options, new int[] {5, 10, 20, 30, 40, 50, 100, 150, 200}, 4, false, 0.3, run);
    }

    /**
     * The error of models with different numbers of trees (R's {@code rmse_by_num_trees()}). Regression only.
     *
     * @param data the predictors
     * @param response what to predict
     * @param options the settings of the models, except for the number of trees
     * @param treeCounts the numbers of trees to compare
     * @param numReplicates the number of models of every size
     * @param inSample whether the error is that on the training data; otherwise on rows held out at random
     * @param holdoutShare the share of the rows that is held out (0.3 in R)
     * @param run the number of threads and the progress function
     * @return the root mean squared error of every replicate (rows) for every number of trees (columns)
     */
    public static Matrix rmseByNumTrees(DataTable data, Response response, BartOptions options, int[] treeCounts, int numReplicates, boolean inSample,
            double holdoutShare, RunOptions run) {
        int size = BartModel.checkedSize(Math.max(1, numReplicates), Math.max(1, treeCounts.length));
        double[][] errors = new double[1][];
        call(data, response, options, run, (table, y, o, progress, stub, arena) -> {
            MemorySegment out = arena.allocate(JAVA_DOUBLE, size);
            MemorySegment counts = arena.allocateFrom(JAVA_INT, treeCounts.length == 0 ? new int[1] : treeCounts);
            Native.call(() -> (int) Native.RMSE_BY_NUM_TREES.invokeExact(table, y, o, counts, treeCounts.length, numReplicates, inSample ? 1 : 0, holdoutShare,
                    run.numThreads(), stub, MemorySegment.NULL, out), progress);
            errors[0] = out.toArray(JAVA_DOUBLE);
        });
        return new Matrix(numReplicates, treeCounts.length, errors[0]);
    }

    /**
     * The Shapiro-Wilk test of normality, for example of residuals.
     *
     * @param x 3 to 5000 numbers
     * @return the statistic and the p-value
     */
    public static ShapiroWilk shapiroWilk(double[] x) {
        try (Arena arena = Arena.ofConfined()) {
            MemorySegment values = arena.allocateFrom(JAVA_DOUBLE, x.length == 0 ? new double[1] : x);
            MemorySegment w = arena.allocate(JAVA_DOUBLE);
            MemorySegment p = arena.allocate(JAVA_DOUBLE);
            Native.call(() -> (int) Native.SHAPIRO_WILK.invokeExact(values, x.length, w, p));
            return new ShapiroWilk(w.get(JAVA_DOUBLE, 0), p.get(JAVA_DOUBLE, 0));
        }
    }

    /** A call of a function that builds models. */
    @FunctionalInterface
    interface Build {
        void run(MemorySegment table, MemorySegment y, MemorySegment options, Native.ProgressCall progress, MemorySegment progressStub, Arena arena);
    }

    static void call(DataTable data, Response response, BartOptions options, RunOptions run, Build build) {
        if (response.size() != data.rows()) {
            throw new IllegalArgumentException("the response has " + response.size() + " values, the data " + data.rows() + " rows");
        }
        if (response.isMulticlass()) {
            throw new IllegalArgumentException("this is for regression and two classes, not for a response of " + response.classes().size() + " classes");
        }
        data.use((table, arena) -> {
            MemorySegment y = arena.allocateFrom(JAVA_DOUBLE, response.values());
            MemorySegment o = options.forCall(data, response.isClassification(), arena);
            Native.ProgressCall progress = Native.ProgressCall.of(run);
            build.run(table, y, o, progress, Native.ProgressCall.stub(progress, arena), arena);
        });
    }
}
