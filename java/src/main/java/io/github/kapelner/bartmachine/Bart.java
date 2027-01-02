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
import java.util.function.Function;

/**
 * What builds models, each function by R's name: the fits of every kind, reading a model file, cross-validation, the choice of the settings by it, the
 * covariate importance test and variable selection.
 */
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
    public static Map<String, String> bartMachineBuildInfo() {
        Map<String, String> info = new java.util.LinkedHashMap<>();
        Native.text((buffer, size) -> (int) Native.BUILD_INFO.invokeExact(buffer, size)).lines().forEach(line -> {
            int at = line.indexOf('=');
            info.put(line.substring(0, at), line.substring(at + 1));
        });
        return info;
    }

    /** Predictions use the best GPU there is: {@link #setBartMachineGpu(String)} with {@code auto}. */
    public static void setBartMachineGpu() {
        setBartMachineGpu("auto");
    }

    /**
     * Chooses whether predictions, posterior draws and credible intervals are computed on a GPU, for all models of the process (R's
     * {@code set_bart_machine_gpu()}). It needs the GPU library, whose path is the environment variable {@code BARTMACHINE_GPU_LIBRARY} of the process.
     * The CPU does the work whenever a GPU cannot: {@link #bartMachineGpuStatus()} says why.
     *
     * @param gpu {@code auto} for the best one there is, {@code nvidia}, {@code amd}, {@code intel}, {@code apple}, or {@code off}, with which a process
     *            starts
     */
    public static void setBartMachineGpu(String gpu) {
        try (Arena arena = Arena.ofConfined()) {
            MemorySegment choice = arena.allocateFrom(gpu);
            Native.call(() -> (int) Native.SET_GPU.invokeExact(choice));
        }
    }

    /**
     * The GPU that predictions use (R's {@code bart_machine_gpu_status()}).
     *
     * @return the GPU that predicted last, or {@code CPU} and why; before the first prediction, what would be used
     */
    public static String bartMachineGpuStatus() {
        return Native.text((buffer, size) -> (int) Native.GPU_STATUS.invokeExact(buffer, size));
    }

    /**
     * The GPUs of this computer (R's {@code bart_machine_gpu_devices()}).
     *
     * @return the best first; none without the GPU library
     */
    public static List<GpuDevice> bartMachineGpuDevices() {
        return Native.text((buffer, size) -> (int) Native.GPU_DEVICES.invokeExact(buffer, size)).lines().map(line -> {
            String[] v = line.split("\t", -1);
            return new GpuDevice(v[0], v[1], v[2], v[3], v[4].equals("true"), Long.parseLong(v[5]));
        }).toList();
    }

    /**
     * The mean of numbers as R's summaries compute it, such as the average of the draws of sigma^2 ({@link BartModel#getSigsqs()}): a plain sum in
     * order, divided once by the count (the engine's reduction, the same bits as R on every platform).
     *
     * @param values the numbers
     * @return their mean; NaN for none
     */
    public static double mean(double[] values) {
        return Native.reduce(values, values.length, 1, false, true, false)[0];
    }

    /**
     * More models of the same data with the same settings, with other trees: with the model that {@link Bart#bartMachine} builds from these data and
     * settings first, they are R's {@code bartMachineArr(model, R = numModels + 1)}, to the last bit (their seeds follow from the settings' seed).
     * Average their predictions with {@link #predictBartMachineArr}.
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
     * {@code bartMachineArr(bartMachine(...), R = numModels)}. Average their predictions with {@link #predictBartMachineArr}. With a model already
     * built, {@link #replicates} gives the others.
     *
     * @param data the predictors
     * @param response the response
     * @param options the settings
     * @param numModels the number of models, at least 2 (R's default is 10)
     * @param run the number of threads and the progress function
     * @return the models, each to be closed
     */
    public static List<BartModel> bartMachineArr(DataTable data, Response response, BartOptions options, int numModels, RunOptions run) {
        run.refuseTreeIllustrations("arrays of models");
        List<BartModel> models = new ArrayList<>();
        models.add(Bart.bartMachine(data, response, options, run));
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
    public static double[] predictBartMachineArr(List<BartModel> models, DataTable data, int numThreads) {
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

    static QuantileErrors quantileErrors(double[] y, double[] prediction, double quantile) {
        checkLengths(y, prediction);
        try (Arena arena = Arena.ofConfined()) {
            MemorySegment ys = arena.allocateFrom(JAVA_DOUBLE, y.length == 0 ? new double[1] : y);
            MemorySegment ps = arena.allocateFrom(JAVA_DOUBLE, prediction.length == 0 ? new double[1] : prediction);
            MemorySegment out = arena.allocate(JAVA_DOUBLE, 3);
            int n = y.length;
            Native.call(() -> (int) Native.QUANTILE_ERRORS.invokeExact(ys, ps, n, quantile, out));
            return new QuantileErrors(out.getAtIndex(JAVA_DOUBLE, 0), out.getAtIndex(JAVA_DOUBLE, 1), out.getAtIndex(JAVA_DOUBLE, 2));
        }
    }

    /**
     * The errors of predicted probabilities of a binary response, computed by the engine as R's {@code summary()} (in sample) and
     * {@code k_fold_cv()} (out of fold) compute them.
     *
     * @param y 1 for the class whose probability is given (R's first level, the target), 0 for the other
     * @param probability the probability of that class per row
     * @param probRuleClass the class is predicted where its probability is above this, such as 0.5 (R's {@code prob_rule_class})
     * @return the counts of actual and predicted classes, the misclassified share, the Brier score and the log loss
     */
    public static ClassificationErrors classificationErrors(double[] y, double[] probability, double probRuleClass) {
        checkLengths(y, probability);
        try (Arena arena = Arena.ofConfined()) {
            MemorySegment ys = arena.allocateFrom(JAVA_DOUBLE, y.length == 0 ? new double[1] : y);
            MemorySegment ps = arena.allocateFrom(JAVA_DOUBLE, probability.length == 0 ? new double[1] : probability);
            MemorySegment counts = arena.allocate(JAVA_INT, 4);
            MemorySegment out = arena.allocate(JAVA_DOUBLE, 3);
            int n = y.length;
            Native.call(() -> (int) Native.CLASSIFICATION_ERRORS.invokeExact(ys, ps, n, probRuleClass, counts, out));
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
     * R's {@code bartMachine()} for numbers or two classes, with one thread per processor.
     *
     * @param data the predictors
     * @param response what to predict, one value per row
     * @param options the settings
     * @return the model
     */
    public static BartModel bartMachine(DataTable data, Response response, BartOptions options) {
        return BartModel.fit(data, response, options);
    }

    /**
     * R's {@code bartMachine()} for numbers or two classes; {@link #bartMachineClasses} also takes more.
     *
     * @param data the predictors
     * @param response what to predict, one value per row
     * @param options the settings
     * @param run the number of threads and the progress function
     * @return the model
     */
    public static BartModel bartMachine(DataTable data, Response response, BartOptions options, RunOptions run) {
        return BartModel.fit(data, response, options, run);
    }

    /**
     * {@link #bartMachine} in the background (R's {@code bartMachine(wait = FALSE)}): returns at once, while threads of the engine build the model. It has a name of its own as it
     * returns another type.
     * The other kinds of models and the cross-validations have theirs too; {@link #bartMachineClasses} and {@link #bartMachineClassesCV} have none: use that of the kind.
     *
     * @param data the predictors, which the engine copies
     * @param response what to predict, one value per row
     * @param options the settings
     * @param run the number of threads; a progress function is refused: ask {@link BartMachineBuild#bartMachineProgress}
     * @return the build; its {@link BartMachineBuild#bartMachineWait} returns the model
     */
    public static BartMachineBuild<BartModel> bartMachineNoWait(DataTable data, Response response, BartOptions options, RunOptions run) {
        return BartModel.start(data, response, options, run);
    }

    /**
     * {@link #bartMachineExtended} in the background, as {@link #bartMachineNoWait}.
     *
     * @param data the predictors, with the linear covariates and the groups among them
     * @param response numbers or two classes, one value per row
     * @param options the settings of the trees and the sampler
     * @param extendedOptions the parts
     * @param run the number of threads
     * @return the build
     */
    public static BartMachineBuild<ExtendedModel> bartMachineExtendedNoWait(DataTable data, Response response, BartOptions options, ExtendedOptions extendedOptions,
            RunOptions run) {
        return ExtendedModel.start(data, response, options, extendedOptions, run);
    }

    /**
     * {@link #bartMachineOrdinal} in the background, as {@link #bartMachineNoWait}.
     *
     * @param data the predictors
     * @param response the label of every row
     * @param labels the labels from the lowest to the highest, at least three, each of which occurs
     * @param options the settings of the trees and the sampler
     * @param extendedOptions the link, and a linear part or random intercepts, if any
     * @param run the number of threads
     * @return the build
     */
    public static BartMachineBuild<ExtendedModel> bartMachineOrdinalNoWait(DataTable data, String[] response, List<String> labels, BartOptions options,
            ExtendedOptions extendedOptions, RunOptions run) {
        return ExtendedModel.startOrdinal(data, response, labels, options, extendedOptions, run);
    }

    /**
     * R's {@code bartMachineCV()}: tries settings by cross-validation and builds the model of all rows with the best one. Where the options have
     * heteroskedastic models to try ({@link CvOptions.Builder#heteroskedasticCvs} or {@link CvOptions.Builder#heteroskedastic}) and one of them is chosen,
     * {@link CvFit#model} is null and {@link CvFit#extended} has the model, as also with {@link BartOptions.ResponseTransform#LOG}.
     *
     * @param data the predictors
     * @param response numbers or two classes, one value per row
     * @param options the settings that the cross-validation does not choose
     * @param cvOptions the settings to try, the folds, the loss and the search
     * @param run the number of threads and the progress function
     * @return the model and what the cross-validation found; close it, or its model
     */
    public static CvFit<BartModel> bartMachineCV(DataTable data, Response response, BartOptions options, CvOptions cvOptions, RunOptions run) {
        return BartModel.fitCv(data, response, options, cvOptions, run);
    }

    /**
     * {@link #bartMachineCV(DataTable, Response, BartOptions, CvOptions, RunOptions)} in the background, as {@link #bartMachineNoWait}.
     * A stop while it cross-validates leaves no model; one after that only shortens the last model.
     *
     * @param data the predictors
     * @param response numbers or two classes, one value per row
     * @param options the settings that the cross-validation does not choose
     * @param cvOptions the settings to try, the folds, the loss and the search
     * @param run the number of threads; a progress function is refused: ask {@link BartMachineBuild#bartMachineProgress}
     * @return the build; its {@link BartMachineBuild#bartMachineWait} returns the model and what the cross-validation found
     */
    public static BartMachineBuild<CvFit<BartModel>> bartMachineCVNoWait(DataTable data, Response response, BartOptions options, CvOptions cvOptions, RunOptions run) {
        return BartModel.startCv(data, response, options, cvOptions, run, Function.identity());
    }

    /**
     * Builds a model of three or more classes, as R's {@code bartMachine()} with a factor of more than two levels.
     *
     * @param data the predictors
     * @param response {@link Response#classes(String[])} of three or more classes
     * @param options the settings of the fits
     * @param multiclassOptions the method and its settings
     * @param run the number of threads and the progress function
     * @return the model
     */
    public static MulticlassModel bartMachineMulticlass(DataTable data, Response response, BartOptions options,
            MulticlassOptions multiclassOptions, RunOptions run) {
        return MulticlassModel.fit(data, response, options, multiclassOptions, run);
    }

    /**
     * {@link #bartMachineMulticlass} in the background, as {@link #bartMachineNoWait}.
     *
     * @param data the predictors
     * @param response {@link Response#classes(String[])} of three or more classes
     * @param options the settings of the fits
     * @param multiclassOptions the method and its settings
     * @param run the number of threads; a progress function is refused: ask {@link BartMachineBuild#bartMachineProgress}
     * @return the build; its {@link BartMachineBuild#bartMachineWait} returns the model
     */
    public static BartMachineBuild<MulticlassModel> bartMachineMulticlassNoWait(DataTable data, Response response, BartOptions options,
            MulticlassOptions multiclassOptions, RunOptions run) {
        return MulticlassModel.start(data, response, options, multiclassOptions, run);
    }

    /**
     * R's {@code bartMachineCV()} for three or more classes: tries every combination of numbers of trees, k and alpha by cross-validation and builds
     * the model of all rows with the best one. The other values of {@link CvOptions} and the searches are for regression and two classes. The models of
     * the folds have the settings of the model that is then built, so k is fixed unless {@link BartOptions.Builder#sampleK(Boolean)} is true.
     *
     * @param data the predictors
     * @param response {@link Response#classes(String[])} of three or more classes
     * @param options the settings that the cross-validation does not choose
     * @param multiclassOptions the method and its settings
     * @param cvOptions the settings to try, the folds and the loss
     * @param run the number of threads and the progress function
     * @return the model and what the cross-validation found; close it, or its model
     */
    public static CvFit<MulticlassModel> bartMachineMulticlassCV(DataTable data, Response response, BartOptions options,
            MulticlassOptions multiclassOptions, CvOptions cvOptions, RunOptions run) {
        return MulticlassModel.fitCv(data, response, options, multiclassOptions, cvOptions, run);
    }

    /**
     * {@link #bartMachineMulticlassCV} in the background, as {@link #bartMachineNoWait}.
     * A stop while it cross-validates leaves no model; one after that only shortens the last model.
     *
     * @param data the predictors
     * @param response {@link Response#classes(String[])} of three or more classes
     * @param options the settings that the cross-validation does not choose
     * @param multiclassOptions the method and its settings
     * @param cvOptions the settings to try, the folds and the loss
     * @param run the number of threads; a progress function is refused: ask {@link BartMachineBuild#bartMachineProgress}
     * @return the build; its {@link BartMachineBuild#bartMachineWait} returns the model and what the cross-validation found
     */
    public static BartMachineBuild<CvFit<MulticlassModel>> bartMachineMulticlassCVNoWait(DataTable data, Response response, BartOptions options,
            MulticlassOptions multiclassOptions, CvOptions cvOptions, RunOptions run) {
        return MulticlassModel.startCv(data, response, options, multiclassOptions, cvOptions, run);
    }

    /**
     * {@link #bartMachineCV} of a model of log(y): the options must have {@link BartOptions.ResponseTransform#LOG}, unless all models to try are heteroskedastic
     * ({@link CvOptions.Builder#heteroskedastic}). The errors of the settings are those of log(y), as in R, but {@link CvOptions.Loss#LOG_DENSITY} is of the density of y;
     * the predictions of the model are on the scale of y. The other parts of {@link ExtendedOptions} are not cross-validated.
     *
     * @param data the predictors
     * @param response numbers above 0, one per row
     * @param options the settings that the cross-validation does not choose
     * @param cvOptions the settings to try, the folds and the search
     * @param run the threads, and a function that is told of the progress
     * @return the model and what the cross-validation found; close it, or its model
     */
    public static CvFit<ExtendedModel> bartMachineExtendedCV(DataTable data, Response response, BartOptions options, CvOptions cvOptions, RunOptions run) {
        return ExtendedModel.fitCv(data, response, options, cvOptions, run);
    }

    /**
     * {@link #bartMachineExtendedCV} in the background, as {@link #bartMachineNoWait}.
     * A stop while it cross-validates leaves no model; one after that only shortens the last model.
     *
     * @param data the predictors
     * @param response numbers above 0, one per row
     * @param options the settings that the cross-validation does not choose
     * @param cvOptions the settings to try, the folds and the search
     * @param run the number of threads; a progress function is refused: ask {@link BartMachineBuild#bartMachineProgress}
     * @return the build; its {@link BartMachineBuild#bartMachineWait} returns the model and what the cross-validation found
     */
    public static BartMachineBuild<CvFit<ExtendedModel>> bartMachineExtendedCVNoWait(DataTable data, Response response, BartOptions options, CvOptions cvOptions, RunOptions run) {
        return ExtendedModel.startCv(data, response, options, cvOptions, run);
    }

    /**
     * Builds a model of numbers or two classes with at least one of the parts of {@link ExtendedOptions}, or with {@link BartOptions.ResponseTransform#LOG}, which
     * combines with all of them but censoring, or with {@link BartOptions.Builder#nonparametricErrors}, which combines with linear covariates only.
     *
     * @param data the predictors, with the linear covariates and the groups among them
     * @param response numbers or two classes, one value per row
     * @param options the settings of the trees and the sampler; weights and interaction constraints are by the columns of the data
     * @param extendedOptions the parts
     * @param run the number of threads and the progress function
     * @return the model
     */
    public static ExtendedModel bartMachineExtended(DataTable data, Response response, BartOptions options, ExtendedOptions extendedOptions,
            RunOptions run) {
        return ExtendedModel.fit(data, response, options, extendedOptions, run);
    }

    /**
     * Builds a model of an ordinal response, as R's {@code bartMachine()} with an ordered factor: a cumulative probit or cloglog model of the level.
     *
     * @param data the predictors
     * @param response the label of every row
     * @param labels the labels from the lowest to the highest, at least three, each of which occurs
     * @param options the settings of the trees and the sampler
     * @param extendedOptions the link, and a linear part or random intercepts, if any
     * @param run the number of threads and the progress function
     * @return the model
     */
    public static ExtendedModel bartMachineOrdinal(DataTable data, String[] response, List<String> labels, BartOptions options,
            ExtendedOptions extendedOptions, RunOptions run) {
        return ExtendedModel.fitOrdinal(data, response, labels, options, extendedOptions, run);
    }

    /**
     * Causal effects of a binary treatment on a response (R's {@code bart_machine_causal()}): BART models of the outcome and, by default, of the
     * propensity score; the conditional effect of every row (CATE) and the average effects ATE, ATT and ATC.
     *
     * @param covariates the covariates
     * @param treatment 0 or 1 per row
     * @param y the response
     * @param options the settings of the fits; classification is not one of them, and sparse is false here unless it is given
     * @param wrapperOptions the settings of the model
     * @param run the number of threads and the progress function
     * @return the model
     */
    public static WrapperModel bartMachineCausal(DataTable covariates, double[] treatment, double[] y, BartOptions options,
            WrapperOptions wrapperOptions, RunOptions run) {
        return WrapperModel.fitCausal(covariates, treatment, y, options, wrapperOptions, run);
    }

    /**
     * {@link #bartMachineCausal} in the background, as {@link #bartMachineNoWait}.
     * A stop while the propensity scores are estimated leaves no model; one after that only shortens the outcome model.
     *
     * @param covariates the covariates
     * @param treatment 0 or 1 per row
     * @param y the response
     * @param options the settings of the fits; classification is not one of them, and sparse is false here unless it is given
     * @param wrapperOptions the settings of the model
     * @param run the number of threads; a progress function is refused: ask {@link BartMachineBuild#bartMachineProgress}
     * @return the build; its {@link BartMachineBuild#bartMachineWait} returns the model
     */
    public static BartMachineBuild<WrapperModel> bartMachineCausalNoWait(DataTable covariates, double[] treatment, double[] y, BartOptions options,
            WrapperOptions wrapperOptions, RunOptions run) {
        return WrapperModel.startCausal(covariates, treatment, y, options, wrapperOptions, run);
    }

    /**
     * Survival (R's {@code bart_machine_survival()}): a discrete-time BART model of the hazard on a grid of times.
     *
     * @param covariates the covariates
     * @param time the positive time of every row
     * @param event 1 for an event, 0 for censoring, per row
     * @param options the settings of the fit; classification is not one of them
     * @param wrapperOptions the settings of the model, such as the number of points of the grid
     * @param run the number of threads and the progress function
     * @return the model
     */
    public static WrapperModel bartMachineSurvival(DataTable covariates, double[] time, int[] event, BartOptions options,
            WrapperOptions wrapperOptions, RunOptions run) {
        return WrapperModel.fitSurvival(covariates, time, event, options, wrapperOptions, run);
    }

    /**
     * {@link #bartMachineSurvival} in the background, as {@link #bartMachineNoWait}.
     *
     * @param covariates the covariates
     * @param time the positive time of every row
     * @param event 1 for an event, 0 for censoring, per row
     * @param options the settings of the fit; classification is not one of them
     * @param wrapperOptions the settings of the model, such as the number of points of the grid
     * @param run the number of threads; a progress function is refused: ask {@link BartMachineBuild#bartMachineProgress}
     * @return the build; its {@link BartMachineBuild#bartMachineWait} returns the model
     */
    public static BartMachineBuild<WrapperModel> bartMachineSurvivalNoWait(DataTable covariates, double[] time, int[] event, BartOptions options,
            WrapperOptions wrapperOptions, RunOptions run) {
        return WrapperModel.startSurvival(covariates, time, event, options, wrapperOptions, run);
    }

    /**
     * Competing risks (R's {@code bart_machine_competing_risks()}): a discrete-time BART model of the cause-specific hazards on a grid of times.
     *
     * @param covariates the covariates
     * @param time the positive time of every row
     * @param event the type of event, 1, 2, ..., or 0 for censoring, per row; at least two types
     * @param options the settings of the fits; classification is not one of them
     * @param wrapperOptions the settings of the model, such as the number of points of the grid
     * @param run the number of threads and the progress function
     * @return the model
     */
    public static WrapperModel bartMachineCompetingRisks(DataTable covariates, double[] time, int[] event, BartOptions options,
            WrapperOptions wrapperOptions, RunOptions run) {
        return WrapperModel.fitCompetingRisks(covariates, time, event, options, wrapperOptions, run);
    }

    /**
     * {@link #bartMachineCompetingRisks} in the background, as {@link #bartMachineNoWait}.
     *
     * @param covariates the covariates
     * @param time the positive time of every row
     * @param event the type of event, 1, 2, ..., or 0 for censoring, per row; at least two types
     * @param options the settings of the fits; classification is not one of them
     * @param wrapperOptions the settings of the model, such as the number of points of the grid
     * @param run the number of threads; a progress function is refused: ask {@link BartMachineBuild#bartMachineProgress}
     * @return the build; its {@link BartMachineBuild#bartMachineWait} returns the model
     */
    public static BartMachineBuild<WrapperModel> bartMachineCompetingRisksNoWait(DataTable covariates, double[] time, int[] event, BartOptions options,
            WrapperOptions wrapperOptions, RunOptions run) {
        return WrapperModel.startCompetingRisks(covariates, time, event, options, wrapperOptions, run);
    }

    /**
     * Recurrent events (R's {@code bart_machine_recurrent()}): a BART model of the intensity of events given the history of each subject.
     *
     * @param covariates the covariates, a row per subject
     * @param eventTimes the times of the events of every subject, increasing and not after its end time; an empty array for none
     * @param endTime the end of the observation of every subject
     * @param options the settings of the fit; classification is not one of them
     * @param wrapperOptions the settings of the model, such as the number of points of the grid
     * @param run the number of threads and the progress function
     * @return the model
     */
    public static WrapperModel bartMachineRecurrent(DataTable covariates, double[][] eventTimes, double[] endTime, BartOptions options,
            WrapperOptions wrapperOptions, RunOptions run) {
        return WrapperModel.fitRecurrent(covariates, eventTimes, endTime, options, wrapperOptions, run);
    }

    /**
     * {@link #bartMachineRecurrent} in the background, as {@link #bartMachineNoWait}.
     *
     * @param covariates the covariates, a row per subject
     * @param eventTimes the times of the events of every subject, increasing and not after its end time; an empty array for none
     * @param endTime the end of the observation of every subject
     * @param options the settings of the fit; classification is not one of them
     * @param wrapperOptions the settings of the model, such as the number of points of the grid
     * @param run the number of threads; a progress function is refused: ask {@link BartMachineBuild#bartMachineProgress}
     * @return the build; its {@link BartMachineBuild#bartMachineWait} returns the model
     */
    public static BartMachineBuild<WrapperModel> bartMachineRecurrentNoWait(DataTable covariates, double[][] eventTimes, double[] endTime, BartOptions options,
            WrapperOptions wrapperOptions, RunOptions run) {
        return WrapperModel.startRecurrent(covariates, eventTimes, endTime, options, wrapperOptions, run);
    }

    /**
     * A hurdle model (R's {@code bart_machine_hurdle()}) of a response that is zero or positive: a BART model of whether it is zero and one of
     * its positive values.
     *
     * @param covariates the covariates
     * @param y the response, not negative, with zeros and at least 5 positive values
     * @param options the settings of the fits; classification is not one of them
     * @param wrapperOptions the settings of the model
     * @param run the number of threads and the progress function
     * @return the model
     */
    public static WrapperModel bartMachineHurdle(DataTable covariates, double[] y, BartOptions options, WrapperOptions wrapperOptions, RunOptions run) {
        return WrapperModel.fitHurdle(covariates, y, options, wrapperOptions, run);
    }

    /**
     * {@link #bartMachineHurdle} in the background, as {@link #bartMachineNoWait}.
     *
     * @param covariates the covariates
     * @param y the response, not negative, with zeros and at least 5 positive values
     * @param options the settings of the fits; classification is not one of them
     * @param wrapperOptions the settings of the model
     * @param run the number of threads; a progress function is refused: ask {@link BartMachineBuild#bartMachineProgress}
     * @return the build; its {@link BartMachineBuild#bartMachineWait} returns the model
     */
    public static BartMachineBuild<WrapperModel> bartMachineHurdleNoWait(DataTable covariates, double[] y, BartOptions options, WrapperOptions wrapperOptions, RunOptions run) {
        return WrapperModel.startHurdle(covariates, y, options, wrapperOptions, run);
    }

    /**
     * Poisson or negative binomial regression of counts with log-linear BART (Murray 2021; R's {@code bart_machine_count()}): the logarithm of the rate is
     * a sum of trees, and the mean of a row is its exposure times its rate.
     *
     * @param covariates the covariates
     * @param y the counts: whole numbers, not negative and not all 0
     * @param options the settings of the fit, but {@code sampleK(true)}, {@code numWarmStart}, {@code dispersedStarts} and those of the error variance ({@code q},
     *     {@code nu}, {@code varianceEstimate}, {@code sigSqEst}), which a count model does not have
     * @param wrapperOptions {@code family}, {@code exposure}, {@code priorSd}, {@code dispersionPrior} and {@code confLevel}
     * @param run the number of threads and the progress function
     * @return the model, which predicts by {@link WrapperModel#predictCount(DataTable, double[], double, boolean, int)}
     */
    public static WrapperModel bartMachineCount(DataTable covariates, double[] y, BartOptions options, WrapperOptions wrapperOptions, RunOptions run) {
        return WrapperModel.fitCount(covariates, y, options, wrapperOptions, run);
    }

    /**
     * {@link #bartMachineCount} in the background, as {@link #bartMachineNoWait}.
     *
     * @param covariates the covariates
     * @param y the counts: whole numbers, not negative and not all 0
     * @param options the settings of the fit, but {@code sampleK(true)}, {@code numWarmStart}, {@code dispersedStarts} and those of the error variance ({@code q},
     *     {@code nu}, {@code varianceEstimate}, {@code sigSqEst}), which a count model does not have
     * @param wrapperOptions {@code family}, {@code exposure}, {@code priorSd}, {@code dispersionPrior} and {@code confLevel}
     * @param run the number of threads; a progress function is refused: ask {@link BartMachineBuild#bartMachineProgress}
     * @return the build; its {@link BartMachineBuild#bartMachineWait} returns the model
     */
    public static BartMachineBuild<WrapperModel> bartMachineCountNoWait(DataTable covariates, double[] y, BartOptions options, WrapperOptions wrapperOptions, RunOptions run) {
        return WrapperModel.startCount(covariates, y, options, wrapperOptions, run);
    }

    /**
     * Builds a Bayesian causal forest, R's {@code bart_machine_bcf()}.
     *
     * @param covariates the covariates; missing values are imputed unless {@link BcfOptions.Builder#impute} says otherwise
     * @param treatment 0 or 1 per row, both present
     * @param y the response
     * @param options the settings of the forest of mu and of the sampler: {@link BcfModel#defaultOptions()}, changed as needed
     * @param bcfOptions the settings of the forest of the effect, the propensity scores and the average effects
     * @param run the number of threads and the progress function
     * @return the model
     */
    public static BcfModel bartMachineBcf(DataTable covariates, double[] treatment, double[] y, BartOptions options, BcfOptions bcfOptions,
            RunOptions run) {
        return BcfModel.fit(covariates, treatment, y, options, bcfOptions, run);
    }

    /**
     * {@link #bartMachineBcf} in the background, as {@link #bartMachineNoWait}.
     * A stop while the propensity scores are estimated leaves no model; one after that only shortens the outcome model.
     *
     * @param covariates the covariates; missing values are imputed unless {@link BcfOptions.Builder#impute} says otherwise
     * @param treatment 0 or 1 per row, both present
     * @param y the response
     * @param options the settings of the forest of mu and of the sampler: {@link BcfModel#defaultOptions()}, changed as needed
     * @param bcfOptions the settings of the forest of the effect, the propensity scores and the average effects
     * @param run the number of threads; a progress function is refused: ask {@link BartMachineBuild#bartMachineProgress}
     * @return the build; its {@link BartMachineBuild#bartMachineWait} returns the model
     */
    public static BartMachineBuild<BcfModel> bartMachineBcfNoWait(DataTable covariates, double[] treatment, double[] y, BartOptions options, BcfOptions bcfOptions,
            RunOptions run) {
        return BcfModel.start(covariates, treatment, y, options, bcfOptions, run);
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
    public static SavedModel bartMachineLoad(Path file) throws IOException {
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
    public static SavedModel bartMachineClasses(DataTable data, Response response, BartOptions options, RunOptions run) {
        return response.isMulticlass() ? Bart.bartMachineMulticlass(data, response, options, MulticlassOptions.defaults(), run)
                : Bart.bartMachine(data, response, options, run);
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
            case MULTICLASS_SEQUENTIAL, MULTICLASS_PROBIT_INDEPENDENT, MULTICLASS_PROBIT, MULTICLASS_LOGIT -> MulticlassModel.fromBytes(bytes);
            case LINEAR_PART, RANDOM_INTERCEPTS, ORDINAL, HETEROSKEDASTIC, CENSORED, LOG_RESPONSE, QUANTILE, NONPARAMETRIC_ERRORS -> ExtendedModel.fromBytes(bytes);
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
     * @param kFolds the number of folds, such as 5
     * @param run the number of threads and the progress function
     * @return the predictions and their errors
     */
    public static CrossValidation kFoldCv(DataTable data, Response response, BartOptions options, Grid grid, int kFolds, RunOptions run) {
        return kFoldCv(data, response, options, grid, kFolds, CvOptions.Loss.BRIER, 0.5, run);
    }

    /**
     * The same with given folds.
     *
     * @param data the predictors
     * @param response what to predict
     * @param options the settings that the grid does not change
     * @param grid the settings to compare
     * @param foldsVec the fold of every row, from 0 to the number of folds - 1
     * @param run the number of threads and the progress function
     * @return the predictions and their errors
     */
    public static CrossValidation kFoldCv(DataTable data, Response response, BartOptions options, Grid grid, int[] foldsVec, RunOptions run) {
        return kFoldCv(data, response, options, grid, foldsVec, CvOptions.Loss.BRIER, 0.5, run);
    }

    /**
     * The same with random folds and another error that decides.
     *
     * @param data the predictors
     * @param response what to predict
     * @param options the settings that the grid does not change
     * @param grid the settings to compare
     * @param kFolds the number of folds, such as 5
     * @param lossFunction the error that {@link CrossValidation#oosError} has and {@link CrossValidation#best} minimizes; for regression
     *     {@link CvOptions.Loss#RMSE} or {@link CvOptions.Loss#LOG_DENSITY}, with which the folds' models have other seeds, as in R
     * @param probRuleClass the probability above which the positive class is predicted, such as 0.5
     * @param run the number of threads and the progress function
     * @return the predictions and their errors
     */
    public static CrossValidation kFoldCv(DataTable data, Response response, BartOptions options, Grid grid, int kFolds, CvOptions.Loss lossFunction,
            double probRuleClass, RunOptions run) {
        return runFolds(data, response, options, null, grid, null, kFolds, lossFunction, probRuleClass, SummarizePosteriorVia.MEAN, run);
    }

    /**
     * The same with given folds and another error that decides.
     *
     * @param data the predictors
     * @param response what to predict
     * @param options the settings that the grid does not change
     * @param grid the settings to compare
     * @param foldsVec the fold of every row, from 0 to the number of folds - 1
     * @param lossFunction the error that {@link CrossValidation#oosError} has and {@link CrossValidation#best} minimizes; for regression
     *     {@link CvOptions.Loss#RMSE} or {@link CvOptions.Loss#LOG_DENSITY}, with which the folds' models have other seeds, as in R
     * @param probRuleClass the probability above which the positive class is predicted, such as 0.5
     * @param run the number of threads and the progress function
     * @return the predictions and their errors
     */
    public static CrossValidation kFoldCv(DataTable data, Response response, BartOptions options, Grid grid, int[] foldsVec, CvOptions.Loss lossFunction,
            double probRuleClass, RunOptions run) {
        int[] fromOne = foldsFromOne(foldsVec, data.rows());
        return runFolds(data, response, options, null, grid, fromOne, numFolds(fromOne), lossFunction, probRuleClass, SummarizePosteriorVia.MEAN, run);
    }

    /**
     * The same, with random folds, for a regression whose noise has a standard deviation that depends on the predictors
     * ({@link ExtendedOptions.Builder#heteroskedastic(boolean)}), on which nu and q have no effect. The other parts are not cross-validated.
     *
     * @param data the predictors
     * @param response numbers, one per row
     * @param options the settings that the grid does not change
     * @param extendedOptions {@code heteroskedastic}, {@code numVarianceTrees} and {@code variancePriorSd}
     * @param grid the settings to compare
     * @param kFolds the number of folds, such as 5
     * @param lossFunction {@link CvOptions.Loss#RMSE} or {@link CvOptions.Loss#LOG_DENSITY}
     * @param run the number of threads and the progress function
     * @return the predictions and their errors
     */
    public static CrossValidation kFoldCv(DataTable data, Response response, BartOptions options, ExtendedOptions extendedOptions, Grid grid, int kFolds,
            CvOptions.Loss lossFunction, RunOptions run) {
        return runFolds(data, response, options, extendedOptions, grid, null, kFolds, lossFunction, 0.5, SummarizePosteriorVia.MEAN, run);
    }

    /**
     * The same with given folds.
     *
     * @param data the predictors
     * @param response numbers, one per row
     * @param options the settings that the grid does not change
     * @param extendedOptions {@code heteroskedastic}, {@code numVarianceTrees} and {@code variancePriorSd}
     * @param grid the settings to compare
     * @param foldsVec the fold of every row, from 0 to the number of folds - 1
     * @param lossFunction {@link CvOptions.Loss#RMSE} or {@link CvOptions.Loss#LOG_DENSITY}
     * @param run the number of threads and the progress function
     * @return the predictions and their errors
     */
    public static CrossValidation kFoldCv(DataTable data, Response response, BartOptions options, ExtendedOptions extendedOptions, Grid grid, int[] foldsVec,
            CvOptions.Loss lossFunction, RunOptions run) {
        int[] fromOne = foldsFromOne(foldsVec, data.rows());
        return runFolds(data, response, options, extendedOptions, grid, fromOne, numFolds(fromOne), lossFunction, 0.5, SummarizePosteriorVia.MEAN, run);
    }

    /**
     * The same with random folds and every argument of R's: the predictions of a regression can also be the medians or the modes of the posterior draws (R's
     * {@code summarize_posterior_via}), and the errors are those of these predictions.
     *
     * @param data the predictors
     * @param response what to predict
     * @param options the settings that the grid does not change
     * @param extendedOptions {@code heteroskedastic}, {@code numVarianceTrees} and {@code variancePriorSd} of a regression, or {@code null}
     * @param grid the settings to compare
     * @param kFolds the number of folds, such as 5
     * @param lossFunction the error that decides ({@link CvOptions.Loss#BRIER}: the default of the kind of response)
     * @param probRuleClass the probability above which the positive class is predicted, such as 0.5
     * @param summarizePosteriorVia what the predictions of a regression are of the draws; classification takes only the mean
     * @param run the number of threads, the progress function and whether R's warning about means of models of log(y) that a few extreme draws rule is printed
     *     ({@link RunOptions#withVerbose})
     * @return the predictions and their errors
     */
    public static CrossValidation kFoldCv(DataTable data, Response response, BartOptions options, ExtendedOptions extendedOptions, Grid grid, int kFolds,
            CvOptions.Loss lossFunction, double probRuleClass, SummarizePosteriorVia summarizePosteriorVia, RunOptions run) {
        return runFolds(data, response, options, extendedOptions, grid, null, kFolds, lossFunction, probRuleClass, summarizePosteriorVia, run);
    }

    /**
     * The same with given folds.
     *
     * @param data the predictors
     * @param response what to predict
     * @param options the settings that the grid does not change
     * @param extendedOptions {@code heteroskedastic}, {@code numVarianceTrees} and {@code variancePriorSd} of a regression, or {@code null}
     * @param grid the settings to compare
     * @param foldsVec the fold of every row, from 0 to the number of folds - 1
     * @param lossFunction the error that decides ({@link CvOptions.Loss#BRIER}: the default of the kind of response)
     * @param probRuleClass the probability above which the positive class is predicted, such as 0.5
     * @param summarizePosteriorVia what the predictions of a regression are of the draws; classification takes only the mean
     * @param run the number of threads, the progress function and whether R's warning about means of models of log(y) that a few extreme draws rule is printed
     *     ({@link RunOptions#withVerbose})
     * @return the predictions and their errors
     */
    public static CrossValidation kFoldCv(DataTable data, Response response, BartOptions options, ExtendedOptions extendedOptions, Grid grid, int[] foldsVec,
            CvOptions.Loss lossFunction, double probRuleClass, SummarizePosteriorVia summarizePosteriorVia, RunOptions run) {
        int[] fromOne = foldsFromOne(foldsVec, data.rows());
        return runFolds(data, response, options, extendedOptions, grid, fromOne, numFolds(fromOne), lossFunction, probRuleClass, summarizePosteriorVia, run);
    }

    /** The folds are numbered from 1; extendedOptions is null for plain models. */
    private static CrossValidation runFolds(DataTable data, Response response, BartOptions options, ExtendedOptions extendedOptions, Grid grid, int[] folds,
            int numFolds, CvOptions.Loss loss, double probRuleClass, SummarizePosteriorVia summarizePosteriorVia, RunOptions run) {
        if (extendedOptions != null && response.isClassification()) {
            throw new IllegalArgumentException("heteroskedastic needs a numeric response");
        }
        CrossValidation[] result = new CrossValidation[1];
        call(data, response, options, run, (table, y, o, progress, stub, arena) -> {
            MemorySegment g = grid.forCall(arena);
            MemorySegment fold = folds == null ? MemorySegment.NULL : arena.allocateFrom(JAVA_INT, folds);
            MemorySegment out = arena.allocate(ADDRESS);
            MemorySegment e = extendedOptions == null ? MemorySegment.NULL : extendedOptions.forCall(response.values(), data.rows(), arena);
            int via = summarizePosteriorVia.ordinal();
            Native.call(() -> (int) Native.K_FOLD_CV_VIA.invokeExact(table, y, o, e, g, fold, numFolds, loss.ordinal(), probRuleClass, via, run.numThreads(), stub,
                    MemorySegment.NULL, out), progress);
            Results results = Results.take(out.get(ADDRESS, 0));
            warnOfUnreliableMeans(results, data.rows(), run);
            result[0] = CrossValidation.of(results, response);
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
     * numbers or two classes, an {@link ExtendedModel} if a heteroskedastic one is chosen, a {@link MulticlassModel} (with the default method) for three or
     * more classes. {@link Bart#bartMachineCV} and
     * {@link Bart#bartMachineMulticlassCV} do the same for one kind.
     *
     * @param data the predictors
     * @param response what to predict, one value per row
     * @param options the settings that the cross-validation does not choose
     * @param cvOptions the settings to try, the folds, the loss and the search
     * @param run the number of threads and the progress function
     * @return the model and what the cross-validation found; close it, or its model
     */
    public static CvFit<? extends SavedModel> bartMachineClassesCV(DataTable data, Response response, BartOptions options, CvOptions cvOptions, RunOptions run) {
        if (response.isMulticlass()) {
            return Bart.bartMachineMulticlassCV(data, response, options, MulticlassOptions.defaults(), cvOptions, run);
        }
        CvFit<BartModel> fit = Bart.bartMachineCV(data, response, options, cvOptions, run);
        return fit.extended() == null ? fit : fit.ofExtended();
    }

    /**
     * Tests whether some columns help to predict the response: the model is compared with models of data whose rows of these columns are permuted
     * together.
     * This is the test for whether a column matters given the others; a factor is permuted as a whole. The p-value
     * does not say how much it matters: for that, compare the error out of sample (kFoldCv) with and without the
     * column.
     *
     * @param data the predictors
     * @param response what to predict
     * @param options the settings of the models
     * @param covariates the names of the columns to test; none for all of them, by permuting the response
     *     (a response of three or more classes goes to {@link MulticlassModel#covImportanceTest})
     * @param numPermutations the number of models of permuted data; the p-value is at least 1 / (numPermutations + 1)
     * @param run the number of threads and the progress function
     * @return the fits and the p-value
     */
    public static PermutationTest covImportanceTest(DataTable data, Response response, BartOptions options, List<String> covariates, int numPermutations,
            RunOptions run) {
        if (response.isMulticlass()) {
            return MulticlassModel.covImportanceTest(data, response, options, MulticlassOptions.defaults(), covariates, numPermutations, run);
        }
        PermutationTest[] result = new PermutationTest[1];
        call(data, response, options, run, (table, y, o, progress, stub, arena) -> {
            MemorySegment at = arena.allocate(JAVA_INT, Math.max(1, covariates.size()));
            int numColumns = covariates.size();
            for (int i = 0; i < numColumns; i++) {
                at.setAtIndex(JAVA_INT, i, data.indexOf(covariates.get(i)));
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
     * R's {@code cov_importance_test(..., stop_alpha)}: {@link #covImportanceTest} that stops as soon as the p-value is above {@code stopAlpha}
     * whatever the remaining permutations give (the sequential p-value of Besag and Clifford 1991). The permuted fits are those of the permutations
     * done, the first ones of the test without a stop; the p-value is (b + 1) / (permutations done + 1).
     *
     * @param data the predictors
     * @param response what to predict
     * @param options the settings of the models
     * @param covariates the columns whose rows are permuted; empty for all of them
     * @param numPermutations the most models of permuted data
     * @param stopAlpha between 0 and 1, or NaN never to stop
     * @param run the number of threads (the result does not depend on it) and the progress function
     * @return the fit, the permuted fits done and the p-value
     */
    public static PermutationTest covImportanceTest(DataTable data, Response response, BartOptions options, List<String> covariates, int numPermutations,
            double stopAlpha, RunOptions run) {
        if (response.isMulticlass()) {
            throw new IllegalArgumentException("a test for three or more classes has no early stop, as in R");
        }
        int stopAfter = permutationStopAfter(stopAlpha, numPermutations);
        PermutationTest[] result = new PermutationTest[1];
        call(data, response, options, run, (table, y, o, progress, stub, arena) -> {
            MemorySegment at = arena.allocate(JAVA_INT, Math.max(1, covariates.size()));
            int numColumns = covariates.size();
            for (int i = 0; i < numColumns; i++) {
                at.setAtIndex(JAVA_INT, i, data.indexOf(covariates.get(i)));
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
     * The residuals of the least-squares regression of {@code y} on the model matrix of the data ({@link #dummifyData} with the default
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
    public static Matrix dummifyData(DataTable data, BartOptions options) {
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
     * <p>As in R, the models have one chain for a regression and one per thread for a classification, whatever {@code numChains} says, at most 250
     * iterations of burn-in and at least 100 samples; so the result for a classification depends on the number of threads, also with a seed.
     * The models always have uniform split probabilities, so {@code sparse} in {@code options} is ignored: the sparse prior piles the splits of
     * every model, null ones included, onto a few features, which raises the cutoffs until hardly anything is selected.
     *
     * <p>How much the rules find depends on the data, and not always in the expected direction. In the package's calibration study
     * (calibration/inference/var_selection_study.R, 50 data sets per setting) the local rule found all five useful features of Friedman's function
     * with 250 and with 500 records, but the global max rule found 95% of them with 250 records and 89% with 500: with more records the weakest
     * useful feature fell below the global cutoff more often. With small linear effects the global rules found 30-40% of the useful features and
     * in classification 40-65%, where the local rule found 60-90%. The error rates kept to {@code alpha} in every setting. This is a property of
     * the procedures, not of their implementation (run with the models of the R package dbarts they found the same): the global rules guard
     * against any false selection, which costs power for weak effects, so the local rule is the one to use when weak effects matter.
     * Not selected does not mean unimportant. The proportions sum to 1, so a few strong features, which take most of
     * the splits, push the others below their own proportions under permuted responses, however much they matter; and
     * every level of a factor is judged by itself. To ask whether a column matters, use covImportanceTest.
     *
     * @param data the predictors
     * @param response what to predict
     * @param options the settings of the models, except for the number of trees
     * @param settings the settings of the procedure
     * @param run the number of threads and the progress function
     * @return the features chosen by each of three rules
     */
    public static VariableSelection varSelectionByPermute(DataTable data, Response response, BartOptions options, SelectionOptions settings, RunOptions run) {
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
     * R's {@code var_selection_by_permute_cv()}: which of the three rules of {@link #varSelectionByPermute} selects the features that predict best out of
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
    public static VariableSelectionCv varSelectionByPermuteCv(DataTable data, Response response, BartOptions options, SelectionCvOptions settings,
            RunOptions run) {
        int[] folds = settings.foldsVec() == null ? null : foldsFromOne(settings.foldsVec(), data.rows());
        int numFolds = folds == null ? settings.kFolds() : numFolds(folds);
        VariableSelectionCv[] result = new VariableSelectionCv[1];
        call(data, response, options, run, (table, y, o, progress, stub, arena) -> {
            warnOfPermutations(settings.numPermutations(), settings.alpha(), run);
            MemorySegment fold = folds == null ? MemorySegment.NULL : arena.allocateFrom(JAVA_INT, folds);
            MemorySegment out = arena.allocate(ADDRESS);
            Native.call(() -> (int) Native.SELECT_VARIABLES_CV.invokeExact(table, y, o, fold, numFolds, settings.numReplicates(),
                    settings.numPermutations(), settings.numTrees(), settings.alpha(), settings.numTreesFinal(), settings.probRuleClass(), run.numThreads(),
                    stub, MemorySegment.NULL, out), progress);
            result[0] = selectionCv(Results.take(out.get(ADDRESS, 0)), featureNames(data, options, response.isClassification()));
        });
        return result[0];
    }

    static VariableSelectionCv selectionCv(Results results, List<String> features) {
        Results r = results.shifted(-1, "folds");
        Map<SelectionRule, List<String>> chosen = new EnumMap<>(SelectionRule.class);
        for (SelectionRule rule : SelectionRule.values()) {
            chosen.put(rule, chosenBy(rule.ordinal(), r.get("chosen"), features));
        }
        return new VariableSelectionCv(SelectionRule.values()[(int) r.scalar("best_method")],
                Arrays.stream(r.integers("important_vars_cv")).mapToObj(features::get).toList(), r.matrix("error_by_method"), r.integers("folds"),
                features, r.get("inclusion"), chosen);
    }

    /** R's warning about means of a model of log(y) that a few extreme draws rule. */
    static void warnOfUnreliableMeans(Results results, int rows, RunOptions run) {
        double[] counts = results.getOrNull("unreliable_means");
        if (run.verbose() && counts != null) {
            int numUnreliable = (int) Arrays.stream(counts).max().orElse(0);
            Native.warning((buffer, size) -> (int) Native.UNRELIABLE_MEANS_WARNING.invokeExact(numUnreliable, rows, buffer, size));
        }
    }

    static void warnOfPermutations(int numPermutations, double alpha, RunOptions run) {
        if (run.verbose()) {
            Native.warning((buffer, size) -> (int) Native.PERMUTATIONS_WARNING.invokeExact(numPermutations, alpha, buffer, size));
        }
    }

    /** The features of a rule: the column of the engine's features x 3 matrix of 1 and 0. */
    static List<String> chosenBy(int rule, double[] chosen, List<String> features) {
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
     * How much models of the same data use each feature, by their splits, with R's 20 trees in every model.
     * The proportions say how the trees use the features, not whether a feature matters: a factor has a proportion
     * per level (add them up for the column), and strong features take splits from the others. To ask whether a
     * column matters, use covImportanceTest.
     *
     * @param data the predictors
     * @param response what to predict
     * @param options the settings of the models, except for the number of trees
     * @param numReplicates the number of models (5 in R)
     * @param run the number of threads and the progress function
     * @return the share of every feature in every model
     */
    public static VariableImportance investigateVarImportance(DataTable data, Response response, BartOptions options, int numReplicates, RunOptions run) {
        return investigateVarImportance(data, response, options, numReplicates, 20, CountType.SPLITS, run);
    }

    /**
     * How much models of the same data use each feature, with R's 20 trees in every model: few trees show the important features best.
     *
     * @param data the predictors
     * @param response what to predict
     * @param options the settings of the models, except for the number of trees
     * @param numReplicates the number of models (5 in R)
     * @param type whether to count the splits on a feature or the trees that split on it (R's {@code type})
     * @param run the number of threads and the progress function
     * @return the share of every feature in every model
     */
    public static VariableImportance investigateVarImportance(DataTable data, Response response, BartOptions options, int numReplicates, CountType type,
            RunOptions run) {
        return investigateVarImportance(data, response, options, numReplicates, 20, type, run);
    }

    /**
     * How much models of the same data use each feature (R's {@code investigate_var_importance()}).
     *
     * @param data the predictors
     * @param response what to predict
     * @param options the settings of the models, except for the number of trees
     * @param numReplicates the number of models (5 in R)
     * @param numTrees the number of trees of every model (20 in R)
     * @param type whether to count the splits on a feature or the trees that split on it (R's {@code type})
     * @param run the number of threads and the progress function
     * @return the share of every feature in every model
     */
    public static VariableImportance investigateVarImportance(DataTable data, Response response, BartOptions options, int numReplicates, int numTrees,
            CountType type, RunOptions run) {
        List<String> features = featureNames(data, options, response.isClassification());
        int size = BartModel.checkedSize(Math.max(1, numReplicates), features.size());
        double[][] shares = new double[1][];
        call(data, response, options.toBuilder().numTrees(numTrees).build(), run, (table, y, o, progress, stub, arena) -> {
            MemorySegment out = arena.allocate(JAVA_DOUBLE, size);
            Native.call(() -> (int) Native.REPLICATE_INCLUSION.invokeExact(table, y, o, numReplicates, type.ordinal(), run.numThreads(), stub,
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
    public static Interactions interactionInvestigator(DataTable data, Response response, BartOptions options, int numReplicates, RunOptions run) {
        return interactionInvestigator(data, response, options, numReplicates, 20, run);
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
    public static Interactions interactionInvestigator(DataTable data, Response response, BartOptions options, int numReplicates, int numTrees, RunOptions run) {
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
     * @param numTrees the numbers of trees to compare
     * @param numReplicates the number of models of every size
     * @param inSample whether the error is that on the training data; otherwise on rows held out at random
     * @param holdoutShare the share of the rows that is held out (0.3 in R)
     * @param run the number of threads and the progress function
     * @return the root mean squared error of every replicate (rows) for every number of trees (columns)
     */
    public static Matrix rmseByNumTrees(DataTable data, Response response, BartOptions options, int[] numTrees, int numReplicates, boolean inSample,
            double holdoutShare, RunOptions run) {
        int size = BartModel.checkedSize(Math.max(1, numReplicates), Math.max(1, numTrees.length));
        double[][] errors = new double[1][];
        call(data, response, options, run, (table, y, o, progress, stub, arena) -> {
            MemorySegment out = arena.allocate(JAVA_DOUBLE, size);
            MemorySegment counts = arena.allocateFrom(JAVA_INT, numTrees.length == 0 ? new int[1] : numTrees);
            Native.call(() -> (int) Native.RMSE_BY_NUM_TREES.invokeExact(table, y, o, counts, numTrees.length, numReplicates, inSample ? 1 : 0, holdoutShare,
                    run.numThreads(), stub, MemorySegment.NULL, out), progress);
            errors[0] = out.toArray(JAVA_DOUBLE);
        });
        return new Matrix(numReplicates, numTrees.length, errors[0]);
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

    // ---- An ordinal response: labels with an order, as an ordered factor in R. The response, the labels and the extended options are those of bartMachineOrdinal().

    /**
     * R's {@code k_fold_cv()} of an ordinal response, with random folds.
     *
     * @param data the predictors
     * @param response the label of every row
     * @param labels the labels from the lowest to the highest, at least three, each of which occurs
     * @param options the settings that the grid does not change
     * @param extendedOptions linear covariates, random intercepts and the link, or {@link ExtendedOptions#defaults()}
     * @param grid the settings to compare, without {@code nu} and {@code q}
     * @param kFolds the number of folds, such as 5
     * @param lossFunction the error that decides; {@link CvOptions.Loss#RPS} is R's default
     * @param run the number of threads and the progress function
     * @return the probabilities and their errors
     */
    public static OrdinalCrossValidation kFoldCv(DataTable data, String[] response, List<String> labels, BartOptions options, ExtendedOptions extendedOptions, Grid grid,
            int kFolds, CvOptions.Loss lossFunction, RunOptions run) {
        return OrdinalFits.kFoldCv(data, response, labels, options, extendedOptions, grid, null, kFolds, lossFunction, run);
    }

    /**
     * R's {@code k_fold_cv()} of an ordinal response, with given folds.
     *
     * @param data the predictors
     * @param response the label of every row
     * @param labels the labels from the lowest to the highest, at least three, each of which occurs
     * @param options the settings that the grid does not change
     * @param extendedOptions linear covariates, random intercepts and the link, or {@link ExtendedOptions#defaults()}
     * @param grid the settings to compare, without {@code nu} and {@code q}
     * @param foldsVec the fold of every row, from 0 to the number of folds - 1
     * @param lossFunction the error that decides; {@link CvOptions.Loss#RPS} is R's default
     * @param run the number of threads and the progress function
     * @return the probabilities and their errors
     */
    public static OrdinalCrossValidation kFoldCv(DataTable data, String[] response, List<String> labels, BartOptions options, ExtendedOptions extendedOptions, Grid grid,
            int[] foldsVec, CvOptions.Loss lossFunction, RunOptions run) {
        int[] fromOne = foldsFromOne(foldsVec, data.rows());
        return OrdinalFits.kFoldCv(data, response, labels, options, extendedOptions, grid, fromOne, numFolds(fromOne), lossFunction, run);
    }

    /**
     * R's {@code bartMachineCV()} of an ordinal response: tries settings by cross-validation and builds the model of all rows with the best one.
     *
     * @param data the predictors
     * @param response the label of every row
     * @param labels the labels from the lowest to the highest, at least three, each of which occurs
     * @param options the settings that the cross-validation does not choose
     * @param extendedOptions linear covariates, random intercepts and the link, or {@link ExtendedOptions#defaults()}
     * @param cvOptions the settings to try, without pairs of {@code nu} and {@code q}, the folds, the loss (by default {@link CvOptions.Loss#RPS}) and the search; with the link
     *     {@code CLOGLOG}, whose prior has no {@code k}, only one value of it
     * @param run the number of threads and the progress function
     * @return the model and what the cross-validation found; close it, or its model
     */
    public static CvFit<ExtendedModel> bartMachineCV(DataTable data, String[] response, List<String> labels, BartOptions options, ExtendedOptions extendedOptions,
            CvOptions cvOptions, RunOptions run) {
        return OrdinalFits.fitCv(data, response, labels, options, extendedOptions, cvOptions, run);
    }

    /**
     * {@link #bartMachineCV(DataTable, String[], List, BartOptions, ExtendedOptions, CvOptions, RunOptions)} in the background, as {@link #bartMachineNoWait}.
     * A stop while it cross-validates leaves no model; one after that only shortens the last model.
     *
     * @param data the predictors
     * @param response the label of every row
     * @param labels the labels from the lowest to the highest, at least three, each of which occurs
     * @param options the settings that the cross-validation does not choose
     * @param extendedOptions linear covariates, random intercepts and the link, or {@link ExtendedOptions#defaults()}
     * @param cvOptions the settings to try, without pairs of {@code nu} and {@code q}, the folds, the loss (by default {@link CvOptions.Loss#RPS}) and the search; with the link
     *     {@code CLOGLOG}, whose prior has no {@code k}, only one value of it
     * @param run the number of threads; a progress function is refused: ask {@link BartMachineBuild#bartMachineProgress}
     * @return the build; its {@link BartMachineBuild#bartMachineWait} returns the model and what the cross-validation found
     */
    public static BartMachineBuild<CvFit<ExtendedModel>> bartMachineCVNoWait(DataTable data, String[] response, List<String> labels, BartOptions options, ExtendedOptions extendedOptions,
            CvOptions cvOptions, RunOptions run) {
        return ExtendedModel.startOrdinalCv(data, response, labels, options, extendedOptions, cvOptions, run);
    }

    /**
     * R's {@code cov_importance_test()} of an ordinal response: the fits are in-sample ranked probability scores, small for a good fit.
     *
     * @param data the predictors
     * @param response the label of every row
     * @param labels the labels from the lowest to the highest, at least three, each of which occurs
     * @param options the settings of the model
     * @param extendedOptions linear covariates, random intercepts and the link, or {@link ExtendedOptions#defaults()}
     * @param covariates the columns to permute together, also linear covariates and that of the random intercepts; none: all, by permuting the response
     * @param numPermutations the number of permutations, such as 100
     * @param stopAlpha R's {@code stop_alpha}: ends the test early once the p-value must be above it; NaN for all permutations
     * @param run the number of threads and the progress function
     * @return the scores and the p-value
     */
    public static PermutationTest covImportanceTest(DataTable data, String[] response, List<String> labels, BartOptions options, ExtendedOptions extendedOptions,
            List<String> covariates, int numPermutations, double stopAlpha, RunOptions run) {
        return OrdinalFits.covImportanceTest(data, response, labels, options, extendedOptions, covariates, numPermutations, stopAlpha, run);
    }

    /**
     * R's {@code investigate_var_importance()} of an ordinal response. Linear covariates and random intercepts are no features.
     *
     * @param data the predictors
     * @param response the label of every row
     * @param labels the labels from the lowest to the highest, at least three, each of which occurs
     * @param options the settings of the models, but for the number of trees
     * @param extendedOptions linear covariates, random intercepts and the link, or {@link ExtendedOptions#defaults()}
     * @param numReplicates the number of models (5 in R)
     * @param numTrees the trees of each (20 in R: few trees make the features compete)
     * @param type whether to count the splits on a feature or the trees that use it
     * @param run the number of threads and the progress function
     * @return the shares
     */
    public static VariableImportance investigateVarImportance(DataTable data, String[] response, List<String> labels, BartOptions options, ExtendedOptions extendedOptions,
            int numReplicates, int numTrees, CountType type, RunOptions run) {
        return OrdinalFits.investigateVarImportance(data, response, labels, options, extendedOptions, numReplicates, numTrees, type, run);
    }

    /**
     * R's {@code interaction_investigator()} of an ordinal response.
     *
     * @param data the predictors
     * @param response the label of every row
     * @param labels the labels from the lowest to the highest, at least three, each of which occurs
     * @param options the settings of the models, but for the number of trees
     * @param extendedOptions linear covariates, random intercepts and the link, or {@link ExtendedOptions#defaults()}
     * @param numReplicates the number of models (5 in R)
     * @param numTrees the trees of each (20 in R)
     * @param run the number of threads and the progress function
     * @return the counts
     */
    public static Interactions interactionInvestigator(DataTable data, String[] response, List<String> labels, BartOptions options, ExtendedOptions extendedOptions,
            int numReplicates, int numTrees, RunOptions run) {
        return OrdinalFits.interactionInvestigator(data, response, labels, options, extendedOptions, numReplicates, numTrees, run);
    }

    /**
     * R's {@code var_selection_by_permute()} of an ordinal response. The selection is among the features of the trees: linear covariates and random intercepts are in every model. As
     * in R, the models that select have one chain per thread, so the result depends on the number of threads.
     *
     * @param data the predictors
     * @param response the label of every row
     * @param labels the labels from the lowest to the highest, at least three, each of which occurs
     * @param options the settings of the models
     * @param extendedOptions linear covariates, random intercepts and the link, or {@link ExtendedOptions#defaults()}
     * @param settings the numbers of models and trees and the level
     * @param run the number of threads and the progress function
     * @return the features that each rule chooses
     */
    public static VariableSelection varSelectionByPermute(DataTable data, String[] response, List<String> labels, BartOptions options, ExtendedOptions extendedOptions,
            SelectionOptions settings, RunOptions run) {
        return OrdinalFits.varSelectionByPermute(data, response, labels, options, extendedOptions, settings, run);
    }

    /**
     * R's {@code var_selection_by_permute_cv()} of an ordinal response, whose rules are compared by the ranked probability score. The selection is among the features of the trees: linear covariates and random intercepts are in every model. As
     * in R, the models that select have one chain per thread, so the result depends on the number of threads.
     *
     * @param data the predictors
     * @param response the label of every row
     * @param labels the labels from the lowest to the highest, at least three, each of which occurs
     * @param options the settings of the models
     * @param extendedOptions linear covariates, random intercepts and the link, or {@link ExtendedOptions#defaults()}
     * @param settings the folds, the numbers of models and trees and the level
     * @param run the number of threads and the progress function
     * @return the best rule and the features it chooses
     */
    public static VariableSelectionCv varSelectionByPermuteCv(DataTable data, String[] response, List<String> labels, BartOptions options, ExtendedOptions extendedOptions,
            SelectionCvOptions settings, RunOptions run) {
        return OrdinalFits.varSelectionByPermuteCv(data, response, labels, options, extendedOptions, settings, run);
    }
}
